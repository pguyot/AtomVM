/*
 * This file is part of AtomVM.
 *
 * Copyright 2017 Davide Bettio <davide@uninstall.it>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

/**
 * @file context.h
 * @brief Context struct and related management functions
 *
 * @details A context represent the state of a running erlang process or port.
 */

#ifndef _CONTEXT_H_
#define _CONTEXT_H_

#include "globalcontext.h"
#include "jit.h"
#include "list.h"
#include "mailbox.h"
#include "smp.h"
#include "term.h"
#include "timer_list.h"

#ifdef __cplusplus
extern "C" {
#endif

struct Module;
struct LinkIndex;

#ifndef TYPEDEF_MODULE
#define TYPEDEF_MODULE
typedef struct Module Module;
#endif

typedef enum NativeHandlerResult
{
    NativeTerminate = 1,
    NativeContinue
} NativeHandlerResult;

// Native handlers. Return NativeTerminate to terminate, NativeContinue
// to keep the handler in the process table.
typedef NativeHandlerResult (*native_handler_f)(Context *ctx);

enum ContextFlags
{
    NoFlags = 0,
    WaitingTimeout = 1,
    WaitingTimeoutExpired = 2,
    Running = 4,
    Ready = 8,
    Killed = 16,
    Trap = 32,
    Distribution = 64,
    Spawning = 128,
    // Set together with Trap when the process traps waiting for the code
    // server (jit_trap_and_load); distinguishes such traps from other traps
    // so a stale code-server resume signal is never applied to an unrelated
    // trap.
    TrapCodeServer = 256,
};

enum HeapGrowthStrategy
{
    BoundedFreeHeapGrowth = 0,
    MinimumHeapGrowth,
    FibonacciHeapGrowth
};

// Max number of x(N) & fr(N) registers
// BEAM sets this to 1024.
// x regs have an additional register that is used for storing an additional working element
// so the number of registers is MAX_REG + 1, but only MAX_REG are addressable as x registers
#define MAX_REG 16

// Values of heap_slack_limit in struct Context.
// Test_heap only looks at a heap that has room if more than
// HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF times what it needs is free. It needs at
// least the two words of a list cell: this is the case after a collection, or
// when a fragment is attached.
#define HEAP_SLACK_LIMIT_UNCHECKED ((2 * (HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF - 1) + 1) * sizeof(term))
// The growth strategy was asked since the last collection, and there are no
// fragments. This is more than any free space, and less than any negative
// number, i.e. when there is not enough room.
#define HEAP_SLACK_LIMIT_CHECKED (UINTPTR_MAX / 2 + 1)
// Native code cannot compute the free space, as the stack is not in the root
// fragment.
#define HEAP_SLACK_LIMIT_NO_STACK ((uintptr_t) 0)

struct Context
{
    // JIT compiler expects fields to be at given offset or sizes.
    // Do not change order or size without bumping the jit version

    // First fields matches ErlNifEnv structure.
    GlobalContext *global;
    Heap heap;
    term *e;

    // Following fields offsets are also hard-coded in jit backends
    //
    // On aarch64, x[0] to x[3] are in CPU registers while native code runs, and have
    // old values here, that can be terms that were collected. A primitive can only
    // read those that native code stores for it, and native code only sees what a
    // primitive writes to those that it loads back. Which ones is in a table,
    // prim_x_regs/1 in libs/jit/src/jit_prim_x_regs.hrl: change it with what a
    // primitive, or a function that it calls, reads or writes here, including the
    // roots of a garbage collection. Build with AVM_JIT_POISON_X_REGS to check it.
    //
    // NIFs have their arguments here, and emulated code all the registers. BIFs that
    // get their arguments as parameters cannot read them from here; those that can
    // collect garbage have the live registers here.
    term x[MAX_REG + 1];
    // Continuation pointer: 64-bit wide, so on 32-bit term platforms it spans
    // two stack slots and can hold a full Module pointer plus a code offset.
    cp_t cp;
    term bs;
    size_t bs_offset;
    // End of hard-coded section

    struct ListHead extended_x_regs;
    struct ListHead processes_list_head;
    struct ListHead processes_table_head;
    int32_t process_id;
    // Arity of the NIF call in progress (0 outside NIF calls): x[0..arity)
    // are made GC roots so a NIF-triggered collection does not free terms
    // the NIF still references through argv. (Placed here to fill the
    // padding hole before the 64-bit aligned timer list item.)
    int nif_call_arity;

    struct TimerListItem timer_list_head;

    struct ListHead monitors_head;

    size_t min_heap_size;
    size_t max_heap_size;
    enum HeapGrowthStrategy heap_growth_strategy;
    size_t fullsweep_after;

    // Remembered set for the generational GC: old-generation cells that
    // hold young-generation pointers. Two sources: in-place update_record
    // stores (memory_record_old_cell_write, the write barrier) and the
    // collector itself, when promotion runs out of old-generation space and
    // spills terms to the young heap. Entries are extra roots for the next
    // minor collection, which promotes their targets and drops the entries.
    // Cleared by full GCs. BEAM instead updates records in place only when
    // the tuple is young (copying otherwise) and sizes the old heap up
    // front so a promotion always fits; the remembered set avoids that
    // worst-case reservation and may be revisited. Standing cost: these
    // four fields per process; the array is allocated on first use.
    term **gc_remembered_set;
    size_t gc_remembered_size;
    size_t gc_remembered_capacity;
    // Set when growing the remembered set failed: the next collection must
    // be a full one (which clears the set and the flag).
    bool gc_remembered_overflow;
    size_t gc_count;

    // Test_heap must look at the heap, to shrink it or to merge fragments, if
    // the free space in bytes minus what it needs is at least this. One of
    // HEAP_SLACK_LIMIT_*. Native code compares both as unsigned integers, which
    // also tells when there is not enough room.
    uintptr_t heap_slack_limit;

    // Largest ref_ticks of any monitor ever installed here. Every monitor
    // except the two link halves is keyed by a ref_ticks drawn from a global
    // monotonic counter, so one that exceeds this cannot duplicate an existing
    // entry and does not need the duplicate scan.
    uint64_t max_monitor_ref_ticks;

    // Local link lookup state: either a pointer to a lazily allocated
    // LinkIndex for a process with many local links, or a tagged Bloom filter
    // of the local links of a small process. The intrusive monitor list stays
    // canonical either way, so a small process allocates no table and a failed
    // allocation only costs speed.
    uintptr_t link_state;

    // saved state when scheduled out
    Module *saved_module;
    union
    {
#ifndef AVM_NO_EMU
        const void *saved_ip;
#endif
#ifndef AVM_NO_JIT
        NativeContinuation saved_function_ptr;
#endif
    };
    // pointer to a trap or wait timeout handler
    void *restore_trap_handler;

    Mailbox mailbox;

    struct ListHead dictionary;

    // Ports support
    native_handler_f native_handler;

    unsigned int leader : 1;
    unsigned int has_min_heap_size : 1;
    unsigned int has_max_heap_size : 1;
    unsigned int active_alias_count : 8;

    bool trap_exit : 1;
#ifndef AVM_NO_EMU
    bool waiting_with_timeout : 1;
#endif
    // Only the process itself accesses these three.
    // Set when it is scheduled out by a wait of a receive, where none of its x
    // registers is live, as opposed to a function that traps or a call that
    // yields.
    bool waits_in_receive : 1;
    // Another process asked it to collect garbage, and it did not do it yet.
    bool gc_requested : 1;
    // Set when it processes signals, in builds with assertions.
    bool processes_signals : 1;
#ifdef ENABLE_ADVANCED_TRACE
    unsigned int trace_calls : 1;
    unsigned int trace_call_args : 1;
    unsigned int trace_returns : 1;
    unsigned int trace_send : 1;
    unsigned int trace_receive : 1;
#endif

    enum ContextFlags ATOMIC flags;

    void *platform_data;

    term group_leader;

    term exit_reason;

    uintptr_t exception_class;
    term exception_reason;
    term exception_stacktrace;

    // Message taken out of the mailbox by a forwarding receive and not yet
    // handed on: OP_REMOVE_MESSAGE keeps the block instead of folding it into
    // the heap so the following send can pass it to the next process as it
    // stands. Cleared by that send, and disposed if the process dies first.
    // Last fields on purpose: nothing's offset is pinned against fields after
    // here (see the _Static_asserts in jit.c).
    Message *forward_pending;

    // Words of the fragments that were attached to the heap since they were
    // last merged into it (see context_fragment_attached). It is only reset
    // when a fragment is attached, so it means nothing when the heap has no
    // fragments.
    size_t fragments_size;

#ifdef AVM_ENABLE_MSACC
    // Last executable_line/debug_line source line this process crossed (see
    // msacc.h): updated by the interpreter's OP_EXECUTABLE_LINE case
    // unconditionally, and by JIT-compiled code only when built with
    // JIT_LINE_PROFILING (see jit_aarch64.erl:track_line/2) -- 0 otherwise.
    // Last field on purpose: nothing else's offset is pinned against fields
    // after it, so adding here never perturbs the JIT-consumed offsets
    // earlier in this struct (see the _Static_asserts in jit.c).
    uint32_t current_line;
#endif
};

#define CONTEXT_LINK_FILTER_BITS (sizeof(uintptr_t) * 8)

/**
 * @brief Bit of the small-process link filter that the given pid maps to.
 *
 * @details Bit zero doubles as the tag that tells a filter from a LinkIndex
 * pointer, so a pid mapping to it merely yields a harmless false positive.
 */
static inline uintptr_t context_link_filter_bit(term pid)
{
    uint32_t value = (uint32_t) term_to_local_process_id(pid);
    value ^= value >> 6;
    // Bit zero tags the filter. Mapping a PID to bit zero only causes a
    // harmless false positive.
    return (uintptr_t) 1 << (value & (CONTEXT_LINK_FILTER_BITS - 1));
}

/**
 * @brief Whether the process may hold a local link to the given pid or port.
 *
 * @details Cheap negative test: a false answer is conclusive, a true answer
 * means context_find_link must be called.
 */
static inline bool context_maybe_has_local_link(const Context *ctx, term pid)
{
    return (ctx->link_state & 1) == 0
        || (ctx->link_state & context_link_filter_bit(pid)) != 0;
}

#ifndef TYPEDEF_CONTEXT
#define TYPEDEF_CONTEXT
typedef struct Context Context;
#endif

enum ContextMonitorType
{
    CONTEXT_MONITOR_LINK_LOCAL,
    CONTEXT_MONITOR_MONITORING_LOCAL,
    CONTEXT_MONITOR_MONITORED_LOCAL,
    CONTEXT_MONITOR_RESOURCE,
    CONTEXT_MONITOR_LINK_REMOTE,
    CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME,
    CONTEXT_MONITOR_ALIAS,
    CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS,
};

typedef enum
{
    ContextMonitorAliasExplicitUnalias,
    ContextMonitorAliasDemonitor,
    ContextMonitorAliasReplyDemonitor,
} context_monitor_alias_type_t;

#define UNLINK_ID_LINK_ACTIVE 0x0

/**
 * @brief A regular monitor or a half link.
 */
struct Monitor
{
    // A monitor is either in transit as a mailbox signal or installed in a
    // context list, never both. Overlay those two intrusive nodes so creation
    // needs one allocation rather than a monitor plus a signal wrapper.
    union
    {
        struct ListHead monitor_list_head;
        MailboxMessage monitor_signal;
    };
    enum ContextMonitorType monitor_type;
};

struct LinkLocalMonitor
{
    struct Monitor monitor;
    uint64_t unlink_id;
    term link_local_process_id;
};

struct MonitorLocalMonitor
{
    struct Monitor monitor;
    uint64_t ref_ticks;
    term monitor_obj;
};

struct MonitorLocalRegisteredNameMonitor
{
    struct Monitor monitor;
    uint64_t ref_ticks;
    int32_t monitor_process_id;
    term monitor_name;
};

struct MonitorAlias
{
    struct Monitor monitor;
    uint64_t ref_ticks;
    context_monitor_alias_type_t alias_type;
};

// The other half is called ResourceMonitor and is a linked list of resources
struct ResourceContextMonitor
{
    struct Monitor monitor;
    uint64_t ref_ticks;
    struct ResourceType *resource_type;
};

struct LinkRemoteMonitor
{
    struct Monitor monitor;
    uint64_t unlink_id;
    term node;
    uint32_t pid_number;
    uint32_t pid_serial;
    uint32_t creation;
};

struct ExtendedRegister
{
    struct ListHead head;
    unsigned int index;
    term value;
};

/**
 * @brief Creates a new context
 *
 * @details Allocates a new Context struct and initialize it. The newly created
 * context is also inserted into the processes table, however it is not scheduled,
 * allowing for further initialization.
 * @param glb The global context of this virtual machine instance.
 * @returns created context.
 */
Context *context_new(GlobalContext *glb);

/**
 * @brief Destroys a context
 *
 * @details Frees context resources and memory and removes it from the processes table.
 * This should be called from the scheduler only. To actually delete a context that
 * was created with context_new, use scheduler_terminate.
 * @param c the context that will be destroyed.
 */
void context_destroy(Context *c);

/**
 * @brief Releases a context, leaving the context structure allocated
 *
 * @details Does everything context_destroy does but freeing the context
 * structure itself, which the caller then frees with free().
 * @param c the context that will be released.
 */
void context_release(Context *c);

/**
 * @brief Starts executing a function
 *
 * @details Start executing bytecode for the specified function, this function will block until it terminates. The outcome is saved to x[0] register.
 * @param ctx the context that will be used to run the specified functions, x registers must be set to function arguments.
 * @param mod the module name C string.
 * @param function_name the function name C string.
 * @param arity the function arity (number of arguments that are required).
 * @returns 1 if an error occurred, otherwise 0 is always returned.
 */
int context_execute_loop(Context *ctx, Module *mod, const char *function_name, int arity);

/**
 * @brief Returns 1 if the context is a port driver
 *
 * @details Checks if the given context has a native_handler or not.
 * @param ctx a valid context
 * @returns 1 if ctx is a port driver, otherwise 0 is returned.
 */
static inline int context_is_port_driver(const Context *ctx)
{
    return ctx->native_handler != NULL;
}

/**
 * @brief Cleans up unused registers
 *
 * @details Sets to NIL unused registers, x[0] - x[live - 1] will not be overwritten.
 * @param ctx a valid context
 * @param live number of used registers
 */
static inline void context_clean_registers(Context *ctx, int live)
{
    for (int i = live; i < MAX_REG; i++) {
        ctx->x[i] = term_nil();
    }
}

/**
 * @brief Returns a context's stack base
 *
 * @details Used for stack traces
 * @param ctx a valid context.
 * @returns the stack base
 */
static inline term *context_stack_base(const Context *ctx)
{
    // Find which fragment the stack belongs to.
    if (ctx->e >= ctx->heap.heap_start && ctx->e <= ctx->heap.heap_end) {
        return ctx->heap.heap_end;
    }
    HeapFragment *fragment = ctx->heap.root->next;
    while (fragment) {
        if (ctx->e >= fragment->storage && ctx->e <= fragment->heap_end) {
            return fragment->heap_end;
        }
        fragment = fragment->next;
    }
    fprintf(stderr, "Context heap is corrupted, cannot find fragment with stack pointer.\n");
    AVM_ABORT();
}

/**
 * @brief To be called after a fragment is attached to the heap of a process
 *
 * @details The next test_heap merges it, if there is enough free space. Its words
 * are counted in \c fragments_size.
 * @param ctx a valid context.
 */
static inline void context_fragment_attached(Context *ctx)
{
    if (ctx->heap_slack_limit > HEAP_SLACK_LIMIT_UNCHECKED) {
        ctx->heap_slack_limit = HEAP_SLACK_LIMIT_UNCHECKED;
    }
    const HeapFragment *fragment = ctx->heap.root->next;
    // Without other fragments, those counted so far were merged by a collection.
    size_t previous_size = fragment->next != NULL ? ctx->fragments_size : 0;
    ctx->fragments_size = previous_size + (fragment->heap_end - fragment->storage);
}

/**
 * @brief To be called after a function that may attach a fragment to the heap of
 * a process, such as \c mailbox_message_dispose with a signal
 *
 * @param ctx a valid context.
 * @param previous the first fragment of the heap before the call, or NULL
 */
static inline void context_fragment_maybe_attached(Context *ctx, const HeapFragment *previous)
{
    if (ctx->heap.root->next != previous) {
        context_fragment_attached(ctx);
    }
}

/**
 * @brief Returns a context's stack size
 *
 * @details Return the number of terms currently on the stack. Used for
 * stack traces.
 * @param ctx a valid context.
 * @returns stack size in terms
 */
static inline size_t context_stack_size(const Context *ctx)
{
    term *stack_base = context_stack_base(ctx);
    return stack_base - ctx->e;
}

/**
 * @brief Returns available free memory in term units
 *
 * @details Returns the number of terms that can fit either on the heap.
 * @param ctx a valid context.
 * @returns available free memory that is avail_size_in_bytes / sizeof(term).
 */
static inline size_t context_avail_free_memory(const Context *ctx)
{
    // Check if stack is on current fragment
    if (ctx->e <= ctx->heap.heap_end && ctx->e >= ctx->heap.heap_start) {
        return ctx->e - ctx->heap.heap_ptr;
    }
    return ctx->heap.heap_end - ctx->heap.heap_ptr;
}

/**
 * @brief Compares a term with an AtomString.
 *
 * @details Checks if the given term and the given AtomString refers to the same atom.
 * This function is just a shortcut that uses the corresponding funtion from globalcontext.
 * @param ctx the current Context.
 * @param atom_a any term of any type, when it is not an atom false is always returned.
 * @param atom_string_b an atom string, which is the atom length followed by atom characters.
 * @returns true if they both refer to the same atom, otherwise false.
 */
static inline bool context_is_term_equal_to_atom_string(Context *ctx, term atom_a, AtomString atom_string_b)
{
    return globalcontext_is_term_equal_to_atom_string(ctx->global, atom_a, atom_string_b);
}

/**
 * @brief Returns number of messages in the process's mailbox
 *
 * @param ctx a valid context.
 * @returns the number of messages in the process's mailbox
 */
size_t context_message_queue_len(Context *ctx);

/**
 * @brief Returns total amount of size (in byes) occupied by the process.
 *
 * @param ctx a valid context.
 * @returns total amount of size (in byes) occupied by the process
 */
size_t context_size(Context *ctx);

/**
 * @brief Set or clear a flag on another context.
 *
 * @details atomically update flags <- (flags & mask) | value
 * @param ctx the context to set/clear flag on.
 * @param mask the mask to apply on flags
 * @param value the value to set
 */
void context_update_flags(Context *ctx, int mask, int value);

/**
 * @brief Get flags on a given context.
 *
 * @param ctx the context to get flags on.
 * @param mask the mask to apply on flags
 */
static inline int context_get_flags(Context *ctx, int mask)
{
    return ctx->flags & mask;
}

/**
 * @brief Process a kill signal, setting the exit reason and changing the
 * killed flag.
 *
 * @param ctx the context being executed
 * @param signal the kill message
 */
void context_process_kill_signal(Context *ctx, struct TermSignal *signal);

/**
 * @brief Leave in the x registers of a killed process what they have after an
 * uncaught `exit(Reason)`.
 *
 * @details What runs the first process of the VM reads its x registers when it
 * has ended. Those of a process that is killed may not be live: they could have
 * terms that do not exist any more. This has to be called last, as they are not
 * roots when garbage collecting.
 * @param ctx the process, that has the \c Killed flag
 */
void context_set_killed_x_regs(Context *ctx);

/**
 * @brief Abandon the receive that a process is in, if any, as it raises an error.
 *
 * @details A receive can raise an error because of its timeout value, or of a
 * signal that it processes.
 *
 * @param ctx the process that raises an error
 */
void context_abandon_receive(Context *ctx);

/**
 * @brief Tell that a process starts to process signals.
 *
 * @details Signals are processed where the live x registers are not known, e.g.
 * when a process that yielded is scheduled in, or by \c remove_message where
 * heap may be reserved as well. So the functions that process a signal may not
 * collect garbage in the heap of the process: they can allocate a heap of their
 * own, or leave terms in the signal, that is attached to the heap afterwards.
 * This is asserted when memory is requested. The only exception is
 * \c context_process_gc_signal.
 *
 * @param ctx the process that processes signals
 */
static inline void context_signals_begin(Context *ctx)
{
#ifndef NDEBUG
    ctx->processes_signals = true;
#else
    UNUSED(ctx);
#endif
}

/**
 * @brief Tell that a process is done with signals.
 *
 * @param ctx the process that processed signals
 */
static inline void context_signals_end(Context *ctx)
{
#ifndef NDEBUG
    ctx->processes_signals = false;
#else
    UNUSED(ctx);
#endif
}

/**
 * @brief Process a request to collect garbage.
 *
 * @details If x registers may be live, the request is recorded. The process
 * collects garbage the next time it calls \c context_collect_if_requested or it
 * requests memory for itself with its roots.
 *
 * @param ctx the process that was requested to collect garbage
 * @param x_regs_live whether x registers may be live
 * @return \c false if there was not enough memory to collect garbage
 */
bool context_process_gc_signal(Context *ctx, bool x_regs_live);

/**
 * @brief Collect garbage if another process requested it and it was not done yet.
 *
 * @details To be called where no x register is live and no heap is reserved.
 *
 * @param ctx the process that may have been requested to collect garbage
 * @return \c false if there was not enough memory to collect garbage
 */
static inline bool context_collect_if_requested(Context *ctx)
{
    return LIKELY(!ctx->gc_requested) || context_process_gc_signal(ctx, false);
}

/**
 * @brief Process a process info request signal.
 *
 * @param ctx the context being executed
 * @param signal the process info request signal
 * @param process_table_locked whether process table is already locked
 */
void context_process_process_info_request_signal(
    Context *ctx, struct ProcessInfoRequestSignal *signal, bool process_table_locked);

/**
 * @brief Process a trap answer signal.
 *
 * @param ctx the context being executed
 * @param signal the answer message
 */
void context_process_signal_trap_answer(Context *ctx, struct TermSignal *signal);

/**
 * @brief Process a flush monitor signal.
 *
 * @param ctx the context being executed
 * @param ref_ticks the monitor reference
 * @param info whether to return FALSE_ATOM if no message was flushed.
 */
void context_process_flush_monitor_signal(Context *ctx, uint64_t ref_ticks, bool info);

/**
 * @brief Process set group leader signal
 *
 * @details The group leader becomes the term in the signal, that has to be
 * attached to the heap afterwards, with \c mailbox_message_dispose.
 *
 * @param ctx the context being executed
 * @param signal the message with the group leader term
 */
void context_process_signal_set_group_leader(Context *ctx, const struct TermSignal *signal);

/**
 * @brief Process a link exit signal.
 *
 * @param ctx the context being executed
 * @param signal the signal with the exit info tuple
 * @return true if the process is trapping exit and info tuple was enqueued as a message;
 */
bool context_process_link_exit_signal(Context *ctx, struct TermSignal *signal);

/**
 * @brief Process a monitor down signal.
 *
 * @param ctx the context being executed
 * @param signal the signal with the down info tuple
 */
void context_process_monitor_down_signal(Context *ctx, struct TermSignal *signal);

/**
 * @brief Process an alias message signal.
 *
 * @details The signal term is a 2-tuple {Ref, Message}. If Ref is an active alias of this process the
 * Message is returned for delivery as a normal message; otherwise an invalid term is returned and the
 * message is dropped. For a reply_demonitor alias the alias is also deactivated and the monitor
 * removed. Runs in the owner's own context (no race). The caller delivers the returned message in send
 * order so an alias send is not reordered against a plain send.
 *
 * @param ctx the context being executed
 * @param signal the signal with the {Ref, Message} tuple
 * @return the message to deliver, or an invalid term to drop it
 */
term context_process_alias_message_signal(Context *ctx, struct TermSignal *signal);

enum CodeServerResumeResult
{
    // The signal was stale
    CodeServerResumeIgnored,
    // The process continues at the function it called
    CodeServerResumeOk,
    // The function has no code to run: raise undef
    CodeServerResumeUndef
};

/**
 * @brief Resume execution after module has been loaded
 *
 * @details Ignores the signal unless the process is currently trapped waiting
 * for the code server for this very module: a process that woke up spuriously
 * while its load request was pending retries the call and gets a second resume
 * signal, which can arrive after it resumed and trapped again, possibly on
 * another module's load.
 *
 * The code server compiles the module that currently has this name. It is not the
 * one that the process waits for if `code:load_binary/3` has replaced it: this one
 * still has no native code, and never will.
 *
 * @param ctx the context being executed
 * @param module_name name of the module the code server finished loading
 * @return what the caller has to do. The process is no longer trapped, unless the
 * signal was ignored.
 */
enum CodeServerResumeResult context_process_code_server_resume_signal(Context *ctx, term module_name);

/**
 * @brief Check a process information key.
 *
 * @param key the item key to check
 * @return \c true if the key is one context_get_process_info can answer
 */
bool context_is_valid_process_info_key(term key);

/**
 * @brief Get process information.
 *
 * @param ctx the context being executed
 * @param out the answer term. Can be NULL if only the size matters.
 * @param term_size the size of the answer term, in words.
 * @param atom_key the key representing the info to get
 * @param heap the heap to allocate the answer to
 * @return \c true if successful, \c false in case of an error in which case
 * *out is filled with an exception atom if it was not NULL
 */
bool context_get_process_info(Context *ctx, term *out, size_t *term_size, term atom_key, Heap *heap);

/**
 * @brief Half-link process to another process
 *
 * @param link_pid process to link to (local or remote)
 * @return the allocated monitor or NULL if allocation failed
 */
struct Monitor *monitor_link_new(term link_pid);

/**
 * @brief Find a local or remote link by pid.
 *
 * @details The returned pointer remains owned by the context. This function is
 * intended for the context owner and callers that otherwise synchronize access
 * to the context's monitor list.
 *
 * @param ctx the context whose links are searched
 * @param link_pid local or external pid/port identifying the other half
 * @returns the link monitor, or NULL when no relation exists
 */
struct Monitor *context_find_link(Context *ctx, term link_pid);

/**
 * @brief Create a monitor on a process.
 *
 * @param monitor_pid monitored process (or monitoring process when ctx is the monitored one)
 * @param ref_ticks reference of the monitor
 * @param monitor_type \c CONTEXT_MONITOR_MONITORING_LOCAL for the monitoring process's half,
 * \c CONTEXT_MONITOR_MONITORED_LOCAL or \c CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS (when the
 * monitor was created with the {alias, _} option) for the monitored process's half
 * @return the allocated monitor or NULL if allocation failed
 */
struct Monitor *monitor_new(term monitor_pid, uint64_t ref_ticks, enum ContextMonitorType monitor_type);

/**
 * @brief Create a process alias.
 *
 * @param ref_ticks reference of the alias
 * @param alias_type when the alias is deactivated, see the erlang:monitor/3 alias option
 * @return the allocated monitor or NULL if allocation failed
 */
struct Monitor *monitor_alias_new(uint64_t ref_ticks, context_monitor_alias_type_t alias_type);

/**
 * @brief Create a monitor on a process by registered name.
 *
 * @param monitor_process_id monitored process id
 * @param monitor_name name of the monitor (atom)
 * @param ref_ticks reference of the monitor
 * @return the allocated monitor or NULL if allocation failed
 */
struct Monitor *monitor_registeredname_monitor_new(int32_t monitor_process_id, term monitor_name, uint64_t ref_ticks);

/**
 * @brief Create a resource monitor.
 *
 * @param resource resource object
 * @param ref_ticks reference associated with the monitor
 * @return the allocated resource monitor or NULL if allocation failed
 */
struct Monitor *monitor_resource_monitor_new(void *resource, uint64_t ref_ticks);

/**
 * @brief Destroy a monitor that was not installed yet.
 * @details Frees the container struct the monitor is embedded in, recovering
 * it from its monitor type with CONTAINER_OF instead of relying on the monitor
 * being the first member. It doesn't remove the monitor from any list, so it
 * must only be used on monitors that were never passed to context_add_monitor,
 * e.g. on error paths.
 *
 * @param monitor the monitor to free, or NULL in which case nothing is done
 */
void monitor_destroy(struct Monitor *monitor);

/**
 * @brief Half-unlink process to another process
 * @details If process is found, an unlink id is generated and the link is
 * deactivated.
 *
 * @param ctx the context being executed
 * @param link_pid process to unlink from
 * @param unlink_id on output, unlink id to send to the target process
 * @return true if process was found
 */
bool context_set_unlink_id(Context *ctx, term link_pid, uint64_t *unlink_id);

/**
 * @brief Half-unlink process to another process
 * @details Called within the process only when an UnlinkID signal is received.
 * If link is found, remove it and sends an UnlinkIDAck signal to the linked
 * process.
 *
 * @param ctx the context being executed
 * @param link_pid process to unlink from
 * @param unlink_id unlink id from the signal
 * @param process_table_locked whether process table is already locked
 */
void context_ack_unlink(Context *ctx, term link_pid, uint64_t unlink_id, bool process_table_locked);

/**
 * @brief Half-unlink process to another process
 * @details Called within the process only when an UnlinkIDAck signal is received.
 * If link is found and matches, remove it.
 *
 * @param ctx the context being executed
 * @param link_pid process to unlink from
 * @param unlink_id unlink id from the signal
 */
void context_unlink_ack(Context *ctx, term link_pid, uint64_t unlink_id);

/**
 * @brief Destroy a monitor on a process (monitoring, monitored or resource)
 * @details Called within the process only. This function is called from
 * DemonitorSignal as well as demonitor nif on monitoring process.
 *
 * @param ctx the context being executed (monitoring or monitored)
 * @param ref_ticks reference of the monitor to remove
 */
/**
 * @brief Find the monitor for a reference and remove it if this process is the
 * monitoring side.
 *
 * @details This is what demonitor/1 needs, in one pass over the monitor list
 * instead of a lookup followed by a removal. A process that holds many monitors
 * walks that list for every demonitor, so the second pass is not free.
 * Deactivates the reference's alias, like context_demonitor.
 *
 * @param ctx the context to search
 * @param ref_ticks the reference of the monitor
 * @param is_monitoring on output, whether this process was the monitoring side,
 * which is also whether the monitor was removed
 * @returns the other end of the monitor, or an invalid term when the reference
 * matches no monitor
 */
term context_take_monitor(Context *ctx, uint64_t ref_ticks, bool *is_monitoring);

void context_demonitor(Context *ctx, uint64_t ref_ticks);

/**
 * @brief Find a process alias
 *
 * @param ctx the context being executed
 * @param ref_ticks reference of the alias to find
 * @return found alias or NULL
 */
struct MonitorAlias *context_find_alias(Context *ctx, uint64_t ref_ticks);

/**
 * @brief Remove an alias of a process
 *
 * @param ctx the context owning the alias
 * @param alias The alias to remove, can be obtained using context_find_alias
 */
void context_unalias(Context *ctx, struct MonitorAlias *alias);

/**
 * @brief Get target of a monitor.
 *
 * @param ctx the context being executed
 * @param ref_ticks reference of the monitor to remove
 * @param is_monitoring whether ctx is the monitoring process.
 * @return pid of monitored or monitoring process or term_invalid()
 * if no monitor could be found.
 */
term context_get_monitor_pid(Context *ctx, uint64_t ref_ticks, bool *is_monitoring);

/**
 * @brief Add a monitor on a process.
 * @details Called within the process only. This function is called from
 * MonitorSignal. Monitor is not added if it already exists. Monitors are
 * identified by a reference, but links have no reference and a link can
 * only exist once.
 *
 * @param ctx the context being executed
 * @param new_monitor monitor object to add (ownership belongs to context
 * afterwards)
 * @return true if the monitor was added, false if it already existed and
 * new_monitor waw freed.
 */
bool context_add_monitor(Context *ctx, struct Monitor *new_monitor);

/**
 * @brief Get catch label from stack
 *
 * @param ctx the context being executed
 * @param mod on output, the module
 * @return the found label or 0 if no catch label was found in the stack
 */
int context_get_catch_label(Context *ctx, Module **mod);

/**
 * @brief Dump context to stderr
 *
 * @param ctx context to dump
 */
void context_dump(Context *ctx);

enum
{
    EXCEPTION_USE_LIVE_REGS_FLAG = 1
};

static inline term context_exception_class(const Context *ctx)
{
    return (ctx->exception_class & ~TERM_IMMED2_TAG_MASK) | TERM_IMMED2_ATOM;
}

static inline void context_set_exception_class(Context *ctx, term exception_class)
{
    ctx->exception_class = exception_class & ~TERM_IMMED2_TAG_MASK;
}

static inline void context_set_exception_class_use_live_flag(Context *ctx, term exception_class)
{
    ctx->exception_class
        = (exception_class & ~TERM_IMMED2_TAG_MASK) | EXCEPTION_USE_LIVE_REGS_FLAG;
}

static inline bool context_exception_class_has_live_regs_flag(const Context *ctx)
{
    return (ctx->exception_class & EXCEPTION_USE_LIVE_REGS_FLAG) != 0;
}

static inline bool context_has_pending_exception(const Context *ctx)
{
    return ctx->exception_class != 0;
}

static inline void context_clear_exception(Context *ctx)
{
    ctx->exception_class = 0;
    ctx->exception_reason = term_nil();
    ctx->exception_stacktrace = term_invalid_term();
}

#ifdef __cplusplus
}
#endif

#endif
