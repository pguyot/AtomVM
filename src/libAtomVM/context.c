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

#include "context.h"

#include <fenv.h>
#include <math.h>

#include "defaultatoms.h"
#include "dictionary.h"
#include "erl_nif.h"
#include "erl_nif_priv.h"
#include "globalcontext.h"
#include "list.h"
#include "mailbox.h"
#include "memory.h"
#include "smp.h"
#include "synclist.h"
#include "sys.h"
#include "term.h"
#include "utils.h"

#ifdef HAVE_PLATFORM_ATOMIC_H
#include "platform_atomic.h"
#else
#if defined(HAVE_ATOMIC)
#include <stdatomic.h>
#define ATOMIC_COMPARE_EXCHANGE_WEAK_INT atomic_compare_exchange_weak
#endif
#endif

#define IMPL_EXECUTE_LOOP
#include "opcodesswitch.h"
#undef IMPL_EXECUTE_LOOP

#ifdef AVM_DEFAULT_HEAP_GROWTH_FIBONACCI
// Match BEAM's default initial heap size (233 words): desktop-class
// platforms trade memory for allocation throughput.
#define DEFAULT_STACK_SIZE 8
#else
#define DEFAULT_STACK_SIZE 8
#endif
#define BYTES_PER_TERM (TERM_BITS / 8)

#define LINK_INDEX_MIN_LINKS 8
#define LINK_INDEX_MIN_CAPACITY 16
#define LINK_FILTER_TAG ((uintptr_t) 1)

struct LinkIndex
{
    size_t count;
    size_t capacity;
    struct Monitor *entries[];
};

// active_alias_count saturates at this value instead of wrapping to 0. A wrap would make
// context_find_alias skip the list walk and silently drop every alias of the process. A
// saturated count is only reset to 0 when the last monitor of the process goes away.
#define ACTIVE_ALIAS_COUNT_SATURATED 0xFF

static struct Monitor *context_monitors_handle_terminate(Context *ctx);
static void context_distribution_handle_terminate(Context *ctx);
static void destroy_extended_registers(Context *ctx, unsigned int live);
static void context_link_index_destroy(Context *ctx);
static void context_link_index_insert(Context *ctx, struct Monitor *monitor);
static void context_remove_link(Context *ctx, struct Monitor *monitor);

Context *context_new(GlobalContext *glb)
{
    Context *ctx = malloc(sizeof(Context));
    if (IS_NULL_PTR(ctx)) {
        fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        return NULL;
    }
    ctx->cp = 0;

    if (UNLIKELY(memory_init_heap(&ctx->heap, DEFAULT_STACK_SIZE) != MEMORY_GC_OK)) {
        fprintf(stderr, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        free(ctx);
        return NULL;
    }
    ctx->e = ctx->heap.heap_end;

    context_clean_registers(ctx, 0);
    list_init(&ctx->extended_x_regs);

    ctx->min_heap_size = 0;
    ctx->max_heap_size = 0;
#ifdef AVM_DEFAULT_HEAP_GROWTH_FIBONACCI
    // Desktop-class platforms favor throughput: geometric heap growth with a
    // conservative shrink policy avoids the grow/shrink thrash that the
    // bounded strategy exhibits on allocation-heavy workloads (each cycle
    // copies the whole live set).
    ctx->heap_growth_strategy = FibonacciHeapGrowth;
#else
    ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
#endif
    // Same default as BEAM: a full sweep every 65535 collections, minor
    // (generational) collections in between. 0 disables the generational
    // collector (always full-sweep); both can be set per process via
    // spawn_opt/process_flag fullsweep_after.
    ctx->fullsweep_after = 65535;
    ctx->nif_call_arity = 0;
    ctx->gc_remembered_set = NULL;
    ctx->gc_remembered_size = 0;
    ctx->gc_remembered_capacity = 0;
    ctx->gc_remembered_overflow = false;
    ctx->gc_count = 0;
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_UNCHECKED;
    ctx->has_min_heap_size = 0;
    ctx->has_max_heap_size = 0;
    ctx->active_alias_count = 0;

    mailbox_init(&ctx->mailbox);

    list_init(&ctx->dictionary);

    ctx->native_handler = NULL;

    ctx->saved_module = NULL;
#ifndef AVM_NO_EMU
    ctx->saved_ip = NULL;
#else
    ctx->saved_function_ptr = (NativeContinuation) 0;
#endif
#ifndef AVM_NO_EMU
    ctx->waiting_with_timeout = false;
#endif

    ctx->leader = 0;

    timer_list_item_init(&ctx->timer_list_head, 0);

    list_init(&ctx->monitors_head);
    ctx->link_state = LINK_FILTER_TAG;
    ctx->max_monitor_ref_ticks = 0;

    ctx->trap_exit = false;
    ctx->waits_in_receive = false;
    ctx->gc_requested = false;
    ctx->processes_signals = false;
#ifdef ENABLE_ADVANCED_TRACE
    ctx->trace_calls = 0;
    ctx->trace_call_args = 0;
    ctx->trace_returns = 0;
    ctx->trace_send = 0;
    ctx->trace_receive = 0;
#endif

    ctx->flags = NoFlags;
    ctx->platform_data = NULL;
    ctx->forward_pending = NULL;
    ctx->fragments_size = 0;

    ctx->group_leader = term_from_local_process_id(INVALID_PROCESS_ID);

    ctx->bs = term_invalid_term();
    ctx->bs_offset = 0;

    context_set_exception_class(ctx, term_nil());
    ctx->exception_reason = term_nil();
    ctx->exception_stacktrace = term_invalid_term();

    ctx->exit_reason = NORMAL_ATOM;

#ifdef AVM_ENABLE_MSACC
    ctx->current_line = 0;
#endif

    globalcontext_init_process(glb, ctx);

    return ctx;
}

void context_release(Context *ctx)
{
    // A message taken out of the mailbox for forwarding but never handed on:
    // the block is still ours, and nothing else will free it.
    if (UNLIKELY(ctx->forward_pending != NULL)) {
        mailbox_message_dispose_unsent(ctx->forward_pending, ctx->global, false);
        ctx->forward_pending = NULL;
    }
    free(ctx->gc_remembered_set);
    // Hold and release the spin lock for timers and cancel any timer
    scheduler_cancel_timeout(ctx);

    // A process terminated by the scheduler was already dequeued and its queue item reset, so this
    // is a no-op. A process destroyed before it was ever scheduled (e.g. a spawn_opt option error)
    // is still on the waiting queue, and dequeuing it here avoids leaving a dangling entry.
    SMP_SPINLOCK_LOCK(&ctx->global->processes_spinlock);
    list_remove(&ctx->processes_list_head);
    SMP_SPINLOCK_UNLOCK(&ctx->global->processes_spinlock);

    // Another process can get an access to our mailbox until this point.
    struct ListHead *processes_table_list = synclist_wrlock(&ctx->global->processes_table);
    UNUSED(processes_table_list);

    list_remove(&ctx->processes_table_head);
    // Takes the shard write lock: from here to the matching unlock no other
    // thread can look this process up to send to its mailbox.
    globalcontext_processes_index_lock_remove(ctx->global, ctx->process_id);

    // Ensure process is not registered
    globalcontext_maybe_unregister_process_id(ctx->global, ctx->process_id);

    // Handle distribution termination
    if (UNLIKELY(ctx->flags & Distribution)) {
        context_distribution_handle_terminate(ctx);
    }

    // Process any link/unlink/monitor/demonitor signal that arrived recently
    // Also process ProcessInfoRequestSignal so caller isn't trapped waiting
    context_signals_begin(ctx);
    MailboxMessage *signal_message = mailbox_process_outer_list_native(&ctx->mailbox);
    while (signal_message) {
        MailboxMessage *next = signal_message->next;
        bool dispose_signal = true;
        switch (signal_message->type) {
            case ProcessInfoRequestSignal: {
                struct ProcessInfoRequestSignal *request_signal
                    = CONTAINER_OF(signal_message, struct ProcessInfoRequestSignal, base);
                context_process_process_info_request_signal(ctx, request_signal, true);
                break;
            }
            case SetGroupLeaderSignal: {
                struct TermSignal *group_leader
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_signal_set_group_leader(ctx, group_leader);
                break;
            }
            case MonitorSignal: {
                struct Monitor *monitor
                    = CONTAINER_OF(signal_message, struct Monitor, monitor_signal);
                (void) context_add_monitor(ctx, monitor);
                dispose_signal = false;
                break;
            }
            case UnlinkIDSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_ack_unlink(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks, true);
                break;
            }
            case UnlinkIDAckSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_unlink_ack(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks);
                break;
            }
            case UnlinkRemoteIDSignal: {
                struct TermSignal *term_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0));
                term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);
                context_ack_unlink(ctx, remote_pid, unlink_id, true);
                break;
            }
            case UnlinkRemoteIDAckSignal: {
                struct TermSignal *term_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0));
                term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);
                context_unlink_ack(ctx, remote_pid, unlink_id);
                break;
            }
            case DemonitorSignal: {
                struct RefSignal *ref_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                context_demonitor(ctx, ref_signal->ref_ticks);
                break;
            }
            case KillSignal: // we are already terminating
            case GCSignal: // we don't need to GC now
            case TrapAnswerSignal: // we don't need to process any trap answer now
            case TrapExceptionSignal: // likewise
            case FlushMonitorSignal:
            case FlushInfoMonitorSignal:
            case LinkExitSignal: // target will not be found when processing this link
            case MonitorDownSignal: // likewise
            case AliasMessageSignal: // process is terminating; drop the alias message
            case CodeServerResumeSignal:
                break;
            case NormalMessage: {
                UNREACHABLE();
            }
        }
        if (dispose_signal) {
            mailbox_message_dispose(signal_message, &ctx->heap);
        }
        signal_message = next;
    }
    // What follows can collect garbage: exit_reason is a root and the process
    // has no registers any more.
    context_signals_end(ctx);

    // When monitor message is sent, process is no longer in the table
    // and is no longer registered either.
    struct Monitor *remaining_monitors = context_monitors_handle_terminate(ctx);
    context_link_index_destroy(ctx);

    globalcontext_processes_index_unlock(ctx->global, ctx->process_id);
    synclist_unlock(&ctx->global->processes_table);

    // Eventually call distribution and resource monitors handlers after the processes table was unlocked
    // The monitors were removed from the list of monitors.
    if (remaining_monitors) {
        struct ListHead monitors;
        list_prepend(&remaining_monitors->monitor_list_head, &monitors);

        struct ListHead *item;
        struct ListHead *tmp;
        MUTABLE_LIST_FOR_EACH (item, tmp, &monitors) {
            struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
            switch (monitor->monitor_type) {
                case CONTEXT_MONITOR_RESOURCE: {
                    struct ResourceContextMonitor *resource_monitor = CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor);
                    resource_type_fire_monitor(resource_monitor->resource_type, erl_nif_env_from_context(ctx), ctx->process_id, resource_monitor->ref_ticks);
                    free(resource_monitor);
                    break;
                }
                case CONTEXT_MONITOR_LINK_REMOTE: {
                    struct LinkRemoteMonitor *link_monitor = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
                    // Handle the case of inactive link.
                    if (link_monitor->unlink_id != UNLINK_ID_LINK_ACTIVE) {
                        free(link_monitor);
                        continue;
                    }
                    dist_send_payload_exit(link_monitor, ctx->exit_reason, ctx);
                    free(link_monitor);
                    break;
                }
                case CONTEXT_MONITOR_LINK_LOCAL:
                case CONTEXT_MONITOR_MONITORED_LOCAL:
                case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS:
                case CONTEXT_MONITOR_MONITORING_LOCAL:
                case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME:
                case CONTEXT_MONITOR_ALIAS:
                    UNREACHABLE();
            }
        }
    }

    // Any other process released our mailbox, so we can clear it.
    mailbox_destroy(&ctx->mailbox, &ctx->heap);

    destroy_extended_registers(ctx, 0);

    memory_destroy_heap(&ctx->heap, ctx->global);

    dictionary_destroy(&ctx->dictionary);

    // Platform data is freed here to allow drivers to use the
    // globalcontext_get_process_lock lock to protect this pointer
    // Typically, another thread or an interrupt would call
    // globalcontext_get_process_lock before accessing platform_data.
    // Here, the context can no longer be acquired with
    // globalcontext_get_process_lock, so it's safe to free the pointer.
    free(ctx->platform_data);

    ets_delete_owned_tables(&ctx->global->ets, ctx->process_id, ctx->global);
}

void context_destroy(Context *ctx)
{
    context_release(ctx);
    free(ctx);
}

static inline term term_pid_or_port_from_context(const Context *ctx)
{
    if (ctx->native_handler != NULL) {
        return term_port_from_local_process_id(ctx->process_id);
    } else {
        return term_from_local_process_id(ctx->process_id);
    }
}

void context_abandon_receive(Context *ctx)
{
    if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired)) {
        scheduler_cancel_timeout(ctx);
    }
#ifndef AVM_NO_EMU
    ctx->waiting_with_timeout = false;
#endif
    mailbox_receive_end(&ctx->mailbox);
}

void context_process_kill_signal(Context *ctx, struct TermSignal *signal)
{
    // exit_reason is one of the roots when garbage collecting
    ctx->exit_reason = signal->signal_term;
    context_update_flags(ctx, ~NoFlags, Killed);
}

void context_set_killed_x_regs(Context *ctx)
{
    ctx->x[0] = LOWERCASE_EXIT_ATOM;
    ctx->x[1] = ctx->exit_reason;
    // As when there is no stacktrace, see stacktrace_create_raw
    ctx->x[2] = LOWERCASE_EXIT_ATOM;
}

void context_process_process_info_request_signal(
    Context *ctx, struct ProcessInfoRequestSignal *signal, bool process_table_locked)
{
    // TODO: guarantee completion to the trapped requester even under allocation
    // failure, e.g. by reserving a fallback answer signal with the request
    Context *target;
    if (process_table_locked) {
        target = globalcontext_get_process_nolock(ctx->global, signal->sender_pid);
    } else {
        target = globalcontext_get_process_lock(ctx->global, signal->sender_pid);
    }

    if (UNLIKELY(!target)) {
        return;
    }

    if (process_table_locked) {
        // Called from context_destroy: this process has already been removed
        // from the process table
        mailbox_send_term_signal(target, TrapAnswerSignal, UNDEFINED_ATOM);
        return;
    }

    if (signal->mode == ProcessInfoSingle) {
        term atom = signal->atoms[0];
        size_t term_size;
        if (!context_get_process_info(ctx, NULL, &term_size, atom, NULL)) {
            mailbox_send_immediate_signal(target, TrapExceptionSignal, BADARG_ATOM);
            goto done;
        }

        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, term_size) != MEMORY_GC_OK)) {
            mailbox_send_immediate_signal(target, TrapExceptionSignal, OUT_OF_MEMORY_ATOM);
            goto done;
        }

        term ret;
        if (context_get_process_info(ctx, &ret, NULL, atom, &heap)) {
            // return [] when unregistered (BEAM compatibility)
            if (atom == REGISTERED_NAME_ATOM && term_is_nil(term_get_tuple_element(ret, 1))) {
                ret = term_nil();
            }
            mailbox_send_term_signal(target, TrapAnswerSignal, ret);
        } else {
            mailbox_send_immediate_signal(target, TrapExceptionSignal, ret);
        }
        memory_destroy_heap(&heap, ctx->global);
    } else {
        assert(signal->mode == ProcessInfoList);
        assert(signal->atoms_len > 0);

        size_t total_size = 0;
        for (size_t i = 0; i < signal->atoms_len; i++) {
            size_t item_size;
            if (UNLIKELY(
                    !context_get_process_info(ctx, NULL, &item_size, signal->atoms[i], NULL))) {
                mailbox_send_immediate_signal(target, TrapExceptionSignal, BADARG_ATOM);
                goto done;
            }
            if (UNLIKELY(item_size > MEMORY_HEAP_MAX_TERMS - CONS_SIZE
                    || item_size + CONS_SIZE > MEMORY_HEAP_MAX_TERMS - total_size)) {
                mailbox_send_immediate_signal(target, TrapExceptionSignal, OUT_OF_MEMORY_ATOM);
                goto done;
            }
            total_size += item_size + CONS_SIZE;
        }

        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, total_size) != MEMORY_GC_OK)) {
            mailbox_send_immediate_signal(target, TrapExceptionSignal, OUT_OF_MEMORY_ATOM);
            goto done;
        }

        // Build list backwards to preserve input order
        term result = term_nil();
        bool build_ok = true;
        for (size_t i = signal->atoms_len; i-- > 0;) {
            term item_result;
            if (UNLIKELY(
                    !context_get_process_info(ctx, &item_result, NULL, signal->atoms[i], &heap))) {
                mailbox_send_immediate_signal(target, TrapExceptionSignal, item_result);
                build_ok = false;
                break;
            }

            result = term_list_prepend(item_result, result, &heap);
        }
        if (LIKELY(build_ok)) {
            mailbox_send_term_signal(target, TrapAnswerSignal, result);
        }
        memory_destroy_heap(&heap, ctx->global);
    }

done:
    if (!process_table_locked) {
        globalcontext_get_process_unlock(ctx->global, target);
    }
}

void context_process_signal_trap_answer(Context *ctx, struct TermSignal *signal)
{
    context_update_flags(ctx, ~(Trap | TrapCodeServer), NoFlags);
    ctx->x[0] = signal->signal_term;
}

void context_process_signal_set_group_leader(Context *ctx, const struct TermSignal *signal)
{
    // group_leader is one of the roots when garbage collecting
    ctx->group_leader = signal->signal_term;
}

bool context_process_gc_signal(Context *ctx, bool x_regs_live)
{
    if (x_regs_live) {
        ctx->gc_requested = true;
        return true;
    }
    // The other roots of the process are known, so it can collect garbage even
    // if it is processing signals. It does it at once, so that the signals that
    // follow, e.g. a request for process_info, see the result.
    bool processes_signals = ctx->processes_signals;
    ctx->processes_signals = false;
    enum MemoryGCResult result = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    ctx->processes_signals = processes_signals;
    return result == MEMORY_GC_OK;
}

void context_process_flush_monitor_signal(Context *ctx, uint64_t ref_ticks, bool info)
{
    context_update_flags(ctx, ~(Trap | TrapCodeServer), NoFlags);
    bool result = true;
    mailbox_reset(&ctx->mailbox);
    term msg;
    while (mailbox_peek(ctx, &msg)) {
        if (term_is_tuple(msg)
            && term_get_tuple_arity(msg) == 5
            && term_get_tuple_element(msg, 0) == DOWN_ATOM
            && term_is_local_reference(term_get_tuple_element(msg, 1))
            && term_to_ref_ticks(term_get_tuple_element(msg, 1)) == ref_ticks) {
            mailbox_remove_message(&ctx->mailbox, &ctx->heap);
            context_fragment_attached(ctx);
            // If option info is combined with option flush, false is returned if a flush was needed, otherwise true.
            result = !info;
        } else {
            mailbox_next(&ctx->mailbox);
        }
    }
    mailbox_reset(&ctx->mailbox);
    ctx->x[0] = result ? TRUE_ATOM : FALSE_ATOM;
}

bool context_process_link_exit_signal(Context *ctx, struct TermSignal *signal)
{
    term link_pid = term_get_tuple_element(signal->signal_term, 1);
    // Always remove link.
    struct Monitor *monitor = context_find_link(ctx, link_pid);
    if (monitor != NULL) {
        context_remove_link(ctx, monitor);
    }
    // Determine if we are trapping exits
    if (ctx->trap_exit) {
        // Simply enqueue the term as a message.
        // Message orders between link_pid and ctx is preserved even if this
        // message is enqueued later than the signal: other messages from
        // link_pid were before the exit signal
        mailbox_send(ctx, signal->signal_term);
        return true;
    } else {
        term reason = term_get_tuple_element(signal->signal_term, 2);
        if (reason != NORMAL_ATOM) {
            // exit_reason is one of the roots when garbage collecting
            ctx->exit_reason = reason;
            context_update_flags(ctx, ~NoFlags, Killed);
        }
        return false;
    }
}

void context_process_monitor_down_signal(Context *ctx, struct TermSignal *signal)
{
    term monitor_ref = term_get_tuple_element(signal->signal_term, 1);
    uint64_t ref_ticks = term_to_ref_ticks(monitor_ref);
    term monitor_obj = term_get_tuple_element(signal->signal_term, 3);
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (monitor->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL) {
            struct MonitorLocalMonitor *monitoring_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
            if (monitoring_monitor->monitor_obj == monitor_obj && monitoring_monitor->ref_ticks == ref_ticks) {
                // Remove link
                list_remove(&monitor->monitor_list_head);
                free(monitoring_monitor);

                // {alias, demonitor} / {alias, reply_demonitor}: the alias is deactivated when the
                // monitor is removed, including the automatic removal at 'DOWN' delivery.
                struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
                if (alias != NULL && alias->alias_type != ContextMonitorAliasExplicitUnalias) {
                    context_unalias(ctx, alias);
                }

                // Enqueue the term as a message.
                mailbox_send(ctx, signal->signal_term);
                break;
            }
        } else if (monitor->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME) {
            int32_t monitor_process_id = term_to_local_process_id(monitor_obj);
            struct MonitorLocalRegisteredNameMonitor *monitoring_monitor = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
            if (monitoring_monitor->monitor_process_id == monitor_process_id && monitoring_monitor->ref_ticks == ref_ticks) {
                // Remove link
                list_remove(&monitor->monitor_list_head);

                // We need to modify the monitor_obj item
                BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(2), temp_heap)
                term name_tuple = term_alloc_tuple(2, &temp_heap);
                term_put_tuple_element(name_tuple, 0, monitoring_monitor->monitor_name);
                term_put_tuple_element(name_tuple, 1, ctx->global->node_name);
                term_put_tuple_element(signal->signal_term, 3, name_tuple);
                mailbox_send(ctx, signal->signal_term);
                END_WITH_STACK_HEAP(temp_heap, ctx->global);

                struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
                if (alias != NULL && alias->alias_type != ContextMonitorAliasExplicitUnalias) {
                    context_unalias(ctx, alias);
                }

                free(monitoring_monitor);
                break;
            }
        }
    }
    // If monitor was not found, it was removed and message should not be sent.
    // (flush option removes messages that were already sent)
}

term context_process_alias_message_signal(Context *ctx, struct TermSignal *signal)
{
    term ref = term_get_tuple_element(signal->signal_term, 0);
    uint64_t ref_ticks = term_to_ref_ticks(ref);
    term message = term_get_tuple_element(signal->signal_term, 1);

    struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
    if (IS_NULL_PTR(alias)) {
        // Alias is not (or no longer) active: drop the message, matching OTP.
        return term_invalid_term();
    }

    if (alias->alias_type == ContextMonitorAliasReplyDemonitor) {
        // Capture the monitored pid before context_demonitor removes the local monitoring entry.
        bool is_monitoring = false;
        term monitor_pid = context_get_monitor_pid(ctx, ref_ticks, &is_monitoring);
        context_demonitor(ctx, ref_ticks);
        if (!term_is_invalid_term(monitor_pid) && is_monitoring) {
            // Takes the processes_table read lock: callers of mailbox_process_outer_list
            // must not already hold it.
            int32_t monitored_process_id = term_to_local_process_id(monitor_pid);
            Context *target = globalcontext_get_process_lock(ctx->global, monitored_process_id);
            if (target) {
                mailbox_send_ref_signal(target, DemonitorSignal, ref_ticks);
                globalcontext_get_process_unlock(ctx->global, target);
            }
        }
    }

    return message;
}

enum CodeServerResumeResult context_process_code_server_resume_signal(Context *ctx, term module_name)
{
#ifndef AVM_NO_JIT
    // A process that woke up spuriously while its load request was pending
    // retries the call, traps again and gets a second resume signal. The
    // label -> entry-point conversion below is not idempotent, so a stale
    // resume must be ignored: it can arrive when the process is no longer
    // trapped (saved_function_ptr already holds the converted entry point),
    // when it trapped again on something else (a NIF trap), or when it
    // trapped again on another module's load. Only resume when this process
    // is trapped waiting for the code server for this very module.
    if (context_get_flags(ctx, Trap | TrapCodeServer) != (Trap | TrapCodeServer)) {
        return CodeServerResumeIgnored;
    }
    Module *module = ctx->saved_module;
    if (module_get_name(module) != module_name) {
        return CodeServerResumeIgnored;
    }
#ifdef AVM_NO_EMU
    if (UNLIKELY(module->native_code == NULL)) {
        // The code server compiled another module, that replaced this one. The
        // label is one of this module: it means nothing in the other one.
        context_update_flags(ctx, ~(Trap | TrapCodeServer), NoFlags);
        return CodeServerResumeUndef;
    }
#endif
    // jit_trap_and_load stores the label in saved_function_ptr
    uint32_t label = (uint32_t) (uintptr_t) ctx->saved_function_ptr;
#ifndef AVM_NO_EMU
    if (module->native_code) {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: store (label + 1) encoding; schedule_in resolves per-thread func ptr
        ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
        ctx->saved_function_ptr = module_get_native_entry_point(module, label);
#endif
    } else {
        // The module is pinned to emulated execution (it ran in the
        // emulator before its compilation completed, and the compiled
        // stream was discarded): resume in the emulator.
        ctx->saved_ip = module->labels[label];
    }
#else
#ifdef JIT_JUMPTABLE_IS_DATA
    ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
    ctx->saved_function_ptr = module_get_native_entry_point(module, label);
#endif
#endif
    // Fix CP to OP_INT_CALL_END if the process was spawned in this module
    if (ctx->cp == make_cp_before_compile(module)) {
        ctx->cp = make_cp(module, module->end_instruction_ii);
    }
#else
    UNUSED(module_name);
#endif
    context_update_flags(ctx, ~(Trap | TrapCodeServer), NoFlags);
    return CodeServerResumeOk;
}

void context_update_flags(Context *ctx, int mask, int value) CLANG_THREAD_SANITIZE_SAFE
{
#ifndef AVM_NO_SMP
    enum ContextFlags expected = ctx->flags;
    enum ContextFlags desired;
    do {
        desired = (expected & mask) | value;
    } while (!ATOMIC_COMPARE_EXCHANGE_WEAK_INT(&ctx->flags, &expected, desired));
#else
    ctx->flags = (ctx->flags & mask) | value;
#endif
}

size_t context_message_queue_len(Context *ctx)
{
    return mailbox_normal_message_len(&ctx->mailbox);
}

size_t context_size(Context *ctx)
{
    size_t messages_size = mailbox_size(&ctx->mailbox);
    struct LinkIndex *link_index = (ctx->link_state & LINK_FILTER_TAG) == 0
        ? (struct LinkIndex *) ctx->link_state
        : NULL;
    size_t link_index_size = link_index == NULL
        ? 0
        : sizeof(struct LinkIndex) + link_index->capacity * sizeof(struct Monitor *);

    // TODO include ctx->platform_data
    return sizeof(Context)
        + messages_size
        + link_index_size
        + memory_heap_memory_size(&ctx->heap) * BYTES_PER_TERM;
}

bool context_is_valid_process_info_key(term key)
{
    // must accept exactly the keys context_get_process_info handles
    switch (key) {
        case HEAP_SIZE_ATOM:
        case TOTAL_HEAP_SIZE_ATOM:
        case STACK_SIZE_ATOM:
        case MESSAGE_QUEUE_LEN_ATOM:
        case REGISTERED_NAME_ATOM:
        case MEMORY_ATOM:
        case TRAP_EXIT_ATOM:
        case FULLSWEEP_AFTER_ATOM:
        case ERROR_HANDLER_ATOM:
        case LINKS_ATOM:
        case MONITORED_BY_ATOM:
        case CURRENT_STACKTRACE_ATOM:
            return true;
        default:
            return false;
    }
}

bool context_get_process_info(Context *ctx, term *out, size_t *term_size, term atom_key, Heap *heap)
{
    size_t ret_size;
    switch (atom_key) {
        case HEAP_SIZE_ATOM:
        case TOTAL_HEAP_SIZE_ATOM:
        case STACK_SIZE_ATOM:
        case MESSAGE_QUEUE_LEN_ATOM:
        case REGISTERED_NAME_ATOM:
        case MEMORY_ATOM:
        case TRAP_EXIT_ATOM:
        case FULLSWEEP_AFTER_ATOM:
        case ERROR_HANDLER_ATOM:
            ret_size = TUPLE_SIZE(2);
            break;
        case LINKS_ATOM: {
            struct ListHead *item;
            ret_size = TUPLE_SIZE(2);
            LIST_FOR_EACH (item, &ctx->monitors_head) {
                struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
                if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
                    struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
                    if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
                        ret_size += CONS_SIZE;
                    }
                } else if (monitor->monitor_type == CONTEXT_MONITOR_LINK_REMOTE) {
                    struct LinkRemoteMonitor *link = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
                    if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
                        ret_size += CONS_SIZE + EXTERNAL_PID_SIZE;
                    }
                }
            }
            break;
        }
        case MONITORED_BY_ATOM: {
            struct ListHead *item;
            ret_size = TUPLE_SIZE(2);
            LIST_FOR_EACH (item, &ctx->monitors_head) {
                struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
                if (monitor->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL
                    || monitor->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS) {
                    ret_size += CONS_SIZE;
                } else if (monitor->monitor_type == CONTEXT_MONITOR_RESOURCE) {
                    ret_size += CONS_SIZE + TERM_BOXED_REFERENCE_RESOURCE_SIZE;
                }
            }
            break;
        }
        case CURRENT_STACKTRACE_ATOM: {
            ret_size = TUPLE_SIZE(2);
            break;
        }
        default:
            if (out != NULL) {
                *out = BADARG_ATOM;
            }
            return false;
    }
    if (term_size != NULL) {
        *term_size = ret_size;
    }
    if (out == NULL) {
        return true;
    }

    term ret = term_alloc_tuple(2, heap);
    switch (atom_key) {
        // heap_size size in words of the heap of the process
        case HEAP_SIZE_ATOM: {
            term_put_tuple_element(ret, 0, HEAP_SIZE_ATOM);
            unsigned long value = memory_heap_youngest_size(&ctx->heap);
            term_put_tuple_element(ret, 1, term_from_int(value));
            break;
        }

        // registered_name for process or port..
        case REGISTERED_NAME_ATOM: {
            term name = globalcontext_get_registered_name_process(ctx->global, ctx->process_id);
            term_put_tuple_element(ret, 0, REGISTERED_NAME_ATOM);
            term_put_tuple_element(ret, 1, term_is_invalid_term(name) ? term_nil() : name);
            break;
        }

        // total_heap_size size in words of the heap of the process, including fragments
        case TOTAL_HEAP_SIZE_ATOM: {
            term_put_tuple_element(ret, 0, TOTAL_HEAP_SIZE_ATOM);
            unsigned long value = memory_heap_memory_size(&ctx->heap);
            term_put_tuple_element(ret, 1, term_from_int(value));
            break;
        }

        // stack_size stack size, in words, of the process
        case STACK_SIZE_ATOM: {
            term_put_tuple_element(ret, 0, STACK_SIZE_ATOM);
            unsigned long value = context_stack_size(ctx);
            term_put_tuple_element(ret, 1, term_from_int(value));
            break;
        }

        // message_queue_len number of messages currently in the message queue of the process
        case MESSAGE_QUEUE_LEN_ATOM: {
            term_put_tuple_element(ret, 0, MESSAGE_QUEUE_LEN_ATOM);
            unsigned long value = context_message_queue_len(ctx);
            term_put_tuple_element(ret, 1, term_from_int(value));
            break;
        }

        // memory size in bytes of the process. This includes call stack, heap, and internal structures.
        case MEMORY_ATOM: {
            term_put_tuple_element(ret, 0, MEMORY_ATOM);
            unsigned long value = context_size(ctx);
            term_put_tuple_element(ret, 1, term_from_int(value));
            break;
        }

        case TRAP_EXIT_ATOM: {
            term_put_tuple_element(ret, 0, TRAP_EXIT_ATOM);
            term_put_tuple_element(ret, 1, ctx->trap_exit ? TRUE_ATOM : FALSE_ATOM);
            break;
        }

        // pids of linked processes
        case LINKS_ATOM: {
            term_put_tuple_element(ret, 0, LINKS_ATOM);
            term list = term_nil();
            struct ListHead *item;
            LIST_FOR_EACH (item, &ctx->monitors_head) {
                struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
                if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
                    struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
                    if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
                        list = term_list_prepend(link->link_local_process_id, list, heap);
                    }
                } else if (monitor->monitor_type == CONTEXT_MONITOR_LINK_REMOTE) {
                    struct LinkRemoteMonitor *link = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
                    if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
                        term external_pid = term_make_external_process_id(link->node, link->pid_number, link->pid_serial, link->creation, heap);
                        list = term_list_prepend(external_pid, list, heap);
                    }
                }
            }
            term_put_tuple_element(ret, 1, list);
            break;
        }
        // pids of monitoring processes / resources
        case MONITORED_BY_ATOM: {
            term_put_tuple_element(ret, 0, MONITORED_BY_ATOM);
            term list = term_nil();
            struct ListHead *item;
            LIST_FOR_EACH (item, &ctx->monitors_head) {
                struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
                if (monitor->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL
                    || monitor->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS) {
                    struct MonitorLocalMonitor *monitored_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                    list = term_list_prepend(monitored_monitor->monitor_obj, list, heap);
                } else if (monitor->monitor_type == CONTEXT_MONITOR_RESOURCE) {
                    struct ResourceContextMonitor *resource_monitor = CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor);
                    term resource = resource_monitor_to_resource(resource_monitor->resource_type, resource_monitor->ref_ticks, heap);
                    if (LIKELY(!term_is_invalid_term(resource))) {
                        list = term_list_prepend(resource, list, heap);
                    }
                }
            }
            term_put_tuple_element(ret, 1, list);
            break;
        }

        case FULLSWEEP_AFTER_ATOM: {
            term_put_tuple_element(ret, 0, FULLSWEEP_AFTER_ATOM);
            term_put_tuple_element(ret, 1, term_from_int(ctx->fullsweep_after));
            break;
        }

        case ERROR_HANDLER_ATOM: {
            // Undef handling is built into the VM; report the default handler.
            term_put_tuple_element(ret, 0, ERROR_HANDLER_ATOM);
            term_put_tuple_element(ret, 1, ERROR_HANDLER_ATOM);
            break;
        }

        case CURRENT_STACKTRACE_ATOM: {
            term_put_tuple_element(ret, 0, CURRENT_STACKTRACE_ATOM);
            // FIXME: since it's not possible how to build stacktrace here with the current API,
            // this mock implementation returns an empty list
            term_put_tuple_element(ret, 1, term_nil());
            break;
        }

        default:
            UNREACHABLE();
    }
    *out = ret;
    return true;
}

static struct Monitor *context_monitors_handle_terminate(Context *ctx)
{
    GlobalContext *glb = ctx->global;
    struct ListHead *item;
    struct ListHead *tmp;
    struct Monitor *result = NULL;
    MUTABLE_LIST_FOR_EACH (item, tmp, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        switch (monitor->monitor_type) {
            case CONTEXT_MONITOR_RESOURCE: {
                // monitor with resource
                // remove it from the list we are iterating on and
                // add it to the list of resource monitors to handle afterwards
                if (result == NULL) {
                    list_init(&monitor->monitor_list_head);
                    result = monitor;
                } else {
                    list_append(&result->monitor_list_head, &monitor->monitor_list_head);
                }
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL: {
                // We are the monitoring process.
                struct MonitorLocalMonitor *monitoring_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                int32_t local_process_id = term_to_local_process_id(monitoring_monitor->monitor_obj);
                Context *target = globalcontext_get_process_nolock(glb, local_process_id);
                if (LIKELY(target != NULL)) {
                    // target can be null if we didn't process a MonitorDownSignal
                    mailbox_send_ref_signal(target, DemonitorSignal, monitoring_monitor->ref_ticks);
                }
                free(monitoring_monitor);
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                // We are the monitoring process.
                struct MonitorLocalRegisteredNameMonitor *monitoring_monitor = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                int32_t local_process_id = monitoring_monitor->monitor_process_id;
                Context *target = globalcontext_get_process_nolock(glb, local_process_id);
                if (LIKELY(target != NULL)) {
                    // target can be null if we didn't process a MonitorDownSignal
                    mailbox_send_ref_signal(target, DemonitorSignal, monitoring_monitor->ref_ticks);
                }
                free(monitoring_monitor);
                break;
            }
            case CONTEXT_MONITOR_LINK_LOCAL: {
                struct LinkLocalMonitor *link_monitor = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
                // Handle the case of inactive link.
                if (link_monitor->unlink_id != UNLINK_ID_LINK_ACTIVE) {
                    free(link_monitor);
                    continue;
                }
                int32_t local_process_id = term_to_local_process_id(link_monitor->link_local_process_id);
                Context *target = globalcontext_get_process_nolock(glb, local_process_id);
                if (LIKELY(target != NULL)) {
                    // target can be null if we didn't process a LinkExitSignal
                    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(3)) != MEMORY_GC_OK)) {
                        // TODO: handle out of memory here
                        fprintf(stderr, "Cannot handle out of memory.\n");
                        globalcontext_get_process_unlock(glb, target);
                        AVM_ABORT();
                    }
                    // Prepare the message on ctx's heap which will be freed afterwards.
                    term info_tuple = term_alloc_tuple(3, &ctx->heap);
                    term_put_tuple_element(info_tuple, 0, EXIT_ATOM);
                    term_put_tuple_element(info_tuple, 1, term_pid_or_port_from_context(ctx));
                    term_put_tuple_element(info_tuple, 2, ctx->exit_reason);
                    mailbox_send_term_signal(target, LinkExitSignal, info_tuple);
                }
                free(link_monitor);
                break;
            }
            case CONTEXT_MONITOR_LINK_REMOTE: {
                // Process it afterwards
                if (result == NULL) {
                    list_init(&monitor->monitor_list_head);
                    result = monitor;
                } else {
                    list_append(&result->monitor_list_head, &monitor->monitor_list_head);
                }
                break;
            }
            case CONTEXT_MONITOR_MONITORED_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                struct MonitorLocalMonitor *monitored_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                int32_t local_process_id = term_to_local_process_id(monitored_monitor->monitor_obj);
                Context *target = globalcontext_get_process_nolock(glb, local_process_id);
                // Target cannot be NULL as we processed Demonitor signals
                assert(target != NULL);
                bool is_monitored_alias = monitor->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS;
                int ref_size = is_monitored_alias ? TERM_BOXED_REFERENCE_PROCESS_SIZE : TERM_BOXED_REFERENCE_SHORT_SIZE;
                int required_terms = ref_size + TUPLE_SIZE(5);
                if (UNLIKELY(memory_ensure_free(ctx, required_terms) != MEMORY_GC_OK)) {
                    // TODO: handle out of memory here
                    fprintf(stderr, "Cannot handle out of memory.\n");
                    globalcontext_get_process_unlock(glb, target);
                    AVM_ABORT();
                }
                // Prepare the message on ctx's heap, which is freed afterwards.
                term ref;
                if (is_monitored_alias) {
                    ref = term_make_process_reference(local_process_id, monitored_monitor->ref_ticks, &ctx->heap);
                } else {
                    ref = term_from_ref_ticks(monitored_monitor->ref_ticks, &ctx->heap);
                }

                term port_or_process = term_pid_or_port_from_context(ctx);
                term port_or_process_atom
                    = term_is_local_port(port_or_process) ? PORT_ATOM : PROCESS_ATOM;

                term info_tuple = term_alloc_tuple(5, &ctx->heap);
                term_put_tuple_element(info_tuple, 0, DOWN_ATOM);
                term_put_tuple_element(info_tuple, 1, ref);
                term_put_tuple_element(info_tuple, 2, port_or_process_atom);
                term_put_tuple_element(info_tuple, 3, port_or_process);
                term_put_tuple_element(info_tuple, 4, ctx->exit_reason);

                mailbox_send_term_signal(target, MonitorDownSignal, info_tuple);
                free(monitored_monitor);
                break;
            }
            case CONTEXT_MONITOR_ALIAS: {
                struct MonitorAlias *alias = CONTAINER_OF(monitor, struct MonitorAlias, monitor);
                if (LIKELY(ctx->active_alias_count != ACTIVE_ALIAS_COUNT_SATURATED)) {
                    ctx->active_alias_count--;
                }
                free(alias);
                break;
            }
        }
    }
    return result;
}

static void context_distribution_handle_terminate(Context *ctx)
{
    // For now, the only process with Distribution flag set is net_kernel.
    GlobalContext *glb = ctx->global;
    glb->node_name = NONODE_AT_NOHOST_ATOM;
    glb->creation = 0;
}

struct Monitor *monitor_link_new(term link_pid)
{
    if (term_is_local_pid_or_port(link_pid)) {
        struct LinkLocalMonitor *monitor = malloc(sizeof(struct LinkLocalMonitor));
        if (IS_NULL_PTR(monitor)) {
            return NULL;
        }
        monitor->monitor.monitor_type = CONTEXT_MONITOR_LINK_LOCAL;
        monitor->unlink_id = UNLINK_ID_LINK_ACTIVE;
        monitor->link_local_process_id = link_pid;
        return &monitor->monitor;
    } else {
        struct LinkRemoteMonitor *monitor = malloc(sizeof(struct LinkRemoteMonitor));
        if (IS_NULL_PTR(monitor)) {
            return NULL;
        }
        monitor->monitor.monitor_type = CONTEXT_MONITOR_LINK_REMOTE;
        monitor->unlink_id = UNLINK_ID_LINK_ACTIVE;
        monitor->node = term_get_external_node(link_pid);
        monitor->pid_number = term_get_external_pid_process_id(link_pid);
        monitor->pid_serial = term_get_external_pid_serial(link_pid);
        monitor->creation = term_get_external_node_creation(link_pid);
        return &monitor->monitor;
    }
}

static size_t link_index_hash(term pid)
{
    uintptr_t value = (uintptr_t) pid;
#if UINTPTR_MAX > UINT32_MAX
    value ^= value >> 33;
    value *= UINT64_C(0xff51afd7ed558ccd);
    value ^= value >> 33;
#else
    value ^= value >> 16;
    value *= UINT32_C(0x7feb352d);
    value ^= value >> 15;
#endif
    return (size_t) value;
}

static struct LinkIndex *context_link_index(const Context *ctx)
{
    return (ctx->link_state & LINK_FILTER_TAG) == 0
        ? (struct LinkIndex *) ctx->link_state
        : NULL;
}

static void context_link_filter_rebuild(Context *ctx)
{
    uintptr_t filter = LINK_FILTER_TAG;
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
            struct LinkLocalMonitor *link
                = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
            filter |= context_link_filter_bit(link->link_local_process_id);
        }
    }
    ctx->link_state = filter;
}

static struct Monitor *link_index_find(const struct LinkIndex *index, term pid)
{
    size_t mask = index->capacity - 1;
    size_t slot = link_index_hash(pid) & mask;
    while (index->entries[slot] != NULL) {
        struct LinkLocalMonitor *link
            = CONTAINER_OF(index->entries[slot], struct LinkLocalMonitor, monitor);
        if (link->link_local_process_id == pid) {
            return index->entries[slot];
        }
        slot = (slot + 1) & mask;
    }
    return NULL;
}

static void link_index_insert_raw(struct LinkIndex *index, struct Monitor *monitor)
{
    struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
    size_t mask = index->capacity - 1;
    size_t slot = link_index_hash(link->link_local_process_id) & mask;
    while (index->entries[slot] != NULL) {
        slot = (slot + 1) & mask;
    }
    index->entries[slot] = monitor;
    index->count++;
}

static struct LinkIndex *link_index_new(size_t capacity)
{
    struct LinkIndex *index
        = calloc(1, sizeof(struct LinkIndex) + capacity * sizeof(struct Monitor *));
    if (index != NULL) {
        index->capacity = capacity;
    }
    return index;
}

static bool context_link_index_build(Context *ctx, size_t local_links)
{
    size_t capacity = LINK_INDEX_MIN_CAPACITY;
    while (capacity < local_links * 2) {
        capacity *= 2;
    }
    struct LinkIndex *index = link_index_new(capacity);
    if (index == NULL) {
        return false;
    }
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
            link_index_insert_raw(index, monitor);
        }
    }
    ctx->link_state = (uintptr_t) index;
    return true;
}

static void context_link_index_destroy(Context *ctx)
{
    free(context_link_index(ctx));
    ctx->link_state = LINK_FILTER_TAG;
}

static void context_link_index_demote(Context *ctx)
{
    free(context_link_index(ctx));
    context_link_filter_rebuild(ctx);
}

static bool context_link_index_grow(Context *ctx)
{
    struct LinkIndex *old_index = context_link_index(ctx);
    struct LinkIndex *new_index = link_index_new(old_index->capacity * 2);
    if (new_index == NULL) {
        return false;
    }
    for (size_t i = 0; i < old_index->capacity; i++) {
        if (old_index->entries[i] != NULL) {
            link_index_insert_raw(new_index, old_index->entries[i]);
        }
    }
    free(old_index);
    ctx->link_state = (uintptr_t) new_index;
    return true;
}

static void context_link_index_insert(Context *ctx, struct Monitor *monitor)
{
    if (monitor->monitor_type != CONTEXT_MONITOR_LINK_LOCAL) {
        return;
    }
    struct LinkIndex *link_index = context_link_index(ctx);
    if (link_index != NULL) {
        if ((link_index->count + 1) * 2 > link_index->capacity
            && !context_link_index_grow(ctx)) {
            // The intrusive list remains authoritative on allocation failure.
            context_link_index_demote(ctx);
            return;
        }
        link_index_insert_raw(context_link_index(ctx), monitor);
        return;
    }

    size_t local_links = 0;
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *entry = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (entry->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
            local_links++;
        }
    }
    if (local_links >= LINK_INDEX_MIN_LINKS && context_link_index_build(ctx, local_links)) {
        return;
    }
    // Either this process is still small or the index could not be allocated:
    // the filter must describe every local link, including this one.
    struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
    ctx->link_state |= context_link_filter_bit(link->link_local_process_id);
}

static void link_index_remove_raw(struct LinkIndex *index, struct Monitor *monitor)
{
    struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
    size_t mask = index->capacity - 1;
    size_t hole = link_index_hash(link->link_local_process_id) & mask;
    while (index->entries[hole] != monitor) {
        if (index->entries[hole] == NULL) {
            return;
        }
        hole = (hole + 1) & mask;
    }

    size_t scan = (hole + 1) & mask;
    while (index->entries[scan] != NULL) {
        struct LinkLocalMonitor *candidate
            = CONTAINER_OF(index->entries[scan], struct LinkLocalMonitor, monitor);
        size_t home = link_index_hash(candidate->link_local_process_id) & mask;
        if (((scan - home) & mask) > ((hole - home) & mask)) {
            index->entries[hole] = index->entries[scan];
            hole = scan;
        }
        scan = (scan + 1) & mask;
    }
    index->entries[hole] = NULL;
    index->count--;
}

static void context_remove_link(Context *ctx, struct Monitor *monitor)
{
    struct LinkIndex *link_index = context_link_index(ctx);
    bool rebuild_filter = false;
    if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
        if (link_index != NULL) {
            link_index_remove_raw(link_index, monitor);
            if (link_index->count < LINK_INDEX_MIN_LINKS) {
                // Demote: the filter is rebuilt below, once the monitor is out
                // of the list it is rebuilt from.
                ctx->link_state = LINK_FILTER_TAG;
                free(link_index);
                rebuild_filter = true;
            }
        } else {
            rebuild_filter = true;
        }
    }
    list_remove(&monitor->monitor_list_head);
    if (rebuild_filter) {
        context_link_filter_rebuild(ctx);
    }
    monitor_destroy(monitor);
}

struct Monitor *context_find_link(Context *ctx, term link_pid)
{
    struct ListHead *item;
    if (term_is_local_pid_or_port(link_pid)) {
        struct LinkIndex *link_index = context_link_index(ctx);
        if (link_index != NULL) {
            return link_index_find(link_index, link_pid);
        }
        if (!context_maybe_has_local_link(ctx, link_pid)) {
            return NULL;
        }
        LIST_FOR_EACH (item, &ctx->monitors_head) {
            struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
            if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
                struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
                if (link->link_local_process_id == link_pid) {
                    return monitor;
                }
            }
        }
    } else if (term_is_external_pid(link_pid)) {
        term node = term_get_external_node(link_pid);
        uint32_t pid_number = term_get_external_pid_process_id(link_pid);
        uint32_t pid_serial = term_get_external_pid_serial(link_pid);
        uint32_t creation = term_get_external_node_creation(link_pid);
        LIST_FOR_EACH (item, &ctx->monitors_head) {
            struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
            if (monitor->monitor_type == CONTEXT_MONITOR_LINK_REMOTE) {
                struct LinkRemoteMonitor *link = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
                if (link->node == node && link->pid_number == pid_number
                    && link->pid_serial == pid_serial && link->creation == creation) {
                    return monitor;
                }
            }
        }
    }
    return NULL;
}

struct Monitor *monitor_new(term monitor_pid, uint64_t ref_ticks, enum ContextMonitorType monitor_type)
{
    assert(monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL
        || monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL
        || monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS);
    struct MonitorLocalMonitor *monitor = malloc(sizeof(struct MonitorLocalMonitor));
    if (IS_NULL_PTR(monitor)) {
        return NULL;
    }
    monitor->monitor.monitor_type = monitor_type;
    monitor->monitor_obj = monitor_pid;
    monitor->ref_ticks = ref_ticks;

    return &monitor->monitor;
}

struct Monitor *monitor_registeredname_monitor_new(int32_t monitor_process_id, term monitor_name, uint64_t ref_ticks)
{
    struct MonitorLocalRegisteredNameMonitor *monitor = malloc(sizeof(struct MonitorLocalRegisteredNameMonitor));
    if (IS_NULL_PTR(monitor)) {
        return NULL;
    }
    monitor->monitor.monitor_type = CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME;
    monitor->monitor_process_id = monitor_process_id;
    monitor->monitor_name = monitor_name;
    monitor->ref_ticks = ref_ticks;

    return &monitor->monitor;
}

struct Monitor *monitor_alias_new(uint64_t ref_ticks, context_monitor_alias_type_t alias_type)
{
    struct MonitorAlias *monitor = malloc(sizeof(struct MonitorAlias));
    if (IS_NULL_PTR(monitor)) {
        return NULL;
    }
    monitor->monitor.monitor_type = CONTEXT_MONITOR_ALIAS;
    monitor->ref_ticks = ref_ticks;
    monitor->alias_type = alias_type;

    return &monitor->monitor;
}

struct Monitor *monitor_resource_monitor_new(void *resource, uint64_t ref_ticks)
{
    struct ResourceContextMonitor *monitor = malloc(sizeof(struct ResourceContextMonitor));
    if (IS_NULL_PTR(monitor)) {
        return NULL;
    }
    monitor->monitor.monitor_type = CONTEXT_MONITOR_RESOURCE;
    struct RefcBinary *refc = refc_binary_from_data(resource);
    monitor->resource_type = refc->resource_type;
    monitor->ref_ticks = ref_ticks;

    return &monitor->monitor;
}

void monitor_destroy(struct Monitor *monitor)
{
    if (monitor == NULL) {
        return;
    }

    switch (monitor->monitor_type) {
        case CONTEXT_MONITOR_LINK_LOCAL:
            free(CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor));
            break;
        case CONTEXT_MONITOR_LINK_REMOTE:
            free(CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor));
            break;
        case CONTEXT_MONITOR_MONITORING_LOCAL:
        case CONTEXT_MONITOR_MONITORED_LOCAL:
        case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS:
            free(CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor));
            break;
        case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME:
            free(CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor));
            break;
        case CONTEXT_MONITOR_ALIAS:
            free(CONTAINER_OF(monitor, struct MonitorAlias, monitor));
            break;
        case CONTEXT_MONITOR_RESOURCE:
            free(CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor));
            break;
    }
}

// The ref_ticks a monitor is keyed by, for every type that has one. The two
// link halves are keyed by the pid of the other end instead.
static bool monitor_ref_ticks(const struct Monitor *monitor, uint64_t *ref_ticks)
{
    switch (monitor->monitor_type) {
        case CONTEXT_MONITOR_MONITORING_LOCAL:
        case CONTEXT_MONITOR_MONITORED_LOCAL:
        case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS:
            *ref_ticks = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor)->ref_ticks;
            return true;
        case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME:
            *ref_ticks = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor)
                             ->ref_ticks;
            return true;
        case CONTEXT_MONITOR_ALIAS:
            *ref_ticks = CONTAINER_OF(monitor, struct MonitorAlias, monitor)->ref_ticks;
            return true;
        case CONTEXT_MONITOR_RESOURCE:
            *ref_ticks = CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor)->ref_ticks;
            return true;
        case CONTEXT_MONITOR_LINK_LOCAL:
        case CONTEXT_MONITOR_LINK_REMOTE:
            return false;
    }
    return false;
}

bool context_add_monitor(Context *ctx, struct Monitor *new_monitor)
{
    if (new_monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
        struct LinkLocalMonitor *new_link
            = CONTAINER_OF(new_monitor, struct LinkLocalMonitor, monitor);
        if (context_find_link(ctx, new_link->link_local_process_id) != NULL) {
            free(new_link);
            return false;
        }
        list_append(&ctx->monitors_head, &new_monitor->monitor_list_head);
        context_link_index_insert(ctx, new_monitor);
        return true;
    }

    // A reference newer than every monitor this process has been given cannot
    // duplicate one of them, and a process that holds many monitors would
    // otherwise walk all of them on every monitor/1.
    uint64_t new_ref_ticks;
    if (monitor_ref_ticks(new_monitor, &new_ref_ticks)
        && new_ref_ticks > ctx->max_monitor_ref_ticks) {
        ctx->max_monitor_ref_ticks = new_ref_ticks;
        list_append(&ctx->monitors_head, &new_monitor->monitor_list_head);
        if (new_monitor->monitor_type == CONTEXT_MONITOR_ALIAS) {
            if (LIKELY(ctx->active_alias_count < ACTIVE_ALIAS_COUNT_SATURATED)) {
                ctx->active_alias_count++;
            }
        }
        return true;
    }

    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *existing = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (existing->monitor_type == new_monitor->monitor_type) {
            switch (new_monitor->monitor_type) {
                case CONTEXT_MONITOR_LINK_LOCAL: {
                    struct LinkLocalMonitor *new_link_monitor = CONTAINER_OF(new_monitor, struct LinkLocalMonitor, monitor);
                    struct LinkLocalMonitor *existing_link_monitor = CONTAINER_OF(existing, struct LinkLocalMonitor, monitor);
                    if (UNLIKELY(existing_link_monitor->link_local_process_id == new_link_monitor->link_local_process_id)) {
                        free(new_link_monitor);
                        return false;
                    }
                    break;
                }
                case CONTEXT_MONITOR_MONITORING_LOCAL:
                case CONTEXT_MONITOR_MONITORED_LOCAL:
                case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                    struct MonitorLocalMonitor *new_local_monitor = CONTAINER_OF(new_monitor, struct MonitorLocalMonitor, monitor);
                    struct MonitorLocalMonitor *existing_local_monitor = CONTAINER_OF(existing, struct MonitorLocalMonitor, monitor);
                    if (UNLIKELY(existing_local_monitor->monitor_obj == new_local_monitor->monitor_obj && existing_local_monitor->ref_ticks == new_local_monitor->ref_ticks)) {
                        free(new_local_monitor);
                        return false;
                    }
                    break;
                }
                case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                    struct MonitorLocalRegisteredNameMonitor *new_local_registeredname_monitor = CONTAINER_OF(new_monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                    struct MonitorLocalRegisteredNameMonitor *existing_local_registeredname_monitor = CONTAINER_OF(existing, struct MonitorLocalRegisteredNameMonitor, monitor);
                    if (UNLIKELY(existing_local_registeredname_monitor->monitor_process_id == new_local_registeredname_monitor->monitor_process_id
                            && existing_local_registeredname_monitor->monitor_name == new_local_registeredname_monitor->monitor_name
                            && existing_local_registeredname_monitor->ref_ticks == new_local_registeredname_monitor->ref_ticks)) {
                        free(new_local_registeredname_monitor);
                        return false;
                    }
                    break;
                }
                case CONTEXT_MONITOR_ALIAS: {
                    struct MonitorAlias *new_alias_monitor = CONTAINER_OF(new_monitor, struct MonitorAlias, monitor);
                    struct MonitorAlias *existing_alias_monitor = CONTAINER_OF(existing, struct MonitorAlias, monitor);

                    if (UNLIKELY(existing_alias_monitor->alias_type == new_alias_monitor->alias_type && existing_alias_monitor->ref_ticks == new_alias_monitor->ref_ticks)) {
                        free(new_alias_monitor);
                        return false;
                    }
                    break;
                }
                case CONTEXT_MONITOR_RESOURCE: {
                    struct ResourceContextMonitor *new_resource_monitor = CONTAINER_OF(new_monitor, struct ResourceContextMonitor, monitor);
                    struct ResourceContextMonitor *existing_resource_monitor = CONTAINER_OF(existing, struct ResourceContextMonitor, monitor);
                    if (UNLIKELY(existing_resource_monitor->resource_type == new_resource_monitor->resource_type && existing_resource_monitor->ref_ticks == new_resource_monitor->ref_ticks)) {
                        free(new_resource_monitor);
                        return false;
                    }
                    break;
                }
                case CONTEXT_MONITOR_LINK_REMOTE: {
                    struct LinkRemoteMonitor *new_link_monitor = CONTAINER_OF(new_monitor, struct LinkRemoteMonitor, monitor);
                    struct LinkRemoteMonitor *existing_link_monitor = CONTAINER_OF(existing, struct LinkRemoteMonitor, monitor);
                    if (UNLIKELY(existing_link_monitor->node == new_link_monitor->node
                            && existing_link_monitor->pid_number == new_link_monitor->pid_number
                            && existing_link_monitor->pid_serial == new_link_monitor->pid_serial
                            && existing_link_monitor->creation == new_link_monitor->creation)) {
                        free(new_link_monitor);
                        return false;
                    }
                    break;
                }
            }
        }
    }
    // No update of max_monitor_ref_ticks here: reaching this point means the
    // reference is not newer than it, and lowering it would let a later
    // duplicate skip the scan above.
    list_append(&ctx->monitors_head, &new_monitor->monitor_list_head);
    if (new_monitor->monitor_type == CONTEXT_MONITOR_ALIAS) {
        if (LIKELY(ctx->active_alias_count < ACTIVE_ALIAS_COUNT_SATURATED)) {
            ctx->active_alias_count++;
        }
    }
    return true;
}

bool context_set_unlink_id(Context *ctx, term link_pid, uint64_t *unlink_id)
{
    struct Monitor *monitor = context_find_link(ctx, link_pid);
    if (monitor == NULL) {
        return false;
    }
    uint64_t *link_unlink_id;
    if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
        struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
        link_unlink_id = &link->unlink_id;
    } else {
        struct LinkRemoteMonitor *link = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
        link_unlink_id = &link->unlink_id;
    }
    if (*link_unlink_id == UNLINK_ID_LINK_ACTIVE) {
        uint64_t new_id = globalcontext_get_ref_ticks(ctx->global);
        *link_unlink_id = new_id;
        *unlink_id = new_id;
        return true;
    } else {
        return false;
    }
}

void context_ack_unlink(Context *ctx, term link_pid, uint64_t unlink_id, bool process_table_locked)
{
    struct Monitor *monitor = context_find_link(ctx, link_pid);
    if (monitor == NULL) {
        return;
    }
    if (monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
        struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
        if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
            int local_process_id = term_to_local_process_id(link_pid);
            Context *target;
            if (process_table_locked) {
                target = globalcontext_get_process_nolock(ctx->global, local_process_id);
            } else {
                target = globalcontext_get_process_lock(ctx->global, local_process_id);
            }
            if (LIKELY(target)) {
                term self_pid = term_pid_or_port_from_context(ctx);
                mailbox_send_immediate_ref_signal(target, UnlinkIDAckSignal, self_pid, unlink_id);
                if (!process_table_locked) {
                    globalcontext_get_process_unlock(ctx->global, target);
                }
            }
            context_remove_link(ctx, monitor);
        }
    } else {
        struct LinkRemoteMonitor *link = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
        if (link->unlink_id == UNLINK_ID_LINK_ACTIVE) {
            dist_send_unlink_id_ack(
                unlink_id, term_from_local_process_id(ctx->process_id), link_pid, ctx);
            context_remove_link(ctx, monitor);
        }
    }
}

void context_unlink_ack(Context *ctx, term link_pid, uint64_t unlink_id)
{
    struct Monitor *monitor = context_find_link(ctx, link_pid);
    if (monitor != NULL && monitor->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
        struct LinkLocalMonitor *link = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
        if (link->unlink_id == unlink_id) {
            context_remove_link(ctx, monitor);
        }
    }
}

term context_take_monitor(Context *ctx, uint64_t ref_ticks, bool *is_monitoring)
{
    struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
    if (alias != NULL && alias->alias_type != ContextMonitorAliasExplicitUnalias) {
        context_unalias(ctx, alias);
    }

    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        switch (monitor->monitor_type) {
            case CONTEXT_MONITOR_MONITORING_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                struct MonitorLocalMonitor *local_monitor
                    = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                if (local_monitor->ref_ticks != ref_ticks) {
                    break;
                }
                term monitor_obj = local_monitor->monitor_obj;
                *is_monitoring = monitor->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL;
                if (*is_monitoring) {
                    list_remove(&monitor->monitor_list_head);
                    free(local_monitor);
                }
                return monitor_obj;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                struct MonitorLocalRegisteredNameMonitor *registered_monitor = CONTAINER_OF(
                    monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                if (registered_monitor->ref_ticks != ref_ticks) {
                    break;
                }
                term monitor_pid
                    = term_from_local_process_id(registered_monitor->monitor_process_id);
                *is_monitoring = true;
                list_remove(&monitor->monitor_list_head);
                free(registered_monitor);
                return monitor_pid;
            }
            case CONTEXT_MONITOR_LINK_LOCAL:
            case CONTEXT_MONITOR_LINK_REMOTE:
            case CONTEXT_MONITOR_RESOURCE:
            case CONTEXT_MONITOR_ALIAS:
                break;
        }
    }
    return term_invalid_term();
}

void context_demonitor(Context *ctx, uint64_t ref_ticks)
{
    struct MonitorAlias *alias = context_find_alias(ctx, ref_ticks);
    if (alias != NULL && alias->alias_type != ContextMonitorAliasExplicitUnalias) {
        context_unalias(ctx, alias);
    }

    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        switch (monitor->monitor_type) {
            case CONTEXT_MONITOR_MONITORING_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                struct MonitorLocalMonitor *local_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                if (local_monitor->ref_ticks == ref_ticks) {
                    list_remove(&monitor->monitor_list_head);
                    free(local_monitor);
                    return;
                }
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                struct MonitorLocalRegisteredNameMonitor *local_registeredname_monitor = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                if (local_registeredname_monitor->ref_ticks == ref_ticks) {
                    list_remove(&monitor->monitor_list_head);
                    free(local_registeredname_monitor);
                    return;
                }
                break;
            }
            case CONTEXT_MONITOR_RESOURCE: {
                struct ResourceContextMonitor *resource_monitor = CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor);
                if (resource_monitor->ref_ticks == ref_ticks) {
                    list_remove(&monitor->monitor_list_head);
                    free(resource_monitor);
                    return;
                }
                break;
            }
            case CONTEXT_MONITOR_LINK_LOCAL:
            case CONTEXT_MONITOR_LINK_REMOTE:
            case CONTEXT_MONITOR_ALIAS:
                break;
        }
    }
}

struct MonitorAlias *context_find_alias(Context *ctx, uint64_t ref_ticks)
{
    // The vast majority of processes never create an alias: skip the monitor list walk
    // entirely for them (this runs for every 'DOWN' and demonitor, not only for aliases).
    if (LIKELY(ctx->active_alias_count == 0)) {
        return NULL;
    }
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        if (monitor->monitor_type == CONTEXT_MONITOR_ALIAS) {
            struct MonitorAlias *alias_monitor = CONTAINER_OF(monitor, struct MonitorAlias, monitor);
            if (alias_monitor->ref_ticks == ref_ticks) {
                return alias_monitor;
            }
        }
    }

    return NULL;
}

void context_unalias(Context *ctx, struct MonitorAlias *alias)
{
    TERM_DEBUG_ASSERT(alias != NULL);
    struct Monitor *monitor = &alias->monitor;
    list_remove(&monitor->monitor_list_head);
    TERM_DEBUG_ASSERT(ctx->active_alias_count > 0);
    if (LIKELY(ctx->active_alias_count != ACTIVE_ALIAS_COUNT_SATURATED)) {
        ctx->active_alias_count--;
    } else if (list_is_empty(&ctx->monitors_head)) {
        // No monitors left means no active alias: a saturated count can recover.
        ctx->active_alias_count = 0;
    }
    free(alias);
}

term context_get_monitor_pid(Context *ctx, uint64_t ref_ticks, bool *is_monitoring)
{
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        switch (monitor->monitor_type) {
            case CONTEXT_MONITOR_MONITORING_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                struct MonitorLocalMonitor *local_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                if (local_monitor->ref_ticks == ref_ticks) {
                    *is_monitoring = monitor->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL;
                    return local_monitor->monitor_obj;
                }
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                struct MonitorLocalRegisteredNameMonitor *local_registeredname_monitor = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                if (local_registeredname_monitor->ref_ticks == ref_ticks) {
                    *is_monitoring = true;
                    return term_from_local_process_id(local_registeredname_monitor->monitor_process_id);
                }
                break;
            }
            case CONTEXT_MONITOR_LINK_LOCAL:
            case CONTEXT_MONITOR_LINK_REMOTE:
            case CONTEXT_MONITOR_RESOURCE:
            case CONTEXT_MONITOR_ALIAS:
                break;
        }
    }
    return term_invalid_term();
}

int context_get_catch_label(Context *ctx, Module **mod)
{
    term *ct = ctx->e;
    term *last_frame = ctx->e;

    while (ct != ctx->heap.heap_end) {
        if (term_is_catch_label(*ct)) {
            int target_label;
            Module *target_module = globalcontext_get_module_by_catch_id(ctx->global, term_to_catch_id(*ct), &target_label);
            TRACE("- found catch: label: %i, module: %i\n", target_label, target_module->module_index);
            *mod = target_module;

            DEBUG_DUMP_STACK(ctx);
            ctx->e = last_frame;
            DEBUG_DUMP_STACK(ctx);

            return target_label;

        } else if (term_is_cp(*ct)) {
            last_frame = ct + 1;
        }

        ct++;
    }

    return 0;
}

static COLD_FUNC void context_dump_cp(cp_t cp, GlobalContext *global)
{
    Module *cp_mod;
    int label;
    size_t offset;
    module_cp_to_label_offset(cp, NULL, &cp_mod, &label, &offset, NULL, global);
    if (cp_mod == NULL) {
        // Not CP_X_FMT: whether newlib defines PRIX64 depends on the order of includes with
        // toolchains where gcc has its own stdint.h
        fprintf(stderr, "#CP<0x%08" PRIX32 "%08" PRIX32 ">\n", (uint32_t) (cp >> 32), (uint32_t) cp);
        return;
    }
    // Cast offset to unsigned as some embedded libc implementations do not support %zu
    fprintf(stderr, "#CP<module: %i, label: %i, offset: %u>\n", cp_mod->module_index, label, (unsigned) offset);
}

COLD_FUNC void context_dump(Context *ctx)
{
    GlobalContext *glb = ctx->global;

    fprintf(stderr, "CRASH \n======\n");

    fprintf(stderr, "pid: ");
    term_display(stderr, term_from_local_process_id(ctx->process_id), ctx);
    fprintf(stderr, "\n");

    fprintf(stderr, "\nStacktrace:\n");
    term_display(stderr, stacktrace_build(ctx, &ctx->x[2], 3), ctx);
    fprintf(stderr, "\n\n");

    fprintf(stderr, "cp: ");
    context_dump_cp(ctx->cp, ctx->global);
    fprintf(stderr, "\n");

    fprintf(stderr, "x[0]: ");
    term_display(stderr, ctx->x[0], ctx);
    fprintf(stderr, "\nx[1]: ");
    term_display(stderr, ctx->x[1], ctx);
    fprintf(stderr, "\nx[2]: ");
    term_display(stderr, ctx->x[2], ctx);
    fprintf(stderr, "\n\nStack \n-----\n\n");

    term *ct = ctx->e;

    while (ct != ctx->heap.heap_end) {
        if (term_is_catch_label(*ct)) {
            int target_label;
            Module *target_module = globalcontext_get_module_by_catch_id(ctx->global, term_to_catch_id(*ct), &target_label);
            fprintf(stderr, "catch: %i:%i\n", target_label, target_module->module_index);

        } else if (term_is_cp(*ct)) {
            // A saved cp spans CP_SIZE_IN_TERMS slots (2 on 32-bit: offset then
            // Module*). Reconstruct it from all its slots and skip the extra one.
            context_dump_cp(load_cp(ct), ctx->global);
            ct += CP_SIZE_IN_TERMS - 1;

        } else {
            term_display(stderr, *ct, ctx);
            fprintf(stderr, "\n");
        }

        ct++;
    }

    fprintf(stderr, "\n\nHeap\n----\n");
    fprintf(stderr, "young heap: %zu words\n", (size_t) (ctx->heap.heap_end - ctx->heap.heap_start));
    if (ctx->heap.old_heap_start) {
        fprintf(stderr, "old heap: %zu words (used: %zu)\n",
            (size_t) (ctx->heap.old_heap_end - ctx->heap.old_heap_start),
            (size_t) (ctx->heap.old_heap_ptr - ctx->heap.old_heap_start));
    }

    fprintf(stderr, "\n\nMailbox\n-------\n");
    mailbox_crashdump(ctx);

    fprintf(stderr, "\n\nMonitors\n--------\n");
    // Lock processes table to make sure any dying process will not modify monitors
    struct ListHead *processes_table = synclist_rdlock(&glb->processes_table);
    UNUSED(processes_table);
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->monitors_head) {
        struct Monitor *monitor = GET_LIST_ENTRY(item, struct Monitor, monitor_list_head);
        switch (monitor->monitor_type) {
            case CONTEXT_MONITOR_LINK_LOCAL: {
                struct LinkLocalMonitor *link_monitor = CONTAINER_OF(monitor, struct LinkLocalMonitor, monitor);
                fprintf(stderr, "link ");
                if (link_monitor->unlink_id) {
                    fprintf(stderr, "(inactive) ");
                }
                fprintf(stderr, "to ");
                term_display(stderr, link_monitor->link_local_process_id, ctx);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_LINK_REMOTE: {
                struct LinkRemoteMonitor *link_monitor = CONTAINER_OF(monitor, struct LinkRemoteMonitor, monitor);
                fprintf(stderr, "remote link ");
                if (link_monitor->unlink_id) {
                    fprintf(stderr, "(inactive) ");
                }
                fprintf(stderr, "to ");
                term_display(stderr, link_monitor->node, ctx);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL: {
                struct MonitorLocalMonitor *monitoring_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                fprintf(stderr, "monitor to ");
                term_display(stderr, monitoring_monitor->monitor_obj, ctx);
                fprintf(stderr, " ref=%lu", (long unsigned) monitoring_monitor->ref_ticks);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_ALIAS: {
                struct MonitorAlias *monitor_alias = CONTAINER_OF(monitor, struct MonitorAlias, monitor);
                fprintf(stderr, "has alias ref=%lu", (long unsigned) monitor_alias->ref_ticks);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_MONITORED_LOCAL:
            case CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS: {
                struct MonitorLocalMonitor *monitored_monitor = CONTAINER_OF(monitor, struct MonitorLocalMonitor, monitor);
                fprintf(stderr, "monitored by ");
                term_display(stderr, monitored_monitor->monitor_obj, ctx);
                fprintf(stderr, " ref=%lu", (long unsigned) monitored_monitor->ref_ticks);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME: {
                struct MonitorLocalRegisteredNameMonitor *local_registeredname_monitor = CONTAINER_OF(monitor, struct MonitorLocalRegisteredNameMonitor, monitor);
                fprintf(stderr, "monitor to ");
                term_display(stderr, local_registeredname_monitor->monitor_name, ctx);
                fprintf(stderr, " (");
                term_display(stderr, term_from_local_process_id(local_registeredname_monitor->monitor_process_id), ctx);
                fprintf(stderr, ") ref=%lu", (long unsigned) local_registeredname_monitor->ref_ticks);
                fprintf(stderr, "\n");
                break;
            }
            case CONTEXT_MONITOR_RESOURCE: {
                struct ResourceContextMonitor *resource_monitor = CONTAINER_OF(monitor, struct ResourceContextMonitor, monitor);
                fprintf(stderr, "monitored by resource type %s ref=%lu", resource_monitor->resource_type->name, (long unsigned) resource_monitor->ref_ticks);
                fprintf(stderr, "\n");
                break;
            }
        }
    }
    synclist_unlock(&glb->processes_table);

    // If crash is caused by out_of_memory, print more data about memory usage
    if (ctx->x[0] == ERROR_ATOM && ctx->x[1] == OUT_OF_MEMORY_ATOM) {
        fprintf(stderr, "\n\nContext memory info\n-------------------\n");
        fprintf(stderr, "context_size = %zu\n", context_size(ctx));
        fprintf(stderr, "context_avail_free_memory = %zu\n", context_avail_free_memory(ctx));
        fprintf(stderr, "heap_size = %zu\n", memory_heap_youngest_size(&ctx->heap));
        fprintf(stderr, "total_heap_size = %zu\n", memory_heap_memory_size(&ctx->heap));
        fprintf(stderr, "stack_size = %zu\n", context_stack_size(ctx));
        fprintf(stderr, "message_queue_len = %zu\n", context_message_queue_len(ctx));
        fprintf(stderr, "\n\nGlobal memory info\n------------------\n");

        processes_table = synclist_rdlock(&glb->processes_table);
        size_t process_count = 0;
        size_t ports_count = 0;
        LIST_FOR_EACH (item, processes_table) {
            Context *p = GET_LIST_ENTRY(item, Context, processes_table_head);
            process_count++;
            if (p->native_handler) {
                ports_count++;
            }
        }
        synclist_unlock(&glb->processes_table);

        fprintf(stderr, "process_count = %zu\n", process_count);
        fprintf(stderr, "ports_count = %zu\n", ports_count);
        fprintf(stderr, "atoms_count = %zu\n", atom_table_count(glb->atom_table));
        refc_binary_dump_info(ctx);
    }
    fprintf(stderr, "\n\n**End Of Crash Report**\n");
}
