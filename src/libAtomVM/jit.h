/*
 * This file is part of AtomVM.
 *
 * Copyright 2025 Paul Guyot <pguyot@kallisys.net>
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

#ifndef _JIT_H_
#define _JIT_H_

#include "bitstring.h"
#include "exportedfunction.h"
#include "term.h"
#include "term_typedef.h"

#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

struct Context;

#ifndef TYPEDEF_CONTEXT
#define TYPEDEF_CONTEXT
typedef struct Context Context;
#endif

struct Module;

#ifndef TYPEDEF_MODULE
#define TYPEDEF_MODULE
typedef struct Module Module;
#endif

#ifndef TYPEDEF_JITSTATE
#define TYPEDEF_JITSTATE
typedef struct JITState JITState;
#endif

#ifndef TYPEDEF_MODULENATIVEINTERFACE
#define TYPEDEF_MODULENATIVEINTERFACE
typedef struct ModuleNativeInterface ModuleNativeInterface;
#endif

struct Module;

#ifndef TYPEDEF_MODULE
#define TYPEDEF_MODULE
typedef struct Module Module;
#endif

// Numeric architecture identifiers. These must be defined before the
// JIT_ARCH_TARGET assignments below so that `JIT_ARCH_TARGET == JIT_ARCH_*`
// comparisons (including those used in struct JITState) resolve correctly
// rather than against undefined identifiers.
#define JIT_ARCH_X86_64 1
#define JIT_ARCH_AARCH64 2
#define JIT_ARCH_ARMV6M 3
#define JIT_ARCH_RISCV32 4
#define JIT_ARCH_RISCV64 5
#define JIT_ARCH_ARM32 6
#define JIT_ARCH_WASM32 7
#define JIT_ARCH_XTENSA 8

#ifndef AVM_NO_JIT

#ifdef __x86_64__
#define JIT_ARCH_TARGET JIT_ARCH_X86_64
#define JIT_JUMPTABLE_ENTRY_SIZE 5
#define JIT_JUMPTABLE_OFFSET 0
// Pinned-register convention (see the aarch64 block below for the general
// contract): jit_state in r13, the primitives table in rbx, ctx in r14,
// ctx->heap.heap_ptr in r12 and ctx->e in r15 — all callee-saved under the
// SysV ABI. Base-register assignment follows ModRM cost (rbx/r14/r15 are
// plain-ModRM bases; r13 forces a disp8 at offset 0; r12 would need a SIB
// byte but hp is never used as a base).
#define JIT_PINNED_JIT_STATE 1
#define JIT_PINNED_JIT_STATE_REG "r13"
#define JIT_PINNED_CTX 1
#define JIT_PINNED_CTX_REG "r14"
// Where calls of imported functions resume is after the call, that has the byte
// just before: see jit_call_import
#define JIT_CALL_EXT_RESUME_OFFSET 1
// Where the code of import_stubs/1 is after the jump table, for calls and for tail
// calls: the one that calls a NIF, and the one that calls call_import. See struct
// ImportSlot
#define JIT_NIF_CALL_STUB_OFFSET 0
#define JIT_NIF_TAIL_CALL_STUB_OFFSET 95
#define JIT_IMPORT_CALL_STUB_OFFSET 212
#define JIT_IMPORT_TAIL_CALL_STUB_OFFSET 214
// Generated code uses the addresses that functions return to as continuation
// pointers. See CP_ENCODED in module.h.
#define JIT_NATIVE_CP 1
// Bits of a site (see jit_site_t). Instructions have any address, that does not use
// the highest bit. Generated code does not tell if the function has a stack frame.
#define JIT_SITE_FRAMELESS 0
// Only the module of the site is known. Generated code does not set this bit.
#define JIT_SITE_MODULE_ONLY ((uintptr_t) 1 << 63)
#endif

#if defined(__arm64__) || defined(__aarch64__)
#define JIT_ARCH_TARGET JIT_ARCH_AARCH64
#define JIT_JUMPTABLE_ENTRY_SIZE 4
#define JIT_JUMPTABLE_OFFSET 0
// Where calls of imported functions resume is after the call, that has the
// instruction just before: see jit_call_import
#define JIT_CALL_EXT_RESUME_OFFSET 4
// Where the code of import_stubs/1 is after the jump table, for calls and for tail
// calls: the one that calls a NIF, and the one that calls call_import. See struct
// ImportSlot
#define JIT_NIF_CALL_STUB_OFFSET 0
#ifndef AVM_JIT_POISON_X_REGS
#define JIT_NIF_TAIL_CALL_STUB_OFFSET 88
#define JIT_IMPORT_CALL_STUB_OFFSET 212
#define JIT_IMPORT_TAIL_CALL_STUB_OFFSET 216
#else
#define JIT_NIF_TAIL_CALL_STUB_OFFSET 120
#define JIT_IMPORT_CALL_STUB_OFFSET 276
#define JIT_IMPORT_TAIL_CALL_STUB_OFFSET 280
#endif
// Generated code can use the return addresses of its call instructions as
// continuation pointers. See CP_ENCODED in module.h.
#define JIT_NATIVE_CP 1
// A site (see jit_site_t) has this bit set where the function has no stack frame.
// ctx->cp is then the continuation pointer of this function; it can be anything
// when there is a frame, that has it.
#define JIT_SITE_FRAMELESS 1
// Only the module of the site is known. Generated code does not set this bit.
#define JIT_SITE_MODULE_ONLY 2
// Pinned-register convention: generated code keeps jit_state in x19, the
// primitives table in x20 and ctx in x21 (callee-saved; seeded once per
// C->native crossing by the dispatch loop). Primitives take neither a
// jit_state nor a ctx parameter: the table-facing entry shims in jit.c read
// the pinned registers. A backend opts in by defining JIT_PINNED_JIT_STATE
// and/or JIT_PINNED_CTX and naming its callee-saved registers here; the
// JSP_/CTXP_ parameter macros and the shim block adapt. See JS_READ/CTX_READ.
#define JIT_PINNED_JIT_STATE 1
#define JIT_PINNED_JIT_STATE_REG "x19"
#define JIT_PINNED_CTX 1
#define JIT_PINNED_CTX_REG "x21"
#endif

#if defined(__arm__) && defined(AVM_JIT_ARM32)
#define JIT_ARCH_TARGET JIT_ARCH_ARM32
#define JIT_JUMPTABLE_ENTRY_SIZE 4
#define JIT_JUMPTABLE_OFFSET 0
// Pinned-register convention (see the aarch64 block for the general
// contract): ctx in r9, jit_state in r10, the primitives table in r7, ctx->e
// in r8 and the remaining reductions in r11. The dispatch loop also takes
// ownership of saving r4-r6 (declared as clobbers at the boundary), so
// generated code has no entry prologue frame. There are no inline heap
// operations on arm32, so hp is not pinned and only e follows the
// write-back/reload protocol.
//
// A register that C binds to a variable, as JS_READ and CTX_READ do in jit.c
// with the two registers below, must not be the frame pointer of either
// instruction set: r7 in Thumb, r11 in ARM. Generated code is always ARM, but
// the C code can be compiled to either. GCC takes stores through the frame
// pointer for stores to the frame of the function, and deletes those that the
// function does not read back. Both registers had ctx, and in both cases
// primitives lost updates of the heap pointer: first r11, then r7, once the C
// code was compiled to Thumb, the default of arm-linux-gnueabihf-gcc.
// A value that C never reads through a register can be there: this is the case
// of the table and of the reductions, that the asm statement of the dispatch
// loop sets and lists as clobbers. GCC rejects jit_check_pinned_registers, in
// jit.c, if a register below breaks this rule.
//
// r9 is also the static base of FDPIC and of -msingle-pic-base, that this
// backend does not support.
#define JIT_PINNED_JIT_STATE 1
#define JIT_PINNED_JIT_STATE_REG "r10"
#define JIT_PINNED_CTX 1
#define JIT_PINNED_CTX_REG "r9"
#elif defined(__arm__)
#define JIT_ARCH_TARGET JIT_ARCH_ARMV6M
#ifdef AVM_JIT_THUMB2
#define JIT_JUMPTABLE_ENTRY_SIZE 6
#else
#define JIT_JUMPTABLE_ENTRY_SIZE 12
#endif
#define JIT_JUMPTABLE_OFFSET 0
#endif

#if defined(__riscv) && (__riscv_xlen == 32)
#define JIT_ARCH_TARGET JIT_ARCH_RISCV32
#define JIT_JUMPTABLE_ENTRY_SIZE 8
#define JIT_JUMPTABLE_OFFSET 0
#endif

#if defined(__riscv) && (__riscv_xlen == 64)
#define JIT_ARCH_TARGET JIT_ARCH_RISCV64
#define JIT_JUMPTABLE_ENTRY_SIZE 8
#define JIT_JUMPTABLE_OFFSET 0
#endif

#if defined(__riscv)
// Pinned-register convention (see the aarch64 block for the general
// contract): ctx in s1, jit_state in s2, the primitives table in s3,
// ctx->e in s4 and the address of the constants of the module in s5 — all
// callee-saved. ctx takes s1, the only RVC-addressable
// callee-saved base besides the frame pointer, so compressed argument
// loads survive. There are no inline heap operations on RISC-V, so hp is
// not pinned and only e follows the write-back/reload protocol.
#define JIT_PINNED_JIT_STATE 1
#define JIT_PINNED_JIT_STATE_REG "s2"
#define JIT_PINNED_CTX 1
#define JIT_PINNED_CTX_REG "s1"
#endif

#ifdef __wasm__
#define JIT_ARCH_TARGET JIT_ARCH_WASM32
#define JIT_JUMPTABLE_ENTRY_SIZE 4
#define JIT_JUMPTABLE_IS_DATA
#define JIT_JUMPTABLE_OFFSET 0
#endif

#ifdef __XTENSA__
#define JIT_ARCH_TARGET JIT_ARCH_XTENSA
#define JIT_JUMPTABLE_ENTRY_SIZE 20
#define JIT_JUMPTABLE_OFFSET 4
#endif

#ifndef JIT_ARCH_TARGET
#error Unknown JIT target
#endif

// Generated code of these backends gets the address of the constants of its
// module (see struct Module) from jit_state->constants. On RISC-V it keeps it in
// s5, that it loads again when a primitive returns an entry point.
#if JIT_ARCH_TARGET == JIT_ARCH_ARMV6M || JIT_ARCH_TARGET == JIT_ARCH_WASM32     \
    || JIT_ARCH_TARGET == JIT_ARCH_XTENSA || JIT_ARCH_TARGET == JIT_ARCH_RISCV32 \
    || JIT_ARCH_TARGET == JIT_ARCH_RISCV64
#define JIT_STATE_HAS_CONSTANTS 1
#endif

// Generated code of these backends reads the constants of its module relatively
// to its own address: they are just before the code, see struct
// NativeCodeMapHeader in sys.h
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64 || JIT_ARCH_TARGET == JIT_ARCH_X86_64 \
    || JIT_ARCH_TARGET == JIT_ARCH_ARM32
#define JIT_CONSTANTS_BEFORE_CODE 1
#endif

// These constants have a struct ImportSlot for each imported function, and not a
// pointer to it
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64 || JIT_ARCH_TARGET == JIT_ARCH_X86_64
#define JIT_IMPORT_SLOTS 1
#endif

// Generated code of these backends branches to another module without a load that
// is ordered before the loads of the constants of this module: the code becomes
// executable once these are written, see sys_make_native_code_executable
#if JIT_ARCH_TARGET == JIT_ARCH_ARM32
#define JIT_EXECUTABLE_AFTER_CONSTANTS 1
#endif

/**
 * @brief Find where an aarch64 instruction goes, if it is an unconditional branch
 *
 * @details Only the \c b instruction is followed, and only once.
 *
 * @param instruction   instruction
 * @param address       address of the instruction
 * @return the address that the instruction branches to, or \c address if it is
 * another instruction
 */
static inline uintptr_t jit_aarch64_follow_branch(uint32_t instruction, uintptr_t address)
{
    // 6 bits of opcode, then the distance in instructions: 26 bits with the sign
    if ((instruction >> 26) != 0x05) {
        return address;
    }
    int32_t distance = (int32_t) ((instruction & 0x3FFFFFF) ^ 0x2000000) - 0x2000000;
    return address + (uintptr_t) ((intptr_t) distance * 4);
}
#endif

// Interface to native code:
// Entry point returns the current (or new) context
// jit_state->remaining_reductions is updated.
// If returned context is different from passed context, scheduler resumes in
// schedule_in.
typedef Context *(*ModuleNativeEntryPoint)(Context *ctx, JITState *jit_state, const ModuleNativeInterface *p);

// Type for storing a native continuation reference.
// On WASM (JIT_JUMPTABLE_IS_DATA), this is a label encoding (label + 1).
// On other architectures, this is the actual function pointer.
#ifdef JIT_JUMPTABLE_IS_DATA
typedef uintptr_t NativeContinuation;
#else
typedef ModuleNativeEntryPoint NativeContinuation;
#endif

// Returned by primitives whose callers in native code go on when they get their
// own context, when an error was raised and caught in the same process:
// execution continues at the catch handler, jit_state->continuation.
#define JIT_CONTEXT_ERROR_CAUGHT ((Context *) 1)

struct SchedulerCaches;

// Where generated code calls a primitive that can raise an error, for the stack
// trace. 0 if this is not known, or if there is a stack trace already.
#ifdef JIT_NATIVE_CP
// The address of an instruction, which also tells the module, and the
// JIT_SITE_... bits
typedef uintptr_t jit_site_t;
#else
// An offset in the code of jit_state->module
typedef int jit_site_t;
#endif

struct JITState
{
#ifdef JIT_NATIVE_CP
    // Generated code goes from a module to another without a word to anyone:
    // there is no current module. It is the one of the address of the code, see
    // globalcontext_get_module_by_native_cp, and generated code gives it to the
    // primitives that need it. This is only set for a continuation in a module
    // that is emulated, continuation_pc; it is NULL if the continuation is native.
    Module *emulated_module;
#else
    Module *module;
#endif
    union
    {
        NativeContinuation continuation;
        const void *continuation_pc;
    };
    int remaining_reductions;
    // FP register bank. Seeded by the scheduler loop from its own lazily
    // allocated bank: fr registers are dead at every schedule-out point (the
    // compiler boxes floats across calls and receives), so all processes
    // executed by a scheduler share one bank. NULL until the first float
    // instruction this scheduler executes; a VM with no float code never
    // allocates a bank.
    avm_float_t *fr;
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
    const void *code_base;
#endif
    // The executing scheduler's caches (registered-name sends, apply/3
    // resolution), living on the scheduler loop's stack. Only used by C
    // primitives, never by generated code, so its offset is not part of the
    // native code ABI.
    struct SchedulerCaches *caches;
#ifdef JIT_CONSTANTS_BEFORE_CODE
    // Set by jit_handle_error when the continuation is a catch handler:
    // jit_direct_continuation then routes it through the dispatcher (which
    // re-seeds the VM x0-x3 home registers from ctx->x) instead of letting
    // the call site branch to it directly. Handlers read x0-x2, which
    // jit_handle_error writes to ctx->x MEMORY only, and call sites are
    // free to reload fewer than all four homes after a call (only x0 is
    // live across a function call). Only used by C.
    bool continuation_via_dispatcher;
#else
    // module_cp_base(module), kept in sync with the module field (see
    // jit_state_set_module in jit.c and the scheduler-loop initialization).
    // Generated 64-bit code reads it to build and check cp values without
    // the module->index dereference chain; its offset is part of the native
    // code ABI (JITSTATE_CPBASE in jit_riscv64.erl). With
    // JIT_CONSTANTS_BEFORE_CODE it is in struct ModuleCodeConstants.
    uintptr_t cp_base;
#endif
#ifdef JIT_STATE_HAS_CONSTANTS
    // module->constants, in sync with the module field like cp_base, except that
    // calls that RISC-V code makes to another module only change the module. Its
    // offset is part of the native code ABI.
    const uint32_t *constants;
#endif
    // Return address into the scheduler loop's native-entry asm block,
    // stored once per C->native crossing. Backends whose generated code
    // does not preserve the link register across primitive calls (aarch64)
    // reload it from here after every call instead of saving it at each
    // site; every exit `ret` then returns to the dispatcher through it.
    // Its offset is part of the native code ABI (JITSTATE_DISPATCHER_RET
    // in jit_aarch64.erl).
    const void *dispatcher_ret;
#ifndef JIT_CONSTANTS_BEFORE_CODE
    // Same as above
    bool continuation_via_dispatcher;
#endif
};

// Remember to keep this struct in sync with libs/jit/src/primitives.hrl
// Primitives must have at most 6 parameters, this is what several backends expect

// jit_state / ctx parameters of primitives. Under JIT_PINNED_JIT_STATE (resp.
// JIT_PINNED_CTX) the parameter disappears: generated code does not pass it
// (it is pinned in a callee-saved register) and the table-facing entry shims
// in jit.c read the register instead. JSP_/CTXP_ sit where the parameter
// followed by a comma would be, JSP_ONLY/CTXP_ONLY where it is the sole
// parameter, and CTX_JS_PARAMS covers the exact (ctx, jit_state) shape for
// every combination of the two flags.
#ifdef JIT_PINNED_JIT_STATE
#define JSP_
#define JSP_ONLY void
#else
#define JSP_ JITState *jit_state,
#define JSP_ONLY JITState *jit_state
#endif

#ifdef JIT_PINNED_CTX
#define CTXP_
#define CTXP_ONLY void
#else
#define CTXP_ Context *ctx,
#define CTXP_ONLY Context *ctx
#endif

#if defined(JIT_PINNED_CTX) && defined(JIT_PINNED_JIT_STATE)
#define CTX_JS_PARAMS void
#elif defined(JIT_PINNED_CTX)
#define CTX_JS_PARAMS JITState *jit_state
#elif defined(JIT_PINNED_JIT_STATE)
#define CTX_JS_PARAMS Context *ctx
#else
#define CTX_JS_PARAMS Context *ctx, JITState *jit_state
#endif

// Module of the code that calls, for the primitives that need it: a parameter
// where there is no current module. MODP_ sits where the parameter followed by a
// comma would be, and CTX_JS_MOD_PARAMS covers the primitives that have no other.
#ifdef JIT_NATIVE_CP
#if !defined(JIT_PINNED_CTX) || !defined(JIT_PINNED_JIT_STATE)
#error "JIT_NATIVE_CP requires JIT_PINNED_CTX and JIT_PINNED_JIT_STATE"
#endif
#define MODP_ Module *current_module,
#define CTX_JS_MOD_PARAMS Module *current_module
#else
#define MODP_
#define CTX_JS_MOD_PARAMS CTX_JS_PARAMS
#endif

// Number of primitives. The number of a primitive in libs/jit/src/primitives.hrl is
// the index of its member in the structure below, on all targets. Because of this no
// member can depend on the target, only the parameters of the functions can: the ones
// that generated code of a target does not call abort (see jit_unused_primitive).
#define JIT_PRIMITIVES_COUNT 113

// The field of the slot that a call of an imported function has read. On x86_64 the
// instruction that reads it tells which one it is, see jit_call_import.
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
#define JIT_SLOT_FIELD_PARAM_
#define JIT_SLOT_FIELD_ARG_
#else
#define JIT_SLOT_FIELD_PARAM_ const void *slot_field,
#define JIT_SLOT_FIELD_ARG_ slot_field,
#endif

struct ModuleNativeInterface
{
    // Helpers
    Context *(*raise_error)(CTXP_ JSP_ jit_site_t site, term error_term);
    Context *(*do_return)(CTX_JS_PARAMS);
    Context *(*schedule_next_cp)(CTXP_ JSP_ uint32_t live_mask);
    term (*module_get_atom_term_by_id)(JSP_ MODP_ int atom_index);
    Context *(*call_ext)(CTXP_ JSP_ MODP_ jit_site_t site, int arity, int index, int n_words);
    bool (*allocate)(CTXP_ JSP_ uint32_t stack_need, uint32_t heap_need, uint32_t live);
    Context *(*handle_error)(CTXP_ JSP_ jit_site_t site);
    void (*jit_trim_live_regs)(CTXP_ uint32_t live);
    BifImpl0 (*get_imported_bif)(JSP_ MODP_ uint32_t bif);
    void (*unused_9)(void); // PRIM_UNUSED_9, never called
    Context *(*terminate_context)(CTX_JS_PARAMS);
    TermCompareResult (*term_compare)(CTXP_ JSP_ term t, term other, TermCompareOpts opts);
    bool (*test_heap)(CTXP_ JSP_ uint32_t heap_need, uint32_t live);
    term (*put_list)(CTXP_ term head, term tail);
    term (*module_load_literal)(CTXP_ JSP_ MODP_ int index);
    term (*alloc_boxed_integer_fragment)(CTXP_ avm_int64_t value);
    term (*term_alloc_tuple)(CTXP_ uint32_t size);
    bool (*send)(CTX_JS_PARAMS);
    term *(*extended_register_pointer)(CTXP_ unsigned int index);
    Context *(*raise_error_tuple)(CTXP_ JSP_ jit_site_t site, term error_atom, term arg1);
    term (*term_alloc_fun)(CTXP_ JSP_ MODP_ uint32_t fun_index, uint32_t numfree);
    Context *(*process_signal_messages)(CTX_JS_MOD_PARAMS);
    term (*mailbox_peek)(CTXP_ONLY);
    void (*mailbox_remove_message)(CTXP_ONLY);
    void (*timeout)(CTXP_ONLY);
    void (*mailbox_next)(CTXP_ONLY);
    void (*cancel_timeout)(CTXP_ONLY);
    void (*clear_timeout_flag)(CTXP_ONLY);
    Context *(*raise)(CTXP_ JSP_ MODP_ term stacktrace, term exc_value);
    Context *(*schedule_wait_cp)(CTX_JS_PARAMS);
    Context *(*wait_timeout)(CTXP_ JSP_ MODP_ term timeout, int label);
    Context *(*wait_timeout_trap_handler)(CTXP_ JSP_ MODP_ int label);
    Context *(*call_fun)(CTXP_ JSP_ jit_site_t site, term fun, unsigned int args_count);
    int (*context_get_flags)(CTXP_ int mask);
    void (*ensure_fpregs)(JSP_ONLY);
    term (*term_from_float)(CTXP_ JSP_ int fpreg);
    bool (*term_is_number)(term t);
    void (*term_conv_to_float)(JSP_ term t, int fpreg);
    bool (*fadd)(JSP_ int fpreg_1, int fpreg_2, int fpreg_3);
    bool (*fsub)(JSP_ int fpreg_1, int fpreg_2, int fpreg_3);
    bool (*fmul)(JSP_ int fpreg_1, int fpreg_2, int fpreg_3);
    bool (*fdiv)(JSP_ int fpreg_1, int fpreg_2, int fpreg_3);
    void (*fnegate)(JSP_ int fpreg_1, int fpreg_2);
    bool (*catch_end)(CTX_JS_PARAMS);
    bool (*memory_ensure_free_with_roots)(CTXP_ JSP_ int sz, int live, int flags);
    term (*term_alloc_bin_match_state)(CTXP_ term src, int slots);
    term (*bitstring_extract_integer)(CTXP_ JSP_ term *bin_ptr, size_t offset, size_t n, int bs_flags);
    size_t (*term_sub_binary_heap_size)(term *bin_ptr, size_t size);
    term (*term_maybe_create_sub_binary)(CTXP_ term bin, size_t offset, size_t len);
    int (*term_find_map_pos)(CTXP_ term map, term key);
    int (*bitstring_utf8_size)(avm_int_t c);
    int (*bitstring_utf16_size)(avm_int_t c);
    term (*term_create_empty_binary)(CTXP_ size_t len);
    int (*decode_flags_list)(CTXP_ JSP_ term l);
    int (*bitstring_insert_utf8)(term bin, size_t offset, avm_int_t c);
    int (*bitstring_insert_utf16)(term bin, size_t offset, avm_int_t c, enum BitstringFlags flags);
    bool (*bitstring_insert_utf32)(term bin, size_t offset, avm_int_t c, enum BitstringFlags flags);
    bool (*bitstring_insert_integer)(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags);
    void (*bitstring_copy_module_str)(CTXP_ JSP_ MODP_ term bin, size_t offset, int str_id, size_t len);
    size_t (*bitstring_copy_binary)(term t, size_t offset, term src, term size);
    Context *(*apply)(CTXP_ JSP_ jit_site_t site, term module, term function, unsigned int arity);
    void *(*malloc)(CTXP_ JSP_ size_t sz);
    void (*free)(void *ptr);
    term (*put_map_assoc)(CTXP_ JSP_ term src, size_t new_entries, size_t num_elements, term *kv);
    term (*bitstring_extract_float)(CTXP_ JSP_ term *match_state_ptr, size_t n, int bs_flags, int live);
    int (*module_get_fun_arity)(Module *fun_module, uint32_t fun_index);
    bool (*bitstring_match_module_str)(CTXP_ JSP_ MODP_ term bin, size_t offset, int str_id, size_t len);
    term (*bitstring_get_utf8)(term src);
    term (*bitstring_get_utf16)(term src, int flags_value);
    term (*bitstring_get_utf32)(term src, int flags_value);
    term (*term_copy_map)(CTXP_ term src);
    term (*stacktrace_build)(CTXP_ONLY);
    term (*term_reuse_binary)(CTXP_ term src, size_t len);
    term (*alloc_big_integer_fragment)(CTXP_ size_t digits_len, term_integer_sign_t sign);
    bool (*bitstring_insert_float)(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags);
    Context *(*raw_raise)(CTX_JS_MOD_PARAMS);
    Context *(*raise_error_mfa)(CTXP_ JSP_ jit_site_t site, int function_atom_index, int arity);
    void (*try_case)(CTXP_ONLY);
    size_t (*bitstring_get_tail_heap_size)(term *bs_bin_ptr, size_t bs_offset);
    term (*bitstring_create_tail)(CTXP_ term bs_bin, size_t bs_offset);
    term (*bs_create_bin_wrap)(CTXP_ term byte_binary, size_t total_bits);
    size_t (*bitstring_slice_heap_size)(term *bs_bin_ptr, size_t offset, size_t len_bits);
    term (*bitstring_slice)(CTXP_ term bs_bin, size_t offset, size_t len_bits);
    bool (*bitstring_is_multiple_of)(size_t bits, size_t unit);
    uint32_t (*record_def_arity)(CTXP_ JSP_ MODP_ term id, term src);
    uint32_t (*record_field_pos)(term src, term field_name);
    term (*put_record)(CTXP_ JSP_ MODP_ term id, term src, uint32_t num_pairs, term *kv);
    uint32_t (*is_record_of)(term src, term mod_atom, term name_atom);
    uint32_t (*is_record_accessible)(CTXP_ JSP_ MODP_ term src, term scope);
    term (*get_record_field)(CTXP_ JSP_ uint32_t fail_label, term src, term id, term field);
    term (*put_record_resolved)(CTXP_ JSP_ MODP_ uint32_t record_index, term src, uint32_t num_pairs, term *kv);
    BifImpl0 (*get_imported_gcbif)(CTXP_ JSP_ MODP_ uint32_t live, uint32_t bif);
    void (*set_tuple_element)(CTXP_ term tuple, uint32_t position, term value);
    size_t (*put_map_heap_need)(CTXP_ term src, size_t new_entries, size_t num_elements);
    term (*map_get_value)(CTXP_ term map, int pos);
    term (*term_get_map_assoc)(CTXP_ term map, term key);
    void (*unused_96)(void); // PRIM_UNUSED_96, never called
    // OP_CALL_FUN direct dispatch: returns the fun's native entry point with
    // bit 0 set (branch to it), or a Context * with bit 0 clear (return to
    // the scheduler loop with it).
    uintptr_t (*call_fun_direct)(CTXP_ JSP_ jit_site_t site, term fun, unsigned int args_count);
    uintptr_t (*call_ext_direct)(CTXP_ JSP_ MODP_ jit_site_t site, int arity, int index, int n_words);
    uintptr_t (*return_direct)(CTX_JS_PARAMS);

    size_t (*put_map_one_heap_need)(CTXP_ term src);
    term (*put_map_assoc_one)(CTXP_ JSP_ term src, term key, term value);
    size_t (*put_map_exact_one_heap_need)(CTXP_ term src);
    term (*put_map_exact_one)(CTXP_ JSP_ term src, int pos, term key, term value);
    term (*bs_private_append)(CTXP_ term src, size_t total_bits);
    void (*recv_marker_reserve)(CTXP_ONLY);
    void (*recv_marker_use)(CTXP_ONLY);
    void (*recv_marker_clear)(CTXP_ONLY);
    void (*remove_message_keep)(CTXP_ONLY);
    bool (*forward_message)(CTX_JS_PARAMS);

    term (*put_map_assoc_one_gc)(CTXP_ JSP_ term src, term key, term value, uint32_t live);
    term (*put_map_exact_one_gc)(CTXP_ JSP_ term src, term key, term value, uint32_t live);
    // Only called by code of the targets with JIT_IMPORT_SLOTS
    uintptr_t (*call_import)(CTXP_ JSP_ MODP_ JIT_SLOT_FIELD_PARAM_ const uint8_t *tail_site, term nif_result);
};

extern const ModuleNativeInterface module_native_interface;

enum TrapAndLoadResult
{
    TRAP_AND_LOAD_OK,
    TRAP_AND_LOAD_CODE_SERVER_NOT_FOUND
};

// n_words parameter values for call_ext
// n_words >= 0 means CALL_EXT_LAST (deallocate n_words from stack)
#define CALL_EXT_NO_DEALLOC -1
#define CALL_EXT_NO_DEALLOC_MFA -2

// Combined with the enum MemoryAllocMode argument of memory_ensure_free_with_roots:
// trim the extended registers first, as trim_live_regs does, with live being the
// number of roots.
#define JIT_MEMORY_TRIM_LIVE_REGS 4

// Instead of a mask of live x registers: native code does not know them
#define JIT_LIVE_UNKNOWN 0x10000

// What put_map_exact_one_gc returns instead of a map. A map is a boxed term
// and has bit 0 clear, both of these have it set, so generated code finds out
// about either with one bit test. term_invalid_term() would not do: bit 0 of 0
// is clear as well.
#define JIT_PUT_MAP_EXACT_ERROR ((term) 1)
#define JIT_PUT_MAP_EXACT_KEY_NOT_FOUND ((term) 3)

#define JIT_FORMAT_VERSION 22

#define JIT_VARIANT_PIC 1
#define JIT_VARIANT_FLOAT32 2
#define JIT_VARIANT_THUMB2 4
// Native code carries a relocation table applied by the loader: primitive calls
// become a direct branch instead of an indirect load through the native-interface
// table. Distinct instruction bytes + a relocation table, so it is its own
// variant: a runtime built without it never matches (and never loads) such code.
#define JIT_VARIANT_RELOC 8
// Generated code dispatches *_direct primitive results with the sentinel-
// continuation contract: the callee entry travels via jit_state->continuation
// and the primitive returns the bare sentinel 1 (see JIT_DIRECT_TAGGED).
// Intrinsic to backends whose jumptable entries are not 4-aligned (x86_64);
// code and runtime must agree, so it is its own variant bit.
#define JIT_VARIANT_DIRECT_CALL 16
// The first x registers are in CPU registers while native code runs: see the comment
// of x in struct Context. Intrinsic to backends that do it (aarch64); code that does
// not load them would read what they do not have, and the other way round.
#define JIT_VARIANT_X_REGS_IN_CPU 32
// Debugging aid for the previous one, see AVM_JIT_POISON_X_REGS in CMakeLists.txt.
#define JIT_VARIANT_POISON_X_REGS 64

// The variant of the native code that this VM runs, whether it was precompiled or not
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
#ifdef AVM_JIT_POISON_X_REGS
#define JIT_VARIANT_X_REGS (JIT_VARIANT_X_REGS_IN_CPU | JIT_VARIANT_POISON_X_REGS)
#else
#define JIT_VARIANT_X_REGS JIT_VARIANT_X_REGS_IN_CPU
#endif
#else
#ifdef AVM_JIT_POISON_X_REGS
#error "AVM_JIT_POISON_X_REGS is for aarch64"
#endif
#define JIT_VARIANT_X_REGS 0
#endif

#ifdef JIT_JUMPTABLE_IS_DATA
/**
 * @brief Get per-thread function pointer for a WASM JIT label.
 *
 * In Emscripten pthreads mode, each thread has its own wasmTable. This function
 * lazily compiles the WASM module for the calling thread and returns a function
 * pointer valid in that thread's table.
 */
ModuleNativeEntryPoint jit_wasm_get_entry_point(const void *native_code, int label);

/**
 * @brief Get the lines/cont_label_map metadata from a WASM JIT module.
 */
const uint8_t *jit_wasm_get_lines_metadata(const void *native_code);
#endif

/**
 * @brief Return the entry point from a given jit stream
 *
 * @details Platform implementing JIT must provide this function which
 * is called by code_server:set_native_code/4
 * @param ctx the current context (code_server)
 * @param jit_stream the jit stream term
 * @returns the pointer to the first function
 */
ModuleNativeEntryPoint jit_stream_entry_point(Context *ctx, term jit_stream);

/**
 * @brief Trap a process and load module, process shall be resumed at given label.
 *
 * @param ctx the process to trap
 * @param mod the module to load
 * @param label the label to resume the process to
 */
enum TrapAndLoadResult jit_trap_and_load(Context *ctx, Module *mod, uint32_t label);

#ifndef AVM_NO_JIT_DWARF
/**
 * @brief Register JIT-compiled code with debug info with GDB/LLDB
 *
 * @details This function registers native code and associated DWARF debug
 * information with the debugger using the GDB JIT interface. This allows
 * debuggers to show function names and source line information for JIT code.
 *
 * @param mod The module containing the JIT code
 * @param native_code Pointer to the native machine code
 * @param native_size Size of the native code in bytes
 * @param entry_point The actual mapped entry point address
 */
void jit_debug_register_code(Module *mod, const void *native_code, size_t native_size, ModuleNativeEntryPoint entry_point);

/**
 * @brief Unregister JIT-compiled code from debugger
 *
 * @details This function unregisters previously registered JIT code from
 * the debugger. Should be called when a module is unloaded.
 *
 * @param ctx The context
 * @param mod The module being unloaded
 */
void jit_debug_unregister_code(Context *ctx, Module *mod);

#endif

#ifdef __cplusplus
}
#endif

#endif
