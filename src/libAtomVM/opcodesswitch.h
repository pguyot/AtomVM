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

#include "module.h"

#include <assert.h>
#include <string.h>

//#define ENABLE_STACK_TRACE

#include "bif.h"
#include "bitstring.h"
#include "debug.h"
#include "defaultatoms.h"
#include "dist_nifs.h"
#include "exportedfunction.h"
#include "intn.h"
#include "jit.h"
#include "mailbox.h"
#include "msacc.h"
#include "native_call.h"
#include "nifs.h"
#include "scheduler.h"
#include "stacktrace.h"
#include "termmap_champ.h"
#include "utils.h"

//#define ENABLE_TRACE
#include "trace.h"

// These constants can be used to reduce the size of the VM for a specific
// range of compiler versions
#ifndef MINIMUM_OTP_COMPILER_VERSION
#define MINIMUM_OTP_COMPILER_VERSION 27
#endif
#ifndef MAXIMUM_OTP_COMPILER_VERSION
#define MAXIMUM_OTP_COMPILER_VERSION 30
#endif

// Support for BEAM files compiled with specific compiler options.
// These are enabled by default and can be set to 0 to reduce VM size
// when the corresponding compiler option is known not to be used.
#ifndef SUPPORT_COMPILER_OPT_NO_BS_MATCH
#define SUPPORT_COMPILER_OPT_NO_BS_MATCH 1
#endif

#ifndef SUPPORT_COMPILER_OPT_NO_SSA_OPT_BS_ENSURE
#define SUPPORT_COMPILER_OPT_NO_SSA_OPT_BS_ENSURE 1
#endif

#ifndef SUPPORT_COMPILER_OPT_NO_BS_CREATE_BIN
#define SUPPORT_COMPILER_OPT_NO_BS_CREATE_BIN 1
#endif

// About X macro: https://en.wikipedia.org/wiki/X_macro
#define X_OPCODE(op_name, num, lower_name, signature) \
    op_name = num,

#define X_OPCODE_HANDLER(op_name, num, lower_name, signature) \
    op_name = num,

#define X_OPCODE_REMOVED(op_name, num, lower_name) \
    op_name = num,

#define X_OPCODE_SKIP(...)

enum beam_opcodes {
#include "opcodes.def"
};

#undef X_OPCODE
#undef X_OPCODE_HANDLER
#undef X_OPCODE_REMOVED
#undef X_OPCODE_SKIP

#ifdef __cplusplus
extern "C" {
#endif


#if AVM_NO_JIT
#define SET_ERROR(error_type_atom)                \
    context_set_exception_class(ctx, ERROR_ATOM); \
    ctx->exception_reason = error_type_atom;      \
    ctx->exception_stacktrace = stacktrace_create_raw(ctx, mod, pc - code);
#elif AVM_NO_EMU
#define SET_ERROR(error_type_atom)                \
    context_set_exception_class(ctx, ERROR_ATOM); \
    ctx->exception_reason = error_type_atom;      \
    ctx->exception_stacktrace = stacktrace_create_raw(ctx, mod, (uintptr_t) native_pc - (uintptr_t) mod->native_code);
#else
#define SET_ERROR(error_type_atom)                                              \
    context_set_exception_class(ctx, ERROR_ATOM);                               \
    ctx->exception_reason = error_type_atom;                                    \
    if (mod->native_code) {                                                     \
        ctx->exception_stacktrace = stacktrace_create_raw(ctx, mod,             \
            (uintptr_t) native_pc - (uintptr_t) mod->native_code);              \
    } else {                                                                    \
        ctx->exception_stacktrace = stacktrace_create_raw(ctx, mod, pc - code); \
    }
#endif

#if AVM_NO_JIT
#define SET_ERROR_MFA(error_type_atom, m, f, a)                 \
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM); \
    ctx->exception_reason = error_type_atom;                    \
    ctx->exception_stacktrace = stacktrace_create_raw_mfa(ctx, mod, pc - code, m, f, a);
#elif AVM_NO_EMU
#define SET_ERROR_MFA(error_type_atom, m, f, a)                 \
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM); \
    ctx->exception_reason = error_type_atom;                    \
    ctx->exception_stacktrace = stacktrace_create_raw_mfa(ctx, mod, (uintptr_t) native_pc - (uintptr_t) mod->native_code, m, f, a);
#else
#define SET_ERROR_MFA(error_type_atom, m, f, a)                                              \
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);                              \
    ctx->exception_reason = error_type_atom;                                                 \
    if (mod->native_code) {                                                                  \
        ctx->exception_stacktrace = stacktrace_create_raw_mfa(ctx, mod,                      \
            (uintptr_t) native_pc - (uintptr_t) mod->native_code, m, f, a);                  \
    } else {                                                                                 \
        ctx->exception_stacktrace = stacktrace_create_raw_mfa(ctx, mod, pc - code, m, f, a); \
    }
#endif

// Override nifs.h RAISE_ERROR macro
#ifdef RAISE_ERROR
#undef RAISE_ERROR
#endif
#define RAISE_ERROR(error_type_atom) \
    SET_ERROR(error_type_atom)       \
    goto handle_error;

#define RAISE_ERROR_MFA(error_type_atom, m, f, a) \
    SET_ERROR_MFA(error_type_atom, m, f, a)       \
    goto handle_error;

#define VM_ABORT() \
    goto do_abort;




// If GC can be performed between decoding of register and accessing it, or if
// extended registers can be trimmed (see TRIM_LIVE_REGS), GC_SAFE variant must
// be used
typedef term * dreg_t;
typedef struct
{
    term *base;
    int index;
} dreg_gc_safe_t;

#define X_REG_FLAG 1

static inline term *with_x_reg_flag(term *xptr)
{
    return (term *) (((uintptr_t) xptr) | X_REG_FLAG);
}

static inline bool has_x_reg_flag(term *xptr)
{
    return ((uintptr_t) xptr) & X_REG_FLAG;
}

static inline term *to_x_reg_ptr(term *xptr)
{
    return (term *) (((uintptr_t) xptr) & ~((uintptr_t) X_REG_FLAG));
}

#ifndef AVM_NO_EMU

static dreg_t extended_register_ptr(Context *ctx, unsigned int index)
{
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        if (ext_reg->index == index) {
            return &ext_reg->value;
        }
    }
    struct ExtendedRegister *new_ext_reg = malloc(sizeof(struct ExtendedRegister));
    new_ext_reg->index = index;
    new_ext_reg->value = term_nil();
    list_append(&ctx->extended_x_regs, &new_ext_reg->head);

    return &new_ext_reg->value;
}

static inline dreg_t dreg_gc_safe_ptr(Context *ctx, dreg_gc_safe_t dreg_gc_safe)
{
    if (!has_x_reg_flag(dreg_gc_safe.base)) {
        return ctx->e + dreg_gc_safe.index;
    }
    term *x_reg = to_x_reg_ptr(dreg_gc_safe.base);
    if (LIKELY(x_reg != NULL)) {
        return x_reg;
    }
    return extended_register_ptr(ctx, dreg_gc_safe.index);
}

// Merge the fragments of the heap in a call where the process runs out of
// reductions. A loop may have no other occasion to do so, but it cannot run for
// ever without a call, or a receive. See jit_schedule_next_cp for native code,
// that has the same rule: see memory_merge_fragments. Unlike the merges where a
// function returns, this happens once in a time slice at most, and can be a full
// sweep.
static NOINLINE bool merge_fragments_in_call(Context *ctx, uint32_t live)
{
    // Extended registers always are roots
    if (UNLIKELY(live > MAX_REG)) {
        live = MAX_REG;
    }
    return memory_merge_fragments(ctx, live) == MEMORY_GC_OK;
}

#define MERGE_FRAGMENTS_IN_CALL(live)                                                              \
    if (UNLIKELY(ctx->heap.root->next) && UNLIKELY(!merge_fragments_in_call(ctx, live))) {         \
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                           \
    }

#endif

static void destroy_extended_registers(Context *ctx, unsigned int live)
{
    struct ListHead *item;
    struct ListHead *tmp;
    MUTABLE_LIST_FOR_EACH (item, tmp, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        if (ext_reg->index >= live) {
            list_remove(item);
            free(ext_reg);
        }
    }
}

#define READ_ANY_XREG(out_term, reg_index)                                                         \
    {                                                                                              \
        if (LIKELY(reg_index < MAX_REG)) {                                                         \
            out_term = x_regs[reg_index];                                                          \
        } else {                                                                                   \
            dreg_t reg = extended_register_ptr(ctx, reg_index);                                    \
            out_term = *reg;                                                                       \
        }                                                                                          \
    }

#define TRIM_LIVE_REGS(live_regs_no)                                                               \
    if (UNLIKELY(!list_is_empty(&ctx->extended_x_regs))) {                                         \
        destroy_extended_registers(ctx, live_regs_no);                                             \
    }                                                                                              \
    if (UNLIKELY(live_regs_no > MAX_REG)) {                                                        \
        live_regs_no = MAX_REG;                                                                    \
    }

#define DEST_REGISTER(reg) dreg_t reg
#define GC_SAFE_DEST_REGISTER(reg) dreg_gc_safe_t reg

// TODO: fix register type heuristics, there is a chance that 'y' might be an "extended" x reg
#define T_DEST_REG(dreg) \
    ((dreg) >= x_regs && (dreg) < x_regs + MAX_REG) ? 'x' : 'y', \
    (int) (((dreg) >= x_regs && (dreg) < x_regs + MAX_REG) ? ((dreg) - x_regs) : ((dreg) - ctx->e))

// TODO: fix register type heuristics, there is a chance that 'y' might be an "extended" x reg
#define T_DEST_REG_GC_SAFE(dreg_gc_safe) \
    (has_x_reg_flag((dreg).base) ? 'x' : 'y'), ((dreg).index)

#define DECODE_COMPACT_TERM(dest_term, decode_pc)                                                                       \
{                                                                                                                       \
    uint8_t first_byte = *(decode_pc)++;                                                                                \
    switch (first_byte & 0xF) {                                                                                         \
        case COMPACT_LARGE_LITERAL:                                                                                     \
        case COMPACT_LITERAL:                                                                                           \
            switch (((first_byte) >> 3) & 0x3) {                                                                        \
                case 0:                                                                                                 \
                case 2:                                                                                                 \
                    dest_term = term_from_int4(first_byte >> 4);                                                        \
                    break;                                                                                              \
                                                                                                                        \
                case 1:                                                                                                 \
                    dest_term = term_from_int(((first_byte & 0xE0) << 3) | *(decode_pc)++);                             \
                    break;                                                                                              \
                                                                                                                        \
                case 3: {                                                                                               \
                    uint8_t sz = (first_byte >> 5) + 2;                                                                 \
                    avm_int_t val = 0;                                                                                  \
                    for (uint8_t vi = 0; vi < sz; vi++) {                                                               \
                        val <<= 8;                                                                                      \
                        val |= *(decode_pc)++;                                                                          \
                    }                                                                                                   \
                    dest_term = term_from_int(val);                                                                     \
                    break;                                                                                              \
                }                                                                                                       \
                default: UNREACHABLE(); /* help gcc 8.4 */                                                              \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_INTEGER:                                                                                           \
            dest_term = term_from_int4(first_byte >> 4);                                                                \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_ATOM:                                                                                              \
            if (first_byte == COMPACT_ATOM) {                                                                           \
                dest_term = term_nil();                                                                                 \
            } else {                                                                                                    \
                dest_term = module_get_atom_term_by_id(mod, first_byte >> 4);                                           \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_XREG:                                                                                              \
            dest_term = x_regs[first_byte >> 4];                                                                        \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_YREG:                                                                                              \
            dest_term = ctx->e[first_byte >> 4];                                                                        \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_EXTENDED:                                                                                          \
            switch (first_byte) {                                                                                       \
                case COMPACT_EXTENDED_LITERAL: {                                                                        \
                    uint8_t first_extended_byte = *(decode_pc)++;                                                       \
                    switch (((first_extended_byte) >> 3) & 0x3) {                                                       \
                        case 0:                                                                                         \
                        case 2:                                                                                         \
                            dest_term = module_load_literal(mod, first_extended_byte >> 4, ctx);                        \
                            break;                                                                                      \
                        case 1: {                                                                                       \
                            uint8_t byte_1 = *(decode_pc)++;                                                            \
                            uint16_t index = (((uint16_t) first_extended_byte & 0xE0) << 3) | byte_1;                   \
                            dest_term = module_load_literal(mod, index, ctx);                                           \
                            break;                                                                                      \
                        }                                                                                               \
                        case 3: {                                                                                       \
                            uint8_t sz = (first_extended_byte >> 5) + 2;                                                \
                            avm_int_t val = 0;                                                                          \
                            for (uint8_t vi = 0; vi < sz; vi++) {                                                       \
                                val <<= 8;                                                                              \
                                val |= *(decode_pc)++;                                                                  \
                            }                                                                                           \
                            dest_term = module_load_literal(mod, val, ctx);                                             \
                            break;                                                                                      \
                        }                                                                                               \
                        default: UNREACHABLE(); /* help gcc 8.4 */                                                      \
                    }                                                                                                   \
                    if (UNLIKELY(term_is_invalid_term(dest_term))) {                                                    \
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                                \
                    }                                                                                                   \
                                                                                                                        \
                    break;                                                                                              \
                }                                                                                                       \
                case COMPACT_EXTENDED_TYPED_REGISTER: {                                                                 \
                    uint8_t reg_byte = *(decode_pc)++;                                                                  \
                    switch (reg_byte & 0x0F) {                                                                          \
                        case COMPACT_XREG:                                                                              \
                            dest_term = x_regs[reg_byte >> 4];                                                          \
                            break;                                                                                      \
                        case COMPACT_YREG:                                                                              \
                            dest_term = ctx->e[reg_byte >> 4];                                                          \
                            break;                                                                                      \
                        case COMPACT_LARGE_XREG:                                                                        \
                            if (LIKELY((reg_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                  \
                                unsigned int reg_index = (((reg_byte & 0xE0) << 3) | *(decode_pc)++);                   \
                                dreg_t ext_reg = extended_register_ptr(ctx, reg_index);                                 \
                                if (IS_NULL_PTR(ext_reg)) {                                                             \
                                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                    \
                                }                                                                                       \
                                dest_term = *ext_reg;                                                                   \
                            } else {                                                                                    \
                                VM_ABORT();                                                                             \
                            }                                                                                           \
                            break;                                                                                      \
                        case COMPACT_LARGE_YREG:                                                                        \
                            if (LIKELY((reg_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                  \
                                dest_term = ctx->e[((reg_byte & 0xE0) << 3) | *(decode_pc)++];                          \
                            } else {                                                                                    \
                                VM_ABORT();                                                                             \
                            }                                                                                           \
                            break;                                                                                      \
                        default:                                                                                        \
                            VM_ABORT();                                                                                 \
                    }                                                                                                   \
                    int type_index;                                                                                     \
                    DECODE_LITERAL(type_index, decode_pc)                                                               \
                    break;                                                                                              \
                }                                                                                                       \
                default:                                                                                                \
                    VM_ABORT();                                                                                         \
                    break;                                                                                              \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_LARGE_ATOM:                                                                                        \
            switch (first_byte & COMPACT_LARGE_IMM_MASK) {                                                              \
                case COMPACT_11BITS_VALUE:                                                                              \
                    dest_term = module_get_atom_term_by_id(mod, ((first_byte & 0xE0) << 3) | *(decode_pc)++);           \
                    break;                                                                                              \
                                                                                                                        \
                default:                                                                                                \
                    VM_ABORT();                                                                                         \
                    break;                                                                                              \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_LARGE_INTEGER:                                                                                     \
            switch (first_byte & COMPACT_LARGE_IMM_MASK) {                                                              \
                case COMPACT_11BITS_VALUE:                                                                              \
                    dest_term = term_from_int11(((first_byte & 0xE0) << 3) | *(decode_pc)++);                           \
                    break;                                                                                              \
                                                                                                                        \
                case COMPACT_NBITS_VALUE: {                                                                             \
                    size_t num_bytes = (first_byte >> 5) + 2;                                                           \
                    dest_term = large_integer_to_term(ctx, num_bytes, &decode_pc);                                      \
                    if (UNLIKELY(term_is_invalid_term(dest_term))) {                                                    \
                        HANDLE_ERROR();                                                                                 \
                    }                                                                                                   \
                    break;                                                                                              \
                }                                                                                                       \
                default:                                                                                                \
                    VM_ABORT();                                                                                         \
                    break;                                                                                              \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_LARGE_XREG:                                                                                        \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                                \
                unsigned int reg_index = (((first_byte & 0xE0) << 3) | *(decode_pc)++);                                 \
                dreg_t ext_reg = extended_register_ptr(ctx, reg_index);                                                 \
                if (IS_NULL_PTR(ext_reg)) {                                                                             \
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                                    \
                }                                                                                                       \
                dest_term = *ext_reg;                                                                                   \
            } else {                                                                                                    \
                VM_ABORT();                                                                                             \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        case COMPACT_LARGE_YREG:                                                                                        \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                                \
                dest_term = ctx->e[((first_byte & 0xE0) << 3) | *(decode_pc)++];                                        \
            } else {                                                                                                    \
                VM_ABORT();                                                                                             \
            }                                                                                                           \
            break;                                                                                                      \
                                                                                                                        \
        default:                                                                                                        \
            VM_ABORT();                                                                                                 \
    }                                                                                                                   \
}

#define READ_DEST_REGISTER(dreg) *(dreg)

#define READ_DEST_REGISTER_GC_SAFE(dreg_gc_safe) *dreg_gc_safe_ptr(ctx, dreg_gc_safe)

#define WRITE_REGISTER(dreg, value)                                                     \
{                                                                                       \
    *dreg = value;                                                                      \
}

#define WRITE_REGISTER_GC_SAFE(dreg_gc_safe, value)                                     \
{                                                                                       \
    dreg_t dreg_ptr = dreg_gc_safe_ptr(ctx, dreg_gc_safe);                              \
    if (IS_NULL_PTR(dreg_ptr)) {                                                        \
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                \
    }                                                                                   \
    *dreg_ptr = value;                                                                  \
}

#define DECODE_EXTENDED_LIST_TAG(decode_pc)                                             \
{                                                                                       \
    decode_pc++;                                                                        \
}

#define DECODE_NIL(decode_pc)                                                           \
{                                                                                       \
    decode_pc++;                                                                        \
}

#define DECODE_DEST_REGISTER(dreg, decode_pc)                                                                   \
{                                                                                                               \
    uint8_t first_byte = *(decode_pc)++;                                                                        \
    uint8_t reg_type = first_byte & 0xF;                                                                        \
    uint8_t reg_index = (first_byte >> 4);                                                                      \
    switch (reg_type) {                                                                                         \
        case COMPACT_XREG:                                                                                      \
            (dreg) = x_regs + reg_index;                                                                        \
            break;                                                                                              \
        case COMPACT_YREG:                                                                                      \
            (dreg) = ctx->e + reg_index;                                                                        \
            break;                                                                                              \
        case COMPACT_LARGE_XREG:                                                                                \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                        \
                unsigned int reg_index = (((first_byte & 0xE0) << 3) | *(decode_pc)++);                         \
                dreg_t ext_reg = extended_register_ptr(ctx, reg_index);                                         \
                if (IS_NULL_PTR(ext_reg)) {                                                                     \
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);                                                            \
                }                                                                                               \
                dreg = ext_reg;                                                                                 \
            } else {                                                                                            \
                VM_ABORT();                                                                                     \
            }                                                                                                   \
            break;                                                                                              \
        case COMPACT_LARGE_YREG:                                                                                \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                        \
                (dreg) = ctx->e + (((first_byte & 0xE0) << 3) | *(decode_pc)++);                                \
            } else {                                                                                            \
                VM_ABORT();                                                                                     \
            }                                                                                                   \
            break;                                                                                              \
        default:                                                                                                \
            VM_ABORT();                                                                                         \
    }                                                                                                           \
}

// NOTE: (dreg_gc_safe).index is initialized for x registers even if not used to avoid compiler
// warnings about unitialized variables (-maybe-uninitialized)
// An extended x register has no address until it is accessed: if it is not live yet, it is freed
// by TRIM_LIVE_REGS.
#define DECODE_DEST_REGISTER_GC_SAFE(dreg_gc_safe, decode_pc)                                                   \
{                                                                                                               \
    uint8_t first_byte = *(decode_pc)++;                                                                        \
    uint8_t reg_type = first_byte & 0xF;                                                                        \
    uint8_t reg_index = (first_byte >> 4);                                                                      \
    switch (reg_type) {                                                                                         \
        case COMPACT_XREG:                                                                                      \
            (dreg_gc_safe).base = with_x_reg_flag(&x_regs[reg_index]);                                          \
            (dreg_gc_safe).index = reg_index;                                                                   \
            break;                                                                                              \
        case COMPACT_YREG:                                                                                      \
            (dreg_gc_safe).base = ctx->e;                                                                       \
            (dreg_gc_safe).index = reg_index;                                                                   \
            break;                                                                                              \
        case COMPACT_LARGE_XREG:                                                                                \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                        \
                (dreg_gc_safe).base = with_x_reg_flag(NULL);                                                    \
                (dreg_gc_safe).index = (((first_byte & 0xE0) << 3) | *(decode_pc)++);                           \
            } else {                                                                                            \
                VM_ABORT();                                                                                     \
            }                                                                                                   \
            break;                                                                                              \
        case COMPACT_LARGE_YREG:                                                                                \
            if (LIKELY((first_byte & COMPACT_LARGE_IMM_MASK) == COMPACT_11BITS_VALUE)) {                        \
                (dreg_gc_safe).base = ctx->e;                                                                   \
                (dreg_gc_safe).index = (((first_byte & 0xE0) << 3) | *(decode_pc)++);                           \
            } else {                                                                                            \
                VM_ABORT();                                                                                     \
            }                                                                                                   \
            break;                                                                                              \
        default:                                                                                                \
            VM_ABORT();                                                                                         \
    }                                                                                                           \
}

// MAX_REG is enforced at decode time
#if MAX_REG <= 16
#define DECODE_FP_REGISTER(freg, decode_pc)                                                         \
{                                                                                                   \
    (decode_pc)++;                                                                                  \
    uint8_t first_byte = *(decode_pc)++;                                                            \
    freg = first_byte >> 4;                                                                         \
}
#else
#define DECODE_FP_REGISTER(freg, decode_pc)                                                         \
{                                                                                                   \
    (decode_pc)++;                                                                                  \
    DECODE_LITERAL(freg, decode_pc);                                                                \
}
#endif

#define DECODE_VALUE(val, decode_pc)                                                                \
{                                                                                                   \
    uint8_t first_byte = *(decode_pc)++;                                                            \
    switch (((first_byte) >> 3) & 0x3) {                                                            \
        case 0:                                                                                     \
        case 2:                                                                                     \
            val = first_byte >> 4;                                                                  \
            break;                                                                                  \
                                                                                                    \
        case 1:                                                                                     \
            val = ((first_byte & 0xE0) << 3) | *(decode_pc)++;                                      \
            break;                                                                                  \
                                                                                                    \
        case 3: {                                                                                   \
            uint8_t sz = (first_byte >> 5) + 2;                                                     \
            val = 0;                                                                                \
            for (uint8_t vi = 0; vi < sz; vi++) {                                                   \
                val <<= 8;                                                                          \
                val |= *(decode_pc)++;                                                              \
            }                                                                                       \
            break;                                                                                  \
        }                                                                                           \
        default: UNREACHABLE(); /* help gcc 8.4 */                                                  \
    }                                                                                               \
}

#define DECODE_ATOM(atom, decode_pc)                                                                \
{                                                                                                   \
    uint32_t atom_ix;                                                                               \
    DECODE_VALUE(atom_ix, decode_pc);                                                               \
    atom = module_get_atom_term_by_id(mod, atom_ix);                                                \
}

#define DECODE_LABEL(label, decode_pc) \
    DECODE_VALUE(label, decode_pc)

#define DECODE_ATOM_OR_LABEL(atom, label, decode_pc)                                                \
{                                                                                                   \
    if ((*(decode_pc) & 0x7) != COMPACT_ATOM) {                                                     \
        atom = term_invalid_term();                                                                 \
        DECODE_VALUE(label, decode_pc);                                                             \
    } else {                                                                                        \
        uint32_t atom_ix;                                                                           \
        DECODE_VALUE(atom_ix, decode_pc);                                                           \
        atom = module_get_atom_term_by_id(mod, atom_ix);                                            \
    }                                                                                               \
}

#define DECODE_LITERAL(val, decode_pc) \
    DECODE_VALUE(val, decode_pc)

#define DECODE_INTEGER(integer, decode_pc) \
    DECODE_VALUE(integer, decode_pc)

// MAX_REG is enforced at decode time
#if MAX_REG <= 16
#define DECODE_XREG(reg, decode_pc)                                                                 \
{                                                                                                   \
    uint8_t first_byte = *(decode_pc)++;                                                            \
    reg = first_byte >> 4;                                                                          \
}
#else
#define DECODE_XREG(reg, decode_pc)                                                                 \
    DECODE_VALUE(reg, decode_pc)
#endif

#define DECODE_YREG(reg, decode_pc) \
    DECODE_VALUE(reg, decode_pc)

#define DECODE_ALLOCATOR_LIST(need, decode_pc)                                          \
    if (IS_EXTENDED_ALLOCATOR(decode_pc)) {                                             \
        need = 0;                                                                       \
        (decode_pc)++; /* skip list tag */                                              \
        uint32_t list_size;                                                             \
        DECODE_LITERAL(list_size, decode_pc);                                           \
        uint32_t allocator_tag;                                                         \
        uint32_t allocator_size;                                                        \
        for (uint32_t j = 0; j < list_size; j++) {                                      \
            DECODE_LITERAL(allocator_tag, decode_pc);                                   \
            DECODE_LITERAL(allocator_size, decode_pc);                                  \
            if (allocator_tag == COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FLOATS) {          \
                allocator_size *= FLOAT_SIZE;                                           \
            } else if (allocator_tag == COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_FUNS) {     \
                allocator_size *= BOXED_FUN_SIZE;                                       \
            } else if (allocator_tag == COMPACT_EXTENDED_ALLOCATOR_LIST_TAG_RECORDS) {  \
                /* fields are counted as words: add header and def */                  \
                allocator_size *= 2;                                                    \
            }                                                                           \
            need += allocator_size;                                                     \
        }                                                                               \
    } else {                                                                            \
        DECODE_LITERAL(need, decode_pc);                                                \
    }


#define IS_EXTENDED_ALLOCATOR(decode_pc) \
    (*decode_pc) == COMPACT_EXTENDED_ALLOCATION_LIST

#define IS_EXTENDED_FP_REGISTER(decode_pc) \
    (*decode_pc) == COMPACT_EXTENDED_FP_REGISTER

#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)
// Cross-module transfer: pin the target module to emulated execution before
// creating any emulator state for it. If native code was published first the
// module is pinned native and must be entered through its native entry point
// instead (mode-interpreted continuation pointers forbid mixing engines
// within one module, see Module.execution_mode).
#define JUMP_TO_LABEL(module, label)                                    \
    if (module != mod) {                                                \
        prev_mod = mod;                                                 \
        mod = module;                                                   \
        code = mod->code->code;                                         \
        if (UNLIKELY(module_enter_emu(mod))) {                          \
            native_pc = module_get_native_entry_point(mod, label);      \
            continue;                                                   \
        }                                                               \
    }                                                                   \
    JUMP_TO_ADDRESS(mod->labels[label])
#else
#define JUMP_TO_LABEL(module, label)    \
    if (module != mod) {                \
        prev_mod = mod;                 \
        mod = module;                   \
        code = mod->code->code;         \
    }                                   \
    JUMP_TO_ADDRESS(mod->labels[label])
#endif

#ifndef TRACE_JUMP
    #define JUMP_TO_ADDRESS(address) \
        pc = (address); \
        goto loop
#else
    #define JUMP_TO_ADDRESS(address)        \
        pc = (address); \
        fprintf(stderr, "going to jump to %" PRIuPTR "\n", (uintptr_t) (pc - code)); \
        goto loop
#endif

// Helper to resolve saved_function_ptr to a per-thread function pointer.
// For WASM, saved_function_ptr stores (label + 1) encoding (thread-independent).
// For other JIT archs, it stores the actual function pointer.
#ifndef AVM_NO_JIT
#ifdef JIT_JUMPTABLE_IS_DATA
#define DO_RESOLVE_SAVED_FUNC_PTR()                             \
    {                                                           \
        int _label = (int) ctx->saved_function_ptr - 1;         \
        native_pc = module_get_native_entry_point(mod, _label); \
    }
#else
#define DO_RESOLVE_SAVED_FUNC_PTR()                             \
    native_pc = ctx->saved_function_ptr
#endif
#endif

// atomvm:profile_stop/0 hotness sampling (see msacc.h): a no-op call when
// not built with AVM_ENABLE_MSACC, so every SCHEDULE_* site below can call
// it unconditionally instead of repeating an #ifdef at each one. Must run
// while ctx->saved_module/saved_ip (or saved_function_ptr) still describe
// the position this process is yielding from -- i.e. right after the
// SCHEDULE_* macro updates them and before the process actually stops
// running (scheduler_next/scheduler_wait).
#ifdef AVM_ENABLE_MSACC
#define MSACC_SAMPLE_AND_TRANSITION() msacc_sample_and_transition(ctx->global, msacc_info, ctx)
#else
#define MSACC_SAMPLE_AND_TRANSITION() ((void) 0)
#endif

#if AVM_NO_JIT

#define SCHEDULE_NEXT(restore_mod, restore_to) \
    {                                                                                             \
        ctx->saved_ip = restore_to;                                                               \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_next(ctx->global, ctx);                                                   \
        goto schedule_in;                                                                         \
    }

#define SCHEDULE_WAIT_ANY(restore_mod) \
    {                                                                                             \
        ctx->saved_ip = pc;                                                                       \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }

#define SCHEDULE_WAIT(restore_mod, restore_to) \
    {                                                                                             \
        ctx->saved_ip = restore_to;                                                               \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }

#elif AVM_NO_EMU

#ifdef JIT_JUMPTABLE_IS_DATA
// WASM: saved_function_ptr already has (label + 1) encoding, don't overwrite
#define SCHEDULE_WAIT_ANY(restore_mod) \
    {                                                                                             \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }
#else
#define SCHEDULE_WAIT_ANY(restore_mod) \
    {                                                                                             \
        ctx->saved_function_ptr = native_pc;                                                      \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }
#endif

#else

#define SCHEDULE_NEXT(restore_mod, restore_to) \
    {                                                                                             \
        assert(restore_mod->native_code == NULL);                                                 \
        ctx->saved_ip = restore_to;                                                               \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_next(ctx->global, ctx);                                                   \
        goto schedule_in;                                                                         \
    }

#define SCHEDULE_WAIT_ANY(restore_mod) \
    {                                                                                             \
        if (restore_mod->native_code == NULL) {                                                   \
            ctx->saved_ip = pc;                                                                   \
        }                                                                                         \
        /* For JIT: saved_function_ptr already has correct encoding */                            \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }

#define SCHEDULE_WAIT(restore_mod, restore_to) \
    {                                                                                             \
        assert(restore_mod->native_code == NULL);                                                 \
        ctx->saved_ip = restore_to;                                                               \
        ctx->saved_module = restore_mod;                                                          \
        MSACC_SAMPLE_AND_TRANSITION();                                                            \
        ctx = scheduler_wait(ctx);                                                                \
        goto schedule_in;                                                                         \
    }

#endif


#if AVM_NO_JIT
    #define RESUME()                                            \
    {                                                           \
        pc = (ctx->saved_ip);                                   \
    }
#elif AVM_NO_EMU
    #define RESUME()                                            \
    {                                                           \
        DO_RESOLVE_SAVED_FUNC_PTR();                            \
    }
#else
    #define RESUME()                                            \
    if (mod->native_code == NULL) {                             \
        pc = (ctx->saved_ip);                                   \
        native_pc = NULL;                                       \
    } else {                                                    \
        DO_RESOLVE_SAVED_FUNC_PTR();                            \
    }
#endif

// We use goto label as values, a GCC extension supported by clang.

// x_regs_live tells whether x registers may be live where signals are processed.
#define PROCESS_SIGNAL_MESSAGES(x_regs_live) \
    {                                                                                           \
        context_signals_begin(ctx);                                                             \
        MailboxMessage *signal_message = mailbox_process_outer_list(ctx);                       \
        /* Creating a stacktrace may collect garbage: errors are set afterwards */              \
        term signal_error = term_invalid_term();                                                \
        bool reprocess_outer = false;                                                           \
        while (signal_message) {                                                                \
            MailboxMessage *next = signal_message->next;                                       \
            bool dispose_signal = true;                                                        \
            switch (signal_message->type) {                                                     \
                case KillSignal: {                                                              \
                    struct TermSignal *kill_signal                                              \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    context_process_kill_signal(ctx, kill_signal);                              \
                    break;                                                                      \
                }                                                                               \
                case GCSignal: {                                                                \
                    if (UNLIKELY(!context_process_gc_signal(ctx, x_regs_live))) {               \
                        signal_error = OUT_OF_MEMORY_ATOM;                                      \
                    }                                                                           \
                    break;                                                                      \
                }                                                                               \
                case ProcessInfoRequestSignal: {                                                \
                    struct ProcessInfoRequestSignal *request_signal                             \
                        = CONTAINER_OF(signal_message, struct ProcessInfoRequestSignal, base);  \
                    context_process_process_info_request_signal(ctx, request_signal, false);    \
                    break;                                                                      \
                }                                                                               \
                case TrapAnswerSignal: {                                                        \
                    struct TermSignal *trap_answer                                              \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    context_process_signal_trap_answer(ctx, trap_answer);                       \
                    break;                                                                      \
                }                                                                               \
                case TrapExceptionSignal: {                                                     \
                    struct ImmediateSignal *trap_exception                                      \
                        = CONTAINER_OF(signal_message, struct ImmediateSignal, base);           \
                    context_update_flags(ctx, ~Trap, NoFlags);                                  \
                    signal_error = trap_exception->immediate;                                   \
                    break;                                                                      \
                }                                                                               \
                case FlushMonitorSignal:                                                        \
                case FlushInfoMonitorSignal: {                                                  \
                    struct RefSignal *flush_signal                                              \
                        = CONTAINER_OF(signal_message, struct RefSignal, base);                 \
                    bool info = signal_message->type == FlushInfoMonitorSignal;                 \
                    context_process_flush_monitor_signal(ctx, flush_signal->ref_ticks, info);   \
                    break;                                                                      \
                }                                                                               \
                case SetGroupLeaderSignal: {                                                    \
                    struct TermSignal *group_leader                                             \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    context_process_signal_set_group_leader(ctx, group_leader);                 \
                    break;                                                                      \
                }                                                                               \
                case UnlinkIDSignal: {                                                          \
                    struct ImmediateRefSignal *immediate_ref_signal                             \
                        = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);        \
                    context_ack_unlink(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks, false); \
                    break;                                                                      \
                }                                                                               \
                case UnlinkIDAckSignal: {                                                       \
                    struct ImmediateRefSignal *immediate_ref_signal                             \
                        = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);        \
                    context_unlink_ack(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks); \
                    break;                                                                      \
                }                                                                               \
                case UnlinkRemoteIDSignal: {                                                    \
                    struct TermSignal *term_signal                                              \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0)); \
                    term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);      \
                    context_ack_unlink(ctx, remote_pid, unlink_id, false);                      \
                    break;                                                                      \
                }                                                                               \
                case UnlinkRemoteIDAckSignal: {                                                 \
                    struct TermSignal *term_signal                                              \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(term_signal->signal_term, 0)); \
                    term remote_pid = term_get_tuple_element(term_signal->signal_term, 1);      \
                    context_unlink_ack(ctx, remote_pid, unlink_id);                             \
                    break;                                                                      \
                }                                                                               \
                case LinkExitSignal: {                                                          \
                    struct TermSignal *link_exit_signal                                         \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    if (context_process_link_exit_signal(ctx, link_exit_signal)) {              \
                        reprocess_outer = true;                                                 \
                    }                                                                           \
                    break;                                                                      \
                }                                                                               \
                case MonitorSignal: {                                                           \
                    struct Monitor *monitor                                                     \
                        = CONTAINER_OF(signal_message, struct Monitor, monitor_signal);          \
                    context_add_monitor(ctx, monitor);                                          \
                    dispose_signal = false;                                                     \
                    break;                                                                      \
                }                                                                               \
                case DemonitorSignal: {                                                         \
                    struct RefSignal *ref_signal                                                \
                        = CONTAINER_OF(signal_message, struct RefSignal, base);                 \
                    context_demonitor(ctx, ref_signal->ref_ticks);                              \
                    break;                                                                      \
                }                                                                               \
                case MonitorDownSignal: {                                                       \
                    struct TermSignal *monitor_down_signal                                      \
                        = CONTAINER_OF(signal_message, struct TermSignal, base);                \
                    context_process_monitor_down_signal(ctx, monitor_down_signal);              \
                    reprocess_outer = true;                                                     \
                    break;                                                                      \
                }                                                                               \
                case CodeServerResumeSignal: {                                                  \
                    struct ImmediateSignal *resume_signal                                       \
                        = CONTAINER_OF(signal_message, struct ImmediateSignal, base);           \
                    if (context_process_code_server_resume_signal(ctx, resume_signal->immediate)) { \
                        RESUME();                                                               \
                    }                                                                           \
                    break;                                                                      \
                }                                                                               \
                case AliasMessageSignal:                                                        \
                case NormalMessage: {                                                           \
                    UNREACHABLE();                                                              \
                }                                                                               \
            }                                                                                   \
            if (dispose_signal) {                                                               \
                /* Only some signals are attached to the heap */                                \
                const HeapFragment *previous = ctx->heap.root->next;                            \
                mailbox_message_dispose(signal_message, &ctx->heap);                            \
                context_fragment_maybe_attached(ctx, previous);                                 \
            }                                                                                   \
            signal_message = next;                                                              \
            if (UNLIKELY(reprocess_outer && signal_message == NULL)) {                          \
                reprocess_outer = false;                                                        \
                signal_message = mailbox_process_outer_list(ctx);                               \
            }                                                                                   \
        }                                                                                       \
        context_signals_end(ctx);                                                               \
        if (context_get_flags(ctx, Killed)) {                                                   \
            context_set_killed_x_regs(ctx);                                                     \
            goto terminate_context;                                                             \
        }                                                                                       \
        if (!(x_regs_live) && term_is_invalid_term(signal_error)                                \
            && UNLIKELY(!context_collect_if_requested(ctx))) {                                  \
            signal_error = OUT_OF_MEMORY_ATOM;                                                  \
        }                                                                                       \
        if (UNLIKELY(!term_is_invalid_term(signal_error))) {                                    \
            RAISE_ERROR(signal_error);                                                          \
        }                                                                                       \
        if (context_get_flags(ctx, Trap)) {                                                     \
            SCHEDULE_WAIT_ANY(mod);                                                             \
        }                                                                                       \
    }

#define RAISE_ERROR_FROM_HELPER(error_type_atom)           \
    do {                                                   \
        context_set_exception_class(ctx, ERROR_ATOM);      \
        ctx->exception_reason = (error_type_atom);         \
        return term_invalid_term();                        \
    } while (0)

#ifndef AVM_NO_EMU

#define PROCESS_MAYBE_TRAP_RETURN_VALUE(return_value)           \
    if (term_is_invalid_term(return_value)) {                   \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {          \
            HANDLE_ERROR();                                     \
        } else {                                                \
            SCHEDULE_WAIT(mod, pc);                             \
        }                                                       \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC(return_value, rest_pc) \
    if (term_is_invalid_term(return_value)) {                             \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                    \
            pc = rest_pc;                                                 \
            HANDLE_ERROR();                                               \
        } else {                                                          \
            SCHEDULE_WAIT(mod, pc);                                       \
        }                                                                 \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC_INDEX_ARITY(return_value, rest_pc, m, i, a)          \
    if (term_is_invalid_term(return_value)) {                                                           \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                                                  \
            term module_atom;                                                                           \
            term function_atom;                                                                         \
            module_get_imported_function_module_and_name_atoms((m), (i), &module_atom, &function_atom); \
            pc = rest_pc;                                                                               \
            HANDLE_ERROR_MFA(module_atom, function_atom, (a));                                          \
        } else {                                                                                        \
            SCHEDULE_WAIT(mod, pc);                                                                     \
        }                                                                                               \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value)      \
    if (term_is_invalid_term(return_value)) {                   \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {          \
            HANDLE_ERROR();                                     \
        } else {                                                \
            DO_RETURN();                                        \
            SCHEDULE_WAIT_AFTER_RETURN();                       \
        }                                                       \
    }

// Resolve the destination module of a return from ctx->cp, keeping the
// prev_mod/mod cache so an intra-module return needs no lookup. On 64-bit the
// module is identified by its packed index (historical layout); on 32-bit the
// cp carries the Module pointer directly (high word), so no index lookup at all.
// Emulated functions never return to a native cp: these are encoded before a
// function of another module is called.
#if TERM_BITS == 64
#define DO_RETURN_RESOLVE_MODULE()                                      \
    {                                                                   \
        assert(!cp_is_native(ctx->cp));                                 \
        int module_index = (int) ((ctx->cp & ~CP_ENCODED) >> 24);       \
        if (module_index == prev_mod->module_index) {                   \
            Module *t = mod;                                            \
            mod = prev_mod;                                             \
            prev_mod = t;                                               \
            code = mod->code->code;                                     \
        } else if (module_index != mod->module_index) {                 \
            prev_mod = mod;                                             \
            mod = globalcontext_get_module_by_index(glb, module_index); \
            code = mod->code->code;                                     \
        }                                                               \
    }
#else
#define DO_RETURN_RESOLVE_MODULE()                                      \
    {                                                                   \
        Module *cp_mod = (Module *) (uintptr_t) (ctx->cp >> 32);        \
        if (cp_mod == prev_mod) {                                       \
            Module *t = mod;                                            \
            mod = prev_mod;                                             \
            prev_mod = t;                                               \
            code = mod->code->code;                                     \
        } else if (cp_mod != mod) {                                     \
            prev_mod = mod;                                             \
            mod = cp_mod;                                               \
            code = mod->code->code;                                     \
        }                                                               \
    }
#endif

#if AVM_NO_JIT

#define DO_RETURN()                                                     \
    {                                                                   \
        DO_RETURN_RESOLVE_MODULE();                                     \
        pc = code + cp_to_offset(ctx->cp);                              \
    }

#else

#ifdef JIT_JUMPTABLE_IS_DATA
static inline ModuleNativeEntryPoint do_return_native(Module *mod, Context *ctx)
{
    int label = (int) cp_to_offset(ctx->cp) / JIT_JUMPTABLE_ENTRY_SIZE;
    return module_get_native_entry_point(mod, label);
}
#else
static inline ModuleNativeEntryPoint do_return_native(Module *mod, Context *ctx)
{
#ifdef AVM_CP_LOW_IS_NATIVE_PC
    // The low word is already the native return address.
    (void) mod;
    return (ModuleNativeEntryPoint) (uintptr_t) (uint32_t) ctx->cp;
#else
    return (ModuleNativeEntryPoint) ((const uint8_t *) mod->native_code)
        + cp_to_offset(ctx->cp);
#endif
}
#endif

#define DO_RETURN()                                                     \
    {                                                                   \
        DO_RETURN_RESOLVE_MODULE();                                     \
        if (mod->native_code) {                                         \
            native_pc = do_return_native(mod, ctx);                     \
        } else {                                                        \
            native_pc = NULL;                                           \
            pc = code + cp_to_offset(ctx->cp);                          \
        }                                                               \
    }

#endif

// Wait after DO_RETURN(), to resume where it returned to. An emulated function
// can return to a native one.
#if AVM_NO_JIT
#define SCHEDULE_WAIT_AFTER_RETURN() SCHEDULE_WAIT(mod, pc)
#elif !defined(AVM_NO_EMU)
#ifdef JIT_JUMPTABLE_IS_DATA
// saved_function_ptr has the (label + 1) encoding
#define SAVE_NATIVE_RETURN() \
    ctx->saved_function_ptr = (NativeContinuation) (uintptr_t) (cp_to_offset(ctx->cp) / JIT_JUMPTABLE_ENTRY_SIZE + 1)
#else
#define SAVE_NATIVE_RETURN() \
    ctx->saved_function_ptr = native_pc
#endif
#define SCHEDULE_WAIT_AFTER_RETURN()    \
    {                                   \
        if (mod->native_code == NULL) { \
            SCHEDULE_WAIT(mod, pc);     \
        }                               \
        SAVE_NATIVE_RETURN();           \
        ctx->saved_module = mod;        \
        MSACC_SAMPLE_AND_TRANSITION();  \
        ctx = scheduler_wait(ctx);      \
        goto schedule_in;               \
    }
#endif

#define HANDLE_ERROR()                                                      \
    ctx->exception_stacktrace = stacktrace_create_raw(ctx, mod, pc - code); \
    goto handle_error;

// Error raised by a NIF, that the current function called
#define HANDLE_ERROR_MFA(m, f, a)                                                              \
    ctx->exception_stacktrace = stacktrace_create_raw_native(ctx, mod, pc - code,              \
        StacktraceFramePresent, true, (m), (f), (a));                                          \
    goto handle_error;

#define VERIFY_IS_INTEGER(t, opcode_name, label)           \
    if (UNLIKELY(!term_is_integer(t))) {                   \
        TRACE(opcode_name ": " #t " is not an integer\n"); \
        if (label == 0) {                                  \
            RAISE_ERROR(BADARG_ATOM);                      \
        } else {                                           \
            JUMP_TO_LABEL(mod, label);                     \
        }                                                  \
    }

// The size of a segment has to be a small integer. A larger one is system_limit, as
// no binary can have this size, and anything else is badarg.
#define VERIFY_IS_SEGMENT_SIZE(t, opcode_name, label)                                      \
    if (UNLIKELY(!term_is_integer(t))) {                                                   \
        TRACE(opcode_name ": " #t " is not a small integer\n");                            \
        if (label == 0) {                                                                  \
            RAISE_ERROR((term_is_pos_boxed_integer(t) ? SYSTEM_LIMIT_ATOM : BADARG_ATOM)); \
        } else {                                                                           \
            JUMP_TO_LABEL(mod, label);                                                     \
        }                                                                                  \
    }

#define VERIFY_IS_ANY_INTEGER(t, opcode_name, label)        \
    if (UNLIKELY(!term_is_any_integer(t))) {                \
        TRACE(opcode_name ": " #t " is not any integer\n"); \
        if (label == 0) {                                   \
            RAISE_ERROR(BADARG_ATOM);                       \
        } else {                                            \
            JUMP_TO_LABEL(mod, label);                      \
        }                                                   \
    }

#define VERIFY_IS_BITSTRING(t, opcode_name, label)          \
    if (UNLIKELY(!term_is_bitstring(t))) {                  \
        TRACE(opcode_name ": " #t " is not a bitstring\n"); \
        if (label == 0) {                                   \
            RAISE_ERROR(BADARG_ATOM);                       \
        } else {                                            \
            JUMP_TO_LABEL(mod, label);                      \
        }                                                   \
    }

#define VERIFY_IS_MATCH_STATE(t, opcode_name, label)             \
    if (UNLIKELY(!term_is_match_state(t))) {                     \
        TRACE(opcode_name ": " #t " is not a match context.\n"); \
        if (label == 0) {                                        \
            RAISE_ERROR(BADARG_ATOM);                            \
        } else {                                                 \
            JUMP_TO_LABEL(mod, label);                           \
        }                                                        \
    }

#define VERIFY_IS_MATCH_OR_BINARY(t, opcode_name)                             \
    if (UNLIKELY(!(term_is_bitstring(t) || term_is_match_state(t)))) {        \
        TRACE(opcode_name ": " #t " is not a bitstring or match context.\n"); \
        RAISE_ERROR(BADARG_ATOM);                                             \
    }

#define CALL_FUN(fun, args_count)                             \
    Module *fun_module;                                                 \
    unsigned int fun_arity;                                             \
    uint32_t n_freeze = 0;                                              \
    uint32_t label;                                                     \
    const term *boxed_value = term_to_const_term_ptr(fun);              \
    term index_or_function = boxed_value[2];                            \
    if (term_is_atom(index_or_function)) {                              \
        term module = boxed_value[1];                                   \
        fun_arity = term_to_int(boxed_value[3]);                        \
        atom_index_t module_name = term_to_atom_index(module);          \
        atom_index_t function_name = term_to_atom_index(index_or_function); \
        term return_value;                                              \
        if (maybe_call_native(ctx, module_name, function_name, fun_arity, &return_value)) { \
            PROCESS_MAYBE_TRAP_RETURN_VALUE(return_value);              \
            x_regs[0] = return_value;                                   \
            if (ctx->heap.root->next) {                                 \
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) { \
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);                    \
                }                                                       \
            }                                                           \
            continue;                                                   \
        } else {                                                        \
            fun_module = globalcontext_get_module(ctx->global, term_to_atom_index(module)); \
            if (IS_NULL_PTR(fun_module)) {                              \
                SET_ERROR(UNDEF_ATOM);                                  \
                HANDLE_ERROR();                                         \
            }                                                           \
            label = module_search_exported_function(fun_module, function_name, fun_arity); \
            if (UNLIKELY(label == 0)) {                                 \
                SET_ERROR(UNDEF_ATOM);                                  \
                HANDLE_ERROR();                                         \
            }                                                           \
        }                                                               \
    } else {                                                            \
        if (term_is_atom(boxed_value[1])) {                             \
            SET_ERROR(UNDEF_ATOM);                                      \
            HANDLE_ERROR();                                             \
        }                                                               \
        fun_module = (Module *) boxed_value[1];                         \
        uint32_t fun_index = term_to_int(index_or_function);            \
        uint32_t fun_arity_and_freeze;                                  \
        module_get_fun(fun_module, fun_index, &label, &fun_arity_and_freeze, &n_freeze); \
        fun_arity = fun_arity_and_freeze - n_freeze;                    \
        TRACE_CALL(ctx, mod, "call_fun", label, args_count);            \
    }                                                                   \
    if (UNLIKELY(args_count != fun_arity)) {                            \
        RAISE_ERROR(BADARITY_ATOM);                                     \
    }                                                                   \
    uint32_t lim_freeze = MINI(fun_arity + n_freeze, MAX_REG);          \
    for (uint32_t i = fun_arity; i < lim_freeze; i++) {                 \
        x_regs[i] = boxed_value[i - fun_arity + 3];                     \
    }                                                                   \
    uint32_t ext_fun_arity = MAXI(fun_arity, MAX_REG);                  \
    for (uint32_t i = ext_fun_arity; i < fun_arity + n_freeze; i++) {   \
        dreg_t ext_reg = extended_register_ptr(ctx, i);                 \
        *ext_reg = boxed_value[i - fun_arity + 3];                      \
    }                                                                   \
    ctx->cp = make_cp(mod, pc - code);             \
    JUMP_TO_LABEL(fun_module, label);

#define DECODE_FLAGS_LIST(flags_value, flags, opcode)                   \
    flags_value = 0;                                                    \
    while (term_is_nonempty_list(flags)) {                              \
        switch (term_get_list_head(flags)) {                            \
            case NATIVE_ATOM:                                           \
                flags_value |= NativeEndianInteger;                     \
                break;                                                  \
            case LITTLE_ATOM:                                           \
                flags_value |= LittleEndianInteger;                     \
                break;                                                  \
            case SIGNED_ATOM:                                           \
                flags_value |= SignedInteger;                           \
                break;                                                  \
            default:                                                    \
                TRACE(#opcode ": Unknown flag atom %lx\n", (long) flags); \
                RAISE_ERROR(BADARG_ATOM);                               \
        }                                                               \
        flags = term_get_list_tail(flags);                              \
    }                                                                   \
    if (UNLIKELY(!term_is_nil(flags))) {                                \
        TRACE(#opcode ": Flags not a proper list %lx\n", (long) flags); \
        RAISE_ERROR(BADARG_ATOM);                                       \
    }

#endif


#ifndef AVM_NO_EMU
struct Int24
{
    int32_t val24 : 24;
};

struct Int40
{
    int64_t val40 : 40;
};

struct Int48
{
    int64_t val48 : 48;
};

struct Int56
{
    int64_t val56 : 56;
};

#define SWAP_KV_PAIR(I, J)            \
    {                                 \
        struct kv_pair tmp = kv[(I)]; \
        kv[(I)] = kv[(J)];            \
        kv[(J)] = tmp;                \
    }

struct kv_pair
{
    term key;
    term value;
};

static bool sort_kv_pairs(struct kv_pair *kv, int size, GlobalContext *global)
{
    int k = size;
    while (1 < k) {
        int max_pos = 0;
        for (int i = 1; i < k; i++) {
            term t_max = kv[max_pos].key;
            term t = kv[i].key;
            // TODO: not sure if exact is the right choice here
            TermCompareResult result = term_compare(t, t_max, TermCompareExact, global);
            if (result == TermGreaterThan) {
                max_pos = i;
            } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                return false;
            }
        }
        if (max_pos != k - 1) {
            SWAP_KV_PAIR(k - 1, max_pos);
        }
        k--;
        // kv[k..size] sorted
    }

    return true;
}
#endif

/**
 * @brief Scale a dynamic segment size by its unit, in bits.
 *
 * @details Matching opcodes take a segment size that is scaled by the segment
 * unit. The size comes from a register and can be negative or large enough for
 * the product to overflow, so it cannot be multiplied blindly: converting a
 * negative value to `size_t` and multiplying can wrap back to a small size that
 * then passes the capacity check and matches, where BEAM fails the match.
 *
 * @param size the segment size, as a term (must be any integer)
 * @param unit the segment unit, in bits
 * @param max_bits the number of bits available for this segment
 * @param size_bits on success, the scaled size, in bits
 * @returns \c true if the scaled size is representable and fits within
 * \c max_bits, \c false if the match should fail
 */
static inline bool bs_scaled_size_bits(term size, uint32_t unit, size_t max_bits, size_t *size_bits)
{
    if (!term_is_integer(size)) {
        // a size that doesn't fit in a small integer cannot fit in max_bits
        return false;
    }
    avm_int_t size_val = term_to_int(size);
    if (size_val < 0) {
        return false;
    }
    if (unit != 0 && (size_t) size_val > max_bits / unit) {
        return false;
    }
    *size_bits = (size_t) size_val * unit;
    return true;
}

#if SUPPORT_COMPILER_OPT_NO_BS_CREATE_BIN
static inline bool bs_put_fits(const Context *ctx, size_t bits)
{
    size_t capacity_bits = term_binary_size(ctx->bs) * 8;
    return ctx->bs_offset <= capacity_bits && capacity_bits - ctx->bs_offset >= bits;
}
#endif

static term maybe_alloc_boxed_integer_fragment(Context *ctx, avm_int64_t value)
{
#if BOXED_TERMS_REQUIRED_FOR_INT64 > 1
    if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT64_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR_FROM_HELPER(OUT_OF_MEMORY_ATOM);
        }
        memory_heap_append_heap(&ctx->heap, &heap);
        context_fragment_attached(ctx);

        return term_make_boxed_int64(value, &heap);
    } else
#endif
    if ((value < MIN_NOT_BOXED_INT) || (value > MAX_NOT_BOXED_INT)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR_FROM_HELPER(OUT_OF_MEMORY_ATOM);
        }
        memory_heap_append_heap(&ctx->heap, &heap);
        context_fragment_attached(ctx);

        return term_make_boxed_int(value, &heap);
    } else {
        return term_from_int(value);
    }
}

static inline term maybe_alloc_boxed_integer_fragment_helper(Context *ctx, avm_int64_t value, unsigned int bytes_count)
{
    if (bytes_count < sizeof(avm_int_t)) {
        return term_from_int(value);
    } else {
        return maybe_alloc_boxed_integer_fragment(ctx, value);
    }
}

#ifndef AVM_NO_EMU

static size_t decode_nbits_integer(Context *ctx, const uint8_t *encoded, term *out_term);

static term large_integer_to_term(Context *ctx, int num_bytes, const uint8_t **encoded)
{
    const uint8_t *compact_term = *encoded;
    // num_bytes is decoded from a 3 bits value and incremented by 2,
    // meaning that minimum value is 0 and maximum value is 7
    switch (num_bytes) {
        case 0:
        case 1:
            UNREACHABLE();

        case 2: {
            *encoded += 2;
            int16_t ret_val16 = ((int16_t) compact_term[0]) << 8 | compact_term[1];
            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val16, 2);
        }

        case 3: {
            *encoded += 3;
            struct Int24 ret_val24;
            ret_val24.val24 = ((int32_t) compact_term[0]) << 16 | ((int32_t) compact_term[1] << 8) | compact_term[2];
            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val24.val24, 3);
        }

        case 4: {
            *encoded += 4;
            int32_t ret_val32;
            ret_val32 = ((int32_t) compact_term[0]) << 24 | ((int32_t) compact_term[1] << 16)
                | ((int32_t) compact_term[2] << 8) | compact_term[3];
            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val32, 4);
        }

        case 5: {
            *encoded += 5;
            struct Int40 ret_val40;
            ret_val40.val40 = ((int64_t) compact_term[0]) << 32 | ((int64_t) compact_term[1] << 24)
                | ((int64_t) compact_term[2] << 16) | ((int64_t) compact_term[3] << 8)
                | (int64_t) compact_term[4];

            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val40.val40, 5);
        }

        case 6: {
            *encoded += 6;
            struct Int48 ret_val48;
            ret_val48.val48 = ((int64_t) compact_term[0]) << 40 | ((int64_t) compact_term[1] << 32)
                | ((int64_t) compact_term[2] << 24) | ((int64_t) compact_term[3] << 16)
                | ((int64_t) compact_term[4] << 8) | (int64_t) compact_term[5];

            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val48.val48, 6);
        }

        case 7: {
            *encoded += 7;
            struct Int56 ret_val56;
            ret_val56.val56 = ((int64_t) compact_term[0]) << 48 | ((int64_t) compact_term[1] << 40)
                | ((int64_t) compact_term[2] << 32) | ((int64_t) compact_term[3] << 24)
                | ((int64_t) compact_term[4] << 16) | ((int64_t) compact_term[5] << 8)
                | (int64_t) compact_term[6];

            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val56.val56, 7);
        }

        case 8: {
            *encoded += 8;
            int64_t ret_val64;
            ret_val64 = ((int64_t) compact_term[0]) << 56 | ((int64_t) compact_term[1] << 48)
                | ((int64_t) compact_term[2] << 40) | ((int64_t) compact_term[3] << 32)
                | ((int64_t) compact_term[4] << 24) | ((int64_t) compact_term[5] << 16)
                | ((int64_t) compact_term[6] << 8) | (int64_t) compact_term[7];

            return maybe_alloc_boxed_integer_fragment_helper(ctx, ret_val64, 8);
        }

        case 9: {
            term int_term;
            *encoded += decode_nbits_integer(ctx, compact_term, &int_term);
            return int_term;
        }

        default: {
            UNREACHABLE();
        }
    }
}



#if MAXIMUM_OTP_COMPILER_VERSION >= 30
// Advance past an operand that is an atom, [] or an extended literal without
// decoding it. Returns false for any other encoding. DECODE_COMPACT_TERM would
// do, but expanded inside the interpreter loop it makes every jump to its
// abort path longer, and on Xtensa the loop is already close to the 128KB range
// of a j instruction.
static bool skip_atom_or_literal_operand(const uint8_t **pc)
{
    uint8_t first_byte = *(*pc)++;
    switch (first_byte & 0xF) {
        case COMPACT_ATOM:
            return true;
        case COMPACT_LARGE_ATOM:
            if ((first_byte & COMPACT_LARGE_IMM_MASK) != COMPACT_11BITS_VALUE) {
                return false;
            }
            (*pc)++;
            return true;
        case COMPACT_EXTENDED: {
            if (first_byte != COMPACT_EXTENDED_LITERAL) {
                return false;
            }
            uint8_t extended_byte = *(*pc)++;
            switch ((extended_byte >> 3) & 0x3) {
                case 1:
                    (*pc)++;
                    return true;
                case 3:
                    *pc += (extended_byte >> 5) + 2;
                    return true;
                default:
                    return true;
            }
        }
        default:
            return false;
    }
}
#endif

#ifdef ENABLE_ADVANCED_TRACE
    static void print_function_args(const Context *ctx, int arity)
    {
        for (int i = 0; i < arity; i++) {
            printf("DBG: <0.%i.0> -- arg%i: ", ctx->process_id, i);
            term_display(stdout, ctx->x[i], ctx);
            printf("\n");
        }
    }

    static void trace_apply(const Context *ctx, const char *call_type, AtomString module_name, AtomString function_name, int arity)
    {
        if (UNLIKELY(ctx->trace_calls)) {
            char module_string[255];
            atom_string_to_c(module_name, module_string, 255);
            char func_string[255];
            atom_string_to_c(function_name, func_string, 255);

            if (ctx->trace_call_args && (arity != 0)) {
                printf("DBG: <0.%i.0> - %s %s:%s/%i:\n", ctx->process_id, call_type, module_string, func_string, arity);
                print_function_args(ctx, arity);
            } else {
                printf("DBG: <0.%i.0> - %s %s:%s/%i.\n", ctx->process_id, call_type, module_string, func_string, arity);
            }
        }
    }

    static void trace_call(const Context *ctx, const Module *mod, const char *call_type, int label, int arity)
    {
        if (UNLIKELY(ctx->trace_calls)) {
            if (ctx->trace_call_args && (arity != 0)) {
                printf("DBG: <0.%i.0> - %s %i:%i/%i:\n", ctx->process_id, call_type, mod->module_index, label, arity);
                print_function_args(ctx, arity);
            } else {
                printf("DBG: <0.%i.0> - %s %i:%i/%i.\n", ctx->process_id, call_type, mod->module_index, label, arity);
            }
        }
    }

    static void trace_call_ext(const Context *ctx, const Module *mod, const char *call_type, int index, int arity)
    {
        if (UNLIKELY(ctx->trace_calls)) {
            AtomString module_name;
            AtomString function_name;
            module_get_imported_function_module_and_name(mod, index, &module_name, &function_name, ctx->global);
            trace_apply(ctx, call_type, module_name, function_name, arity);
        }
    }

    static void trace_return(const Context *ctx)
    {
        if (UNLIKELY(ctx->trace_returns)) {
            printf("DBG: <0.%i.0> - return, value: ", ctx->process_id);
            term_display(stdout, ctx->x[0], ctx);
            printf(".\n");
        }
    }

    static void trace_send(const Context *ctx, term pid, term message)
    {
        if (UNLIKELY(ctx->trace_send)) {
            printf("DBG: <0.%i.0> - send, pid: ", ctx->process_id);
            term_display(stdout, pid, ctx);
            printf(" message: ");
            term_display(stdout, message, ctx);
            printf(".\n");
        }
    }

    static void trace_receive(const Context *ctx, term message)
    {
        if (UNLIKELY(ctx->trace_send)) {
            printf("DBG: <0.%i.0> - receive, message: ", ctx->process_id);
            term_display(stdout, message, ctx);
            printf(".\n");
        }
    }

    #define TRACE_APPLY trace_apply
    #define TRACE_CALL trace_call
    #define TRACE_CALL_EXT trace_call_ext
    #define TRACE_RETURN trace_return
    #define TRACE_SEND trace_send
    #define TRACE_RECEIVE trace_receive
#else
    #define TRACE_APPLY(...)
    #define TRACE_CALL(...)
    #define TRACE_CALL_EXT(...)
    #define TRACE_RETURN(...)
    #define TRACE_SEND(...)
    #define TRACE_RECEIVE(...)
#endif

#endif


#ifndef AVM_NO_EMU
    static term make_bigint_from_digits(Context *ctx, intn_digit_t *bigint, intn_integer_sign_t sign, size_t count)
    {
        count = intn_count_digits(bigint, count);
        if (intn_fits_int64(bigint, count, sign)) {
            return maybe_alloc_boxed_integer_fragment(ctx, intn_to_int64(bigint, count, sign));
        }

        size_t intn_data_size;
        size_t rounded_res_len;
        term_bigint_size_requirements(count, &intn_data_size, &rounded_res_len);

        Heap heap;
        if (UNLIKELY(
                memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
            RAISE_ERROR_FROM_HELPER(OUT_OF_MEMORY_ATOM);
        }

        term bigint_term
            = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
        term_initialize_bigint(bigint_term, bigint, count, rounded_res_len);

        memory_heap_append_heap(&ctx->heap, &heap);
        context_fragment_attached(ctx);

        return bigint_term;
    }

    static term extract_nbits_integer(Context *ctx, const uint8_t *bytes, size_t bytes_size, intn_from_integer_options_t opts)
    {
        intn_integer_sign_t sign;
        intn_digit_t bigint[INTN_MAX_RES_LEN];
        int count = intn_from_integer_bytes(bytes, bytes_size, opts, bigint, &sign);
        if (UNLIKELY(count < 0)) {
            // this is likely unreachable, compiler seem to generate an external term
            // and to encode this as SMALL_BIG_EXT, so I don't think this code is executed
            RAISE_ERROR_FROM_HELPER(OVERFLOW_ATOM);
        }

        return make_bigint_from_digits(ctx, bigint, sign, count);
    }

    static size_t decode_nbits_integer(Context *ctx, const uint8_t *encoded, term *out_term)
    {
        const uint8_t *new_encoded = encoded;
        uint32_t len;
        DECODE_LITERAL(len, new_encoded);
        // TODO: check this: actually should be enough: len = *(new_encoded)++ >> 4;
        // it seems that likely range is something like from 9 (9 + 0) to 24 (9 + 15)
        // that is 192 bits integer

        len += 9;

        if (out_term) {
            *out_term = extract_nbits_integer(ctx, new_encoded, len, IntnSigned);
        }

        return (new_encoded - encoded) + len;
    }
#endif

#ifndef __clang__
#pragma GCC diagnostic push
#ifdef __GNUC__
#pragma GCC diagnostic ignored "-Wunused-but-set-variable"
#endif
#else
#pragma clang diagnostic push
// Apple Clang 13.0.0 and clang < 13 do not know -Wunused-but-set-variable
#pragma clang diagnostic ignored "-Wunknown-warning-option"
#pragma clang diagnostic ignored "-Wunused-but-set-variable"
#endif

int context_execute_loop(Context *ctx, Module *mod, const char *function_name, int arity)
{
    TRACE("-- Executing code\n");

    atom_index_t function_name_index;
    enum AtomTableEnsureAtomResult ensure_result = atom_table_ensure_atom(ctx->global->atom_table, (const uint8_t *) function_name, strlen(function_name), AtomTableAlreadyExisting, &function_name_index);
    if (UNLIKELY(ensure_result != AtomTableEnsureAtomOk)) {
        fprintf(stderr, "No %s/%i function found.\n", function_name, arity);
        return 0;
    }

    int label = module_search_exported_function(mod, function_name_index, arity);
    if (UNLIKELY(!label)) {
        fprintf(stderr, "No %s/%i function found.\n", function_name, arity);
        return 0;
    }

    ctx->cp = make_cp(mod, mod->end_instruction_ii);
    ctx->saved_module = mod;

#if AVM_NO_JIT
    ctx->saved_ip = mod->labels[label];
#elif AVM_NO_EMU
    if (UNLIKELY(mod->native_code == NULL)) {
        fprintf(stderr,
            "Startup module has no native code for this JIT-only build. "
            "Precompile the startup AVM (including atomvmlib) with jit_precompile.\n");
        return 0;
    }
#ifdef JIT_JUMPTABLE_IS_DATA
    ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
    ctx->saved_function_ptr = module_get_native_entry_point(mod, label);
#endif
#else
    if (mod->native_code || module_enter_emu(mod)) {
#ifdef JIT_JUMPTABLE_IS_DATA
        ctx->saved_function_ptr = (NativeContinuation) (label + 1);
#else
        ctx->saved_function_ptr = module_get_native_entry_point(mod, label);
#endif
    } else {
        // The startup module is pinned to emulated execution.
        ctx->saved_ip = mod->labels[label];
    }
#endif
    scheduler_init_ready(ctx);

// This process is the first scheduler process
#ifndef AVM_NO_SMP
    ctx->global->running_schedulers = 1;
#endif
    return scheduler_entry_point(ctx->global);
}

// Lazily allocate this scheduler's FP register bank (see JITState.fr in
// jit.h: fr registers are dead at schedule-out points, so all processes of
// a scheduler share one bank, and a VM with no float code never allocates
// one).
#define ENSURE_FPREGS()                                                        \
    if (UNLIKELY(fr_bank == NULL)) {                                           \
        fr_bank = (avm_float_t *) malloc(sizeof(avm_float_t) * MAX_REG);       \
        if (UNLIKELY(fr_bank == NULL)) {                                       \
            fprintf(stderr, "Could not allocate FP registers\n");              \
            AVM_ABORT();                                                       \
        }                                                                      \
    }

HOT_FUNC int scheduler_entry_point(GlobalContext *glb)
{
    const uint8_t *code;
    Module *mod;
    term *x_regs;
#ifndef AVM_NO_EMU
    Module *prev_mod;
    const uint8_t *pc;
#endif
#ifndef AVM_NO_JIT
    ModuleNativeEntryPoint native_pc;
#endif
    int remaining_reductions;
    // This scheduler's FP register bank, lazily allocated by ENSURE_FPREGS or
    // by the jit ensure_fpregs primitive (through jit_state.fr).
    avm_float_t *fr_bank = NULL;
    // This scheduler's registered-name and apply/3 caches (see
    // native_call.h); zero-initialized means empty.
    struct SchedulerCaches scheduler_caches = { 0 };

#ifdef AVM_ENABLE_MSACC
    // Registers this OS thread's accounting block for msacc_transition_current
    // (see msacc.h) to find via thread-local storage, and is also passed
    // explicitly to MSACC_SAMPLE_AND_TRANSITION at every SCHEDULE_* site
    // below (avoids a thread-local lookup on every yield).
    struct MsaccInfo *msacc_info = msacc_thread_init(glb);
#endif

    Context *ctx = scheduler_run(glb);

// This is where loop starts after context switching.
schedule_in:
    TRACE("scheduling in, ctx = %p\n", (void *) ctx);
    if (ctx == NULL) {
        // This scheduler exits.
        free(fr_bank);
        return 0;
    }
    x_regs = ctx->x;
    mod = ctx->saved_module;
#ifndef AVM_NO_EMU
    prev_mod = mod;
#endif
    remaining_reductions = DEFAULT_REDUCTIONS_AMOUNT;
#if AVM_NO_JIT
    code = mod->code->code;
    // set PC
    pc = (ctx->saved_ip);
#elif AVM_NO_EMU
#ifdef JIT_JUMPTABLE_IS_DATA
    // WASM: saved_function_ptr stores (label + 1) encoding; resolve per-thread
    {
        int label = (int) ctx->saved_function_ptr - 1;
        native_pc = module_get_native_entry_point(mod, label);
    }
#else
    native_pc = ctx->saved_function_ptr;
#endif
#else
    if (mod->native_code == NULL) {
        code = mod->code->code;
        // set PC
        pc = (ctx->saved_ip);
        native_pc = NULL;
    } else {
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: saved_function_ptr stores (label + 1) encoding; resolve per-thread
        {
            int label = (int) ctx->saved_function_ptr - 1;
            native_pc = module_get_native_entry_point(mod, label);
        }
#else
        native_pc = ctx->saved_function_ptr;
#endif
    }
#endif

    bool x_regs_live = !ctx->waits_in_receive;
    ctx->waits_in_receive = false;

    // Handle waiting timeout
#ifndef AVM_NO_EMU
    if (ctx->waiting_with_timeout) {
        goto wait_timeout_trap_handler;
    } else {
#endif
        // Handle signals
        PROCESS_SIGNAL_MESSAGES(x_regs_live);
#ifndef AVM_NO_EMU
    }
#endif

    while (1) {
#ifndef AVM_NO_JIT
#ifndef AVM_NO_EMU
        if (native_pc) {
#else
        assert(native_pc);
#endif
            struct JITState jit_state;
            jit_state.continuation = (NativeContinuation) 0;
#ifdef JIT_NATIVE_CP
            jit_state.emulated_module = NULL;
#else
            jit_state.module = mod;
#endif
            jit_state.remaining_reductions = remaining_reductions;
            jit_state.fr = fr_bank;
            jit_state.caches = &scheduler_caches;
#ifndef JIT_CONSTANTS_BEFORE_CODE
            jit_state.cp_base = module_cp_base(mod);
#endif
#ifdef JIT_STATE_HAS_CONSTANTS
            jit_state.constants = mod->constants;
#endif
            jit_state.continuation_via_dispatcher = false;
            // __asm__ volatile("int $0x03");
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
            jit_state.code_base = (const void *) mod->native_code;
#endif
            TRACE("calling native code at %p, ctx = %p\n", (void *) native_pc, (void *) ctx);
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
            // x86_64 pinned-register convention: generated code reads
            // jit_state from r13, the primitives table from rbx, ctx from
            // r14, and keeps ctx->heap.heap_ptr in r12 / ctx->e in r15
            // (callee-saved, so C primitives preserve them for free). Same
            // contract as the aarch64 block below: this is the single
            // C->native entry boundary and it only SEEDS the registers —
            // generated code writes hp/e back to ctx before every C call,
            // so the ctx fields are always authoritative when C runs. The
            // entry pointer is a memory operand: every callee-saved
            // register is pinned and rbp stays with the frame.
            Context *new_ctx;
            {
                register JITState *pin_js __asm__("r13") = &jit_state;
                register const ModuleNativeInterface *pin_p __asm__("rbx") = &module_native_interface;
                register Context *pin_ctx __asm__("r14") = ctx;
                register term *pin_hp __asm__("r12") = ctx->heap.heap_ptr;
                register term *pin_e __asm__("r15") = ctx->e;
                Context *asm_result;
                __asm__ volatile(
                    "call *%[entry]"
                    : "=a"(asm_result), "+r"(pin_js), "+r"(pin_p), "+r"(pin_ctx),
                      "+r"(pin_hp), "+r"(pin_e)
                    : [entry] "m"(native_pc)
                    : "rcx", "rdx", "rsi", "rdi", "r8", "r9", "r10", "r11",
                      "memory", "cc",
                      "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5", "xmm6", "xmm7",
                      "xmm8", "xmm9", "xmm10", "xmm11", "xmm12", "xmm13", "xmm14", "xmm15");
                new_ctx = asm_result;
            }
#elif JIT_ARCH_TARGET == JIT_ARCH_ARM32
            // arm32 pinned-register convention: generated code reads ctx
            // from r7, jit_state from r10, the primitives table from r9,
            // keeps ctx->e in r8 and the remaining reduction count in r11
            // (all callee-saved, preserved by C primitives). The boundary
            // also owns saving r4-r6 and r11: generated code uses them
            // with no prologue frame, so they are declared as clobbers
            // here. e and the reduction count are seeded (there are no
            // inline heap operations, so hp is not pinned); generated code
            // writes e back to ctx before every C call. The reduction
            // count, unlike e, is NOT kept current in memory on every
            // decrement -- that is the point of pinning it -- so generated
            // code flushes it explicitly at the few points where C can
            // observe it (call_primitive_last and the *_direct wrappers).
            // The entry pointer rides in r4 (a clobbered-by-variable
            // callee-saved register).
            Context *new_ctx;
            {
                register Context *pin_ctx __asm__("r7") = ctx;
                register JITState *pin_js __asm__("r10") = &jit_state;
                register const ModuleNativeInterface *pin_p __asm__("r9") = &module_native_interface;
                register term *pin_e __asm__("r8") = ctx->e;
                register ModuleNativeEntryPoint entry_reg __asm__("r4") = native_pc;
                register Context *result_reg __asm__("r0");
// Soft-float arm32 builds have no d registers to clobber.
#if defined(__ARM_FP)
#define AVM_JIT_ARM32_FP_CLOBBERS                            \
    "d0", "d1", "d2", "d3", "d4", "d5", "d6", "d7",          \
        "d16", "d17", "d18", "d19", "d20", "d21", "d22",     \
        "d23", "d24", "d25", "d26", "d27", "d28", "d29",     \
        "d30", "d31",
#else
#define AVM_JIT_ARM32_FP_CLOBBERS
#endif
                __asm__ volatile(
                    // Seed the pinned remaining-reductions register (r11,
                    // jit_state offset 0x8, asserted in jit.c).
                    "ldr r11, [r10, #8]\n\t"
                    "blx r4"
                    : "=r"(result_reg), "+r"(pin_ctx), "+r"(pin_js), "+r"(pin_p),
                      "+r"(pin_e), "+r"(entry_reg)
                    :
                    // r11 is the ARM frame pointer when one is in use. It is
                    // listed as a clobber, never bound to a register variable:
                    // a variable would make the compiler materialize its value
                    // into r11 around the asm, which is the undefined-behaviour
                    // shape that once cost us a dropped heap-pointer bump. A
                    // clobber is honoured or rejected at compile time, so a
                    // -fno-omit-frame-pointer build fails loudly rather than
                    // miscompiling.
                    : "r1", "r2", "r3", "r5", "r6", "r11", "r12", "lr",
                      AVM_JIT_ARM32_FP_CLOBBERS "memory", "cc");
                new_ctx = result_reg;
            }
#elif JIT_ARCH_TARGET == JIT_ARCH_RISCV32 || JIT_ARCH_TARGET == JIT_ARCH_RISCV64
            // RISC-V pinned-register convention: generated code reads ctx
            // from s1, jit_state from s2, the primitives table from s3 and
            // the constants of the module from s5, and keeps ctx->e in s4
            // (callee-saved, so C primitives preserve them for free). Same
            // contract as the aarch64 block below; there are no inline heap
            // operations on RISC-V, so hp is not pinned and only e is seeded
            // (and, like hp/e on aarch64, only SEEDED: generated code writes e
            // back to ctx before every C call). The entry pointer rides in s6.
            // s5 also changes when generated code branches to another module.
            Context *new_ctx;
            {
                register Context *pin_ctx __asm__("s1") = ctx;
                register JITState *pin_js __asm__("s2") = &jit_state;
                register const ModuleNativeInterface *pin_p __asm__("s3") = &module_native_interface;
                register term *pin_e __asm__("s4") = ctx->e;
                register const uint32_t *pin_constants __asm__("s5") = mod->constants;
                register ModuleNativeEntryPoint entry_reg __asm__("s6") = native_pc;
                register Context *result_reg __asm__("a0");
                __asm__ volatile(
                    "jalr ra, s6, 0"
                    : "=r"(result_reg), "+r"(pin_ctx), "+r"(pin_js), "+r"(pin_p),
                      "+r"(pin_e), "+r"(pin_constants), "+r"(entry_reg)
                    :
// Soft-float targets (e.g. rv32imac on esp32c3) have no f registers.
#if defined(__riscv_flen) && (__riscv_flen > 0)
#define AVM_JIT_RISCV_FP_CLOBBERS                                     \
    "ft0", "ft1", "ft2", "ft3", "ft4", "ft5", "ft6", "ft7",           \
        "fa0", "fa1", "fa2", "fa3", "fa4", "fa5", "fa6", "fa7",       \
        "ft8", "ft9", "ft10", "ft11",
#else
#define AVM_JIT_RISCV_FP_CLOBBERS
#endif
                    : "ra", "t0", "t1", "t2", "t3", "t4", "t5", "t6",
                      "a1", "a2", "a3", "a4", "a5", "a6", "a7",
                      AVM_JIT_RISCV_FP_CLOBBERS "memory");
                new_ctx = result_reg;
            }
#elif JIT_ARCH_TARGET == JIT_ARCH_AARCH64
            // aarch64 pinned-register convention: generated code reads
            // jit_state from x19, the primitives table from x20 and ctx
            // from x21 (callee-saved, so C primitives preserve them for
            // free) and never saves or reloads them around primitive
            // calls. All three are invariant for the whole invocation: a
            // primitive that switches context makes generated code return
            // here (return_if_not_equal_to_ctx / the direct-dispatch
            // result==ctx guards), and the next iteration re-seeds. This
            // is the single C->native entry boundary; the label-0 metadata
            // stub (adr x0; ret) reads none of them, so its plain
            // NULL-argument call sites need no seeding.
            // hp/e are seeded here but NOT written back on return: generated
            // code writes them to ctx before every C call and every exit to
            // this loop goes through a C call, so the ctx fields are always
            // authoritative when C runs (a write-back here would stomp a
            // GC's heap move with stale registers).
            Context *new_ctx;
            {
                register JITState *pin_js __asm__("x19") = &jit_state;
                register const ModuleNativeInterface *pin_p __asm__("x20") = &module_native_interface;
                register Context *pin_ctx __asm__("x21") = ctx;
                register term *pin_hp __asm__("x22") = ctx->heap.heap_ptr;
                register term *pin_e __asm__("x23") = ctx->e;
                // The entry pointer rides in x1 (caller-saved: dead the
                // moment blr reads it, so it does not need its own clobber
                // exemption). x24 is reserved for the pinned reduction
                // count below.
                register ModuleNativeEntryPoint entry_reg __asm__("x1") = native_pc;
                register Context *result_reg __asm__("x0");
// On Darwin x18 is reserved (never allocated, clobber listing warns); on
// other aarch64 platforms it is a temporary the callee may use.
#ifdef __APPLE__
#define AVM_JIT_AARCH64_X18_CLOBBER
#else
#define AVM_JIT_AARCH64_X18_CLOBBER "x18",
#endif
                __asm__ volatile(
                    // Store the address of the label below in
                    // jit_state->dispatcher_ret (offset 0x30, asserted in
                    // jit.c): generated code loads it to x30 to exit, with a
                    // ret or as the return address of a last primitive.
                    "adr x9, 1f\n\t"
                    "str x9, [x19, #0x30]\n\t"
                    // Seed the VM x0-x3 home registers (x25-x28) from
                    // ctx->x[0..3]; generated code keeps them write-through
                    // current and reloads them after non-cache-safe calls.
                    "ldp x25, x26, [x21, #88]\n\t"
                    "ldp x27, x28, [x21, #104]\n\t"
                    // Seed the pinned remaining-reductions register (x24,
                    // offset 0x10, asserted in jit.c) from jit_state: unlike
                    // x25-x28, generated code does NOT keep memory
                    // authoritative on every decrement (that is the whole
                    // point of pinning it), so it must be flushed back
                    // explicitly at the few points that can expose it to C
                    // (call_primitive_last, the *_direct wrappers) instead
                    // of being reloaded here on return.
                    "ldr w24, [x19, #0x10]\n\t"
                    // x30 has the continuation pointer of functions that have
                    // no stack frame. Generated code writes it to ctx->cp
                    // (offset 0xE0, asserted in jit.c) before every C call and
                    // every exit from such functions. The value is not used
                    // when the function that is entered has a frame.
                    "ldr x30, [x21, #0xE0]\n\t"
                    "br x1\n\t"
                    "1:"
                    : "=r"(result_reg), "+r"(pin_js), "+r"(pin_p), "+r"(pin_ctx),
                      "+r"(pin_hp), "+r"(pin_e), "+r"(entry_reg)
                    :
                    : "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9", "x10",
                      "x11", "x12", "x13", "x14", "x15", "x16", "x17",
                      // x24-x28: allocatable callee-saved registers of the
                      // JIT ABI. Declaring them clobbered makes the compiler
                      // save them once per C->native crossing, so generated
                      // code uses them with no prologue and its register
                      // cache survives C primitive calls in them.
                      "x24", "x25", "x26", "x27", "x28",
                      AVM_JIT_AARCH64_X18_CLOBBER "x30",
                      "memory", "cc",
                      "v0", "v1", "v2", "v3", "v4", "v5", "v6", "v7",
                      "v16", "v17", "v18", "v19", "v20", "v21", "v22", "v23",
                      "v24", "v25", "v26", "v27", "v28", "v29", "v30", "v31");
                new_ctx = result_reg;
            }
#else
            Context *new_ctx = native_pc(ctx, &jit_state, &module_native_interface);
#endif
            TRACE("returning from native code at %p, ctx = %p, new_ctx = %p, jit_state.continuation = %p\n", (void *) native_pc, (void *) ctx, (void *) new_ctx, (void *) jit_state.continuation);
            remaining_reductions = jit_state.remaining_reductions;
            fr_bank = jit_state.fr;
            if (UNLIKELY(new_ctx != ctx) && LIKELY(new_ctx != JIT_CONTEXT_ERROR_CAUGHT)) {
                ctx = new_ctx;
                goto schedule_in;
            }
            if (UNLIKELY(jit_state.continuation == (NativeContinuation) 0)) {
                goto schedule_in;
            }
            if (UNLIKELY(remaining_reductions == 0)) {
#ifdef AVM_ENABLE_MSACC
                // Does not go through SCHEDULE_NEXT/WAIT (same ctx, just out
                // of reductions): ctx->saved_module/saved_function_ptr are
                // not necessarily current here (they are the interpreter's
                // own resumption bookkeeping), but jit_state already has the
                // right module/position for where generated code is about to
                // resume (see msacc_sample_position_and_transition's doc).
#ifdef JIT_NATIVE_CP
                // The primitives that schedule out find the module for this
                Module *msacc_mod = ctx->saved_module;
#else
                Module *msacc_mod = jit_state.module;
#endif
                msacc_sample_position_and_transition(
                    ctx->global, msacc_info, msacc_mod, jit_state.continuation_pc, ctx->current_line);
#endif
                goto schedule_in;
            }
#ifdef JIT_NATIVE_CP
            // The module of a native continuation is not known, nor needed: mod
            // is only read by emulated code, and scheduling a process in sets it
            bool continue_emulated = jit_state.emulated_module != NULL;
            if (continue_emulated) {
                mod = jit_state.emulated_module;
#else
            if (jit_state.module != mod) {
                mod = jit_state.module;
#endif
#ifndef AVM_NO_EMU
                prev_mod = mod;
#endif
                if (mod->native_code == NULL) {
                    code = mod->code->code;
                }
            }
#ifndef AVM_NO_EMU
#ifndef JIT_NATIVE_CP
            bool continue_emulated = mod->native_code == NULL;
#endif
            if (continue_emulated) {
                // set PC
                native_pc = NULL;
                JUMP_TO_ADDRESS(jit_state.continuation_pc);
            } else {
#endif
#ifdef JIT_JUMPTABLE_IS_DATA
                // WASM: continuation stores (label + 1); convert to function pointer
                {
                    int label = (int) jit_state.continuation - 1;
                    native_pc = module_get_native_entry_point(mod, label);
                }
#else
                native_pc = jit_state.continuation;
#endif
#ifndef AVM_NO_EMU
            }
#endif
            continue;
#ifndef AVM_NO_EMU
        }
#endif
#endif

#ifndef AVM_NO_EMU

        TRACE("-- loop -- i = %" PRIuPTR ", next ocopde = %d\n", pc - code, *pc);
    loop:
        switch (*pc++) {
            case OP_LABEL: {
                uint32_t label;
                DECODE_LITERAL(label, pc)

                TRACE("label/1 label=%i\n", label);
                USED_BY_TRACE(label);

                break;
            }

            case OP_FUNC_INFO: {
                term module_atom;
                DECODE_ATOM(module_atom, pc)
                term function_name_atom;
                DECODE_ATOM(function_name_atom, pc)
                uint32_t arity;
                DECODE_LITERAL(arity, pc);

                TRACE("func_info/3 module_name_a=%i, function_name_a=%i, arity=%i\n", module_atom, function_name_atom, arity);

                RAISE_ERROR_MFA(FUNCTION_CLAUSE_ATOM, module_atom, function_name_atom, arity);
                break;
            }

            case OP_INT_CALL_END: {
                TRACE("int_call_end!\n");

                goto terminate_context;
            }

            case OP_CALL: {
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t label;
                DECODE_LABEL(label, pc);

                TRACE("call/2, arity=%i, label=%i\n", arity, label);
                USED_BY_TRACE(arity);

                ctx->cp = make_cp(mod, pc - code);

                remaining_reductions--;
                if (LIKELY(remaining_reductions)) {
                    TRACE_CALL(ctx, mod, "call", label, arity);
                    JUMP_TO_ADDRESS(mod->labels[label]);
                } else {
                    MERGE_FRAGMENTS_IN_CALL(arity);
                    SCHEDULE_NEXT(mod, mod->labels[label]);
                }

                break;
            }

            case OP_CALL_LAST: {
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t label;
                DECODE_LABEL(label, pc);
                uint32_t n_words;
                DECODE_LITERAL(n_words, pc);

                TRACE("call_last/3, arity=%i, label=%i, dellocate=%i\n", arity, label, n_words);
                USED_BY_TRACE(arity);

                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);

                DEBUG_DUMP_STACK(ctx);

                remaining_reductions--;
                if (LIKELY(remaining_reductions)) {
                    TRACE_CALL(ctx, mod, "call_last", label, arity);
                    JUMP_TO_ADDRESS(mod->labels[label]);
                } else {
                    MERGE_FRAGMENTS_IN_CALL(arity);
                    SCHEDULE_NEXT(mod, mod->labels[label]);
                }
                break;
            }

            case OP_CALL_ONLY: {
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t label;
                DECODE_LABEL(label, pc)

                TRACE("call_only/2, arity=%i, label=%i\n", arity, label);
                USED_BY_TRACE(arity);

                remaining_reductions--;
                if (LIKELY(remaining_reductions)) {
                    TRACE_CALL(ctx, mod, "call_only", label, arity);
                    JUMP_TO_ADDRESS(mod->labels[label]);
                } else {
                    MERGE_FRAGMENTS_IN_CALL(arity);
                    SCHEDULE_NEXT(mod, mod->labels[label]);
                }
                break;
            }

            case OP_CALL_EXT: {
                // save pc in case of error
                const uint8_t *orig_pc = pc - 1;

                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live);
                    SCHEDULE_NEXT(mod, orig_pc);
                }
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t index;
                DECODE_LITERAL(index, pc);

                TRACE("call_ext/2, arity=%i, index=%i\n", arity, index);
                USED_BY_TRACE(arity);

                TRACE_CALL_EXT(ctx, mod, "call_ext", index, arity);

                const struct ExportedFunction *func = module_resolve_function(mod, index, glb);
                if (IS_NULL_PTR(func)) {
                    // Name the unresolved import in the error, instead of the
                    // caller's module with undefined/0.
                    term unresolved_module, unresolved_function;
                    module_get_imported_function_module_and_name_atoms(mod, index, &unresolved_module, &unresolved_function);
                    RAISE_ERROR_MFA(UNDEF_ATOM, unresolved_module, unresolved_function, (int) arity);
                }

                switch (func->type) {
                    case LeafNIFFunctionType:
                    case NIFFunctionType: {
                        const struct Nif *nif = EXPORTED_FUNCTION_TO_NIF(func);
                        ctx->nif_call_arity = arity;
                        term return_value = nif->nif_ptr(ctx, arity, x_regs);
                        ctx->nif_call_arity = 0;
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC_INDEX_ARITY(return_value, orig_pc, mod, index, arity);
                        x_regs[0] = return_value;
                        if (ctx->heap.root->next) {
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                        }
                        break;
                    }
                    case ModuleFunction: {
                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);

                        ctx->cp = make_cp(mod, pc - code);
                        JUMP_TO_LABEL(jump->target, jump->label);

                        break;
                    }
#ifndef AVM_NO_JIT
                    case ModuleNativeFunction: {
                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);

                        ctx->cp = make_cp(mod, pc - code);
                        if (jump->target != mod) {
                            prev_mod = mod;
                            mod = jump->target;
                            code = mod->code->code;
                        }
                        native_pc = jump->entry_point;
                        continue;
                    }
#endif
                    case BIFFunctionType: {
                        const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
                        term return_value;
                        switch (arity) {
                            case 0:
                                return_value = bif->bif0_ptr(ctx);
                                break;
                            case 1:
                                return_value = bif->bif1_ptr(ctx, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = bif->bif2_ptr(ctx, 0, x_regs[0], x_regs[1]);
                                break;
                            case 3:
                                return_value = bif->bif3_ptr(ctx, 0, x_regs[0], x_regs[1], x_regs[2]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC(return_value, orig_pc);
                        x_regs[0] = return_value;

                        break;
                    }
                    case GCBIFFunctionType: {
                        // Support compilers < OTP28 that generate CALL_EXT
                        // for binary_to_(existing_)atom/1,2 and list_to_(existing_)atom/1
                        // functions.
                        // Regular CALL_EXTs to those functions are generated as well
                        // even on OTP28, so it is required to allow calling them using
                        // CALL_EXT even on OTP28: BIFs are used for try ... catch.
                        const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
                        term return_value;
                        switch (arity) {
                            case 1:
                                return_value = gcbif->gcbif1_ptr(ctx, 0, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = gcbif->gcbif2_ptr(ctx, 0, 0, x_regs[0], x_regs[1]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC(return_value, orig_pc);
                        x_regs[0] = return_value;

                        break;
                    }
                    default: {
                        fprintf(stderr, "Invalid function type %i at index: %" PRIu32 "\n", func->type, index);
                        AVM_ABORT();
                    }
                }

                break;
            }

            case OP_CALL_EXT_LAST: {
                // save pc in case of error
                const uint8_t *orig_pc = pc - 1;

                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live);
                    SCHEDULE_NEXT(mod, orig_pc);
                }
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t index;
                DECODE_LITERAL(index, pc);
                uint32_t n_words;
                DECODE_LITERAL(n_words, pc);

                TRACE("call_ext_last/3, arity=%i, index=%i, n_words=%i\n", arity, index, n_words);
                USED_BY_TRACE(arity);
                USED_BY_TRACE(n_words);

                TRACE_CALL_EXT(ctx, mod, "call_ext_last", index, arity);

                const struct ExportedFunction *func = module_resolve_function(mod, index, glb);
                if (IS_NULL_PTR(func)) {
                    // Name the unresolved import in the error, instead of the
                    // caller's module with undefined/0.
                    term unresolved_module, unresolved_function;
                    module_get_imported_function_module_and_name_atoms(mod, index, &unresolved_module, &unresolved_function);
                    RAISE_ERROR_MFA(UNDEF_ATOM, unresolved_module, unresolved_function, (int) arity);
                }

                switch (func->type) {
                    case LeafNIFFunctionType:
                    case NIFFunctionType: {
                        const struct Nif *nif = EXPORTED_FUNCTION_TO_NIF(func);
                        ctx->nif_call_arity = arity;
                        term return_value = nif->nif_ptr(ctx, arity, x_regs);
                        ctx->nif_call_arity = 0;
                        if (UNLIKELY(term_is_invalid_term(return_value) && context_get_flags(ctx, Trap))) {
                            // The process resumes in the caller of this
                            // function, so deallocate before returning to it.
                            // Errors need the frame.
                            ctx->cp = load_cp(ctx->e + n_words);
                            ctx->e += (n_words + CP_SIZE_IN_TERMS);
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        // We deallocate after (instead of before) as a
                        // workaround for issue
                        // https://github.com/erlang/otp/issues/7152

                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);

                        if (ctx->heap.root->next) {
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                        }
                        DO_RETURN();

                        break;
                    }
                    case ModuleFunction: {
                        // In the non-nif case, we can deallocate before
                        // (and it doesn't matter as the code below does
                        // not access ctx->e or ctx->cp)

                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);

                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
                        JUMP_TO_LABEL(jump->target, jump->label);

                        break;
                    }
#ifndef AVM_NO_JIT
                    case ModuleNativeFunction: {
                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);

                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);

                        if (jump->target != mod) {
                            prev_mod = mod;
                            mod = jump->target;
                            code = mod->code->code;
                        }
                        native_pc = jump->entry_point;
                        continue;
                    }
#endif
                    case BIFFunctionType: {
                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);

                        const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
                        term return_value;
                        switch (arity) {
                            case 0:
                                return_value = bif->bif0_ptr(ctx);
                                break;
                            case 1:
                                return_value = bif->bif1_ptr(ctx, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = bif->bif2_ptr(ctx, 0, x_regs[0], x_regs[1]);
                                break;
                            case 3:
                                return_value = bif->bif3_ptr(ctx, 0, x_regs[0], x_regs[1], x_regs[2]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        DO_RETURN();

                        break;
                    }
                    case GCBIFFunctionType: {
                        // Support compilers < OTP28 that generate CALL_EXT_LAST
                        // for binary_to_(existing_)atom/1,2 and list_to_(existing_)atom/1
                        // functions.
                        // Regular CALL_EXT_LASTs to those functions are generated as well
                        // even on OTP28, so it is required to allow calling them using
                        // CALL_EXT_LAST even on OTP28: BIFs are used for try ... catch.
                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);

                        const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
                        term return_value;
                        switch (arity) {
                            case 1:
                                return_value = gcbif->gcbif1_ptr(ctx, 0, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = gcbif->gcbif2_ptr(ctx, 0, 0, x_regs[0], x_regs[1]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        DO_RETURN();

                        break;
                    }
                    default: {
                        fprintf(stderr, "Invalid function type %i at index: %" PRIu32 "\n", func->type, index);
                        AVM_ABORT();
                    }
                }
                break;
            }

            case OP_BIF0: {
                uint32_t bif;
                DECODE_LITERAL(bif, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bif0/2 bif=%i, dreg=%c%i\n", bif, T_DEST_REG(dreg));

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                BifImpl0 func = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif0_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx);

                WRITE_REGISTER(dreg, ret);
                break;
            }

            case OP_BIF1: {
                uint32_t fail_label;
                DECODE_LABEL(fail_label, pc);
                uint32_t bif;
                DECODE_LITERAL(bif, pc);
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bif1/2 bif=%i, fail=%i, dreg=%c%i\n", bif, fail_label, T_DEST_REG(dreg));

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                BifImpl1 func = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif1_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx, fail_label, arg1);
                if (UNLIKELY(term_is_invalid_term(ret))) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                        break;
                    } else {
                        HANDLE_ERROR();
                    }
                }

                WRITE_REGISTER(dreg, ret);
                break;
            }

            case OP_BIF2: {
                uint32_t fail_label;
                DECODE_LABEL(fail_label, pc);
                uint32_t bif;
                DECODE_LITERAL(bif, pc);
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bif2/2 bif=%i, fail=%i, dreg=%c%i\n", bif, fail_label, T_DEST_REG(dreg));

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                BifImpl2 func = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif2_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx, fail_label, arg1, arg2);
                if (UNLIKELY(term_is_invalid_term(ret))) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                        break;
                    } else {
                        HANDLE_ERROR();
                    }
                }

                WRITE_REGISTER(dreg, ret);
                break;
            }

            case OP_ALLOCATE: {
                uint32_t stack_need;
                DECODE_LITERAL(stack_need, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                TRACE("allocate/2 stack_need=%i, live=%i\n", stack_need, live);

                if (ctx->heap.root->next || ((ctx->heap.heap_ptr > ctx->e - (stack_need + CP_SIZE_IN_TERMS)))) {
                    TRIM_LIVE_REGS(live);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, stack_need + CP_SIZE_IN_TERMS, live, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                ctx->e -= stack_need + CP_SIZE_IN_TERMS;
                store_cp(ctx->e + stack_need, ctx->cp);
                break;
            }

            case OP_ALLOCATE_HEAP: {
                uint32_t stack_need;
                DECODE_LITERAL(stack_need, pc);
                uint32_t heap_need;
                DECODE_ALLOCATOR_LIST(heap_need, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                TRACE("allocate_heap/2 stack_need=%i, heap_need=%i, live=%i\n", stack_need, heap_need, live);

                if (ctx->heap.root->next || ((ctx->heap.heap_ptr + heap_need) > ctx->e - (stack_need + CP_SIZE_IN_TERMS))) {
                    TRIM_LIVE_REGS(live);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need + stack_need + CP_SIZE_IN_TERMS, live, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                ctx->e -= stack_need + CP_SIZE_IN_TERMS;
                store_cp(ctx->e + stack_need, ctx->cp);
                break;
            }

            case OP_TEST_HEAP: {
                uint32_t heap_need;
                DECODE_ALLOCATOR_LIST(heap_need, pc);
                uint32_t live_registers;
                DECODE_LITERAL(live_registers, pc);

                TRACE("test_heap/2 heap_need=%i, live_registers=%i\n", heap_need, live_registers);

                size_t heap_free = context_avail_free_memory(ctx);
                // if we need more heap space than is currently free, then try to GC the needed space
                if (heap_free < heap_need) {
                    TRIM_LIVE_REGS(live_registers);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need, live_registers, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    // otherwise, there is enough space for the needed heap, but there might
                    // more more than necessary.  In that case, try to shrink the heap,
                    // unless it was already tried since the last collection. (A smaller
                    // heap_need can make it worth shrinking later; missing that merely
                    // defers it to the next collection.)
                } else if (heap_free > heap_need * HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF && ctx->heap_slack_limit != HEAP_SLACK_LIMIT_CHECKED) {
                    TRIM_LIVE_REGS(live_registers);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need * (HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF / 2), live_registers, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        TRACE("Unable to ensure free memory.  heap_need=%i\n", heap_need);
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
                }
                break;
            }

            case OP_DEALLOCATE: {
                uint32_t n_words;
                DECODE_LITERAL(n_words, pc);

                TRACE("deallocate/1 n_words=%i\n", n_words);

                DEBUG_DUMP_STACK(ctx);

                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += n_words + CP_SIZE_IN_TERMS;
                DEBUG_DUMP_STACK(ctx);
                // Hopefully, we only need x[0]
                // Functions can return with fragments many times in a time slice:
                // do not force a full sweep, that would collapse the old generation
                // each time, unlike merge_fragments_in_call. This is also true of
                // the merges after calls of native functions.
                if (ctx->heap.root->next) {
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                break;
            }

            case OP_RETURN: {
                TRACE("return/0\n");

                TRACE_RETURN(ctx);

                if (cp_is_terminate(ctx->cp)) {
                    return 0;
                }

                DO_RETURN();
                break;
            }

            case OP_SEND: {

                term recipient_term = x_regs[0];
                if (UNLIKELY(term_is_external_pid(recipient_term) || term_is_tuple(recipient_term))) {
                    term return_value = dist_send_message(recipient_term, x_regs[1], ctx);
                    if (UNLIKELY(term_is_invalid_term(return_value))) {
                        HANDLE_ERROR();
                    }
                    x_regs[0] = return_value;
                } else {
                    if (term_is_atom(recipient_term)) {
                        recipient_term = get_registered_process_cached(ctx->global, &scheduler_caches, term_to_atom_index(recipient_term));
                        if (UNLIKELY(recipient_term == UNDEFINED_ATOM)) {
                            RAISE_ERROR(BADARG_ATOM);
                        }
                    }

                    int local_process_id;
                    if (term_is_local_pid_or_port(recipient_term)) {
                        local_process_id = term_to_local_process_id(recipient_term);
                        TRACE("send/0 target_pid=%i\n", local_process_id);
                        TRACE_SEND(ctx, x_regs[0], x_regs[1]);
                        globalcontext_send_message(ctx->global, local_process_id, x_regs[1]);
                    } else if (UNLIKELY(!term_is_reference(recipient_term))) {
                        RAISE_ERROR(BADARG_ATOM);
                    } else if (term_is_process_reference(recipient_term)) {
                        int32_t target_process_id = term_process_ref_to_process_id(recipient_term);
                        TRACE("send/0 target_pid=%i\n", target_process_id);
                        TRACE_SEND(ctx, x_regs[0], x_regs[1]);
                        globalcontext_send_message_to_alias(ctx->global, target_process_id, recipient_term, x_regs[1]);
                    }
                    // Silently dropped, as OTP does for a send to a non-active-alias reference.
                    // Outbound distributed aliases are unsupported.
                    x_regs[0] = x_regs[1];
                }
                break;
            }

            case OP_REMOVE_MESSAGE: {
                TRACE("remove_message/0\n");

                if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired)) {
                    scheduler_cancel_timeout(ctx);
                }
                PROCESS_SIGNAL_MESSAGES(true);
                const HeapFragment *previous = ctx->heap.root->next;
                mailbox_remove_message(&ctx->mailbox, &ctx->heap);
                context_fragment_maybe_attached(ctx, previous);
                ctx->mailbox.receive_has_match_clauses = false;
                // Cannot GC now as remove_message is GC neutral
                break;
            }

            case OP_TIMEOUT: {
                TRACE("timeout/0\n");

                context_update_flags(ctx, ~WaitingTimeoutExpired, NoFlags);
                mailbox_receive_end(&ctx->mailbox);
                break;
            }

            case OP_LOOP_REC: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("loop_rec/2, dreg=%c%i\n", T_DEST_REG(dreg));

                ctx->mailbox.receive_has_match_clauses = true;
                term ret;
                PROCESS_SIGNAL_MESSAGES(false);
                if (mailbox_peek(ctx, &ret)) {
                    TRACE_RECEIVE(ctx, ret);

                    WRITE_REGISTER(dreg, ret);
                } else {
                    JUMP_TO_ADDRESS(mod->labels[label]);
                }
                break;
            }

            case OP_LOOP_REC_END: {
                uint32_t label;
                DECODE_LABEL(label, pc);

                TRACE("loop_rec_end/1 label=%i\n", label);

                PROCESS_SIGNAL_MESSAGES(false);
                mailbox_next(&ctx->mailbox);
                pc = mod->labels[label];
                break;
            }

            case OP_WAIT: {
                uint32_t label;
                DECODE_LABEL(label, pc)

                TRACE("wait/1\n");

                // When a message is sent, process is moved to ready list
                // after message is enqueued. So we always schedule out
                // when executing wait/1 and process will be scheduled in
                // and the outer list will be processed.
                ctx->waits_in_receive = true;
                SCHEDULE_WAIT(mod, mod->labels[label]);
                break;
            }

            case OP_WAIT_TIMEOUT: {
                // PC for wait_timeout_trap_handler, just before label
                const uint8_t *saved_pc = pc;
                uint32_t label;
                DECODE_LABEL(label, pc)
                term timeout;
                DECODE_COMPACT_TERM(timeout, pc)

                avm_int64_t t = 0;
                if (term_is_any_integer(timeout)) {
                    t = term_maybe_unbox_int64(timeout);
                    if (UNLIKELY(t < 0)) {
                        RAISE_ERROR(TIMEOUT_VALUE_ATOM);
                    }
                } else if (UNLIKELY(timeout != INFINITY_ATOM)) {
                    RAISE_ERROR(TIMEOUT_VALUE_ATOM);
                }
                TRACE("wait_timeout/2, label: %i, timeout: %li\n", label, (long int) t);

                PROCESS_SIGNAL_MESSAGES(false);
                int needs_to_wait = 0;
                if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired) == 0) {
                    if (timeout != INFINITY_ATOM) {
                        scheduler_set_timeout(ctx, t);
                    }
                    needs_to_wait = 1;
                } else if (context_get_flags(ctx, WaitingTimeout) != 0) {
                    needs_to_wait = 1;
                }
                // else: WaitingTimeoutExpired -- fall through to timeout.
                // Any messages in the mailbox are left for the next receive.

                if (needs_to_wait) {
                    // Signal processing may have moved messages to the inner
                    // list. If there are match clauses (loop_rec was
                    // executed), jump to loop_rec to scan them.
                    if (ctx->mailbox.receive_has_match_clauses && mailbox_has_next(&ctx->mailbox)) {
                        JUMP_TO_ADDRESS(mod->labels[label]);
                    }
                    ctx->waiting_with_timeout = true;
                    ctx->waits_in_receive = true;
                    SCHEDULE_WAIT(mod, saved_pc);
                }

                break;
            }

            wait_timeout_trap_handler: {
                // Redo the offset computation and refetch the label
                int label;
                DECODE_LABEL(label, pc)
                term timeout;
                DECODE_COMPACT_TERM(timeout, pc)
                TRACE("wait_timeout_trap_handler, label: %i\n", label);
                PROCESS_SIGNAL_MESSAGES(false);
                if (context_get_flags(ctx, WaitingTimeoutExpired)) {
                    // Timer expired -- fall through to timeout.
                    // Any messages in the mailbox are left for the next receive.
                    ctx->waiting_with_timeout = false;
                } else {
                    if (UNLIKELY(!mailbox_has_next(&ctx->mailbox))) {
                        // No message is here.
                        // We were signaled for another reason.
                        ctx->waits_in_receive = true;
                        ctx = scheduler_wait(ctx);
                        goto schedule_in;
                    } else {
                        ctx->waiting_with_timeout = false;
                        JUMP_TO_ADDRESS(mod->labels[label]);
                    }
                }
                break;
            }

            case OP_IS_LT: {
                uint32_t label;
                DECODE_LABEL(label, pc);
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);

                TRACE("is_lt/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, TermCompareNoOpts, ctx->global);
                if (result & (TermGreaterThan | TermEquals)) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_GE: {
                uint32_t label;
                DECODE_LABEL(label, pc);
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);

                TRACE("is_ge/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, TermCompareNoOpts, ctx->global);
                if (result == TermLessThan) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_EQUAL: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc)

                TRACE("is_equal/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, (TermCompareOpts) (TermCompareNoOpts | TermCompareEqualOnly), ctx->global);
                if (result & (TermLessThan | TermGreaterThan)) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_NOT_EQUAL: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc)

                TRACE("is_not_equal/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, (TermCompareOpts) (TermCompareNoOpts | TermCompareEqualOnly), ctx->global);
                if (result == TermEquals) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_EQ_EXACT: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc)

                TRACE("is_eq_exact/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, (TermCompareOpts) (TermCompareExact | TermCompareEqualOnly), ctx->global);
                if (result & (TermLessThan | TermGreaterThan)) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_NOT_EQ_EXACT: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc)

                TRACE("is_not_eq_exact/3, label=%" PRIu32 ", arg1=%" TERM_X_FMT ", arg2=%" TERM_X_FMT "\n", label, arg1, arg2);

                TermCompareResult result = term_compare(arg1, arg2, (TermCompareOpts) (TermCompareExact | TermCompareEqualOnly), ctx->global);
                if (result == TermEquals) {
                    pc = mod->labels[label];
                } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                break;
            }

            case OP_IS_INTEGER: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_integer/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_any_integer(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_FLOAT: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_float/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_float(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_NUMBER: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_number/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_number(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_BINARY: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_binary/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_binary(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_LIST: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_list/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_list(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_NONEMPTY_LIST: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_nonempty_list/2, label=%" PRIu32 ", arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_nonempty_list(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_NIL: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_nil/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_nil(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_ATOM: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_atom/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_atom(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_PID: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_pid/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_pid(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_REFERENCE: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_reference/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_reference(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_PORT: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_port/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_port(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_TUPLE: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_tuple/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_tuple(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_TEST_ARITY: {
                uint32_t label;
                DECODE_LABEL(label, pc);
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc);
                uint32_t arity;
                DECODE_LITERAL(arity, pc);

                TRACE("test_arity/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                assert(term_is_tuple(arg1));
                if ((uint32_t) term_get_tuple_arity(arg1) != arity) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_SELECT_VAL: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc)
                uint32_t default_label;
                DECODE_LABEL(default_label, pc)
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t size;
                DECODE_LITERAL(size, pc)

                TRACE("select_val/3, default_label=%i, vals=%i\n", default_label, size);

                const uint8_t *jump_to_address = NULL;

                for (uint32_t j = 0; j < size / 2; j++) {
                    term cmp_value;
                    DECODE_COMPACT_TERM(cmp_value, pc)
                    uint32_t jmp_label;
                    DECODE_LABEL(jmp_label, pc)

                    if (!jump_to_address) {
                        TermCompareResult result = term_compare(src_value, cmp_value,
                            (TermCompareOpts) (TermCompareExact | TermCompareEqualOnly), ctx->global);
                        if (result == TermEquals) {
                            jump_to_address = mod->labels[jmp_label];
                        } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                        }
                    }
                }

                if (!jump_to_address) {
                    JUMP_TO_ADDRESS(mod->labels[default_label]);
                } else {
                    JUMP_TO_ADDRESS(jump_to_address);
                }
                break;
            }

            case OP_SELECT_TUPLE_ARITY: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc)
                uint32_t default_label;
                DECODE_LABEL(default_label, pc)
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t size;
                DECODE_LITERAL(size, pc)

                TRACE("select_tuple_arity/3, default_label=%i, vals=%i\n", default_label, size);

                const uint8_t *jump_to_address = NULL;

                assert(term_is_tuple(src_value));
                int arity = term_get_tuple_arity(src_value);

                for (uint32_t j = 0; j < size / 2; j++) {
                    uint32_t cmp_value;
                    DECODE_LITERAL(cmp_value, pc)
                    uint32_t jmp_label;
                    DECODE_LABEL(jmp_label, pc)

                    if (!jump_to_address && ((uint32_t) arity == cmp_value)) {
                        jump_to_address = mod->labels[jmp_label];
                    }
                }

                if (!jump_to_address) {
                    JUMP_TO_ADDRESS(mod->labels[default_label]);
                } else {
                    JUMP_TO_ADDRESS(jump_to_address);
                }
                break;
            }

            case OP_JUMP: {
                uint32_t label;
                DECODE_LABEL(label, pc)

                TRACE("jump/1 label=%i\n", label);

                remaining_reductions--;
                if (LIKELY(remaining_reductions)) {
                    JUMP_TO_ADDRESS(mod->labels[label]);
                } else if (ctx->heap.root->next && ctx->fragments_size > FRAGMENTS_MERGE_THRESHOLD
                    && scheduler_caches.jumps_without_yield < DEFAULT_REDUCTIONS_AMOUNT) {
                    // Go on until the next call, that merges the fragments: see
                    // jit_schedule_next_cp
                    scheduler_caches.jumps_without_yield++;
                    remaining_reductions = 1;
                    JUMP_TO_ADDRESS(mod->labels[label]);
                } else {
                    scheduler_caches.jumps_without_yield = 0;
                    SCHEDULE_NEXT(mod, mod->labels[label]);
                }
                break;
            }

            case OP_MOVE: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("move/2 %" TERM_X_FMT ", %c%i\n", src_value, T_DEST_REG(dreg));

                WRITE_REGISTER(dreg, src_value);

                break;
            }

            case OP_GET_LIST: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc)
                DEST_REGISTER(head_dreg);
                DECODE_DEST_REGISTER(head_dreg, pc);
                DEST_REGISTER(tail_dreg);
                DECODE_DEST_REGISTER(tail_dreg, pc);

                TRACE("get_list/3 %" TERM_X_FMT ", %c%i, %c%i\n", src_value, T_DEST_REG(head_dreg), T_DEST_REG(tail_dreg));

                term *list_ptr = term_get_list_ptr(src_value);

                WRITE_REGISTER(head_dreg, list_ptr[LIST_HEAD_INDEX]);
                WRITE_REGISTER(tail_dreg, list_ptr[LIST_TAIL_INDEX]);

                break;
            }

            case OP_GET_TUPLE_ELEMENT: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc);
                uint32_t element;
                DECODE_LITERAL(element, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("get_tuple_element/2, element=%i, dest=%c%i\n", element, T_DEST_REG(dreg));

                if (UNLIKELY(!term_is_tuple(src_value) || (element >= (uint32_t) term_get_tuple_arity(src_value)))) {
                    AVM_ABORT();
                }

                term t = term_get_tuple_element(src_value, element);
                WRITE_REGISTER(dreg, t);

                break;
            }

            case OP_SET_TUPLE_ELEMENT: {
                term new_element;
                DECODE_COMPACT_TERM(new_element, pc);
                term tuple;
                DECODE_COMPACT_TERM(tuple, pc);
                uint32_t position;
                DECODE_LITERAL(position, pc);

                TRACE("set_tuple_element/2\n");

                if (UNLIKELY(!term_is_tuple(tuple) || (position >= (uint32_t) term_get_tuple_arity(tuple)))) {
                    AVM_ABORT();
                }

                // No write barrier: the compiler emits set_tuple_element only
                // right after the tuple's creation, with no possible GC in
                // between (use_set_tuple_element in beam_ssa_pre_codegen), so
                // the tuple cannot be in the old generation.
                term_put_tuple_element(tuple, position, new_element);

                break;
            }

            case OP_PUT_LIST: {

                term head;
                DECODE_COMPACT_TERM(head, pc);
                term tail;
                DECODE_COMPACT_TERM(tail, pc);

                term *list_elem = term_list_alloc(&ctx->heap);

                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("put_list/3 dreg=%c%i\n", T_DEST_REG(dreg));
                term t = term_list_init_prepend(list_elem, head, tail);
                WRITE_REGISTER(dreg, t);
                break;
            }

            case OP_BADMATCH: {
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("badmatch/1, v=0x%" TERM_X_FMT "\n", arg1);

                // We can gc as we are raising
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &arg1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(new_error_tuple, 0, BADMATCH_ATOM);
                term_put_tuple_element(new_error_tuple, 1, arg1);

                RAISE_ERROR(new_error_tuple);
                break;
            }

            case OP_IF_END: {
                TRACE("if_end/0\n");

                RAISE_ERROR(IF_CLAUSE_ATOM);
                break;
            }

            case OP_CASE_END: {
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("case_end/1, v=0x%" TERM_X_FMT "\n", arg1);

                // We can gc as we are raising
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &arg1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(new_error_tuple, 0, CASE_CLAUSE_ATOM);
                term_put_tuple_element(new_error_tuple, 1, arg1);

                RAISE_ERROR(new_error_tuple);
                break;
            }

            case OP_CALL_FUN: {
                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live + 1);
                    SCHEDULE_NEXT(mod, pc - 1);
                }
                uint32_t args_count;
                DECODE_LITERAL(args_count, pc)

                TRACE("call_fun/1, args_count=%i\n", args_count);

                term fun;
                READ_ANY_XREG(fun, args_count);
                if (UNLIKELY(!term_is_function(fun))) {
                    // We can gc as we are raising
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &fun, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                    term_put_tuple_element(new_error_tuple, 0, BADFUN_ATOM);
                    term_put_tuple_element(new_error_tuple, 1, fun);
                    RAISE_ERROR(new_error_tuple);
                }

                CALL_FUN(fun, args_count)

                break;
            }

            case OP_IS_FUNCTION: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_function/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_function(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_CALL_EXT_ONLY: {
                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live);
                    SCHEDULE_NEXT(mod, pc - 1);
                }
                uint32_t arity;
                DECODE_LITERAL(arity, pc);
                uint32_t index;
                DECODE_LITERAL(index, pc);

                TRACE("call_ext_only/2, arity=%i, index=%i\n", arity, index);
                USED_BY_TRACE(arity);
                TRACE_CALL_EXT(ctx, mod, "call_ext_only", index, arity);

                const struct ExportedFunction *func = module_resolve_function(mod, index, glb);
                if (IS_NULL_PTR(func)) {
                    // Name the unresolved import in the error, instead of the
                    // caller's module with undefined/0.
                    term unresolved_module, unresolved_function;
                    module_get_imported_function_module_and_name_atoms(mod, index, &unresolved_module, &unresolved_function);
                    RAISE_ERROR_MFA(UNDEF_ATOM, unresolved_module, unresolved_function, (int) arity);
                }

                switch (func->type) {
                    case LeafNIFFunctionType:
                    case NIFFunctionType: {
                        const struct Nif *nif = EXPORTED_FUNCTION_TO_NIF(func);
                        ctx->nif_call_arity = arity;
                        term return_value = nif->nif_ptr(ctx, arity, x_regs);
                        ctx->nif_call_arity = 0;
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        if (ctx->heap.root->next) {
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                        }
                        if (cp_is_terminate(ctx->cp)) {
                            return 0;
                        }

                        DO_RETURN();

                        break;
                    }
                    case ModuleFunction: {
                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
                        JUMP_TO_LABEL(jump->target, jump->label);

                        break;
                    }
#ifndef AVM_NO_JIT
                    case ModuleNativeFunction: {
                        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);

                        if (jump->target != mod) {
                            prev_mod = mod;
                            mod = jump->target;
                            code = mod->code->code;
                        }
                        native_pc = jump->entry_point;
                        continue;
                    }
#endif
                    case BIFFunctionType: {
                        const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
                        term return_value;
                        switch (arity) {
                            case 0:
                                return_value = bif->bif0_ptr(ctx);
                                break;
                            case 1:
                                return_value = bif->bif1_ptr(ctx, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = bif->bif2_ptr(ctx, 0, x_regs[0], x_regs[1]);
                                break;
                            case 3:
                                return_value = bif->bif3_ptr(ctx, 0, x_regs[0], x_regs[1], x_regs[2]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        DO_RETURN();

                        break;
                    }
                    case GCBIFFunctionType: {
                        // Support compilers < OTP28 that generate CALL_EXT_ONLY
                        // for binary_to_(existing_)atom/1,2 and list_to_(existing_)atom/1
                        // functions.
                        // Regular CALL_EXT_ONLYs to those functions are generated as well
                        // even on OTP28, so it is required to allow calling them using
                        // CALL_EXT_ONLY even on OTP28: BIFs are used for try ... catch.
                        const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
                        term return_value;
                        switch (arity) {
                            case 1:
                                return_value = gcbif->gcbif1_ptr(ctx, 0, 0, x_regs[0]);
                                break;
                            case 2:
                                return_value = gcbif->gcbif2_ptr(ctx, 0, 0, x_regs[0], x_regs[1]);
                                break;
                            default:
                                fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", arity);
                                AVM_ABORT();
                        }
                        PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value);
                        x_regs[0] = return_value;

                        DO_RETURN();

                        break;
                    }
                    default: {
                        AVM_ABORT();
                    }
                }

                break;
            }

            case OP_TRY: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                uint32_t label;
                DECODE_LABEL(label, pc)

                TRACE("try/2, label=%i, reg=%c%i\n", label, T_DEST_REG(dreg));

                term catch_term = module_term_from_catch_label(mod, label);
                WRITE_REGISTER(dreg, catch_term);
                break;
            }

            case OP_TRY_END: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("try_end/1, reg=%c%i\n", T_DEST_REG(dreg));

                WRITE_REGISTER(dreg, term_nil());
                break;
            }

            case OP_TRY_CASE: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("try_case/1, reg=%c%i\n", T_DEST_REG(dreg));

                // clears the catch value on stack
                WRITE_REGISTER(dreg, term_nil());

                context_clear_exception(ctx);
                break;
            }

            case OP_TRY_CASE_END: {
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("try_case_end/1, val=%" TERM_X_FMT "\n", arg1);

                // We can gc as we are raising
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &arg1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(new_error_tuple, 0, TRY_CLAUSE_ATOM);
                term_put_tuple_element(new_error_tuple, 1, arg1);

                RAISE_ERROR(new_error_tuple);
                break;
            }

            case OP_RAISE: {
                term stacktrace;
                DECODE_COMPACT_TERM(stacktrace, pc);
                term exc_value;
                DECODE_COMPACT_TERM(exc_value, pc);

                TRACE("raise/2 stacktrace=0x%" TERM_X_FMT " exc_value=0x%" TERM_X_FMT "\n", stacktrace, exc_value);
                context_set_exception_class(ctx, stacktrace_exception_class(stacktrace));
                ctx->exception_reason = exc_value;
                ctx->exception_stacktrace = stacktrace;
                goto handle_error;

                break;
            }

            case OP_CATCH: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                uint32_t label;
                DECODE_LABEL(label, pc)

                TRACE("catch/2, label=%i, reg=%c%i\n", label, T_DEST_REG(dreg));

                term catch_term = module_term_from_catch_label(mod, label);
                WRITE_REGISTER(dreg, catch_term);
                break;
            }

            case OP_CATCH_END: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("catch_end/1, reg=%c%i\n", T_DEST_REG(dreg));

                WRITE_REGISTER(dreg, term_nil());
                // C.f. https://www.erlang.org/doc/reference_manual/expressions.html#catch-and-throw
                if (context_has_pending_exception(ctx)) {
                    switch (term_to_atom_index(context_exception_class(ctx))) {
                        case THROW_ATOM_INDEX:
                            x_regs[0] = x_regs[1];
                            break;

                        case ERROR_ATOM_INDEX: {
                            x_regs[2] = stacktrace_build(ctx, &x_regs[2], 3);
                            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) * 2, 2, x_regs + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            term reason_tuple = term_alloc_tuple(2, &ctx->heap);
                            term_put_tuple_element(reason_tuple, 0, x_regs[1]);
                            term_put_tuple_element(reason_tuple, 1, x_regs[2]);
                            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
                            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
                            term_put_tuple_element(exit_tuple, 1, reason_tuple);
                            x_regs[0] = exit_tuple;

                            break;
                        }
                        case LOWERCASE_EXIT_ATOM_INDEX: {
                            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, x_regs + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
                            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
                            term_put_tuple_element(exit_tuple, 1, x_regs[1]);
                            x_regs[0] = exit_tuple;

                            break;
                        }
                    }
                    context_clear_exception(ctx);
                }
                break;
            }

#if SUPPORT_COMPILER_OPT_NO_BS_CREATE_BIN
            case OP_BS_ADD: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src1;
                DECODE_COMPACT_TERM(src1, pc);
                term src2;
                DECODE_COMPACT_TERM(src2, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                VERIFY_IS_INTEGER(src1, "bs_add", fail);
                VERIFY_IS_INTEGER(src2, "bs_add", fail);
                avm_int_t src1_val = term_to_int(src1);
                avm_int_t src2_val = term_to_int(src2);

                TRACE("bs_add/5, fail=%i src1=" AVM_INT_FMT " src2=" AVM_INT_FMT " unit=%u dreg=%c%i\n", fail, src1_val, src2_val, (unsigned) unit, T_DEST_REG(dreg));

                if (UNLIKELY(src1_val < 0 || src2_val < 0)) {
                    if (fail == 0) {
                        RAISE_ERROR(BADARG_ATOM);
                    } else {
                        JUMP_TO_LABEL(mod, fail);
                    }
                }
                size_t bs_add_total = (size_t) src1_val;
                if (LIKELY(unit == 0 || (size_t) src2_val <= (size_t) MAX_NOT_BOXED_INT / unit)) {
                    bs_add_total += (size_t) src2_val * unit;
                } else {
                    bs_add_total = (size_t) MAX_NOT_BOXED_INT + 1;
                }
                if (UNLIKELY(bs_add_total > (size_t) MAX_NOT_BOXED_INT)) {
                    if (fail == 0) {
                        RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                    } else {
                        JUMP_TO_LABEL(mod, fail);
                    }
                }

                WRITE_REGISTER(dreg, term_from_int((avm_int_t) bs_add_total));
                break;
            }

            case OP_BS_INIT_BITS: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t words;
                DECODE_ALLOCATOR_LIST(words, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc)
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);

                VERIFY_IS_INTEGER(size, "bs_init_bits", 0);
                avm_int_t size_val = term_to_int(size);
                if (UNLIKELY(size_val < 0)) {
                    TRACE("bs_init_bits: size_val (" AVM_INT_FMT ") is negative\n", size_val);
                    RAISE_ERROR(BADARG_ATOM);
                }
                if (flags_value != 0) {
                    TRACE("bs_init_bits: neither signed nor native or little endian encoding supported.\n");
                    RAISE_ERROR(UNSUPPORTED_ATOM);
                }

                TRACE("bs_init_bits/6, fail=%i size=" AVM_INT_FMT " words=%u live=%u dreg=%c%i\n", fail, size_val, (unsigned) words, (unsigned) live, T_DEST_REG_GC_SAFE(dreg));

                // A non-byte-aligned total size yields a bitstring
                size_t bs_total_bits = (size_t) size_val;
                size_t bs_total_bytes = (bs_total_bits + 7) / 8;
                size_t bs_trailing_bits = bs_total_bits % 8;
                size_t bs_heap_size = words + term_binary_heap_size(bs_total_bytes);
                if (bs_trailing_bits != 0) {
                    bs_heap_size += TERM_BOXED_SUB_BINARY_SIZE;
                }
                TRIM_LIVE_REGS(live);
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, bs_heap_size, live, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term t = term_create_empty_binary(bs_total_bytes, &ctx->heap, ctx->global);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                ctx->bs = t;
                ctx->bs_offset = 0;

                if (bs_trailing_bits != 0) {
                    t = term_alloc_sub_binary_bits(t, 0, bs_total_bits / 8, (uint8_t) bs_trailing_bits, &ctx->heap);
                }
                WRITE_REGISTER_GC_SAFE(dreg, t);
                break;
            }

            case OP_BS_APPEND: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t extra;
                DECODE_ALLOCATOR_LIST(extra, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                term src;
                DECODE_COMPACT_TERM(src, pc)
                term flags;
                UNUSED(flags);
                DECODE_COMPACT_TERM(flags, pc)
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);

                VERIFY_IS_BITSTRING(src, "bs_append", 0);
                VERIFY_IS_INTEGER(size, "bs_append", 0);
                avm_int_t size_val = term_to_int(size);

                if (UNLIKELY(size_val < 0)) {
                    TRACE("bs_append: size_val (" AVM_INT_FMT ") is negative\n", size_val);
                    RAISE_ERROR(BADARG_ATOM);
                }

                size_t src_bits = term_bit_size(src);
                if (UNLIKELY(unit == 0 || (src_bits % unit) != 0)) {
                    TRACE("bs_append: source bit size (%zu) is not a multiple of unit %u\n", src_bits, (unsigned) unit);
                    RAISE_ERROR(BADARG_ATOM);
                }

                // As in bs_create_bin, an unrepresentable total is system_limit
                if (UNLIKELY(src_bits > SIZE_MAX - (size_t) size_val)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t bs_total_bits = src_bits + (size_t) size_val;
                if (UNLIKELY(bs_total_bits > SIZE_MAX - 7)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t bs_total_bytes = (bs_total_bits + 7) / 8;
                if (UNLIKELY(bs_total_bytes > TERM_MAX_BINARY_SIZE)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t bs_trailing_bits = bs_total_bits % 8;
                size_t bs_heap_size = extra + term_binary_heap_size(bs_total_bytes);
                if (bs_trailing_bits != 0) {
                    bs_heap_size += TERM_BOXED_SUB_BINARY_SIZE;
                }
                TRIM_LIVE_REGS(live);
                x_regs[live] = src;
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, bs_heap_size, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                TRACE("bs_append/8, fail=%u size=" AVM_INT_FMT " unit=%u src=0x%" TERM_X_FMT " dreg=%c%i\n", (unsigned) fail, size_val, (unsigned) unit, src, T_DEST_REG_GC_SAFE(dreg));
                src = x_regs[live];
                term t = term_create_empty_binary(bs_total_bytes, &ctx->heap, ctx->global);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                bitstring_copy_bits((uint8_t *) term_binary_data(t), 0, (const uint8_t *) term_binary_data(src), src_bits);

                ctx->bs = t;
                ctx->bs_offset = src_bits;

                if (bs_trailing_bits != 0) {
                    t = term_alloc_sub_binary_bits(t, 0, bs_total_bits / 8, (uint8_t) bs_trailing_bits, &ctx->heap);
                }
                WRITE_REGISTER_GC_SAFE(dreg, t);
                break;
            }

            case OP_BS_PRIVATE_APPEND: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                term src;
                DECODE_COMPACT_TERM(src, pc)
                term flags;
                UNUSED(flags);
                DECODE_COMPACT_TERM(flags, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                VERIFY_IS_BITSTRING(src, "bs_private_append", 0);
                VERIFY_IS_INTEGER(size, "bs_private_append", 0);
                avm_int_t size_val = term_to_int(size);

                if (UNLIKELY(size_val < 0)) {
                    TRACE("bs_private_append: size_val (%li) is negative\n", (long int) size_val);
                    RAISE_ERROR(BADARG_ATOM);
                }

                size_t src_bits = term_bit_size(src);
                if (UNLIKELY(unit == 0 || (src_bits % unit) != 0)) {
                    TRACE("bs_private_append: source bit size (%zu) is not a multiple of unit %u\n", src_bits, (unsigned) unit);
                    RAISE_ERROR(BADARG_ATOM);
                }

                // As in bs_create_bin, an unrepresentable total is system_limit
                if (UNLIKELY(src_bits > SIZE_MAX - (size_t) size_val)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t bs_total_bits = src_bits + (size_t) size_val;
                if (UNLIKELY(bs_total_bits > SIZE_MAX - 7)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t bs_total_bytes = (bs_total_bits + 7) / 8;
                if (UNLIKELY(bs_total_bytes > TERM_MAX_BINARY_SIZE)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }

                term t = bitstring_private_append(ctx, src, bs_total_bits);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                TRACE("bs_private_append/6, fail=%u size=" AVM_INT_FMT " unit=%u src=0x%" TERM_X_FMT " dreg=%c%i\n", (unsigned) fail, size_val, (unsigned) unit, src, T_DEST_REG(dreg));
                WRITE_REGISTER(dreg, t);
                break;
            }

            case OP_BS_PUT_INTEGER: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);

                VERIFY_IS_ANY_INTEGER(src, "bs_put_integer", 0);
                VERIFY_IS_INTEGER(size, "bs_put_integer", 0);

                avm_int_t size_value = term_to_int(size);
                if (UNLIKELY(size_value < 0 || (unit != 0 && (size_t) size_value > SIZE_MAX / unit))) {
                    TRACE("bs_put_integer: invalid size\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                size_t field_bits = (size_t) size_value * (size_t) unit;

                if (term_is_int(src)
                    || term_boxed_size(src) <= BOXED_TERMS_REQUIRED_FOR_INT64) {
                    avm_int64_t src_value = term_maybe_unbox_int64(src);

                    TRACE("bs_put_integer/5, fail=%u size=" AVM_INT_FMT
                          " unit=%u flags=%x src=%i\n",
                        (unsigned) fail, size_value, (unsigned) unit, (int) flags_value,
                        (unsigned int) src_value);

                    bool result = bitstring_insert_integer(
                        ctx->bs, ctx->bs_offset, src_value, field_bits, flags_value);
                    if (UNLIKELY(!result)) {
                        TRACE("bs_put_integer: Failed to insert integer into binary\n");
                        RAISE_ERROR(BADARG_ATOM);
                    }
                } else {
                    const intn_digit_t *big_src_value = NULL;
                    size_t big_len = 0;
                    intn_integer_sign_t big_sign;

                    term_to_bigint(src, &big_src_value, &big_len, &big_sign);

                    if (UNLIKELY(!bitstring_insert_bigint(ctx->bs, ctx->bs_offset,
                            big_src_value, big_len, big_sign, field_bits, flags_value))) {
                        TRACE("bs_put_integer: Failed to insert big integer into binary\n");
                        RAISE_ERROR(BADARG_ATOM);
                    }
                }

                ctx->bs_offset += field_bits;
                break;
            }

            case OP_BS_PUT_BINARY: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);

                VERIFY_IS_BITSTRING(src, "bs_put_binary", 0);
                size_t src_bits = term_bit_size(src);
                size_t size_bits = 0;
                if (term_is_integer(size)) {
                    avm_int_t signed_size_value = term_to_int(size);
                    if (UNLIKELY(signed_size_value < 0)) {
                        TRACE("bs_put_binary: size is negative\n");
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    if (UNLIKELY(unit != 0 && (size_t) signed_size_value > src_bits / unit)) {
                        TRACE("bs_put_binary: size larger than the source bitstring\n");
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    size_bits = (size_t) signed_size_value * unit;
                } else if (size == ALL_ATOM) {
                    if (UNLIKELY(unit == 0 || (src_bits % unit) != 0)) {
                        TRACE("bs_put_binary: source bit size (%zu) is not a multiple of unit %u\n", src_bits, (unsigned) unit);
                        RAISE_ERROR(BADARG_ATOM);
                    }
                    size_bits = src_bits;
                } else {
                    TRACE("bs_put_binary: Unsupported size term type in put binary: %p\n", (void *) size);
                    RAISE_ERROR(BADARG_ATOM);
                }
                if (UNLIKELY(size_bits > src_bits)) {
                    TRACE("bs_put_binary: binary data size (%zu bits) larger than source binary size (%zu bits)\n", size_bits, src_bits);
                    RAISE_ERROR(BADARG_ATOM);
                }
                if (flags_value != 0) {
                    TRACE("bs_put_binary: neither signed nor native or little endian encoding supported.\n");
                    RAISE_ERROR(UNSUPPORTED_ATOM);
                }
                size_t bs_capacity_bits = term_binary_size(ctx->bs) * 8;
                if (UNLIKELY(ctx->bs_offset > bs_capacity_bits || bs_capacity_bits - ctx->bs_offset < size_bits)) {
                    TRACE("bs_put_binary: insufficient capacity to write binary\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                TRACE("bs_put_binary/5, fail=%u size=%zu bits unit=%u flags=%x src=0x%x\n", (unsigned) fail, size_bits, (unsigned) unit, (int) flags_value, (unsigned int) src);

                bitstring_copy_bits((uint8_t *) term_binary_data(ctx->bs), ctx->bs_offset, (const uint8_t *) term_binary_data(src), size_bits);
                ctx->bs_offset += size_bits;
                break;
            }

            case OP_BS_PUT_FLOAT: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term size;
                DECODE_COMPACT_TERM(size, pc)
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);

                avm_float_t float_value = 0;
                bool is_number = false;
                if (term_is_float(src)) {
                    float_value = term_to_float(src);
                    is_number = true;
                } else if (term_is_any_integer(src)) {
                    float_value = term_conv_to_float(src);
                    is_number = isfinite(float_value);
                }

                if (UNLIKELY(!is_number)) {
                    if (fail == 0) {
                        RAISE_ERROR(BADARG_ATOM);
                    } else {
                        JUMP_TO_LABEL(mod, fail);
                    }
                }

                avm_int_t signed_size_value = 64;
                if (size != term_nil()) {
                    VERIFY_IS_INTEGER(size, "bs_put_float", fail);
                    signed_size_value = term_to_int(size);
                }
                // The field width is Size * Unit bits and must be 16, 32 or 64;
                // validate and dispatch on the product, not on Size alone.
                avm_int_t total_size_value = signed_size_value * unit;
                if (UNLIKELY(total_size_value != 16 && total_size_value != 32 && total_size_value != 64)) {
                    if (fail == 0) {
                        RAISE_ERROR(BADARG_ATOM);
                    } else {
                        JUMP_TO_LABEL(mod, fail);
                    }
                }

                bool result;
                if (total_size_value == 16) {
                    result = bitstring_insert_f16(ctx->bs, ctx->bs_offset, float_value, flags_value);
                } else if (total_size_value == 32) {
                    result = bitstring_insert_f32(ctx->bs, ctx->bs_offset, float_value, flags_value);
                } else {
                    result = bitstring_insert_f64(ctx->bs, ctx->bs_offset, float_value, flags_value);
                }

                if (UNLIKELY(!result)) {
                    TRACE("bs_put_float: Failed to insert float into binary\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                ctx->bs_offset += total_size_value;
                break;
            }

            case OP_BS_PUT_STRING: {
                uint32_t size;
                DECODE_LITERAL(size, pc);
                uint32_t offset;
                DECODE_LITERAL(offset, pc);

                if (UNLIKELY(!term_is_bitstring(ctx->bs))) {
                    TRACE("bs_put_string: Bad state.  ctx->bs is not a binary.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                TRACE("bs_put_string/2, size=%u offset=%u\n", size, offset);

                size_t remaining = 0;
                const uint8_t *str = module_get_str(mod, offset, &remaining);
                if (IS_NULL_PTR(str)) {
                    TRACE("bs_put_string: Bad offset in strings table.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                size_t size_in_bits = (size_t) size * 8;
                if (UNLIKELY(!bs_put_fits(ctx, size_in_bits))) {
                    TRACE("bs_put_string: insufficient capacity to write string\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                uint8_t *dst = (uint8_t *) term_binary_data(ctx->bs);
                bitstring_copy_bits(dst, ctx->bs_offset, str, size_in_bits);
                ctx->bs_offset += size_in_bits;
                break;
            }

            case OP_BS_UTF8_SIZE: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                VERIFY_IS_INTEGER(src, "bs_utf8_size/3", 0);
                avm_int_t src_value = term_to_int(src);
                TRACE("bs_utf8_size/3 fail=%i src=0x%lx dreg=%c%i\n", fail, (long) src_value, T_DEST_REG(dreg));
                size_t utf8_size;
                if (UNLIKELY(!bitstring_utf8_size(src_value, &utf8_size))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
                WRITE_REGISTER(dreg, term_from_int(utf8_size));
                break;
            }

            case OP_BS_PUT_UTF8: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                uint32_t flags;
                DECODE_LITERAL(flags, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc)

                VERIFY_IS_INTEGER(src, "bs_put_utf8/3", 0);
                avm_int_t src_value = term_to_int(src);
                TRACE("bs_put_utf8/3 flags=%x, src=0x%lx\n", (int) flags, (long) src_value);
                if (UNLIKELY(!term_is_bitstring(ctx->bs))) {
                    TRACE("bs_put_utf8/3: Bad state.  ctx->bs is not a binary.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                size_t byte_size;
                if (UNLIKELY(!bitstring_utf8_size(src_value, &byte_size) || !bs_put_fits(ctx, byte_size * 8))) {
                    TRACE("bs_put_utf8/3: Invalid character or insufficient capacity\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                bool result = bitstring_insert_utf8(ctx->bs, ctx->bs_offset, src_value, &byte_size);
                if (UNLIKELY(!result)) {
                    TRACE("bs_put_utf8/3: Failed to insert character as utf8 into binary: %i\n", result);
                    RAISE_ERROR(BADARG_ATOM);
                }
                ctx->bs_offset += byte_size * 8;
                break;
            }

            case OP_BS_UTF16_SIZE: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc)
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                VERIFY_IS_INTEGER(src, "bs_utf16_size/3", 0);
                avm_int_t src_value = term_to_int(src);
                TRACE("bs_utf16_size/3 fail=%i src=0x%lx dreg=%c%i\n", fail, (long) src_value, T_DEST_REG(dreg));
                size_t utf16_size;
                if (UNLIKELY(!bitstring_utf16_size(src_value, &utf16_size))) {
                    RAISE_ERROR(BADARG_ATOM);
                }
                WRITE_REGISTER(dreg, term_from_int(utf16_size));
                break;
            }

            case OP_BS_PUT_UTF16: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                uint32_t flags;
                DECODE_LITERAL(flags, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc)

                VERIFY_IS_INTEGER(src, "bs_put_utf16/3", 0);
                avm_int_t src_value = term_to_int(src);
                TRACE("bs_put_utf16/3 flags=%x, src=" AVM_INT_FMT "\n", (int) flags, src_value);
                if (UNLIKELY(!term_is_bitstring(ctx->bs))) {
                    TRACE("bs_put_utf16: Bad state.  ctx->bs is not a binary.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                size_t byte_size;
                if (UNLIKELY(!bitstring_utf16_size(src_value, &byte_size) || !bs_put_fits(ctx, byte_size * 8))) {
                    TRACE("bs_put_utf16: Invalid character or insufficient capacity\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                bool result = bitstring_insert_utf16(ctx->bs, ctx->bs_offset, src_value, flags, &byte_size);
                if (UNLIKELY(!result)) {
                    TRACE("bs_put_utf16/3: Failed to insert character as utf16 into binary: %i\n", result);
                    RAISE_ERROR(BADARG_ATOM);
                }
                ctx->bs_offset += byte_size * 8;
                break;
            }

            case OP_BS_PUT_UTF32: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                uint32_t flags;
                DECODE_LITERAL(flags, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc)

                VERIFY_IS_INTEGER(src, "bs_put_utf32/3", 0);
                avm_int_t src_value = term_to_int(src);
                TRACE("bs_put_utf32/3 flags=%x, src=" AVM_INT_FMT "\n", (int) flags, src_value);
                if (UNLIKELY(!term_is_bitstring(ctx->bs))) {
                    TRACE("bs_put_utf32/3: Bad state.  ctx->bs is not a binary.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                if (UNLIKELY(!bs_put_fits(ctx, 32))) {
                    TRACE("bs_put_utf32/3: Insufficient capacity\n");
                    RAISE_ERROR(BADARG_ATOM);
                }
                bool result = bitstring_insert_utf32(ctx->bs, ctx->bs_offset, src_value, flags);
                if (UNLIKELY(!result)) {
                    TRACE("bs_put_utf32/3: Failed to insert integer into binary: %i\n", result);
                    RAISE_ERROR(BADARG_ATOM);
                }
                ctx->bs_offset += 4 * 8;
                break;
            }
#endif

            case OP_BS_GET_UTF8: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                term arg3;
                DECODE_COMPACT_TERM(arg3, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bs_get_utf8/5, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " arg3=0x%" TERM_X_FMT " dreg=%c%i\n", fail, src, arg2, arg3, T_DEST_REG(dreg));

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                uint32_t val = 0;
                size_t out_size = 0;
                bool is_valid = bitstring_match_utf8(src_bin, (size_t) offset_bits, &val, &out_size);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + (out_size * 8));
                    WRITE_REGISTER(dreg, term_from_int(val));
                }

                break;
            }

            case OP_BS_SKIP_UTF8: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                term arg3;
                DECODE_COMPACT_TERM(arg3, pc);

                TRACE("bs_skip_utf8/4, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " arg3=0x%" TERM_X_FMT "\n", fail, src, arg2, arg3);

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                uint32_t c = 0;
                size_t out_size = 0;
                bool is_valid = bitstring_match_utf8(src_bin, (size_t) offset_bits, &c, &out_size);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + (out_size * 8));
                }

                break;
            }

            case OP_BS_GET_UTF16: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bs_get_utf16/5, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " flags=0x%" PRIu32 " dreg=%c%i\n", fail, src, arg2, flags_value, T_DEST_REG(dreg));

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                int32_t val = 0;
                size_t out_size = 0;
                bool is_valid = bitstring_match_utf16(src_bin, (size_t) offset_bits, &val, &out_size, flags_value);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + (out_size * 8));
                    WRITE_REGISTER(dreg, term_from_int(val));
                }

                break;
            }

            case OP_BS_SKIP_UTF16: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc);

                TRACE("bs_skip_utf16/5, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " flags=0x%" TERM_X_FMT "\n", fail, src, arg2, flags);

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                int32_t val = 0;
                size_t out_size = 0;
                bool is_valid = bitstring_match_utf16(src_bin, (size_t) offset_bits, &val, &out_size, flags_value);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + (out_size * 8));
                }

                break;
            }

            case OP_BS_GET_UTF32: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("bs_get_utf32/5, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " flags=0x%" PRIu32 " dreg=%c%i\n", fail, src, arg2, flags_value, T_DEST_REG(dreg));

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                int32_t val = 0;
                bool is_valid = bitstring_match_utf32(src_bin, (size_t) offset_bits, &val, flags_value);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + 32);
                    WRITE_REGISTER(dreg, term_from_int(val));
                }

                break;
            }

            case OP_BS_SKIP_UTF32: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc);

                TRACE("bs_skip_utf32/5, fail=%i src=0x%" TERM_X_FMT " arg2=0x%" TERM_X_FMT " flags=0x%" TERM_X_FMT "\n", fail, src, arg2, flags);

                assert(term_is_match_state(src));

                term src_bin = term_get_match_state_binary(src);
                avm_int_t offset_bits = term_get_match_state_offset(src);

                int32_t val = 0;
                bool is_valid = bitstring_match_utf32(src_bin, (size_t) offset_bits, &val, flags_value);

                if (!is_valid) {
                    pc = mod->labels[fail];
                } else {
                    term_set_match_state_offset(src, offset_bits + 32);
                }

                break;
            }

            case OP_BS_INIT_WRITABLE: {

                TRACE("bs_init_writable/0\n");

                if (UNLIKELY(memory_ensure_free_opt(ctx, term_binary_heap_size(0), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term t = term_create_empty_binary(0, &ctx->heap, ctx->global);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }

                ctx->bs = t;
                ctx->bs_offset = 0;
                x_regs[0] = t;
                break;
            }

            case OP_BS_START_MATCH3: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);

                TRACE("bs_start_match3/4, fail=%i src=0x%" TERM_X_FMT " live=%u dreg=%c%i\n", fail, src, live, T_DEST_REG_GC_SAFE(dreg));
                if (term_is_match_state(src)) {
                    // Match contexts are used linearly (beam_ssa_bsm), so an
                    // existing one is reused in place like BEAM does instead
                    // of allocating a copy: per-byte matching loops would
                    // otherwise allocate a match state for every byte.
                    WRITE_REGISTER_GC_SAFE(dreg, src);
                } else if (!term_is_bitstring(src)) {
                    pc = mod->labels[fail];
                } else {
                    // MEMORY_CAN_SHRINK because bs_start_match is classified as gc in beam_ssa_codegen.erl
                    TRIM_LIVE_REGS(live);
                    x_regs[live] = src;
                    if (memory_ensure_free_with_roots(ctx, TERM_BOXED_BIN_MATCH_STATE_SIZE, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    src = x_regs[live];
                    term match_state = term_alloc_bin_match_state(src, 0, &ctx->heap);

                    WRITE_REGISTER_GC_SAFE(dreg, match_state);
                }
                break;
            }

            case OP_BS_GET_POSITION: {
                term src;
                DECODE_COMPACT_TERM(src, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                // TODO: determine why we're not GC-ing here as we have live
                uint32_t live;
                UNUSED(live);
                DECODE_LITERAL(live, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_get_position", 0);

                TRACE("bs_get_position/3 src=0x%" TERM_X_FMT " dreg=%c%i live=%u\n", src, T_DEST_REG(dreg), live);

                avm_int_t offset = term_get_match_state_offset(src);
                term offset_term = term_from_int(offset);

                WRITE_REGISTER(dreg, offset_term);
                break;
            }

            case OP_BS_GET_TAIL: {
                term src;
                DECODE_COMPACT_TERM(src, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_get_tail", 0);

                avm_int_t bs_offset = term_get_match_state_offset(src);
                term bs_bin = term_get_match_state_binary(src);

                TRACE("bs_get_tail/3 src=0x%" TERM_X_FMT " dreg=%c%i live=%u\n", src, T_DEST_REG_GC_SAFE(dreg), live);
                if (bs_offset == 0) {
                    WRITE_REGISTER_GC_SAFE(dreg, bs_bin);
                } else {
                    size_t heap_size = bitstring_get_tail_heap_size(bs_bin, bs_offset);
                    TRIM_LIVE_REGS(live);
                    x_regs[live] = src;
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    src = x_regs[live];
                    bs_bin = term_get_match_state_binary(src);
                    term t = bitstring_get_tail(bs_bin, bs_offset, &ctx->heap, ctx->global);
                    if (UNLIKELY(term_is_invalid_term(t))) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    WRITE_REGISTER_GC_SAFE(dreg, t);
                }
                break;
            }

            case OP_BS_SET_POSITION: {
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term pos;
                DECODE_COMPACT_TERM(pos, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_set_position", 0);
                VERIFY_IS_INTEGER(pos, "bs_set_position", 0);

                avm_int_t pos_val = term_to_int(pos);
                TRACE("bs_set_position/2 src=0x%" TERM_X_FMT " pos=" AVM_INT_FMT "\n", src, pos_val);
                term_set_match_state_offset(src, pos_val);
                break;
            }

            case OP_BS_MATCH_STRING: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t bits;
                DECODE_LITERAL(bits, pc);
                uint32_t offset;
                DECODE_LITERAL(offset, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_match_string", 0);

                avm_int_t bs_offset = term_get_match_state_offset(src);
                term bs_bin = term_get_match_state_binary(src);

                TRACE("bs_match_string/4, fail=%u src=%p bits=%u offset=%u\n", (unsigned) fail, (void *) src, (unsigned) bits, (unsigned) offset);

                size_t remaining = 0;
                const uint8_t *str = module_get_str(mod, offset, &remaining);
                if (IS_NULL_PTR(str)) {
                    TRACE("bs_match_string: Bad offset in strings table.\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                if (term_bit_size(bs_bin) - bs_offset < MINI(remaining * 8, bits)) {
                    TRACE("bs_match_string: failed to match (binary is shorter)\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                } else {
                    if (bits % 8 == 0 && bs_offset % 8 == 0) {
                        avm_int_t bytes = bits / 8;
                        avm_int_t byte_offset = bs_offset / 8;

                        if (memcmp(term_binary_data(bs_bin) + byte_offset, str, MINI(remaining, (unsigned int) bytes)) != 0) {
                            TRACE("bs_match_string: failed to match\n");
                            JUMP_TO_ADDRESS(mod->labels[fail]);
                        } else {
                            term_set_match_state_offset(src, bs_offset + bits);
                        }
                    } else {
                        // Compare unaligned bits
                        const uint8_t *bs_str = (const uint8_t *) term_binary_data(bs_bin) + (bs_offset / 8);
                        uint8_t bin_bit_offset = 7 - (bs_offset - (8 * (bs_offset / 8)));
                        uint8_t str_bit_offset = 7;
                        size_t remaining_bits = bits;
                        while (remaining_bits > 0) {
                            uint8_t str_ch = *str;
                            uint8_t bin_ch = *bs_str;
                            uint8_t str_ch_bit = (str_ch >> str_bit_offset) & 1;
                            uint8_t bin_ch_bit = (bin_ch >> bin_bit_offset) & 1;
                            if (str_ch_bit ^ bin_ch_bit) {
                                TRACE("bs_match_string: failed to match\n");
                                JUMP_TO_ADDRESS(mod->labels[fail]);
                                break;
                            }
                            if (str_bit_offset) {
                                str_bit_offset--;
                            } else {
                                str_bit_offset = 7;
                                str++;
                            }
                            if (bin_bit_offset) {
                                bin_bit_offset--;
                            } else {
                                bin_bit_offset = 7;
                                bs_str++;
                            }
                            remaining_bits--;
                        }
                        if (remaining_bits == 0) {
                            term_set_match_state_offset(src, bs_offset + bits);
                        }
                    }
                }
                break;
            }

            case OP_BS_SKIP_BITS2: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                term size;
                DECODE_COMPACT_TERM(size, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)

                VERIFY_IS_MATCH_STATE(src, "bs_skip_bits2", 0);
                VERIFY_IS_ANY_INTEGER(size, "bs_skip_bits2", 0);
                // Ignore flags value as skipping bits is the same whatever the endianness
                TRACE("bs_skip_bits2/5, fail=%u src=%p size=0x%lx unit=%u flags=%x\n", (unsigned) fail, (void *) src, (unsigned long) term_to_int(size), (unsigned) unit, (int) flags_value);

                avm_int_t bs_offset = term_get_match_state_offset(src);
                term bs_bin = term_get_match_state_binary(src);
                size_t bs_capacity = term_bit_size(bs_bin);
                size_t increment;
                if ((size_t) bs_offset > bs_capacity
                    || !bs_scaled_size_bits(size, unit, bs_capacity - bs_offset, &increment)) {
                    TRACE("bs_skip_bits2: Insufficient capacity to skip bits: %lu\n", (unsigned long) bs_offset);
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                } else {
                    term_set_match_state_offset(src, bs_offset + increment);
                }

                break;
            }

#if SUPPORT_COMPILER_OPT_NO_BS_MATCH || SUPPORT_COMPILER_OPT_NO_SSA_OPT_BS_ENSURE
            case OP_BS_TEST_UNIT: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_test_unit", 0);

                TRACE("bs_test_unit/3, fail=%u src=%p unit=%u\n", (unsigned) fail, (void *) src, (unsigned) unit);

                term bs_bin = term_get_match_state_binary(src);
                avm_int_t bs_offset = term_get_match_state_offset(src);
                if ((term_bit_size(bs_bin) - bs_offset) % unit != 0) {
                    TRACE("bs_test_unit: Available bits in source not evenly divisible by unit\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                }
                break;
            }
#endif

            // Not guarded by SUPPORT_COMPILER_OPT_*: besides no_bs_match and
            // no_ssa_opt_bs_ensure, OTP 27+ also emits it with no_ssa_opt and
            // beam_debug_info (OTP 28+)
            case OP_BS_TEST_TAIL2: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t bits;
                DECODE_LITERAL(bits, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_test_tail2", 0);

                TRACE("bs_test_tail2/3, fail=%u src=%p bits=%u\n", (unsigned) fail, (void *) src, (unsigned) bits);

                term bs_bin = term_get_match_state_binary(src);
                avm_int_t bs_offset = term_get_match_state_offset(src);

                if ((term_bit_size(bs_bin) - bs_offset) != (unsigned int) bits) {
                    TRACE("bs_test_tail2: Expected exactly %u bits remaining, but remaining=%u\n", (unsigned) bits, (unsigned) (term_bit_size(bs_bin) - bs_offset));
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                }
                break;
            }

            case OP_BS_GET_INTEGER2: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t live;
                UNUSED(live);
                DECODE_LITERAL(live, pc);
                term size;
                DECODE_COMPACT_TERM(size, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)

                VERIFY_IS_MATCH_STATE(src, "bs_get_integer", 0);
                VERIFY_IS_ANY_INTEGER(size, "bs_get_integer", 0);

                TRACE("bs_get_integer2/7, fail=%u src=%p live=%u size=%u unit=%u flags=%x\n", (unsigned) fail, (void *) src, (unsigned) term_to_int(size), (unsigned) live, (unsigned) unit, (int) flags_value);

                union maybe_unsigned_int64 value;
                term bs_bin = term_get_match_state_binary(src);
                avm_int_t bs_offset = term_get_match_state_offset(src);
                size_t bs_capacity = term_bit_size(bs_bin);
                size_t increment_bits;
                if ((size_t) bs_offset > bs_capacity
                    || !bs_scaled_size_bits(size, unit, bs_capacity - bs_offset, &increment_bits)) {
                    TRACE("bs_get_integer2: size is negative or exceeds the remaining capacity\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                }
                // bounded by the remaining capacity, so it fits in an avm_int_t
                avm_int_t increment = (avm_int_t) increment_bits;
                term t;
                if (increment <= 64) {
                    bool status = bitstring_extract_integer(bs_bin, bs_offset, increment, flags_value, &value);
                    if (UNLIKELY(!status)) {
                        TRACE("bs_get_integer2: error extracting integer.\n");
                        JUMP_TO_ADDRESS(mod->labels[fail]);
                    } else {
                        term_set_match_state_offset(src, bs_offset + increment);

                        if ((flags_value & SignedInteger) || (value.u <= INT64_MAX)) {
                            t = maybe_alloc_boxed_integer_fragment(ctx, value.s);
                        } else {
                            intn_digit_t int_buf[INTN_UINT64_LEN];
                            intn_from_uint64(value.u, int_buf);
                            t = make_bigint_from_digits(
                                ctx, int_buf, IntNPositiveInteger, INTN_UINT64_LEN);
                        }

                        if (UNLIKELY(term_is_invalid_term(t))) {
                            HANDLE_ERROR();
                        }
                    }
                } else if (increment <= INTN_MAX_UNSIGNED_BITS_SIZE) {
                    uint8_t int_bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
                    size_t int_bytes_size;
                    bool status = bitstring_extract_bigint_bytes(bs_bin, bs_offset, increment, flags_value, int_bytes, &int_bytes_size);
                    assert(status);
                    UNUSED(status);

                    t = extract_nbits_integer(ctx, int_bytes, int_bytes_size,
                        bitstring_flags_to_intn_opts(flags_value));
                    term_set_match_state_offset(src, bs_offset + increment);
                    if (term_is_invalid_term(t)) {
                        HANDLE_ERROR();
                    }
                } else {
                    RAISE_ERROR(UNSUPPORTED_ATOM);
                }

                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                WRITE_REGISTER(dreg, t);
                break;
            }

            case OP_BS_GET_FLOAT2: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                term size;
                DECODE_COMPACT_TERM(size, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc);

                VERIFY_IS_MATCH_STATE(src, "bs_get_float", 0);
                VERIFY_IS_ANY_INTEGER(size, "bs_get_float", 0);

                TRACE("bs_get_float2/7, fail=%u src=%p unit=%u flags=%x\n", (unsigned) fail, (void *) src, (unsigned) unit, (int) flags_value);

                avm_float_t value;
                term bs_bin = term_get_match_state_binary(src);
                avm_int_t bs_offset = term_get_match_state_offset(src);
                size_t bs_capacity = term_bit_size(bs_bin);
                size_t increment_bits;
                if ((size_t) bs_offset > bs_capacity
                    || !bs_scaled_size_bits(size, unit, bs_capacity - bs_offset, &increment_bits)) {
                    TRACE("bs_get_float2: size is negative or exceeds the remaining capacity\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                }
                // The field width is Size * Unit bits and must be 16, 32 or 64;
                // dispatch on the product, not on Size alone. Both bounded by the
                // remaining capacity, so it fits in an avm_int_t.
                avm_int_t increment = (avm_int_t) increment_bits;
                bool status;
                switch (increment) {
                    case 16:
                        status = bitstring_extract_f16(bs_bin, bs_offset, increment, flags_value, &value);
                        break;
                    case 32:
                        status = bitstring_extract_f32(bs_bin, bs_offset, increment, flags_value, &value);
                        break;
                    case 64:
                        status = bitstring_extract_f64(bs_bin, bs_offset, increment, flags_value, &value);
                        break;
                    default:
                        TRACE("bs_get_float2: error extracting float.\n");
                        status = false;
                        JUMP_TO_ADDRESS(mod->labels[fail]);
                        break;
                }
                if (UNLIKELY(!status)) {
                    TRACE("bs_get_float2: error extracting float.\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                } else {
                    term_set_match_state_offset(src, bs_offset + increment);

                    TRIM_LIVE_REGS(live);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, FLOAT_SIZE, live, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    term t = term_from_float(value, &ctx->heap);

                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);

                    WRITE_REGISTER(dreg, t);
                }
                break;
            }

            case OP_BS_GET_BINARY2: {
                uint32_t fail;
                DECODE_LABEL(fail, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                term size;
                DECODE_COMPACT_TERM(size, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                uint32_t flags_value;
                DECODE_LITERAL(flags_value, pc)

                VERIFY_IS_MATCH_STATE(src, "bs_get_binary2", 0);
                // a segment unit is 1..256 in the language, so it never divides by zero
                assert(unit != 0);

                term bs_bin = term_get_match_state_binary(src);
                avm_int_t bs_offset = term_get_match_state_offset(src);

                if (flags_value != 0) {
                    TRACE("bs_get_binary2: neither signed nor native or little endian encoding supported.\n");
                    RAISE_ERROR(UNSUPPORTED_ATOM);
                }

                size_t bs_capacity = term_bit_size(bs_bin);
                if ((size_t) bs_offset > bs_capacity) {
                    TRACE("bs_get_binary2: match state offset is past the end of the bitstring\n");
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                }
                size_t remaining_bits = bs_capacity - bs_offset;
                size_t size_bits;
                if (term_is_any_integer(size)) {
                    // A negative or overflowing size fails the match
                    if (!bs_scaled_size_bits(size, unit, remaining_bits, &size_bits)) {
                        TRACE("bs_get_binary2: size is negative or exceeds the remaining capacity\n");
                        JUMP_TO_ADDRESS(mod->labels[fail]);
                    }
                } else if (size == ALL_ATOM) {
                    if (remaining_bits % unit != 0) {
                        TRACE("bs_get_binary2: remainder is not a multiple of unit\n");
                        JUMP_TO_ADDRESS(mod->labels[fail]);
                    }
                    size_bits = remaining_bits;
                } else {
                    TRACE("bs_get_binary2: size is neither an integer nor the atom `all`\n");
                    RAISE_ERROR(BADARG_ATOM);
                }

                TRACE("bs_get_binary2/7, fail=%u src=%p live=%u unit=%u\n", (unsigned) fail, (void *) bs_bin, (unsigned) live, (unsigned) unit);

                if (size_bits > remaining_bits) {
                    TRACE("bs_get_binary2: insufficient capacity -- bs_offset = %d, size_bits = %d\n", (int) bs_offset, (int) size_bits);
                    JUMP_TO_ADDRESS(mod->labels[fail]);
                } else {
                    term_set_match_state_offset(src, bs_offset + size_bits);

                    TRIM_LIVE_REGS(live);
                    // there is always room for a MAX_REG + 1 register, used as working register
                    x_regs[live] = bs_bin;
                    size_t heap_size = bitstring_slice_heap_size(bs_bin, bs_offset, size_bits);
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }

                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);

                    bs_bin = x_regs[live];

                    term t = bitstring_slice(bs_bin, bs_offset, size_bits, &ctx->heap, ctx->global);
                    if (UNLIKELY(term_is_invalid_term(t))) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    WRITE_REGISTER(dreg, t);
                }
                break;
            }

            case OP_APPLY: {
                // save pc in case of error
                const uint8_t *orig_pc = pc - 1;

                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live + 2);
                    SCHEDULE_NEXT(mod, orig_pc);
                }
                uint32_t arity;
                DECODE_LITERAL(arity, pc)
                term module;
                READ_ANY_XREG(module, arity);
                term function;
                READ_ANY_XREG(function, arity + 1);
                TRACE("apply/1, module=%" TERM_U_FMT ", function=%" TERM_U_FMT " arity=%i\n", module, function, arity);

                if (UNLIKELY(!term_is_atom(module) || !term_is_atom(function))) {
                    RAISE_ERROR(BADARG_ATOM);
                }

                atom_index_t module_name = term_to_atom_index(module);
                atom_index_t function_name = term_to_atom_index(function);

                TRACE_APPLY(ctx, "apply", module_name, function_name, arity);

                const struct ExportedFunction *native;
                Module *target_module;
                int target_label;
                enum ApplyResolution resolution = apply_resolve_cached(ctx, &scheduler_caches,
                    module_name, function_name, arity, &native, &target_module, &target_label);
                if (resolution == ApplyResolvedNative) {
                    term native_return = native_call_invoke(ctx, native, arity);
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC(native_return, orig_pc);
                    x_regs[0] = native_return;

                } else if (resolution == ApplyResolvedModule) {
                    ctx->cp = make_cp(mod, pc - code);
                    JUMP_TO_LABEL(target_module, target_label);
                } else {
                    pc = orig_pc;
                    SET_ERROR(UNDEF_ATOM);
                    HANDLE_ERROR();
                }
                break;
            }

            case OP_APPLY_LAST: {
                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    const uint8_t *live_pc = pc;
                    uint32_t live;
                    DECODE_LITERAL(live, live_pc);
                    MERGE_FRAGMENTS_IN_CALL(live + 2);
                    SCHEDULE_NEXT(mod, pc - 1);
                }
                uint32_t arity;
                DECODE_LITERAL(arity, pc)
                uint32_t n_words;
                DECODE_LITERAL(n_words, pc);
                term module;
                READ_ANY_XREG(module, arity);
                term function;
                READ_ANY_XREG(function, arity + 1);
                TRACE("apply_last/1, module=%" TERM_U_FMT ", function=%" TERM_U_FMT " arity=%i deallocate=%i\n", module, function, arity, n_words);

                if (UNLIKELY(!term_is_atom(module) || !term_is_atom(function))) {
                    RAISE_ERROR(BADARG_ATOM);
                }

                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);

                atom_index_t module_name = term_to_atom_index(module);
                atom_index_t function_name = term_to_atom_index(function);

                TRACE_APPLY(ctx, "apply_last", module_name, function_name, arity);

                const struct ExportedFunction *native;
                Module *target_module;
                int target_label;
                enum ApplyResolution resolution = apply_resolve_cached(ctx, &scheduler_caches,
                    module_name, function_name, arity, &native, &target_module, &target_label);
                if (resolution == ApplyResolvedNative) {
                    term native_return = native_call_invoke(ctx, native, arity);
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(native_return);
                    x_regs[0] = native_return;
                    DO_RETURN();

                } else if (resolution == ApplyResolvedModule) {
                    JUMP_TO_LABEL(target_module, target_label);
                } else {
                    SET_ERROR(UNDEF_ATOM);
                    HANDLE_ERROR();
                }
                break;
            }

            case OP_IS_BOOLEAN: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_boolean/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if ((arg1 != TRUE_ATOM) && (arg1 != FALSE_ATOM)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_IS_FUNCTION2: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                term arity_term;
                DECODE_COMPACT_TERM(arity_term, pc)

                TRACE("is_function2/3, label=%i, arg1=%" TERM_X_FMT ", arity=%p\n", label, arg1, (void *) arity_term);

                if (term_is_function(arg1) && term_is_integer(arity_term)) {
                    const term *boxed_value = term_to_const_term_ptr(arg1);

                    term index_or_module = boxed_value[2];

                    avm_int_t arity = term_to_int(arity_term);

                    uint32_t fun_arity;

                    // external funs and funs decoded when their module was not
                    // loaded keep the arity in the fun
                    if (term_is_atom(index_or_module) || term_is_atom(boxed_value[1])) {
                        fun_arity = term_to_int(boxed_value[3]);

                    } else {
                        Module *fun_module = (Module *) boxed_value[1];
                        uint32_t fun_index = term_to_int32(index_or_module);

                        uint32_t fun_label;
                        uint32_t fun_arity_and_freeze;
                        uint32_t fun_n_freeze;

                        module_get_fun(fun_module, fun_index, &fun_label, &fun_arity_and_freeze, &fun_n_freeze);
                        fun_arity = fun_arity_and_freeze - fun_n_freeze;
                    }

                    if ((arity < 0) || (arity != (avm_int_t) fun_arity)) {
                        pc = mod->labels[label];
                    }
                } else {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_GC_BIF1: {
                uint32_t fail_label;
                DECODE_LABEL(fail_label, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                uint32_t bif;
                DECODE_LITERAL(bif, pc); // s?
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRIM_LIVE_REGS(live);

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                GCBifImpl1 func = EXPORTED_FUNCTION_TO_GCBIF(exported_bif)->gcbif1_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx, fail_label, live, arg1);
                if (UNLIKELY(term_is_invalid_term(ret))) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                        break;
                    } else {
                        HANDLE_ERROR();
                    }
                }

                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("gc_bif1/5 fail_lbl=%i, live=%i, bif=%i, arg1=0x%" TERM_X_FMT ", dest=%c%i\n", fail_label, live, bif, arg1, T_DEST_REG(dreg));
                WRITE_REGISTER(dreg, ret);

                break;
            }

            case OP_GC_BIF2: {
                uint32_t fail_label;
                DECODE_LABEL(fail_label, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                uint32_t bif;
                DECODE_LITERAL(bif, pc); // s?
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);

                TRIM_LIVE_REGS(live);

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                GCBifImpl2 func = EXPORTED_FUNCTION_TO_GCBIF(exported_bif)->gcbif2_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx, fail_label, live, arg1, arg2);
                if (UNLIKELY(term_is_invalid_term(ret))) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                        break;
                    } else {
                        HANDLE_ERROR();
                    }
                }

                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("gc_bif2/6 fail_lbl=%i, live=%i, bif=%i, arg1=0x%" TERM_X_FMT ", arg2=0x%" TERM_X_FMT ", dest=%c%i\n", fail_label, live, bif, arg1, arg2, T_DEST_REG(dreg));
                WRITE_REGISTER(dreg, ret);

                break;
            }

            case OP_IS_BITSTR: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_bitstr/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_bitstring(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_GC_BIF3: {
                uint32_t fail_label;
                DECODE_LABEL(fail_label, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                uint32_t bif;
                DECODE_LITERAL(bif, pc); // s?
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc);
                term arg2;
                DECODE_COMPACT_TERM(arg2, pc);
                term arg3;
                DECODE_COMPACT_TERM(arg3, pc);

                TRIM_LIVE_REGS(live);

                const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                GCBifImpl3 func = EXPORTED_FUNCTION_TO_GCBIF(exported_bif)->gcbif3_ptr;
                DEBUG_FAIL_NULL(func);
                term ret = func(ctx, fail_label, live, arg1, arg2, arg3);
                if (UNLIKELY(term_is_invalid_term(ret))) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                        break;
                    } else {
                        HANDLE_ERROR();
                    }
                }

                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);

                TRACE("gc_bif3/7 fail_lbl=%i, live=%i, bif=%i, arg1=0x%" TERM_X_FMT ", arg2=0x%" TERM_X_FMT ", arg3=0x%" TERM_X_FMT ", dest=%c%i\n", fail_label, live, bif, arg1, arg2, arg3, T_DEST_REG(dreg));
                WRITE_REGISTER(dreg, ret);

                break;
            }

            case OP_TRIM: {
                uint32_t n_words;
                DECODE_LITERAL(n_words, pc);
                uint32_t n_remaining;
                DECODE_LITERAL(n_remaining, pc);

                TRACE("trim/2 words=%i, remaining=%i\n", n_words, n_remaining);
                USED_BY_TRACE(n_remaining);

                DEBUG_DUMP_STACK(ctx);
                ctx->e += n_words;
                DEBUG_DUMP_STACK(ctx);

                UNUSED(n_remaining)
                break;
            }

            case OP_LINE: {
                uint32_t line_number;
                // This decode increments pc and ensures we can decode it
                DECODE_LITERAL(line_number, pc);

                TRACE("line/1: %i\n", line_number);

                break;
            }

            case OP_PUT_MAP_ASSOC: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);

                TRACE("put_map_assoc/5: label: %i src: 0x%" TERM_X_FMT " dest=%c%i live: %i\n", label, src, T_DEST_REG_GC_SAFE(dreg), live);

                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t list_len;
                DECODE_LITERAL(list_len, pc);
                const uint8_t *list_pc = pc;
                uint32_t num_elements = list_len / 2;
                //
                // Count how many of the entries in list(...) are not already in src
                //
                // A hash-backed src needs no count: the result is hash-backed
                // whatever it says, and the trie's per-put reservation does not
                // depend on it, so counting would navigate every key twice for
                // nothing. num_elements is the upper bound, which is all the
                // collision-node sizing below asks for.
                bool src_is_hash = term_is_map_hash(src);
                unsigned new_entries = src_is_hash ? num_elements : 0;
                for (uint32_t j = 0; j < num_elements; ++j) {
                    term key, value;
                    DECODE_COMPACT_TERM(key, pc);
                    DECODE_COMPACT_TERM(value, pc);
                    if (src_is_hash) {
                        continue;
                    }

                    int map_pos = term_map_key_pos(src, key, ctx->global);
                    if (map_pos == TERM_MAP_NOT_FOUND) {
                        new_entries++;
                    } else if (UNLIKELY(map_pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }

                //
                // Maybe GC
                //
                size_t src_size = term_get_map_size(src);
                size_t new_map_size = src_size + new_entries;
                // Large maps are backed by a CHAMP trie (see termmap_champ.h),
                // which a growing insert converts to earlier than a pure
                // update; the trie's entries are in hash order, so it cannot
                // feed the ordered merge the flat path below does.
                bool as_hash = src_is_hash
                    || new_map_size > TERM_MAP_HASH_THRESHOLD
                    || (new_entries > 0 && new_map_size > TERM_MAP_FLAT_GROW_MAX);
                bool is_shared = !as_hash && new_entries == 0;
                size_t heap_needed;
                if (as_hash) {
                    heap_needed = TERM_MAP_HASH_BOXED_ARITY + 1;
                    if (term_is_map_hash(src)) {
                        heap_needed += num_elements
                            * termmap_champ_put_heap_size(
                                term_get_map_hash_root(src), new_map_size);
                    } else {
                        // A trie converted from the flat src has no root to ask
                        // about collision nodes yet, so its puts take the bound
                        // that allows for one.
                        heap_needed += termmap_champ_from_array_heap_size(src_size)
                            + num_elements * termmap_champ_put_heap_size_max(new_map_size);
                    }
                } else {
                    heap_needed = term_map_size_in_terms_maybe_shared(new_map_size, is_shared);
                }
                TRIM_LIVE_REGS(live);
                // MEMORY_CAN_SHRINK because put_map is classified as gc in beam_ssa_codegen.erl
                x_regs[live] = src;
                if (memory_ensure_free_with_roots(ctx, heap_needed, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                src = x_regs[live];
                //
                //
                //
                struct kv_pair *kv = malloc(num_elements * sizeof(struct kv_pair));
                if (IS_NULL_PTR(kv)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                for (uint32_t j = 0; j < num_elements; j++) {
                    term key, value;
                    DECODE_COMPACT_TERM(key, list_pc);
                    DECODE_COMPACT_TERM(value, list_pc);
                    kv[j].key = key;
                    kv[j].value = value;
                }
                if (as_hash) {
                    term root;
                    if (term_is_map_hash(src)) {
                        root = term_get_map_hash_root(src);
                    } else {
                        const term *src_keys
                            = term_to_const_term_ptr(term_get_map_keys(src)) + 1;
                        const term *src_vals
                            = term_to_const_term_ptr(src) + term_get_map_value_offset();
                        root = termmap_champ_from_array(
                            &ctx->heap, src_keys, src_vals, src_size, ctx->global);
                    }
                    // The trie stores no subtree counts, so the wrapper's size
                    // comes from counting the inserts as they happen.
                    size_t hash_size = src_size;
                    for (uint32_t j = 0; j < num_elements; j++) {
                        bool added = false;
                        root = termmap_champ_put(
                            &ctx->heap, root, kv[j].key, kv[j].value, ctx->global, &added);
                        hash_size += added ? 1 : 0;
                    }
                    free(kv);
                    WRITE_REGISTER_GC_SAFE(dreg, term_alloc_map_hash(&ctx->heap, root, hash_size));
                    break;
                }
                if (UNLIKELY(!sort_kv_pairs(kv, num_elements, ctx->global))) {
                    free(kv);
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                //
                // Create a new map of the requested size and stitch src
                // and kv together into new map.  Both src and kv are sorted.
                //
                term map = term_alloc_map_maybe_shared(new_map_size, is_shared ? term_get_map_keys(src) : term_invalid_term(), &ctx->heap);
                size_t src_pos = 0;
                uint32_t kv_pos = 0;
                for (size_t j = 0; j < new_map_size; j++) {
                    if (src_pos >= src_size) {
                        term new_key = kv[kv_pos].key;
                        term new_value = kv[kv_pos].value;
                        term_set_map_assoc(map, j, new_key, new_value);
                        kv_pos++;
                    } else if (kv_pos >= num_elements) {
                        term src_key = term_get_map_key(src, src_pos);
                        term src_value = term_get_map_value(src, src_pos);
                        term_set_map_assoc(map, j, src_key, src_value);
                        src_pos++;
                    } else {
                        term src_key = term_get_map_key(src, src_pos);
                        term new_key = kv[kv_pos].key;
                        // TODO: not sure if exact is the right choice here
                        switch (term_compare(src_key, new_key, TermCompareExact, ctx->global)) {
                            case TermLessThan: {
                                term src_value = term_get_map_value(src, src_pos);
                                term_set_map_assoc(map, j, src_key, src_value);
                                src_pos++;
                                break;
                            }

                            case TermGreaterThan: {
                                term new_value = kv[kv_pos].value;
                                term_set_map_assoc(map, j, new_key, new_value);
                                kv_pos++;
                                break;
                            }

                            case TermEquals: {
                                term new_value = kv[kv_pos].value;
                                term_set_map_assoc(map, j, src_key, new_value);
                                src_pos++;
                                kv_pos++;
                                break;
                            }

                            case TermCompareMemoryAllocFail: {
                                free(kv);
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                        }
                    }
                }
                free(kv);

                WRITE_REGISTER_GC_SAFE(dreg, map);
                break;
            }

            case OP_PUT_MAP_EXACT: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);

                TRACE("put_map_exact/5: label: %i src: 0x%" TERM_X_FMT " dest=%c%i live: %i\n", label, src, T_DEST_REG_GC_SAFE(dreg), live);
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t list_len;
                DECODE_LITERAL(list_len, pc);
                const uint8_t *list_pc = pc;
                uint32_t num_elements = list_len / 2;
                //
                // Make sure every key from list is in src. A hash-backed src
                // skips this: its put reports whether the key was there, so the
                // check rides along with the update instead of navigating every
                // key a second time.
                //
                bool src_is_hash = term_is_map_hash(src);
                for (uint32_t j = 0; j < num_elements; ++j) {
                    term key, value;
                    DECODE_COMPACT_TERM(key, pc);
                    DECODE_COMPACT_TERM(value, pc);
                    if (src_is_hash) {
                        continue;
                    }

                    int map_pos = term_map_key_pos(src, key, ctx->global);
                    if (map_pos == TERM_MAP_NOT_FOUND) {
                        // A missing required key (:=) fails the guard when a
                        // fail label is set; only raise in body context.
                        if (label == 0) {
                            RAISE_ERROR(BADARG_ATOM);
                        } else {
                            JUMP_TO_LABEL(mod, label);
                        }
                    } else if (map_pos == TERM_MAP_MEMORY_ALLOC_FAIL) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }

                //
                // Maybe GC
                //
                size_t src_size = term_get_map_size(src);
                TRIM_LIVE_REGS(live);
                // MEMORY_CAN_SHRINK because put_map is classified as gc in beam_ssa_codegen.erl
                x_regs[live] = src;
                size_t exact_needed = src_is_hash
                    ? num_elements
                            * termmap_champ_put_heap_size(term_get_map_hash_root(src), src_size)
                        + (TERM_MAP_HASH_BOXED_ARITY + 1)
                    : term_map_size_in_terms_maybe_shared(src_size, true);
                if (memory_ensure_free_with_roots(ctx, exact_needed, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                src = x_regs[live];
                if (src_is_hash) {
                    // Every key is known to be present, so the size is unchanged
                    // and each update just path-copies its root-to-entry path.
                    term root = term_get_map_hash_root(src);
                    for (uint32_t j = 0; j < num_elements; ++j) {
                        term key, value;
                        DECODE_COMPACT_TERM(key, list_pc);
                        DECODE_COMPACT_TERM(value, list_pc);
                        bool added = false;
                        root = termmap_champ_put(
                            &ctx->heap, root, key, value, ctx->global, &added);
                        if (UNLIKELY(added)) {
                            // The key was not there: := fails. The half-updated
                            // trie is unreachable and the next collection takes
                            // it back.
                            if (label == 0) {
                                RAISE_ERROR(BADARG_ATOM);
                            } else {
                                JUMP_TO_LABEL(mod, label);
                            }
                        }
                    }
                    WRITE_REGISTER_GC_SAFE(dreg, term_alloc_map_hash(&ctx->heap, root, src_size));
                    break;
                }
                //
                // Create a new map of the same size as src and populate with entries from src
                //
                term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
                term *exact_vals = term_to_term_ptr(map) + term_get_map_value_offset();
                const term *exact_src_vals
                    = term_to_const_term_ptr(src) + term_get_map_value_offset();
                memcpy(exact_vals, exact_src_vals, src_size * sizeof(term));
                //
                // Copy the new terms into the new map, in situ only
                //
                for (uint32_t j = 0; j < num_elements; ++j) {
                    term key, value;
                    DECODE_COMPACT_TERM(key, list_pc);
                    DECODE_COMPACT_TERM(value, list_pc);
                    int pos = term_find_map_pos(src, key, ctx->global);
                    if (UNLIKELY(pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    // The keys tuple is shared with src: only the value may be
                    // updated. Writing the key operand (equal but not
                    // necessarily identical) would mutate src's keys in place.
                    term_set_map_value(map, pos, value);
                }
                WRITE_REGISTER_GC_SAFE(dreg, map);
                break;
            }

            case OP_IS_MAP: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)

                TRACE("is_map/2, label=%i, arg1=%" TERM_X_FMT "\n", label, arg1);

                if (!term_is_map(arg1)) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_HAS_MAP_FIELDS: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);

                TRACE("has_map_fields/3: label: %i src: 0x%" TERM_X_FMT "\n", label, src);

                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t list_len;
                DECODE_LITERAL(list_len, pc);
                for (uint32_t j = 0; j < list_len; ++j) {
                    term key;
                    DECODE_COMPACT_TERM(key, pc);

                    int pos = term_map_key_pos(src, key, ctx->global);
                    if (pos == TERM_MAP_NOT_FOUND) {
                        pc = mod->labels[label];
                        break;
                    } else if (pos == TERM_MAP_MEMORY_ALLOC_FAIL) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                }
                break;
            }

            case OP_GET_MAP_ELEMENTS: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term src;
                DECODE_COMPACT_TERM(src, pc);
                TRACE("get_map_elements/3: label: %i src: 0x%" TERM_X_FMT "\n", label, src);

                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t list_len;
                DECODE_LITERAL(list_len, pc);
                uint32_t num_elements = list_len / 2;
                // Hash-backed maps look the value up with one hashed descent
                // instead of find_pos + value-at, which would walk the whole
                // trie. A trie lookup never hits the compare-OOM path that
                // find_pos signals for flat maps, so the flat branch keeps it.
                bool src_is_hash = term_is_map_hash(src);
                for (uint32_t j = 0; j < num_elements; ++j) {
                    term key;
                    DECODE_COMPACT_TERM(key, pc);
                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);

                    if (src_is_hash) {
                        term value = term_map_hash_get(src, key, ctx->global);
                        if (term_is_invalid_term(value)) {
                            pc = mod->labels[label];
                            break;
                        }
                        WRITE_REGISTER(dreg, value);
                    } else {
                        int pos = term_find_map_pos(src, key, ctx->global);
                        if (pos == TERM_MAP_NOT_FOUND) {
                            pc = mod->labels[label];
                            break;
                        } else if (UNLIKELY(pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
                            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                        } else {
                            term value = term_get_map_value(src, pos);
                            WRITE_REGISTER(dreg, value);
                        }
                    }
                }
                break;
            }

            case OP_IS_TAGGED_TUPLE: {
                uint32_t label;
                DECODE_LABEL(label, pc)
                term arg1;
                DECODE_COMPACT_TERM(arg1, pc)
                uint32_t arity;
                DECODE_LITERAL(arity, pc)
                term tag_atom;
                DECODE_ATOM(tag_atom, pc)

                TRACE("is_tagged_tuple/2, label=%u, arg1=%p, arity=%u, atom_id=%p\n", (unsigned) label, (void *) arg1, (unsigned) arity, (void *) tag_atom);

                if (!(term_is_tuple(arg1) && ((uint32_t) term_get_tuple_arity(arg1) == arity) && (term_get_tuple_element(arg1, 0) == tag_atom))) {
                    pc = mod->labels[label];
                }

                break;
            }

            case OP_FMOVE: {
                if (IS_EXTENDED_FP_REGISTER(pc)) {
                    int freg;
                    DECODE_FP_REGISTER(freg, pc);
                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);
                    TRACE("fmove/2 fp%i, %c%i\n", freg, T_DEST_REG(dreg));
                    // Space should be available on heap as compiler added an allocate opcode
                    term float_value = term_from_float(fr_bank[freg], &ctx->heap);
                    WRITE_REGISTER(dreg, float_value);
                } else {
                    term src_value;
                    DECODE_COMPACT_TERM(src_value, pc);
                    int freg;
                    DECODE_FP_REGISTER(freg, pc);
                    TRACE("fmove/2 %" TERM_X_FMT ", fp%i\n", src_value, freg);
                    ENSURE_FPREGS();
                    fr_bank[freg] = term_to_float(src_value);
                }
                break;
            }

            case OP_FCONV: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc);
                int freg;
                DECODE_FP_REGISTER(freg, pc);

                TRACE("fconv/2 %" TERM_X_FMT ", fp%i\n", src_value, freg);
                ENSURE_FPREGS();
                if (UNLIKELY(!term_is_number(src_value))) {
                    RAISE_ERROR(BADARITH_ATOM);
                }
                avm_float_t converted = term_conv_to_float(src_value);
                if (UNLIKELY(!isfinite(converted))) {
                    RAISE_ERROR(BADARITH_ATOM);
                }
                fr_bank[freg] = converted;

                break;
            }

            case OP_FADD: {
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
                int fail_label;
                DECODE_LABEL(fail_label, pc);
                int freg1, freg2, freg3;
                DECODE_FP_REGISTER(freg1, pc);
                DECODE_FP_REGISTER(freg2, pc);
                DECODE_FP_REGISTER(freg3, pc);
                TRACE("fadd/3 fp%i, fp%i, fp%i\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                feclearexcept(FE_OVERFLOW);
#endif
                fr_bank[freg3] = fr_bank[freg1] + fr_bank[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                if (fetestexcept(FE_OVERFLOW)) {
                    if (fail_label) {
                        // Not sure this can happen, float operations
                        // in guards are translated to gc_bif calls
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#else
                if (!isfinite(fr_bank[freg3])) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#endif

                break;
            }

            case OP_FSUB: {
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
                int fail_label;
                DECODE_LABEL(fail_label, pc);
                int freg1, freg2, freg3;
                DECODE_FP_REGISTER(freg1, pc);
                DECODE_FP_REGISTER(freg2, pc);
                DECODE_FP_REGISTER(freg3, pc);
                TRACE("fsub/3 fp%i, fp%i, fp%i\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                feclearexcept(FE_OVERFLOW);
#endif
                fr_bank[freg3] = fr_bank[freg1] - fr_bank[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                if (fetestexcept(FE_OVERFLOW)) {
                    if (fail_label) {
                        // Not sure this can happen, float operations
                        // in guards are translated to gc_bif calls
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#else
                if (!isfinite(fr_bank[freg3])) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#endif

                break;
            }

            case OP_FMUL: {
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
                int fail_label;
                DECODE_LABEL(fail_label, pc);
                int freg1, freg2, freg3;
                DECODE_FP_REGISTER(freg1, pc);
                DECODE_FP_REGISTER(freg2, pc);
                DECODE_FP_REGISTER(freg3, pc);
                TRACE("fmul/3 fp%i, fp%i, fp%i\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                feclearexcept(FE_OVERFLOW);
#endif
                fr_bank[freg3] = fr_bank[freg1] * fr_bank[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                if (fetestexcept(FE_OVERFLOW)) {
                    if (fail_label) {
                        // Not sure this can happen, float operations
                        // in guards are translated to gc_bif calls
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#else
                if (!isfinite(fr_bank[freg3])) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#endif

                break;
            }

            case OP_FDIV: {
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
#endif
                int fail_label;
                DECODE_LABEL(fail_label, pc);
                int freg1, freg2, freg3;
                DECODE_FP_REGISTER(freg1, pc);
                DECODE_FP_REGISTER(freg2, pc);
                DECODE_FP_REGISTER(freg3, pc);
                TRACE("fdiv/3 fp%i, fp%i, fp%i\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                feclearexcept(FE_OVERFLOW | FE_DIVBYZERO);
#endif
                fr_bank[freg3] = fr_bank[freg1] / fr_bank[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
                if (fetestexcept(FE_OVERFLOW | FE_DIVBYZERO)) {
                    if (fail_label) {
                        // Not sure this can happen, float operations
                        // in guards are translated to gc_bif calls
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#else
                if (!isfinite(fr_bank[freg3])) {
                    if (fail_label) {
                        pc = mod->labels[fail_label];
                    } else {
                        RAISE_ERROR(BADARITH_ATOM);
                    }
                }
#endif

                break;
            }

            case OP_FNEGATE: {
                int fail_label;
                DECODE_LABEL(fail_label, pc);
                int freg1, freg2;
                DECODE_FP_REGISTER(freg1, pc);
                DECODE_FP_REGISTER(freg2, pc);
                TRACE("fnegate/2 fp%i, fp%i\n", freg1, freg2);
                ENSURE_FPREGS();
                fr_bank[freg2] = -fr_bank[freg1];

                break;
            }

            case OP_BUILD_STACKTRACE: {

                TRACE("build_stacktrace/0\n");

                x_regs[0] = stacktrace_build(ctx, &x_regs[0], 1);

                break;
            }

            case OP_RAW_RAISE: {

                TRACE("raw_raise/0\n");

                // The compiler emits raw_raise for erlang:raise/3 calls.
                // x_regs[2] may hold a built stacktrace (list of {M,F,A,Loc}
                // tuples). We use HANDLE_ERROR() instead of a bare goto so
                // stacktrace_create_raw_mfa wraps it into a raw 6-tuple that
                // OP_RAISE can later process.
                term ex_class = x_regs[0];
                if (UNLIKELY(ex_class != ERROR_ATOM && ex_class != LOWERCASE_EXIT_ATOM && ex_class != THROW_ATOM)) {
                    x_regs[0] = BADARG_ATOM;
                } else {
                    context_set_exception_class(ctx, x_regs[0]);
                    ctx->exception_reason = x_regs[1];
                    ctx->exception_stacktrace = x_regs[2];
                    HANDLE_ERROR();
                }
                break;
            }

            case OP_GET_HD: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc)
                DEST_REGISTER(head_dreg);
                DECODE_DEST_REGISTER(head_dreg, pc);

                TRACE("get_hd/2 %" TERM_X_FMT ", %c%i\n", src_value, T_DEST_REG(head_dreg));

                term head = term_get_list_head(src_value);

                WRITE_REGISTER(head_dreg, head);

                break;
            }

            case OP_GET_TL: {
                term src_value;
                DECODE_COMPACT_TERM(src_value, pc)
                DEST_REGISTER(tail_dreg);
                DECODE_DEST_REGISTER(tail_dreg, pc);

                TRACE("get_tl/2 %" TERM_X_FMT ", %c%i\n", src_value, T_DEST_REG(tail_dreg));

                term tail = term_get_list_tail(src_value);

                WRITE_REGISTER(tail_dreg, tail);

                break;
            }

            case OP_PUT_TUPLE2: {
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t size;
                DECODE_LITERAL(size, pc)

                TRACE("put_tuple2/2, size=%i\n", size);

                term t = term_alloc_tuple(size, &ctx->heap);

                for (uint32_t j = 0; j < size; j++) {
                    term element;
                    DECODE_COMPACT_TERM(element, pc)

                    term_put_tuple_element(t, j, element);
                }

                WRITE_REGISTER(dreg, t);
                break;
            }

            case OP_SWAP: {
                DEST_REGISTER(reg_a);
                DECODE_DEST_REGISTER(reg_a, pc);
                DEST_REGISTER(reg_b);
                DECODE_DEST_REGISTER(reg_b, pc);

                TRACE("swap/2 a=%c%i, b=%c%i\n", T_DEST_REG(reg_a), T_DEST_REG(reg_b));

                term a = READ_DEST_REGISTER(reg_a);
                term b = READ_DEST_REGISTER(reg_b);

                WRITE_REGISTER(reg_a, b);
                WRITE_REGISTER(reg_b, a);
                break;
            }

            case OP_BS_START_MATCH4: {
                term fail_atom;
                uint32_t fail_label = 0;
                DECODE_ATOM_OR_LABEL(fail_atom, fail_label, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                term src;
                DECODE_COMPACT_TERM(src, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);

                TRACE("bs_start_match4/4, fail_atom=%u fail_label=%u live=%u src=%p dreg=%c%i\n", (unsigned) fail_atom, (unsigned) fail_label, (unsigned) live, (void *) src, T_DEST_REG_GC_SAFE(dreg));

                // no_fail: we know it's a binary or a match_state
                // resume: we know it's a match_state
                if (term_is_match_state(src)) {
                    // Reuse an existing match state in place, like
                    // bs_start_match3 above.
                    WRITE_REGISTER_GC_SAFE(dreg, src);
                } else if (term_is_invalid_term(fail_atom) && !term_is_bitstring(src)) {
                    pc = mod->labels[fail_label];
                } else {
                    assert(term_is_bitstring(src));

                    TRIM_LIVE_REGS(live);
                    x_regs[live] = src;
                    // MEMORY_CAN_SHRINK because bs_start_match is classified as gc in beam_ssa_codegen.erl
                    if (memory_ensure_free_with_roots(ctx, TERM_BOXED_BIN_MATCH_STATE_SIZE, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    src = x_regs[live];
                    term match_state = term_alloc_bin_match_state(src, 0, &ctx->heap);

                    WRITE_REGISTER_GC_SAFE(dreg, match_state);
                }
                break;
            }

            case OP_MAKE_FUN3: {
                uint32_t fun_index;
                DECODE_LITERAL(fun_index, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t numfree;
                DECODE_LITERAL(numfree, pc)
                TRACE("make_fun3/3, fun_index=%i dreg=%c%i numfree=%i\n", fun_index, T_DEST_REG(dreg), numfree);

                size_t size = numfree + BOXED_FUN_SIZE;
                term *boxed_func = memory_heap_alloc(&ctx->heap, size);

                boxed_func[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
                boxed_func[1] = (term) mod;
                boxed_func[2] = term_from_int(fun_index);

                for (uint32_t j = 0; j < numfree; j++) {
                    term arg;
                    DECODE_COMPACT_TERM(arg, pc);
                    boxed_func[3 + j] = arg;
                }

                term fun = ((term) boxed_func) | TERM_PRIMARY_BOXED;
                WRITE_REGISTER(dreg, fun);
                break;
            }

            case OP_INIT_YREGS: {
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t size;
                DECODE_LITERAL(size, pc);
                for (uint32_t j = 0; j < size; j++) {
                    uint32_t target;
                    DECODE_YREG(target, pc);
                    ctx->e[target] = term_nil();
                }
                break;
            }

            case OP_RECV_MARKER_BIND: {
                DEST_REGISTER(reg_a);
                DECODE_DEST_REGISTER(reg_a, pc);
                DEST_REGISTER(reg_b);
                DECODE_DEST_REGISTER(reg_b, pc);
                TRACE("recv_marker_bind/2: reg1=%c%i reg2=%c%i\n", T_DEST_REG(reg_a), T_DEST_REG(reg_b));
                break;
            }

            case OP_RECV_MARKER_CLEAR: {
                DEST_REGISTER(reg_a);
                DECODE_DEST_REGISTER(reg_a, pc);
                TRACE("recv_marker_clear/1: reg1=%c%i\n", T_DEST_REG(reg_a));
                mailbox_marker_clear(&ctx->mailbox);
                break;
            }

            case OP_RECV_MARKER_RESERVE: {
                DEST_REGISTER(reg_a);
                DECODE_DEST_REGISTER(reg_a, pc);
                TRACE("recv_marker_reserve/1: reg1=%c%i\n", T_DEST_REG(reg_a));
                mailbox_marker_reserve(&ctx->mailbox);
                // Clear register to avoid any issue with GC
                WRITE_REGISTER(reg_a, term_nil());
                break;
            }

            case OP_RECV_MARKER_USE: {
                DEST_REGISTER(reg_a);
                DECODE_DEST_REGISTER(reg_a, pc);
                TRACE("recv_marker_use/1: reg1=%c%i\n", T_DEST_REG(reg_a));
                mailbox_marker_use(&ctx->mailbox);
                break;
            }

            case OP_BS_CREATE_BIN: {
                uint32_t fail;
                DECODE_LABEL(fail, pc);
                uint32_t alloc;
                DECODE_ALLOCATOR_LIST(alloc, pc);
                uint32_t live;
                DECODE_LITERAL(live, pc);
                uint32_t unit;
                DECODE_LITERAL(unit, pc);
                GC_SAFE_DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);
                TRACE("bs_create_bin/6 fail=%i, alloc=%i live=%i unit=%i dreg=%c%i\n", fail, alloc, live, unit, T_DEST_REG_GC_SAFE(dreg));
                DECODE_EXTENDED_LIST_TAG(pc);
                uint32_t list_len;
                DECODE_LITERAL(list_len, pc);
                const uint8_t *list_pc = pc;
                size_t nb_segments = list_len / 6;
                // Verify parameters and compute binary size in first iteration
                size_t binary_size = 0;
                bool reuse_binary = false;
                for (size_t j = 0; j < nb_segments; j++) {
                    term atom_type;
                    DECODE_ATOM(atom_type, pc);
                    int seg;
                    DECODE_LITERAL(seg, pc);
                    int segment_unit;
                    DECODE_LITERAL(segment_unit, pc);
                    term flags;
                    DECODE_COMPACT_TERM(flags, pc);
                    term src;
                    DECODE_COMPACT_TERM(src, pc);
                    term size;
                    DECODE_COMPACT_TERM(size, pc);
                    size_t segment_size = 0;
                    switch (atom_type) {
                        // OTP ignores size for these types
                        case UTF8_ATOM: {
                            VERIFY_IS_INTEGER(src, "bs_create_bin/6", fail);
                            // Silently ignore segment_unit != 0
                            segment_unit = 8;
                            avm_int_t src_value = term_to_int(src);
                            if (UNLIKELY(!bitstring_utf8_size(src_value, &segment_size))) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            break;
                        }
                        case UTF16_ATOM: {
                            VERIFY_IS_INTEGER(src, "bs_create_bin/6", fail);
                            // Silently ignore segment_unit != 0
                            segment_unit = 8;
                            avm_int_t src_value = term_to_int(src);
                            if (UNLIKELY(!bitstring_utf16_size(src_value, &segment_size))) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            break;
                        }
                        case UTF32_ATOM: {
                            VERIFY_IS_INTEGER(src, "bs_create_bin/6", fail);
                            // Silently ignore segment_unit != 0
                            segment_unit = 8;
                            segment_size = 4;
                            break;
                        }
                        case INTEGER_ATOM: {
                            VERIFY_IS_ANY_INTEGER(src, "bs_create_bin/6", fail);
                            VERIFY_IS_SEGMENT_SIZE(size, "bs_create_bin/6", fail);
                            avm_int_t signed_size_value = term_to_int(size);
                            if (UNLIKELY(signed_size_value < 0)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            segment_size = signed_size_value;
                            break;
                        }
                        case FLOAT_ATOM: {
                            if (!term_is_number(src)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            VERIFY_IS_INTEGER(size, "bs_create_bin/6", fail);
                            avm_int_t signed_size_value = term_to_int(size);
                            // The field width is Size * Unit bits and must be
                            // 16, 32 or 64; validate the product, not Size
                            // alone. segment_size is kept as Size so the
                            // binary_size += segment_unit * segment_size below
                            // accounts for the full width.
                            if (UNLIKELY(signed_size_value * segment_unit != 16 && signed_size_value * segment_unit != 32 && signed_size_value * segment_unit != 64)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            segment_size = signed_size_value;
                            break;
                        }
                        case STRING_ATOM: {
                            VERIFY_IS_SEGMENT_SIZE(size, "bs_create_bin/6", fail);
                            avm_int_t signed_size_value = term_to_int(size);
                            if (UNLIKELY(signed_size_value < 0)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            segment_size = signed_size_value;
                            break;
                        }
                        case APPEND_ATOM:
                        case BINARY_ATOM:
                        case PRIVATE_APPEND_ATOM: {
                            VERIFY_IS_BITSTRING(src, "bs_create_bin/6", fail);
                            if (size == ALL_ATOM) {
                                size_t src_bits = term_bit_size(src);
                                if (UNLIKELY(segment_unit == 0 || (src_bits % segment_unit) != 0)) {
                                    if (fail == 0) {
                                        RAISE_ERROR(BADARG_ATOM);
                                    } else {
                                        JUMP_TO_LABEL(mod, fail);
                                    }
                                }
                                if (atom_type == PRIVATE_APPEND_ATOM && j == 0) {
                                    // The accumulator may be a bitstring: its
                                    // storage is reused as a whole, so its
                                    // trailing bits are kept (see
                                    // term_reuse_binary).
                                    reuse_binary = true;
                                }
                                segment_size = src_bits;
                                segment_unit = 1;
                            } else {
                                VERIFY_IS_SEGMENT_SIZE(size, "bs_create_bin/6", fail);
                                avm_int_t signed_size_value = term_to_int(size);
                                if (UNLIKELY(signed_size_value < 0)) {
                                    if (fail == 0) {
                                        RAISE_ERROR(BADARG_ATOM);
                                    } else {
                                        JUMP_TO_LABEL(mod, fail);
                                    }
                                }
                                size_t src_bits = term_bit_size(src);
                                if (segment_unit != 0
                                    && (size_t) signed_size_value > src_bits / (size_t) segment_unit) {
                                    if (fail == 0) {
                                        bool overflows = (size_t) signed_size_value > SIZE_MAX / (size_t) segment_unit;
                                        RAISE_ERROR((overflows ? SYSTEM_LIMIT_ATOM : BADARG_ATOM));
                                    } else {
                                        JUMP_TO_LABEL(mod, fail);
                                    }
                                }
                                segment_size = signed_size_value;
                            }
                            break;
                        }
                        default: {
                            TRACE("bs_create_bin/6: unsupported type atom_index=%i\n", (int) term_to_atom_index(atom_type));
                            RAISE_ERROR(UNSUPPORTED_ATOM);
                        }
                    }
                    if (segment_unit != 0
                        && (size_t) segment_size > SIZE_MAX / (size_t) segment_unit) {
                        RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                    }
                    size_t segment_bits = (size_t) segment_unit * (size_t) segment_size;
                    if (binary_size > SIZE_MAX - segment_bits) {
                        RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                    }
                    binary_size += segment_bits;
                }
                // Allocate and build binary in second iteration. A non-byte-aligned
                // total size yields a bitstring: the whole bytes are stored in a heap
                // binary and wrapped in a sub-binary carrying the trailing bit count.
                size_t trailing_bits = binary_size % 8;
                if (binary_size > SIZE_MAX - 7) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                size_t binary_bytes = (binary_size + 7) / 8;
                if (UNLIKELY(binary_bytes > TERM_MAX_BINARY_SIZE)) {
                    RAISE_ERROR(SYSTEM_LIMIT_ATOM);
                }
                TRIM_LIVE_REGS(live);
                size_t bs_heap_size = alloc + term_binary_heap_size(binary_bytes);
                if (trailing_bits != 0) {
                    bs_heap_size += TERM_BOXED_SUB_BINARY_SIZE;
                }
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, bs_heap_size, live, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term t;
                if (!reuse_binary) {
                    t = term_create_empty_binary(binary_bytes, &ctx->heap, ctx->global);
                    if (UNLIKELY(term_is_invalid_term(t))) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                } else {
                    // t will be created in the first segment (PRIVATE_APPEND case)
                    t = term_invalid_term();
                }
                size_t offset = 0;

                for (size_t j = 0; j < nb_segments; j++) {
                    term atom_type;
                    DECODE_ATOM(atom_type, list_pc);
                    int seg;
                    DECODE_LITERAL(seg, list_pc);
                    int segment_unit;
                    DECODE_LITERAL(segment_unit, list_pc);
                    term flags;
                    DECODE_COMPACT_TERM(flags, list_pc);
                    term src;
                    DECODE_COMPACT_TERM(src, list_pc);
                    term size;
                    DECODE_COMPACT_TERM(size, list_pc);
                    size_t segment_size;
                    avm_int_t flags_value = 0;
                    avm_int64_t src_value = 0;
                    const intn_digit_t *big_src_value = NULL;
                    size_t big_len = 0;
                    intn_integer_sign_t big_sign = IntNPositiveInteger;
                    size_t size_value = 0;
                    switch (atom_type) {
                        case UTF16_ATOM:
                        case UTF32_ATOM:
                        case INTEGER_ATOM:
                        case FLOAT_ATOM:
                            DECODE_FLAGS_LIST(flags_value, flags, opcode);
                            break;
                        default:
                            break;
                    }
                    switch (atom_type) {
                        case STRING_ATOM:
                        case UTF8_ATOM:
                        case UTF16_ATOM:
                        case UTF32_ATOM:
                            src_value = term_to_int(src);
                            break;
                        case INTEGER_ATOM:
                            if (term_is_int(src)
                                || term_boxed_size(src) <= BOXED_TERMS_REQUIRED_FOR_INT64) {
                                src_value = term_maybe_unbox_int64(src);
                            } else {
                                term_to_bigint(src, &big_src_value, &big_len, &big_sign);
                            }
                            break;
                        default:
                            break;
                    }
                    switch (atom_type) {
                        case INTEGER_ATOM:
                        case STRING_ATOM:
                            size_value = (size_t) term_to_int(size);
                            break;
                        case FLOAT_ATOM:
                            size_value = (size_t) term_to_int(size);
                            break;
                        default:
                            break;
                    }
                    switch (atom_type) {
                        case UTF8_ATOM: {
                            bool result = bitstring_insert_utf8(t, offset, src_value, &segment_size);
                            // bitstring_utf8_size was called so bitstring_insert_utf8 succeeds
                            UNUSED(result);
                            assert(result);
                            segment_size *= 8;
                            break;
                        }
                        case UTF16_ATOM: {
                            bool result = bitstring_insert_utf16(t, offset, src_value, flags_value, &segment_size);
                            // bitstring_utf16_size was called so bitstring_insert_utf16 succeeds
                            UNUSED(result);
                            assert(result);
                            segment_size *= 8;
                            break;
                        }
                        case UTF32_ATOM: {
                            bool result = bitstring_insert_utf32(t, offset, src_value, flags_value);
                            if (UNLIKELY(!result)) {
                                TRACE("bs_create_bin/6: Failed to insert character as utf32 into binary: %i\n", result);
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            segment_size = 32;
                            break;
                        }
                        case INTEGER_ATOM: {
                            if (!big_src_value) {
                                bool result = bitstring_insert_integer(t, offset, src_value,
                                    size_value * segment_unit, flags_value);
                                if (UNLIKELY(!result)) {
                                    TRACE("bs_create_bin/6: Failed to insert integer into "
                                          "binary\n");
                                    RAISE_ERROR(BADARG_ATOM);
                                }
                            } else {
                                bool result = bitstring_insert_bigint(t, offset, big_src_value,
                                    big_len, big_sign, size_value * segment_unit, flags_value);
                                if (UNLIKELY(!result)) {
                                    TRACE("bs_create_bin/6: Failed to insert integer into "
                                          "binary\n");
                                    RAISE_ERROR(BADARG_ATOM);
                                }
                            }
                            segment_size = size_value * segment_unit;
                            break;
                        }
                        case FLOAT_ATOM: {
                            avm_float_t float_value = 0;
                            bool is_number = false;
                            if (term_is_float(src)) {
                                float_value = term_to_float(src);
                                is_number = true;
                            } else if (term_is_any_integer(src)) {
                                float_value = term_conv_to_float(src);
                                is_number = isfinite(float_value);
                            }

                            if (UNLIKELY(!is_number)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }

                            // The field width is Size * Unit bits and must be
                            // 16, 32 or 64; validate and dispatch on the
                            // product, not on Size alone.
                            size_t total_size_value = size_value * segment_unit;
                            if (UNLIKELY(total_size_value != 16 && total_size_value != 32 && total_size_value != 64)) {
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }

                            bool result;
                            if (total_size_value == 16) {
                                result = bitstring_insert_f16(t, offset, float_value, flags_value);
                            } else if (total_size_value == 32) {
                                result = bitstring_insert_f32(t, offset, float_value, flags_value);
                            } else {
                                result = bitstring_insert_f64(t, offset, float_value, flags_value);
                            }
                            if (UNLIKELY(!result)) {
                                TRACE("bs_create_bin/6: Failed to insert float into binary\n");
                                if (fail == 0) {
                                    RAISE_ERROR(BADARG_ATOM);
                                } else {
                                    JUMP_TO_LABEL(mod, fail);
                                }
                            }
                            segment_size = total_size_value;
                            break;
                        }
                        case STRING_ATOM: {
                            uint8_t *dst = (uint8_t *) term_binary_data(t);
                            size_t remaining = 0;
                            const uint8_t *str = module_get_str(mod, src_value, &remaining);
                            segment_size = size_value * segment_unit;
                            bitstring_copy_bits(dst, offset, str, segment_size);
                            break;
                        }
                        case APPEND_ATOM:
                        case BINARY_ATOM:
                        case PRIVATE_APPEND_ATOM: {
                            size_t src_bits = term_bit_size(src);
                            if (reuse_binary && j == 0) {
                                // src_bits is the exact bit count: a bitstring
                                // accumulator contributes its trailing bits too
                                t = term_reuse_binary(src, binary_bytes, &ctx->heap, ctx->global);
                                if (UNLIKELY(term_is_invalid_term(t))) {
                                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                                }
                                segment_size = src_bits;
                                break;
                            }
                            uint8_t *dst = (uint8_t *) term_binary_data(t);
                            const uint8_t *bin = (const uint8_t *) term_binary_data(src);
                            size_t copy_bits = src_bits;
                            if (size != ALL_ATOM) {
                                VERIFY_IS_INTEGER(size, "bs_create_bin/6", fail);
                                avm_int_t signed_size_value = term_to_int(size);
                                if (UNLIKELY(signed_size_value < 0)) {
                                    TRACE("bs_create_bin/6: size value less than 0: %i\n", (int) signed_size_value);
                                    RAISE_ERROR(BADARG_ATOM);
                                }
                                copy_bits = ((size_t) signed_size_value) * segment_unit;
                                if (copy_bits > src_bits) {
                                    if (fail == 0) {
                                        RAISE_ERROR(BADARG_ATOM);
                                    } else {
                                        JUMP_TO_LABEL(mod, fail);
                                    }
                                }
                            }
                            bitstring_copy_bits(dst, offset, bin, copy_bits);
                            segment_size = copy_bits;
                            break;
                        }
                        default:
                            UNREACHABLE();
                    }
                    offset += segment_size;
                }
                if (trailing_bits != 0) {
                    t = term_alloc_sub_binary_bits(t, 0, binary_size / 8, (uint8_t) trailing_bits, &ctx->heap);
                }
                WRITE_REGISTER_GC_SAFE(dreg, t);
                break;
            }

            case OP_CALL_FUN2: {
                const uint8_t *orig_pc = pc - 1;
                term tag;
                DECODE_COMPACT_TERM(tag, pc)
                unsigned int args_count;
                DECODE_LITERAL(args_count, pc)
                remaining_reductions--;
                if (UNLIKELY(!remaining_reductions)) {
                    uint32_t live = args_count;
                    uint8_t fun_operand = *pc == COMPACT_EXTENDED_TYPED_REGISTER ? pc[1] : pc[0];
                    if ((fun_operand & 0xF) == COMPACT_XREG) {
                        // The registers between the arguments and the fun are
                        // not live
                        uint32_t fun_reg = fun_operand >> 4;
                        for (; live < fun_reg; live++) {
                            x_regs[live] = term_nil();
                        }
                        if (live == fun_reg) {
                            live++;
                        }
                    }
                    MERGE_FRAGMENTS_IN_CALL(live);
                    SCHEDULE_NEXT(mod, orig_pc);
                }
                term fun;
                DECODE_COMPACT_TERM(fun, pc)

                TRACE("call_fun2/3, tag, args_count=%i, fun\n", args_count);

                if (UNLIKELY(!term_is_function(fun))) {
                    // We can gc as we are raising
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &fun, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }
                    term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                    term_put_tuple_element(new_error_tuple, 0, BADFUN_ATOM);
                    term_put_tuple_element(new_error_tuple, 1, fun);
                    RAISE_ERROR(new_error_tuple);
                }
                CALL_FUN(fun, args_count)
                break;
            }

            case OP_BADRECORD: {
                TRACE("badrecord/1\n");

                term value;
                DECODE_COMPACT_TERM(value, pc)

                // We can gc as we are raising
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &value, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(new_error_tuple, 0, BADRECORD_ATOM);
                term_put_tuple_element(new_error_tuple, 1, value);
                RAISE_ERROR(new_error_tuple);

                break;
            }

            case OP_UPDATE_RECORD: {

                term hint;
                DECODE_ATOM(hint, pc);
                int size;
                DECODE_LITERAL(size, pc);
                term src;
                DECODE_COMPACT_TERM(src, pc);
                DEST_REGISTER(dreg);
                DECODE_DEST_REGISTER(dreg, pc);
                if (UNLIKELY(!term_is_tuple(src) || (size != term_get_tuple_arity(src)))) {
                    fprintf(stderr, "update_record/5 !term_is_tuple(src) or size doesn't match\n");
                    AVM_ABORT();
                }
                DECODE_EXTENDED_LIST_TAG(pc);
                int list_len;
                DECODE_LITERAL(list_len, pc);

                if (hint == INPLACE_ATOM) {
                    // The compiler proved src unique and dying with this
                    // update (and never a literal): update destructively.
                    // The write barrier covers stores into a promoted tuple.
                    TRACE("update_record/5 hint=inplace, size=%i, src=%p, updates_len=%d\n", size, (void *) src, list_len);
                    for (int j = 0; j < list_len; j += 2) {
                        int update_ix;
                        DECODE_LITERAL(update_ix, pc);
                        term update_value;
                        DECODE_COMPACT_TERM(update_value, pc);
                        term_put_tuple_element(src, update_ix - 1, update_value);
                        memory_record_old_cell_write(ctx, term_to_term_ptr(src) + update_ix);
                    }
                    WRITE_REGISTER(dreg, src);
                    break;
                }

                term dst;
                dst = term_alloc_tuple(size, &ctx->heap);

                TRACE("update_record/5 hint=%" TERM_X_FMT ", size=%i, src=%p, dst=%p, updates_len=%d\n", hint, size, (void *) src, (void *) dst, list_len);
                bool reuse = hint == REUSE_ATOM;
                for (int j = 0; j < size; j++) {
                    term_put_tuple_element(dst, j, term_get_tuple_element(src, j));
                }
                for (int j = 0; j < list_len; j += 2) {
                    int update_ix;
                    DECODE_LITERAL(update_ix, pc);
                    term update_value;
                    DECODE_COMPACT_TERM(update_value, pc);
                    if (reuse) {
                        term old_value = term_get_tuple_element(dst, update_ix - 1);
                        TermCompareResult result = term_compare(update_value, old_value, (TermCompareOpts) (TermCompareExact | TermCompareEqualOnly), ctx->global);
                        if (result == TermEquals) {
                            continue;
                        } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
                            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                        }
                        reuse = false;
                    }
                    term_put_tuple_element(dst, update_ix - 1, update_value);
                }
                if (reuse) {
                    WRITE_REGISTER(dreg, src);
                } else {
                    WRITE_REGISTER(dreg, dst);
                }
                break;
            }

            case OP_BS_MATCH: {
                TRACE("bs_match/3\n");

                int fail;
                DECODE_LABEL(fail, pc);
                term match_state;
                DECODE_COMPACT_TERM(match_state, pc);
                VERIFY_IS_MATCH_STATE(match_state, "bs_match/3", fail)
                term bs_bin = term_get_match_state_binary(match_state);
                size_t bs_offset = term_get_match_state_offset(match_state);
                DECODE_EXTENDED_LIST_TAG(pc);
                int list_len;
                DECODE_LITERAL(list_len, pc);
                int j = 0;
                while (j < list_len) {
                    term command;
                    DECODE_ATOM(command, pc);
                    j++;
                    switch (command) {
                        case ENSURE_AT_LEAST_ATOM: {
                            int stride;
                            DECODE_LITERAL(stride, pc);
                            j++;
                            int unit;
                            DECODE_LITERAL(unit, pc);
                            j++;
                            if (UNLIKELY(stride < 0)) {
                                RAISE_ERROR(BADARG_ATOM);
                            }
                            size_t unsigned_stride = (size_t) stride;
                            size_t remaining = term_bit_size(bs_bin) - bs_offset;
                            if (remaining < unsigned_stride || (remaining - unsigned_stride) % unit != 0) {
                                TRACE("bs_match/3: ensure_at_least failed -- bs_offset = %d, stride = %d, unit = %d\n", (int) bs_offset, (int) stride, (int) unit);
                                goto bs_match_jump_to_fail;
                            }
                            break;
                        }

                        case ENSURE_EXACTLY_ATOM: {
                            int stride;
                            DECODE_LITERAL(stride, pc);
                            j++;
                            if (UNLIKELY(stride < 0)) {
                                RAISE_ERROR(BADARG_ATOM);
                            }
                            size_t unsigned_stride = (size_t) stride;
                            if (term_bit_size(bs_bin) - bs_offset != unsigned_stride) {
                                TRACE("bs_match/3: ensure_exactly failed -- bs_offset = %lu, stride = %lu\n", (unsigned long) bs_offset, (unsigned long) stride);
                                goto bs_match_jump_to_fail;
                            }
                            break;
                        }

                        case INTEGER_ATOM: {
                            uint32_t live;
                            DECODE_LITERAL(live, pc);
                            j++;
                            term flags;
                            DECODE_COMPACT_TERM(flags, pc);
                            j++;
                            avm_int_t flags_value;
                            DECODE_FLAGS_LIST(flags_value, flags, opcode)
                            // The size of a bs_match integer command is always a literal
                            int size;
                            DECODE_LITERAL(size, pc);
                            j++;
                            int unit;
                            DECODE_LITERAL(unit, pc);
                            j++;
                            // context_clean_registers(ctx, live); // TODO: check if needed
                            avm_int_t increment = (avm_int_t) size * unit;
                            union maybe_unsigned_int64 value;
                            term t;
                            if (increment <= 64) {
                                bool status = bitstring_extract_integer(bs_bin, bs_offset, increment, flags_value, &value);
                                if (UNLIKELY(!status)) {
                                    TRACE("bs_match/3: error extracting integer.\n");
                                    goto bs_match_jump_to_fail;
                                }
                                if ((flags_value & SignedInteger) || (value.u <= INT64_MAX)) {
                                    t = maybe_alloc_boxed_integer_fragment(ctx, value.s);
                                } else {
                                    intn_digit_t int_buf[INTN_UINT64_LEN];
                                    intn_from_uint64(value.u, int_buf);
                                    t = make_bigint_from_digits(
                                        ctx, int_buf, IntNPositiveInteger, INTN_UINT64_LEN);
                                }
                                if (UNLIKELY(term_is_invalid_term(t))) {
                                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                                }
                            } else if (increment <= INTN_MAX_UNSIGNED_BITS_SIZE) {
                                uint8_t int_bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
                                size_t int_bytes_size;
                                if (!bitstring_extract_bigint_bytes(bs_bin, bs_offset, increment,
                                        flags_value, int_bytes, &int_bytes_size)) {
                                    goto bs_match_jump_to_fail;
                                }

                                t = extract_nbits_integer(ctx, int_bytes, int_bytes_size,
                                    bitstring_flags_to_intn_opts(flags_value));
                                if (term_is_invalid_term(t)) {
                                    HANDLE_ERROR();
                                }
                            } else {
                                RAISE_ERROR(UNSUPPORTED_ATOM);
                            }
                            DEST_REGISTER(dreg);
                            DECODE_DEST_REGISTER(dreg, pc);
                            j++;
                            WRITE_REGISTER(dreg, t);
                            bs_offset += increment;
                            break;
                        }

                        case BINARY_ATOM: {
                            uint32_t live;
                            DECODE_LITERAL(live, pc);
                            j++;
                            term flags;
                            DECODE_COMPACT_TERM(flags, pc);
                            j++;
                            // TODO : determine what this is used for
                            avm_int_t flags_value;
                            DECODE_FLAGS_LIST(flags_value, flags, opcode)
                            int size;
                            DECODE_LITERAL(size, pc);
                            j++;
                            int unit;
                            DECODE_LITERAL(unit, pc);
                            j++;
                            int matched_bits = size * unit;
                            if ((bs_offset + matched_bits) > term_bit_size(bs_bin)) {
                                TRACE("bs_match/3: insufficient capacity\n");
                                goto bs_match_jump_to_fail;
                            }
                            size_t heap_size = bitstring_slice_heap_size(bs_bin, bs_offset, matched_bits);
                            TRIM_LIVE_REGS(live);
                            x_regs[live] = match_state;
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            match_state = x_regs[live];
                            bs_bin = term_get_match_state_binary(match_state);
                            term t = bitstring_slice(bs_bin, bs_offset, matched_bits, &ctx->heap, ctx->global);
                            if (UNLIKELY(term_is_invalid_term(t))) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            DEST_REGISTER(dreg);
                            DECODE_DEST_REGISTER(dreg, pc);
                            j++;
                            WRITE_REGISTER(dreg, t);
                            bs_offset += matched_bits;
                            break;
                        }

                        case GET_TAIL_ATOM: {
                            uint32_t live;
                            DECODE_LITERAL(live, pc);
                            j++;
                            int unit;
                            DECODE_LITERAL(unit, pc);
                            j++;
                            size_t heap_size = bitstring_get_tail_heap_size(bs_bin, bs_offset);
                            TRIM_LIVE_REGS(live);
                            x_regs[live] = match_state;
                            if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_size, live + 1, x_regs, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            match_state = x_regs[live];
                            bs_bin = term_get_match_state_binary(match_state);
                            term t = bitstring_get_tail(bs_bin, bs_offset, &ctx->heap, ctx->global);
                            if (UNLIKELY(term_is_invalid_term(t))) {
                                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                            }
                            DEST_REGISTER(dreg);
                            DECODE_DEST_REGISTER(dreg, pc);
                            j++;
                            WRITE_REGISTER(dreg, t);
                            break;
                        }

                        case EQUAL_COLON_EQUAL_ATOM: {
                            // genot.tab says Live, but compiler always put nil
                            DECODE_NIL(pc);
                            j++;
                            int size;
                            DECODE_LITERAL(size, pc);
                            j++;
                            avm_int_t pattern_value;
                            DECODE_LITERAL(pattern_value, pc);
                            j++;
                            if (size > 64) {
                                // TODO: implement support for big integers also here
                                RAISE_ERROR(BADARG_ATOM);
                            }
                            union maybe_unsigned_int64 matched_value;
                            bool status = bitstring_extract_integer(bs_bin, bs_offset, size, 0, &matched_value);
                            if (UNLIKELY(!status)) {
                                TRACE("bs_match/3: error extracting integer for =:=.\n");
                                goto bs_match_jump_to_fail;
                            }
                            if (matched_value.s != pattern_value) {
                                TRACE("bs_match/3: =:= : value doesn't match %lu != %lu\n", (unsigned long) pattern_value, (unsigned long) matched_value.s);
                                goto bs_match_jump_to_fail;
                            }
                            bs_offset += size;
                            break;
                        }

                        case SKIP_ATOM: {
                            int stride;
                            DECODE_LITERAL(stride, pc);
                            j++;
                            bs_offset += stride;
                            break;
                        }

                        default:
                            fprintf(stderr, "bs_match/3: undecoded command: %i, j = %d, list_len = %d\n\n", (int) term_to_atom_index(command), j, list_len);
                            fprintf(stderr, "failed at %" PRIuPTR "\n", pc - code);

                            AVM_ABORT();
                    }
                    term_set_match_state_offset(match_state, bs_offset);
                }
                break;

            bs_match_jump_to_fail:
                JUMP_TO_ADDRESS(mod->labels[fail]);

#if MAXIMUM_OTP_COMPILER_VERSION >= 29
                case OP_BIF3: {
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
                    uint32_t bif;
                    DECODE_LITERAL(bif, pc);
                    term arg1;
                    DECODE_COMPACT_TERM(arg1, pc)
                    term arg2;
                    DECODE_COMPACT_TERM(arg2, pc)
                    term arg3;
                    DECODE_COMPACT_TERM(arg3, pc);
                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);

                    TRACE("bif3/6 bif=%i, fail=%i, dreg=%c%i\n", bif, fail_label, T_DEST_REG(dreg));

                    const struct ExportedFunction *exported_bif = mod->imported_funcs[bif];
                    BifImpl3 func = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif3_ptr;
                    DEBUG_FAIL_NULL(func);
                    term ret = func(ctx, fail_label, arg1, arg2, arg3);
                    if (UNLIKELY(term_is_invalid_term(ret))) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        } else {
                            HANDLE_ERROR();
                        }
                    }

                    WRITE_REGISTER(dreg, ret);

                    break;
                }

                case OP_IS_ANY_NATIVE_RECORD: {
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
                    term src;
                    DECODE_COMPACT_TERM(src, pc);
                    TRACE("is_any_native_record/2 fail=%u\n", (unsigned) fail_label);
                    if (!term_is_record(src)) {
                        pc = mod->labels[fail_label];
                    }
                    break;
                }

                case OP_IS_NATIVE_RECORD: {
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
                    term src;
                    DECODE_COMPACT_TERM(src, pc);
                    term mod_atom;
                    DECODE_ATOM(mod_atom, pc);
                    term rec_name;
                    DECODE_ATOM(rec_name, pc);

                    TRACE("is_native_record/4 fail=%u, mod=0x%" TERM_X_FMT ", name=0x%" TERM_X_FMT "\n",
                        (unsigned) fail_label, mod_atom, rec_name);

                    bool matches = false;
                    if (term_is_record(src)) {
                        const struct RecordDef *def = term_get_record_def(src);
                        matches = (def->module == mod_atom) && (def->name == rec_name);
                    }
                    if (!matches) {
                        pc = mod->labels[fail_label];
                    }
                    break;
                }

                case OP_GET_RECORD_ELEMENTS:
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                case OP_GET_RECORD_ELEMENTS_ID:
#endif
                {
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                    // Dispatch is switch (*pc++), so the opcode byte is the
                    // one just behind pc: the two forms differ only by the
                    // extra operand read below.
                    uint8_t elements_opcode = pc[-1];
#endif
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                    if (elements_opcode == OP_GET_RECORD_ELEMENTS_ID) {
                        // What the loader could have resolved ahead of time:
                        // the record name, a {Module, Name} pair, or [] when
                        // nothing is known. The captured definition in src is
                        // what decides here either way, so drop it -- the OTP
                        // emulator rewrites both forms to the same
                        // i_get_record_elements (erts ops.tab).
                        if (UNLIKELY(!skip_atom_or_literal_operand(&pc))) {
                            VM_ABORT();
                        }
                    }
#endif
                    DEST_REGISTER(src_reg);
                    DECODE_DEST_REGISTER(src_reg, pc);
                    DECODE_EXTENDED_LIST_TAG(pc);
                    uint32_t list_len;
                    DECODE_LITERAL(list_len, pc);

                    TRACE("get_record_elements/3 fail=%u, list_len=%u\n", (unsigned) fail_label, list_len);

                    term src = READ_DEST_REGISTER(src_reg);
                    const struct RecordDef *def = term_is_record(src)
                        ? term_get_record_def(src) : NULL;

                    // Two-pass to validate without writing dest
                    const uint8_t *list_pc = pc;
                    bool any_missing = (def == NULL);
                    for (uint32_t j = 0; j < list_len; j += 2) {
                        term field_name;
                        DECODE_ATOM(field_name, pc);
                        DEST_REGISTER(dreg);
                        DECODE_DEST_REGISTER(dreg, pc);
                        UNUSED(dreg);

                        if (def != NULL && !any_missing) {
                            bool found = false;
                            for (size_t k = 0; k < def->num_fields; k++) {
                                if (def->fields[k].name == field_name) {
                                    found = true;
                                    break;
                                }
                            }
                            if (!found) {
                                any_missing = true;
                            }
                        }
                    }

                    if (any_missing) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        }
                        (void) raise_badrecord(ctx, src);
                        HANDLE_ERROR();
                    }

                    const uint8_t *end_pc = pc;
                    pc = list_pc;
                    for (uint32_t j = 0; j < list_len; j += 2) {
                        term field_name;
                        DECODE_ATOM(field_name, pc);
                        DEST_REGISTER(dreg);
                        DECODE_DEST_REGISTER(dreg, pc);
                        for (size_t k = 0; k < def->num_fields; k++) {
                            if (def->fields[k].name == field_name) {
                                WRITE_REGISTER(dreg, term_get_record_value(src, k));
                                break;
                            }
                        }
                    }
                    pc = end_pc;
                    break;
                }

                case OP_PUT_RECORD:
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                case OP_UPDATE_RECORD_ID:
#endif
                {
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                    uint8_t record_opcode = pc[-1];
#endif
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
#if MAXIMUM_OTP_COMPILER_VERSION >= 30
                    if (record_opcode == OP_UPDATE_RECORD_ID) {
                        // The hint tells the compiler's allocator whether the
                        // source may be reused; OTP's emulator drops it (erts
                        // ops.tab) and so does this: the update below always
                        // builds a fresh record.
                        term hint;
                        DECODE_ATOM(hint, pc);
                        UNUSED(hint);
                    }
#endif
                    // The compiler emits id as either an atom or a 2-tuple
                    // literal {Module, Name}. A tuple is loaded into a heap
                    // fragment, so id must not be used after the
                    // memory_ensure_free_with_roots call below.
                    term id;
                    DECODE_COMPACT_TERM(id, pc);

                    // src may decode to a value living on the context heap
                    // (X/Y register reference), so remember its position to
                    // re-decode after a possible GC.
                    const uint8_t *src_pc = pc;
                    term src;
                    DECODE_COMPACT_TERM(src, pc);

                    // GC-safe form: the upcoming memory_ensure_free_with_roots
                    // can move ctx->e, which would invalidate a raw dreg_t
                    // pointing into the Y register stack.
                    GC_SAFE_DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER_GC_SAFE(dreg, pc);
                    uint32_t live;
                    DECODE_LITERAL(live, pc);
                    DECODE_EXTENDED_LIST_TAG(pc);
                    uint32_t list_len;
                    DECODE_LITERAL(list_len, pc);

                    TRACE("put_record/6 id=0x%" TERM_X_FMT ", live=%u, list_len=%u\n", id, live, list_len);

                    // Like ERTS, an update ignores id.
                    const struct RecordDef *def = NULL;
                    if (term_is_record(src)) {
                        def = term_get_record_def(src);
                    } else if (term_is_nil(src)) {
                        if (term_is_atom(id)) {
                            // Local record: name atom only, resolve against current module.
                            def = module_find_record_def(mod, id);
                        } else if (term_is_tuple(id) && term_get_tuple_arity(id) == 2) {
                            // Cross-module record: literal {Module, Name}, which
                            // requires the record to be exported.
                            def = module_find_record_def_global(ctx->global,
                                term_get_tuple_element(id, 0),
                                term_get_tuple_element(id, 1));
                            if (def != NULL && !def->is_exported) {
                                def = NULL;
                            }
                        }
                    }
                    if (UNLIKELY(def == NULL)) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        }
                        (void) raise_badrecord(ctx, term_is_nil(src) ? id : src);
                        HANDLE_ERROR();
                    }

                    size_t num_fields = def->num_fields;
                    // A record instance occupies num_fields + 2 heap words
                    // (header + def pointer + values).
                    size_t heap_need = num_fields + 2;

                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need,
                            MINI(MAX_REG, (int) live), x_regs, MEMORY_CAN_SHRINK)
                                != MEMORY_GC_OK)) {
                        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                    }

                    // src may have been a register reference; re-read post-GC.
                    {
                        const uint8_t *redec_pc = src_pc;
                        DECODE_COMPACT_TERM(src, redec_pc);
                    }

                    term dst_record = term_alloc_record(def, num_fields, &ctx->heap);

                    if (term_is_nil(src)) {
                        for (size_t i = 0; i < num_fields; i++) {
                            term_put_record_value(dst_record, i, term_nil());
                        }
                        // Defaults must resolve against the defining module's
                        // atom/literal tables, not the executing module's.
                        Module *owning_mod = globalcontext_get_module(
                            ctx->global, term_to_atom_index(def->module));
                        if (UNLIKELY(owning_mod == NULL)) {
                            (void) raise_badrecord(ctx, def->name);
                            HANDLE_ERROR();
                        }
                        for (size_t i = 0; i < num_fields; i++) {
                            if (def->fields[i].default_encoded == NULL) {
                                continue;
                            }
                            term default_val = module_decode_record_default(
                                owning_mod, ctx, def->fields[i].default_encoded);
                            if (UNLIKELY(term_is_invalid_term(default_val))) {
                                (void) raise_badrecord(ctx, def->name);
                                HANDLE_ERROR();
                            }
                            term_put_record_value(dst_record, i, default_val);
                        }
                        // Mark fields without a default as invalid until provided, so
                        // that missing ones can be detected once the updates are applied.
                        for (size_t i = 0; i < num_fields; i++) {
                            if (def->fields[i].default_encoded == NULL) {
                                term_put_record_value(dst_record, i, term_invalid_term());
                            }
                        }
                    } else {
                        for (size_t i = 0; i < num_fields; i++) {
                            term_put_record_value(dst_record, i, term_get_record_value(src, i));
                        }
                    }

                    term bad_field = term_invalid_term();
                    for (uint32_t j = 0; j < list_len; j += 2) {
                        term field_name;
                        DECODE_ATOM(field_name, pc);
                        term value;
                        DECODE_COMPACT_TERM(value, pc);

                        size_t k = 0;
                        while (k < num_fields && def->fields[k].name != field_name) {
                            k++;
                        }
                        if (k < num_fields) {
                            term_put_record_value(dst_record, k, value);
                        } else if (term_is_invalid_term(bad_field)) {
                            bad_field = field_name;
                        }
                    }
                    // A field without a default must be provided. Always reset the
                    // markers so that an abandoned record is valid for the GC.
                    term missing_field = term_invalid_term();
                    if (term_is_nil(src)) {
                        for (size_t i = 0; i < num_fields; i++) {
                            if (term_is_invalid_term(term_get_record_value(dst_record, i))) {
                                if (term_is_invalid_term(missing_field)) {
                                    missing_field = def->fields[i].name;
                                }
                                term_put_record_value(dst_record, i, term_nil());
                            }
                        }
                    }
                    if (UNLIKELY(!term_is_invalid_term(bad_field))) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        }
                        (void) raise_badfield(ctx, def, term_to_atom_index(bad_field));
                        HANDLE_ERROR();
                    }

                    if (UNLIKELY(!term_is_invalid_term(missing_field))) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        }
                        (void) raise_novalue(ctx, def, term_to_atom_index(missing_field));
                        HANDLE_ERROR();
                    }

                    WRITE_REGISTER_GC_SAFE(dreg, dst_record);
                    break;
                }

                case OP_IS_RECORD_ACCESSIBLE: {
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
                    term src;
                    DECODE_COMPACT_TERM(src, pc);
                    term scope;
                    DECODE_ATOM(scope, pc);

                    TRACE("is_record_accessible/3 fail=%u, scope=0x%" TERM_X_FMT "\n",
                        (unsigned) fail_label, scope);

                    bool accessible = false;
                    if (term_is_record(src)) {
                        const struct RecordDef *def = term_get_record_def(src);
                        if (def->is_exported || (scope != EXTERNAL_ATOM && module_get_name(mod) == def->module)) {
                            accessible = true;
                        }
                    }
                    if (!accessible) {
                        pc = mod->labels[fail_label];
                    }
                    break;
                }

                case OP_GET_RECORD_FIELD: {
                    uint32_t fail_label;
                    DECODE_LABEL(fail_label, pc);
                    term src;
                    DECODE_COMPACT_TERM(src, pc);
                    term id;
                    DECODE_COMPACT_TERM(id, pc);
                    term field;
                    DECODE_ATOM(field, pc);
                    DEST_REGISTER(dreg);
                    DECODE_DEST_REGISTER(dreg, pc);

                    TRACE("get_record_field/5 fail=%u, field=0x%" TERM_X_FMT "\n",
                        (unsigned) fail_label, field);

                    term value = record_get_field(ctx, fail_label, src, id, field);
                    if (UNLIKELY(term_is_invalid_term(value))) {
                        if (fail_label) {
                            pc = mod->labels[fail_label];
                            break;
                        }
                        HANDLE_ERROR();
                    }

                    WRITE_REGISTER(dreg, value);
                    break;
                }
#endif

                case OP_NIF_START: {
                    TRACE("nif_start/0\n");
                    break;
                }

#if MAXIMUM_OTP_COMPILER_VERSION >= 27
                case OP_EXECUTABLE_LINE: {
                    term location;
                    DECODE_COMPACT_TERM(location, pc);
                    uint32_t line_number;
                    DECODE_LITERAL(line_number, pc);

                    TRACE("executable_line/2 location=0x%" TERM_X_FMT ", line=%u\n", location, line_number);

                    USED_BY_TRACE(location);
                    break;
                }
#endif

#if MAXIMUM_OTP_COMPILER_VERSION >= 28
                case OP_DEBUG_LINE: {
                    term kind;
                    DECODE_COMPACT_TERM(kind, pc);
                    uint32_t location_index;
                    DECODE_LITERAL(location_index, pc);
                    uint32_t index;
                    DECODE_LITERAL(index, pc);
                    uint32_t live;
                    DECODE_LITERAL(live, pc);

                    TRACE("debug_line/4 kind=0x%" TERM_X_FMT ", location=%u, index=%u, live=%u\n", kind, location_index, index, live);

                    USED_BY_TRACE(kind);
                    break;
                }
#endif
            }

            default:
                printf("Undecoded opcode: %i\n", pc[-1]);
                fprintf(stderr, "failed at %" PRIuPTR "\n", pc - code);
                AVM_ABORT();
                return 1;
        }

        continue;

#endif

#ifndef AVM_NO_EMU
    do_abort:
        context_set_exception_class(ctx, ERROR_ATOM);
        ctx->exception_reason = VM_ABORT_ATOM;
#endif

    handle_error: {
        context_abandon_receive(ctx);

        x_regs[0] = context_exception_class(ctx);
        x_regs[1] = ctx->exception_reason;
        x_regs[2] = ctx->exception_stacktrace;

        int target_label = context_get_catch_label(ctx, &mod);
        if (target_label) {
#if AVM_NO_JIT
            code = mod->code->code;
            JUMP_TO_ADDRESS(mod->labels[target_label]);
#elif AVM_NO_EMU
            native_pc = module_get_native_entry_point(mod, target_label);
            continue;
#else
            if (mod->native_code) {
                native_pc = module_get_native_entry_point(mod, target_label);
                continue;
            } else {
                native_pc = NULL;
                code = mod->code->code;
                JUMP_TO_ADDRESS(mod->labels[target_label]);
            }
#endif
        }
    }

#ifdef AVM_PRINT_PROCESS_CRASH_DUMPS
        // Do not print crash dump on exit/1: as on BEAM, a deliberate exit of
        // a plain process is silent whatever the reason; only error (and
        // nocatch) classes are reported.
        if (x_regs[0] != LOWERCASE_EXIT_ATOM) {
            context_dump(ctx);
        }
#endif

        if (x_regs[0] == LOWERCASE_EXIT_ATOM) {
            ctx->exit_reason = x_regs[1];
        } else {
            bool throw = ctx->x[0] == THROW_ATOM;

            int exit_reason_tuple_size = (throw ? TUPLE_SIZE(2) : 0) + TUPLE_SIZE(2);
            if (memory_ensure_free_with_roots(ctx, exit_reason_tuple_size, 1, x_regs + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                ctx->exit_reason = OUT_OF_MEMORY_ATOM;
            } else {
                term error_term;
                if (throw) {
                    error_term = term_alloc_tuple(2, &ctx->heap);
                    term_put_tuple_element(error_term, 0, NOCATCH_ATOM);
                    term_put_tuple_element(error_term, 1, x_regs[1]);
                } else {
                    // error
                    error_term = x_regs[1];
                }

                term exit_reason_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(exit_reason_tuple, 0, error_term);
                term_put_tuple_element(exit_reason_tuple, 1, term_nil());
                ctx->exit_reason = exit_reason_tuple;
            }
        }

    terminate_context:
        TRACE("-- Code execution finished for %i--\n", (int) ctx->process_id);
        GlobalContext *global = ctx->global;
        if (ctx->leader) {
            scheduler_stop_all(global);
        }
        scheduler_terminate(ctx);
        ctx = scheduler_run(global);
        goto schedule_in;
    }
}

#ifndef __clang__
#pragma GCC diagnostic pop
#else
#pragma clang diagnostic pop
#endif

#undef DECODE_COMPACT_TERM

#ifdef __cplusplus
}
#endif
