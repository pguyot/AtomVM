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

#include "jit.h"
#include "memory.h"

#ifndef AVM_NO_JIT

#include "bif.h"
#include "bitstring.h"
#include "context.h"
#include "debug.h"
#include "defaultatoms.h"
#include "dist_nifs.h"
#include "module.h"
#include "native_call.h"
#include "nifs.h"
#include "refc_binary.h"
#include "scheduler.h"
#include "stacktrace.h"
#include "sys.h"
#include "term.h"
#include "termmap_champ.h"
#include "utils.h"

#include <math.h>
#include <stddef.h>
#ifndef AVM_NO_JIT_DWARF
#include <stdlib.h>
#include <string.h>
#ifdef AVM_IMPORT_SLOT_UPDATE_DELAY
#include <time.h>
#endif

#if TERM_BYTES == 4
// ELF32 structures
typedef struct
{
    unsigned char e_ident[16];
    uint16_t e_type;
    uint16_t e_machine;
    uint32_t e_version;
    uint32_t e_entry;
    uint32_t e_phoff;
    uint32_t e_shoff;
    uint32_t e_flags;
    uint16_t e_ehsize;
    uint16_t e_phentsize;
    uint16_t e_phnum;
    uint16_t e_shentsize;
    uint16_t e_shnum;
    uint16_t e_shstrndx;
} Elf_Ehdr;

typedef struct
{
    uint32_t sh_name;
    uint32_t sh_type;
    uint32_t sh_flags;
    uint32_t sh_addr;
    uint32_t sh_offset;
    uint32_t sh_size;
    uint32_t sh_link;
    uint32_t sh_info;
    uint32_t sh_addralign;
    uint32_t sh_entsize;
} Elf_Shdr;

#elif TERM_BYTES == 8
// ELF64 structures
typedef struct
{
    unsigned char e_ident[16];
    uint16_t e_type;
    uint16_t e_machine;
    uint32_t e_version;
    uint64_t e_entry;
    uint64_t e_phoff;
    uint64_t e_shoff;
    uint32_t e_flags;
    uint16_t e_ehsize;
    uint16_t e_phentsize;
    uint16_t e_phnum;
    uint16_t e_shentsize;
    uint16_t e_shnum;
    uint16_t e_shstrndx;
} Elf_Ehdr;

typedef struct
{
    uint32_t sh_name;
    uint32_t sh_type;
    uint64_t sh_flags;
    uint64_t sh_addr;
    uint64_t sh_offset;
    uint64_t sh_size;
    uint32_t sh_link;
    uint32_t sh_info;
    uint64_t sh_addralign;
    uint64_t sh_entsize;
} Elf_Shdr;

#else
#error TERM_BYTES should be 4 or 8
#endif

// ELF symbol type extraction
#define ELF_ST_TYPE(info) ((info) &0xf)

#endif

// #define ENABLE_TRACE
#include "trace.h"

// JIT_ENTRY_SHIM: attributes of the entry shims of the pinned-register
// convention. They keep instrumentation out of the shims, where it would run
// before the pinned registers are read: see the comment above JS_READ for
// what this covers and what it does not. None of them changes the code of a
// build without instrumentation. It can be defined on the command line, for
// PGO builds that reserve the pinned registers instead (same comment).
#ifdef __has_attribute
#define JIT_HAS_ATTRIBUTE(attribute) __has_attribute(attribute)
#else
#define JIT_HAS_ATTRIBUTE(attribute) 0
#endif

// clang never inlines across a difference in this attribute, even without
// profiling, so it is set there only when counters are being emitted.
#if JIT_HAS_ATTRIBUTE(no_profile_instrument_function) \
    && (!defined(__clang__) || defined(__LLVM_INSTR_PROFILE_GENERATE))
#define JIT_SHIM_NO_PROFILE __attribute__((no_profile_instrument_function))
#else
#define JIT_SHIM_NO_PROFILE
#endif

// -finstrument-functions and -pg
#if JIT_HAS_ATTRIBUTE(no_instrument_function)
#define JIT_SHIM_NO_INSTRUMENT __attribute__((no_instrument_function))
#else
#define JIT_SHIM_NO_INSTRUMENT
#endif

// With clang, no_sanitize("thread") keeps the call to __tsan_func_entry.
#if JIT_HAS_ATTRIBUTE(disable_sanitizer_instrumentation)
#define JIT_SHIM_NO_SANITIZE __attribute__((disable_sanitizer_instrumentation))
#elif JIT_HAS_ATTRIBUTE(no_sanitize)
#define JIT_SHIM_NO_SANITIZE __attribute__((no_sanitize("address", "thread", "undefined")))
#else
#define JIT_SHIM_NO_SANITIZE
#endif

#if JIT_HAS_ATTRIBUTE(no_sanitize_coverage)
#define JIT_SHIM_NO_SANITIZE_COVERAGE __attribute__((no_sanitize_coverage))
#else
#define JIT_SHIM_NO_SANITIZE_COVERAGE
#endif

#ifndef JIT_ENTRY_SHIM
#ifdef JIT_PINNED_JIT_STATE
#define JIT_ENTRY_SHIM     \
    JIT_SHIM_NO_PROFILE    \
    JIT_SHIM_NO_INSTRUMENT \
    JIT_SHIM_NO_SANITIZE   \
    JIT_SHIM_NO_SANITIZE_COVERAGE
#else
#define JIT_ENTRY_SHIM
#endif
#endif

// JIT_INLINE_IN_SHIM: a function that must be inlined in its entry shim. It
// takes the attributes of the shim, as GCC refuses to compile a call to an
// always_inline function that differs in no_profile_instrument_function when
// only its early inliner runs (-O0, -Og). A sanitizer would not see the
// atomic accesses of a function inlined in a shim: it stays out of line
// there, and also in unoptimized builds, for coverage.
#if defined(__SANITIZE_ADDRESS__) || defined(__SANITIZE_THREAD__)
#define JIT_SANITIZED 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer) || __has_feature(thread_sanitizer)
#define JIT_SANITIZED 1
#endif
#endif
#if defined(__OPTIMIZE__) && !defined(JIT_SANITIZED)
#define JIT_INLINE_IN_SHIM inline __attribute__((always_inline)) JIT_ENTRY_SHIM
#else
#define JIT_INLINE_IN_SHIM
#endif

// The inline bs_get_integer fast path resolves refc binary data pointers in
// generated code; verify the layout constants mirrored in libs/jit/src/term.hrl.
_Static_assert(offsetof(struct RefcBinary, data) == 5 * sizeof(term),
    "REFC_BINARY_DATA_OFFSET_WORDS is 5 in libs/jit/src/term.hrl");
_Static_assert(RefcBinaryIsConst == 1, "REFC_BINARY_IS_CONST is 1 in libs/jit/src/term.hrl");
_Static_assert(RefcBinaryIsResourceManaged == 2,
    "REFC_BINARY_IS_RESOURCE_MANAGED is 2 in libs/jit/src/term.hrl");

// The inline cross-module return fast path resolves the target module in
// generated code: ctx->global->modules_by_index[cp >> 24]->native_code.
_Static_assert(offsetof(Context, global) == 0,
    "global is the first Context field (cross-module return fast path)");
_Static_assert(offsetof(GlobalContext, modules_by_index) == 0,
    "modules_by_index is the first GlobalContext field (cross-module return fast path)");

// The inline allocate/test_heap/put_list fast paths in the 64-bit backends read
// these Context fields at hard-coded offsets.
#if TERM_BYTES == 8
_Static_assert(offsetof(Context, heap.heap_ptr) == 0x18,
    "heap_ptr is at ctx+0x18 in 64-bit jit backends");
_Static_assert(offsetof(Context, heap.heap_end) == 0x20,
    "heap_end is at ctx+0x20 in 64-bit jit backends");
_Static_assert(offsetof(Context, heap_slack_limit) == 0x1A0,
    "heap_slack_limit is at ctx+0x1A0 in 64-bit jit backends");
#ifndef JIT_CONSTANTS_BEFORE_CODE
_Static_assert(offsetof(struct JITState, cp_base) == 0x28,
    "cp_base is at jit_state+0x28 in jit/src/jit_riscv64.erl");
#endif
#endif

// Module of the code that called a primitive. The functions that need it have
// JIT_MODULE_PARAM after jit_state, and are given JIT_MODULE_ARG.
#ifdef JIT_NATIVE_CP
#define JIT_MODULE_PARAM , Module *current_module
#define JIT_MODULE_ARG , current_module
#define JIT_CURRENT_MODULE current_module
#else
#define JIT_MODULE_PARAM
#define JIT_MODULE_ARG
#define JIT_CURRENT_MODULE jit_state->module
#endif

// Set the module of the continuation.
//
// Keep jit_state->cp_base and jit_state->constants in sync with
// jit_state->module wherever the executing module changes; generated code
// builds cp values from the first one and reads the second one. With
// JIT_CONSTANTS_BEFORE_CODE it has both at a constant distance.
static inline void jit_state_set_module(JITState *jit_state, Module *mod)
{
#ifdef JIT_NATIVE_CP
    jit_state->emulated_module = mod->native_code == NULL ? mod : NULL;
#else
    jit_state->module = mod;
#endif
#ifndef JIT_CONSTANTS_BEFORE_CODE
    jit_state->cp_base = module_cp_base(mod);
#endif
#ifdef JIT_STATE_HAS_CONSTANTS
    jit_state->constants = mod->constants;
#endif
}

#ifndef JIT_JUMPTABLE_IS_DATA
// Whether the module of the continuation has native code
static inline bool jit_continuation_is_native(const JITState *jit_state)
{
#ifdef JIT_NATIVE_CP
    return jit_state->emulated_module == NULL;
#else
    return jit_state->module->native_code != NULL;
#endif
}
#endif

// Module of the continuation
static inline Module *jit_continuation_module(Context *ctx, const JITState *jit_state)
{
#ifdef JIT_NATIVE_CP
    if (UNLIKELY(jit_state->emulated_module != NULL)) {
        return jit_state->emulated_module;
    }
    Module *mod = globalcontext_get_module_by_native_cp(ctx->global, (cp_t) (uintptr_t) jit_state->continuation);
    assert(mod != NULL);
    return mod;
#else
    UNUSED(ctx);
    return jit_state->module;
#endif
}

// Encode ctx->cp for a function that is emulated, or that may be: it has no
// return instruction for a native one, whatever the module it is in.
static void jit_encode_cp(Context *ctx)
{
#ifdef JIT_NATIVE_CP
    if (cp_is_native(ctx->cp)) {
        Module *mod = globalcontext_get_module_by_native_cp(ctx->global, ctx->cp);
        assert(mod != NULL);
        ctx->cp = make_cp(mod, (unsigned int) ((uintptr_t) ctx->cp - (uintptr_t) mod->native_code));
    }
#else
    UNUSED(ctx);
#endif
}

#ifdef JIT_NATIVE_CP
// Site of an error of mod, if nothing else is known
static inline jit_site_t jit_module_site(const Module *mod)
{
    return (uintptr_t) mod->native_code | JIT_SITE_MODULE_ONLY;
}

// Forget everything but the module of a site
static inline jit_site_t jit_site_module_only(jit_site_t site)
{
    return site | JIT_SITE_MODULE_ONLY;
}

// Whether there is more than a module in a site
static inline bool jit_site_is_known(jit_site_t site)
{
    return site != 0 && (site & JIT_SITE_MODULE_ONLY) == 0;
}

static inline Module *jit_site_module(Context *ctx, const JITState *jit_state, jit_site_t site)
{
    UNUSED(jit_state);
    cp_t address = site & ~(jit_site_t) (JIT_SITE_FRAMELESS | JIT_SITE_MODULE_ONLY);
    Module *mod = globalcontext_get_module_by_native_cp(ctx->global, address);
    assert(mod != NULL);
    return mod;
}
#else
#define JIT_SITE_FRAMELESS 0

static inline jit_site_t jit_module_site(const Module *mod)
{
    UNUSED(mod);
    return 0;
}

static inline jit_site_t jit_site_module_only(jit_site_t site)
{
    UNUSED(site);
    return 0;
}

static inline bool jit_site_is_known(jit_site_t site)
{
    return site != 0;
}

static inline Module *jit_site_module(Context *ctx, const JITState *jit_state, jit_site_t site)
{
    UNUSED(ctx);
    UNUSED(site);
    return jit_state->module;
}
#endif

// Raw stack trace of an error at a site given by generated code, which also tells
// if the function has a stack frame. in_callee is true if the error is that of a
// function that is called there, module_atom:function_atom/arity. Module and
// function are UNDEFINED_ATOM for the ones of the site.
static term jit_create_stacktrace(Context *ctx, JITState *jit_state, jit_site_t site, bool in_callee, term module_atom, term function_atom, int arity)
{
    enum StacktraceFrame frame = StacktraceFrameUnknown;
    Module *mod = jit_site_module(ctx, jit_state, site);
    size_t offset;
    if (!jit_site_is_known(site)) {
        in_callee = false;
    } else if (in_callee) {
        // A function that calls another one, and goes on after it, has a stack frame
        frame = StacktraceFramePresent;
    }
#ifdef JIT_NATIVE_CP
    if (!jit_site_is_known(site)) {
        offset = 0;
    } else {
        offset = (site & ~(jit_site_t) JIT_SITE_FRAMELESS) - (uintptr_t) mod->native_code;
#if JIT_SITE_FRAMELESS != 0
        frame = (site & JIT_SITE_FRAMELESS) != 0 ? StacktraceFrameNone : StacktraceFramePresent;
#endif
    }
#else
    offset = site;
#endif
    return stacktrace_create_raw_native(ctx, mod, offset, frame, in_callee, module_atom, function_atom, arity);
}

_Static_assert(sizeof(ModuleNativeInterface) == JIT_PRIMITIVES_COUNT * sizeof(void (*)(void)),
    "ModuleNativeInterface has a member for each primitive of libs/jit/src/primitives.hrl");

_Static_assert(offsetof(Module, module_index) == 0, "module->module_index is 0x0 in jit backends");
_Static_assert(offsetof(Module, catch_labels_base) == 4, "module->catch_labels_base is 0x4 in jit backends");

// Verify matching atom index in default_atoms.hrl
_Static_assert(OK_ATOM_INDEX == 2, "OK_ATOM_INDEX is 2 in libs/jit/src/default_atoms.hrl ");
_Static_assert(ERROR_ATOM_INDEX == 3, "ERROR_ATOM_INDEX is 3 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADARG_ATOM_INDEX == 4, "BADARG_ATOM_INDEX is 4 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADARITH_ATOM_INDEX == 5, "BADARITH_ATOM_INDEX is 5 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADFUN_ATOM_INDEX == 6, "BADFUN_ATOM_INDEX is 6 in libs/jit/src/default_atoms.hrl ");
_Static_assert(FUNCTION_CLAUSE_ATOM_INDEX == 7, "FUNCTION_CLAUSE_ATOM_INDEX is 7 in libs/jit/src/default_atoms.hrl ");
_Static_assert(TRY_CLAUSE_ATOM_INDEX == 8, "TRY_CLAUSE_ATOM_INDEX is 8 in libs/jit/src/default_atoms.hrl ");
_Static_assert(OUT_OF_MEMORY_ATOM_INDEX == 9, "OUT_OF_MEMORY_ATOM_INDEX is 9 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADMATCH_ATOM_INDEX == 10, "BADMATCH_ATOM_INDEX is 10 in libs/jit/src/default_atoms.hrl ");
_Static_assert(CASE_CLAUSE_ATOM_INDEX == 11, "CASE_CLAUSE_ATOM_INDEX is 11 in libs/jit/src/default_atoms.hrl ");
_Static_assert(IF_CLAUSE_ATOM_INDEX == 12, "IF_CLAUSE_ATOM_INDEX is 12 in libs/jit/src/default_atoms.hrl ");
_Static_assert(THROW_ATOM_INDEX == 13, "THROW_ATOM_INDEX is 13 in libs/jit/src/default_atoms.hrl ");
_Static_assert(UNSUPPORTED_ATOM_INDEX == 14, "UNSUPPORTED_ATOM_INDEX is 14 in libs/jit/src/default_atoms.hrl ");
_Static_assert(ALL_ATOM_INDEX == 15, "ALL_ATOM_INDEX is 15 in libs/jit/src/default_atoms.hrl ");
_Static_assert(LOWERCASE_EXIT_ATOM_INDEX == 16, "LOWERCASE_EXIT_ATOM_INDEX is 16 in libs/jit/src/default_atoms.hrl ");
_Static_assert(BADRECORD_ATOM_INDEX == 17, "BADRECORD_ATOM_INDEX is 17 in libs/jit/src/default_atoms.hrl ");
_Static_assert(SYSTEM_LIMIT_ATOM_INDEX == 18, "SYSTEM_LIMIT_ATOM_INDEX is 18 in libs/jit/src/default_atoms.hrl ");
_Static_assert(EXTERNAL_ATOM_INDEX == 19, "EXTERNAL_ATOM_INDEX is 19 in libs/jit/src/default_atoms.hrl ");

// Verify n_words constants in primitives.hrl
_Static_assert(
    CALL_EXT_NO_DEALLOC == -1, "CALL_EXT_NO_DEALLOC is -1 in libs/jit/src/primitives.hrl");
_Static_assert(
    CALL_EXT_NO_DEALLOC_MFA == -2, "CALL_EXT_NO_DEALLOC_MFA is -2 in libs/jit/src/primitives.hrl");

// Verify the masks of live x registers in primitives.hrl
_Static_assert(JIT_LIVE_UNKNOWN == 0x10000, "LIVE_UNKNOWN is 16#10000 in libs/jit/src/primitives.hrl");
_Static_assert(MAX_REG == 16, "LIVE_MASK is 16#FFFF in libs/jit/src/primitives.hrl");

// Verify the flag of memory_ensure_free_with_roots in primitives.hrl, and that
// it is not part of an allocation mode
_Static_assert(JIT_MEMORY_TRIM_LIVE_REGS == 4, "MEMORY_TRIM_LIVE_REGS is 4 in libs/jit/src/primitives.hrl");
_Static_assert(((MEMORY_NO_SHRINK | MEMORY_CAN_SHRINK | MEMORY_FORCE_SHRINK | MEMORY_NO_GC) & JIT_MEMORY_TRIM_LIVE_REGS) == 0,
    "JIT_MEMORY_TRIM_LIVE_REGS overlaps enum MemoryAllocMode");

// Verify the failure results of put_map_exact_one_gc in primitives.hrl, and
// that the bit the generated code tests tells them from a map
_Static_assert(JIT_PUT_MAP_EXACT_ERROR == 1, "PUT_MAP_EXACT_ERROR is 1 in libs/jit/src/primitives.hrl");
_Static_assert(JIT_PUT_MAP_EXACT_KEY_NOT_FOUND == 3,
    "PUT_MAP_EXACT_KEY_NOT_FOUND is 3 in libs/jit/src/primitives.hrl");
_Static_assert((JIT_PUT_MAP_EXACT_ERROR & JIT_PUT_MAP_EXACT_KEY_NOT_FOUND & 1) == 1 && (TERM_PRIMARY_BOXED & 1) == 0,
    "PUT_MAP_EXACT_FAILED_MASK is 1 in libs/jit/src/primitives.hrl");

// Verify offsets in jit_x86_64.erl
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64 || JIT_ARCH_TARGET == JIT_ARCH_AARCH64 || JIT_ARCH_TARGET == JIT_ARCH_RISCV64
_Static_assert(offsetof(Context, e) == 0x50, "ctx->e is 0x50 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, heap.heap_ptr) == 0x18, "ctx->heap.heap_ptr is 0x18 in jit/src/jit_x86_64.erl (read_avail_heap_memory)");
_Static_assert(offsetof(Context, x) == 0x58, "ctx->x is 0x58 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, cp) == 0xE0, "ctx->cp is 0xE0 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, bs) == 0xE8, "ctx->bs is 0xE8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(Context, bs_offset) == 0xF0, "ctx->bs_offset is 0xF0 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");

#ifndef JIT_NATIVE_CP
_Static_assert(offsetof(JITState, module) == 0x0, "jit_state->module is 0x0 in jit/src/jit_riscv64.erl");
#endif
_Static_assert(offsetof(JITState, continuation) == 0x8, "jit_state->continuation is 0x8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(JITState, remaining_reductions) == 0x10, "jit_state->remaining_reductions is 0x10 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(JITState, fr) == 0x18, "jit_state->fr is 0x18 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
// On 64-bit RISC-V, jit_state->constants is at this offset
_Static_assert(offsetof(JITState, dispatcher_ret) == 0x30,
    "jit_state->dispatcher_ret is 0x30 in jit/src/jit_aarch64.erl");
#endif

// Offset of the terms of the atoms, the imported functions and the literals.
// Code of aarch64 and x86_64 does not use it, see JIT_CONSTANTS_BEFORE_CODE.
_Static_assert(offsetof(Module, constants) == 0x80, "module->constants is 0x80 in jit/src/jit_riscv64.erl");
#ifdef JIT_STATE_HAS_CONSTANTS
_Static_assert(offsetof(JITState, constants) == 0x30, "jit_state->constants is 0x30 in jit/src/jit_riscv64.erl");
#endif
#ifdef JIT_CONSTANTS_BEFORE_CODE
// Between the constants of a module and its code
_Static_assert(sizeof(struct NativeCodeMapHeader) == 16, "NATIVE_CODE_MAP_HEADER_WORDS is 2 in jit/src/jit_constants.erl");
_Static_assert(sizeof(struct ModuleCodeConstants) == 24, "MODULE_CODE_CONSTANTS_WORDS is 3 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, module) == 0, "module is the first one in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, catch_labels_base) == 8, "catch_labels_base is the second one in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, cp_base) == 16, "cp_base is the last one in jit/src/jit_constants.erl");
#endif
#ifdef JIT_IMPORT_SLOTS
_Static_assert(sizeof(struct ImportSlot) == 40, "IMPORT_SLOT_WORDS is 5 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ImportSlot, call) == 0, "import_field_offset/1 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ImportSlot, tail_call) == 8, "import_field_offset/1 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ImportSlot, module) == 16, "import_field_offset/1 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ImportSlot, function) == 24, "import_field_offset/1 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ImportSlot, arity) == 32, "import_field_offset/1 in jit/src/jit_constants.erl");
#endif
// Offsets for the resolved call_ext fast path.
_Static_assert(offsetof(struct ModuleFunction, target) == 0x8, "module_function->target is 0x8 in jit/src/jit_{aarch64,riscv64}.erl");
_Static_assert(offsetof(struct ModuleFunction, entry_point) == 0x10, "module_function->entry_point is 0x10 in jit/src/jit_{aarch64,riscv64}.erl");
// Offset for the inline cross-module return fast path.
_Static_assert(offsetof(Module, native_code) == 0x78, "module->native_code is 0x78 in jit/src/jit_{aarch64,x86_64}.erl");
// Offset for the inline call_fun fast path.
_Static_assert(offsetof(Module, fun_table) == 0x30, "module->fun_table is 0x30 in jit/src/jit_{aarch64,x86_64}.erl");
// Offset for the inline atom-vs-atom compare-stub fast path (64-bit desktop
// layout: SMP + AVM_TASK_DRIVER_ENABLED, the only configuration that builds
// the aarch64 backend): ctx->global->atom_table->index_to_node[idx]->sort_key.
// struct AtomTable/HNode are opaque here; their field offsets are asserted
// in atom_table.c, where the struct definitions are visible.
_Static_assert(offsetof(GlobalContext, atom_table) == 0x8, "global->atom_table is 0x8 in jit/src/jit_{aarch64,x86_64}.erl");
_Static_assert(offsetof(Context, extended_x_regs) == 0xF8, "ctx->extended_x_regs is 0xF8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
// Used only when built with -DJIT_LINE_PROFILING (AVM_ENABLE_JIT_LINE_PROFILING,
// jit_aarch64.erl only, see msacc.h), which requires AVM_ENABLE_MSACC (the
// field this asserts only exists in that config). current_line is Context's
// last field on purpose (its offset depends on which conditionally-compiled
// bitfield members precede it), so this assert -- unlike the others here --
// is not portable across build configs beyond what was actually measured.
#ifdef AVM_ENABLE_MSACC
_Static_assert(offsetof(Context, current_line) == 0x270, "ctx->current_line is 0x270 in jit/src/jit_aarch64.erl");
#endif
_Static_assert(offsetof(struct Bif, bif0_ptr) == 0x8, "bif->bif0_ptr is 0x8 in jit/src/jit_{aarch64,x86_64,riscv64}.erl");
_Static_assert(offsetof(struct Bif, base) == 0x0, "bif->base is 0x0 (EXPORTED_FUNCTION_TO_BIF is identity)");
#elif JIT_ARCH_TARGET == JIT_ARCH_ARMV6M || JIT_ARCH_TARGET == JIT_ARCH_ARM32 || JIT_ARCH_TARGET == JIT_ARCH_RISCV32 || JIT_ARCH_TARGET == JIT_ARCH_WASM32 || JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(Context, e) == 0x28, "ctx->e is 0x28 in 32-bit backends");
_Static_assert(offsetof(Context, x) == 0x2C, "ctx->x is 0x2C in 32-bit backends");
// cp is 8 bytes (cp_t) on 32-bit too: it holds a Module pointer plus an offset
// and spans two stack slots. ?CP_OFFSET=0x70, ?CP_MODULE=0x74 in the backends.
_Static_assert(offsetof(Context, cp) == 0x70, "ctx->cp is 0x70 in 32-bit backends");
_Static_assert(sizeof(((Context *) 0)->cp) == 8, "ctx->cp is 8 bytes (cp_t) on all backends");
_Static_assert(offsetof(Context, bs) == 0x78, "ctx->bs is 0x78 in 32-bit backends");
_Static_assert(offsetof(Context, bs_offset) == 0x7C, "ctx->bs_offset is 0x7C in 32-bit backends");

_Static_assert(offsetof(JITState, module) == 0x0, "jit_state->module is 0x0 in 32-bit backends");
_Static_assert(offsetof(JITState, continuation) == 0x4, "jit_state->continuation is 0x4 in 32-bit backends");
_Static_assert(offsetof(JITState, remaining_reductions) == 0x8, "jit_state->remaining_reductions is 0x8 in 32-bit backends");
_Static_assert(offsetof(JITState, fr) == 0xC, "jit_state->fr is 0xC in 32-bit backends");
// The inline allocation fast paths read the heap fields at hard-coded offsets
// here too (jit_arm32.erl's ?HEAP_PTR, jit_riscv32.erl's
// ?HEAP_PTR_OFFSET); they differ from the 64-bit ones asserted above, so they
// need their own assertions, like heap_slack_limit and cp_base.
_Static_assert(offsetof(Context, heap.heap_ptr) == 0xC,
    "heap_ptr is at ctx+0xC in 32-bit jit backends");
_Static_assert(offsetof(Context, heap.heap_end) == 0x10,
    "heap_end is at ctx+0x10 in 32-bit jit backends");
_Static_assert(offsetof(Context, heap_slack_limit) == 0xDC,
    "heap_slack_limit is at ctx+0xDC in 32-bit jit backends");
// xtensa's JITState carries an extra code_base pointer before cp_base, so it
// is one word further along there (the 64-bit block excludes it for the same
// reason).
#if defined(JIT_CONSTANTS_BEFORE_CODE)
// Between the constants of a module and its code
_Static_assert(sizeof(struct NativeCodeMapHeader) == 8, "NATIVE_CODE_MAP_HEADER_WORDS is 2 in jit/src/jit_constants.erl");
_Static_assert(sizeof(struct ModuleCodeConstants) == 12, "MODULE_CODE_CONSTANTS_WORDS is 3 in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, module) == 0, "module is the first one in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, catch_labels_base) == 4, "catch_labels_base is the second one in jit/src/jit_constants.erl");
_Static_assert(offsetof(struct ModuleCodeConstants, cp_base) == 8, "cp_base is the last one in jit/src/jit_constants.erl");
#elif JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(JITState, cp_base) == 0x18,
    "cp_base is at jit_state+0x18 in the 32-bit xtensa backend");
#else
_Static_assert(offsetof(JITState, cp_base) == 0x14,
    "cp_base is at jit_state+0x14 in 32-bit jit backends");
#endif
// Offset of the terms of the atoms, the imported functions and the literals
_Static_assert(offsetof(Module, constants) == 0x44, "module->constants is 0x44 in jit/src/jit_riscv32.erl");
#ifdef JIT_STATE_HAS_CONSTANTS
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(JITState, constants) == 0x1C, "jit_state->constants is 0x1C in jit/src/jit_xtensa.erl");
#else
_Static_assert(offsetof(JITState, constants) == 0x18, "jit_state->constants is 0x18 in jit/src/jit_{armv6m,riscv32,wasm32}.erl");
#endif
#endif
// Offsets for the inline resolved call_ext fast path.
_Static_assert(offsetof(struct ModuleFunction, target) == 0x4, "module_function->target is 0x4 in jit/src/jit_{arm32,riscv32}.erl");
_Static_assert(offsetof(struct ModuleFunction, entry_point) == 0x8, "module_function->entry_point is 0x8 in jit/src/jit_{arm32,riscv32}.erl");
#ifdef AVM_CP_LOW_IS_NATIVE_PC
// The return path reads module->native_code to tell a native resume address in
// the cp's low word from an emulated module's bytecode offset.
_Static_assert(offsetof(Module, native_code) == 0x40, "module->native_code is 0x40 in jit/src/jit_arm32.erl");
#endif
#if JIT_ARCH_TARGET == JIT_ARCH_XTENSA
_Static_assert(offsetof(JITState, code_base) == 0x10, "jit_state->code_base is 0x10 in jit/src/jit_xtensa.erl");
#endif

#else
#error Unknown jit target
#endif

#ifdef AVM_USE_SINGLE_PRECISION
_Static_assert(sizeof(avm_float_t) == 0x4, "sizeof(avm_float_t) is 0x4 for single precision");
#else
_Static_assert(sizeof(avm_float_t) == 0x8, "sizeof(avm_float_t) is 0x8 for double precision");
#endif

// Convert a label number to a continuation value for jit_state->continuation.
// For WASM (JIT_JUMPTABLE_IS_DATA), stores (label + 1) encoding that the
// dispatch loop converts to a function pointer.
// For other archs, stores the actual function pointer directly.
#ifdef JIT_JUMPTABLE_IS_DATA
#define JIT_CONTINUATION_FOR_LABEL(mod, label) ((NativeContinuation) ((label) + 1))
#else
#define JIT_CONTINUATION_FOR_LABEL(mod, label) module_get_native_entry_point(mod, label)
#endif

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, offset)              \
    if (term_is_invalid_term(return_value)) {                                   \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                          \
            return jit_handle_error(ctx, jit_state, offset);                    \
        } else {                                                                \
            return jit_schedule_wait_cp(jit_return(ctx, jit_state), jit_state); \
        }                                                                       \
    }

#define PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST_MFA(return_value, offset, m, i, a)    \
    if (term_is_invalid_term(return_value)) {                                      \
        if (UNLIKELY(!context_get_flags(ctx, Trap))) {                             \
            term module_atom;                                                      \
            term function_atom;                                                    \
            module_get_imported_function_module_and_name_atoms(                    \
                (m), (i), &module_atom, &function_atom);                           \
            ctx->exception_stacktrace = jit_create_stacktrace(ctx, jit_state,      \
                (offset), true, module_atom, function_atom, (a));                  \
            return jit_handle_error(ctx, jit_state, jit_site_module_only(offset)); \
        } else {                                                                   \
            return jit_schedule_wait_cp(jit_return(ctx, jit_state), jit_state);    \
        }                                                                          \
    }

#ifndef MIN
#define MIN(X, Y) ((X) < (Y) ? (X) : (Y))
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

static void jit_trim_live_regs(Context *ctx, uint32_t live)
{
    TRACE("jit_trim_live_regs: ctx->process_id = %" PRId32 ", live = %" PRIu32 "\n", ctx->process_id, live);
    if (UNLIKELY(!list_is_empty(&ctx->extended_x_regs))) {
        destroy_extended_registers(ctx, live);
    }
}

#define TRIM_LIVE_REGS(live_regs_no)        \
    jit_trim_live_regs(ctx, live_regs_no);  \
    if (UNLIKELY(live_regs_no > MAX_REG)) { \
        live_regs_no = MAX_REG;             \
    }

// Update jit_state->continuation, and its module
static Context *jit_return(Context *ctx, JITState *jit_state)
{
#ifdef JIT_NATIVE_CP
    if (cp_is_native(ctx->cp)) {
        jit_state->emulated_module = NULL;
        jit_state->continuation = (NativeContinuation) (uintptr_t) ctx->cp;
        return ctx;
    }
#endif
    Module *mod = cp_to_module(ctx->cp, ctx->global);
    unsigned int offset = cp_to_offset_in_module(ctx->cp, mod);
    TRACE("jit_return: ctx->cp = 0x%" CP_X_FMT ", offset = %u\n", ctx->cp, offset);

    // Native case
#ifndef AVM_NO_EMU
    if (mod->native_code == NULL) {
        // return to emulated
        const uint8_t *code = mod->code->code;
        const uint8_t *pc = code + offset;
        jit_state->continuation_pc = pc;
    } else {
#endif
#ifdef JIT_JUMPTABLE_IS_DATA
        // WASM: continuation stores (label + 1) for the dispatch loop to convert.
        int label = offset / JIT_JUMPTABLE_ENTRY_SIZE;
        TRACE("jit_return: cp=0x%" CP_X_FMT " label=%d\n", ctx->cp, label);
        jit_state->continuation = (NativeContinuation) (label + 1);
#else
    uintptr_t native_pc = (uintptr_t) mod->native_code + offset;
    jit_state->continuation = (NativeContinuation) native_pc;
#endif
#ifndef AVM_NO_EMU
    }
#endif
    jit_state_set_module(jit_state, mod);
    return ctx;
}

static Context *jit_terminate_context(Context *ctx, JITState *jit_state)
{
    TRACE("jit_terminate_context: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    TRACE("-- Code execution finished for %" PRId32 "--\n", ctx->process_id);
    GlobalContext *global = ctx->global;
    if (ctx->leader) {
        scheduler_stop_all(global);
    }
    bool free_ctx = scheduler_terminate_keep_context(ctx);
    jit_state->remaining_reductions = 0;
    // Keep the context allocated until the next process is picked: a new
    // process could otherwise be given its address, and native code that
    // compares the returned context with its own would take it for this one
    // and carry on running this process's code with it.
    Context *next = scheduler_run(global);
    if (free_ctx) {
        free(ctx);
    }
    return next;
}

static Context *jit_handle_error(Context *ctx, JITState *jit_state, jit_site_t site)
{
    TRACE("jit_handle_error: ctx->process_id = %" PRId32 ", site = %p\n", ctx->process_id, (void *) (uintptr_t) site);
    if (jit_site_is_known(site) || term_is_invalid_term(ctx->exception_stacktrace)
        || term_is_list(ctx->exception_stacktrace)) {
        ctx->exception_stacktrace = jit_create_stacktrace(
            ctx, jit_state, site, false, UNDEFINED_ATOM, UNDEFINED_ATOM, 0);
    }

    context_abandon_receive(ctx);

    // Copy exception fields to x registers
    ctx->x[0] = context_exception_class(ctx);
    ctx->x[1] = ctx->exception_reason;
    ctx->x[2] = ctx->exception_stacktrace;

    Module *catch_module = NULL;
    int target_label = context_get_catch_label(ctx, &catch_module);
    if (target_label) {
        // The catch may be in another module; resync cp_base, as the catch
        // continuation can be entered through a direct branch that skips the
        // dispatcher's jit_state rebuild. A stale cp_base makes every
        // subsequent call in the handler push a cp whose module index and
        // offset belong to different modules, and the eventual return takes
        // a wild jump.
        jit_state_set_module(jit_state, catch_module);
        if (catch_module->native_code) {
            // catch label is in native code. Route it through the dispatcher
            // (see continuation_via_dispatcher in jit.h): the handler reads
            // x0-x2, written to ctx->x memory above, and the dispatcher
            // crossing re-seeds the home registers from there.
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(catch_module, target_label);
            jit_state->continuation_via_dispatcher = true;
        } else {
#ifndef AVM_NO_EMU
            // The catch handler is in an emulator-pinned module (its catch
            // was created by emulated execution): hand off to the emulator.
            jit_state->continuation_pc = catch_module->labels[target_label];
#else
            // (catch label necessarily is native in a JIT-only build)
            assert(false);
#endif
        }
        return ctx;
    }

    // Do not print crash dump on exit/1: as on BEAM, a deliberate exit of a
    // plain process is silent whatever the reason; only error (and nocatch)
    // classes are reported.
#ifdef AVM_PRINT_PROCESS_CRASH_DUMPS
    if (ctx->x[0] != LOWERCASE_EXIT_ATOM) {
        context_dump(ctx);
    }
#endif

    if (ctx->x[0] == LOWERCASE_EXIT_ATOM) {
        ctx->exit_reason = ctx->x[1];
    } else {
        bool throw = ctx->x[0] == THROW_ATOM;

        int exit_reason_tuple_size = (throw ? TUPLE_SIZE(2) : 0) + TUPLE_SIZE(2);
        if (memory_ensure_free_with_roots(ctx, exit_reason_tuple_size, 1, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
            ctx->exit_reason = OUT_OF_MEMORY_ATOM;
        } else {
            term error_term;
            if (throw) {
                error_term = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(error_term, 0, NOCATCH_ATOM);
                term_put_tuple_element(error_term, 1, ctx->x[1]);
            } else {
                // error
                error_term = ctx->x[1];
            }

            term exit_reason_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_reason_tuple, 0, error_term);
            term_put_tuple_element(exit_reason_tuple, 1, term_nil());
            ctx->exit_reason = exit_reason_tuple;
        }
    }

    return jit_terminate_context(ctx, jit_state);
}

static void set_error(Context *ctx, JITState *jit_state, jit_site_t site, term error_term)
{
    context_set_exception_class(ctx, ERROR_ATOM);
    ctx->exception_reason = error_term;
    if (jit_site_is_known(site)) {
        ctx->exception_stacktrace = jit_create_stacktrace(
            ctx, jit_state, site, false, UNDEFINED_ATOM, UNDEFINED_ATOM, 0);
    } else {
        ctx->exception_stacktrace = term_invalid_term();
    }
}

static Context *jit_raise_error(Context *ctx, JITState *jit_state, jit_site_t site, term error_type_atom)
{
    TRACE("jit_raise_error: ctx->process_id = %" PRId32 ", site = %p\n", ctx->process_id, (void *) (uintptr_t) site);
    set_error(ctx, jit_state, site, error_type_atom);
    return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
}

static Context *jit_raise_error_mfa(
    Context *ctx, JITState *jit_state, jit_site_t site, int function_atom_index, int arity)
{
    TRACE("jit_raise_error_mfa: ctx->process_id = %" PRId32 ", site = %p\n", ctx->process_id,
        (void *) (uintptr_t) site);
    Module *mod = jit_site_module(ctx, jit_state, site);
    term module_atom = module_get_name(mod);
    term function_atom = module_get_atom_term_by_id(mod, function_atom_index);
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);
    ctx->exception_reason = FUNCTION_CLAUSE_ATOM;
    ctx->exception_stacktrace = jit_create_stacktrace(
        ctx, jit_state, site, false, module_atom, function_atom, arity);
    return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
}

// Raise undef for an unresolved external call, naming the real imported
// Module:Function/Arity rather than the caller's module with undefined/0.
static Context *jit_raise_undef_import(
    Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int index, int arity)
{
    term module_atom, function_atom;
    module_get_imported_function_module_and_name_atoms(
        JIT_CURRENT_MODULE, index, &module_atom, &function_atom);
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);
    ctx->exception_reason = UNDEF_ATOM;
    ctx->exception_stacktrace = jit_create_stacktrace(
        ctx, jit_state, site, true, module_atom, function_atom, arity);
    return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
}

static const struct RecordDef *jit_resolve_record_id(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term id, term src)
{
    UNUSED(jit_state);
    // Like ERTS, an update ignores id.
    if (term_is_record(src)) {
        return term_get_record_def(src);
    }
    if (!term_is_nil(src)) {
        return NULL;
    }
    if (term_is_atom(id)) {
        return module_find_record_def(JIT_CURRENT_MODULE, id);
    }
    if (term_is_tuple(id) && term_get_tuple_arity(id) == 2) {
        // Like ERTS, creating a record with a {Module, Name} id requires it
        // to be exported.
        const struct RecordDef *def = module_find_record_def_global(ctx->global,
            term_get_tuple_element(id, 0),
            term_get_tuple_element(id, 1));
        return (def != NULL && def->is_exported) ? def : NULL;
    }
    return NULL;
}

static uint32_t jit_record_def_arity(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term id, term src)
{
    const struct RecordDef *def = jit_resolve_record_id(ctx, jit_state JIT_MODULE_ARG, id, src);
    if (def == NULL) {
        return 0;
    }
    return (uint32_t) def->num_fields;
}

static uint32_t jit_record_field_pos(term src, term field_name)
{
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    for (size_t i = 0; i < def->num_fields; i++) {
        if (def->fields[i].name == field_name) {
            return (uint32_t) (i + 2);
        }
    }
    return 0;
}

static uint32_t jit_is_record_of(term src, term mod_atom, term name_atom)
{
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    return (def->module == mod_atom && def->name == name_atom) ? 1 : 0;
}

static uint32_t jit_is_record_accessible(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term src, term scope)
{
    UNUSED(jit_state);
    UNUSED(ctx);
    if (!term_is_record(src)) {
        return 0;
    }
    const struct RecordDef *def = term_get_record_def(src);
    if (def->is_exported) {
        return 1;
    }
    if (scope != EXTERNAL_ATOM && module_get_name(JIT_CURRENT_MODULE) == def->module) {
        return 1;
    }
    return 0;
}

static term jit_get_record_field(Context *ctx, JITState *jit_state, uint32_t fail_label, term src, term id, term field)
{
    UNUSED(jit_state);
    return record_get_field(ctx, fail_label, src, id, field);
}

/**
 * @brief JIT-resolved put_record variant.
 *
 * The JIT-compile-time RecordResolver has already mapped the record id to its
 * index in the current module's records_table, and each provided field's name
 * to a 1-based boxed-array position (counting the def-pointer slot, so the
 * first field is position 2 — matching jit_record_field_pos's return values).
 *
 * kv is laid out as alternating (position, value) words: kv[2j] is the
 * position as a raw integer (written directly by the JIT via
 * move_to_array_element, not a small-int term), kv[2j+1] is the term value.
 */
/*
 * num_pairs_and_fail packs the number of key/value pairs in bits 1.. and, in
 * bit 0, whether the instruction has a fail label. With a fail label, errors
 * return term_invalid_term() without raising, as the generated code jumps to
 * the fail label and x registers are not GC roots here.
 */
static term jit_put_record_resolved(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, uint32_t record_index, term src, uint32_t num_pairs_and_fail, term *kv)
{
    UNUSED(jit_state);
    uint32_t num_pairs = num_pairs_and_fail >> 1;
    bool has_fail_label = (num_pairs_and_fail & 1) != 0;
    Module *current_mod = JIT_CURRENT_MODULE;
    TERM_DEBUG_ASSERT(record_index < current_mod->records_count);
    const struct RecordDef *def = &current_mod->records_table[record_index];

    if (UNLIKELY(!term_is_nil(src) && !term_is_record(src))) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, src);
    }
    if (!term_is_nil(src) && term_get_record_def(src) != def) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, src);
    }

    size_t num_fields = def->num_fields;
    term dst = term_alloc_record(def, num_fields, &ctx->heap);

    if (term_is_nil(src)) {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_nil());
        }
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded == NULL) {
                continue;
            }
            term default_val = module_decode_record_default(
                current_mod, ctx, def->fields[i].default_encoded);
            if (UNLIKELY(term_is_invalid_term(default_val))) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                return raise_badrecord(ctx, def->name);
            }
            term_put_record_value(dst, i, default_val);
        }
    } else {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_get_record_value(src, i));
        }
    }

    for (uint32_t j = 0; j < num_pairs; j++) {
        size_t pos = (size_t) kv[j * 2];
        term value = kv[j * 2 + 1];
        TERM_DEBUG_ASSERT(pos >= 2 && pos < num_fields + 2);
        term_put_record_value(dst, pos - 2, value);
    }

    return dst;
}

static term jit_put_record(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term id, term src, uint32_t num_pairs_and_fail, term *kv)
{
    uint32_t num_pairs = num_pairs_and_fail >> 1;
    bool has_fail_label = (num_pairs_and_fail & 1) != 0;
    const struct RecordDef *def = jit_resolve_record_id(ctx, jit_state JIT_MODULE_ARG, id, src);
    if (UNLIKELY(def == NULL)) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, term_is_nil(src) ? id : src);
    }

    Module *owning_mod = globalcontext_get_module(
        ctx->global, term_to_atom_index(def->module));
    if (UNLIKELY(owning_mod == NULL)) {
        if (has_fail_label) {
            return term_invalid_term();
        }
        return raise_badrecord(ctx, id);
    }

    size_t num_fields = def->num_fields;
    term dst = term_alloc_record(def, num_fields, &ctx->heap);

    if (term_is_nil(src)) {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_nil());
        }
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded == NULL) {
                continue;
            }
            term default_val = module_decode_record_default(
                owning_mod, ctx, def->fields[i].default_encoded);
            if (UNLIKELY(term_is_invalid_term(default_val))) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                return raise_badrecord(ctx, id);
            }
            term_put_record_value(dst, i, default_val);
        }
    } else {
        for (size_t i = 0; i < num_fields; i++) {
            term_put_record_value(dst, i, term_get_record_value(src, i));
        }
    }

    for (uint32_t j = 0; j < num_pairs; j++) {
        term field_name = kv[j * 2];
        term value = kv[j * 2 + 1];
        size_t k = 0;
        while (k < num_fields && def->fields[k].name != field_name) {
            k++;
        }
        if (UNLIKELY(k == num_fields)) {
            if (has_fail_label) {
                return term_invalid_term();
            }
            return raise_badfield(ctx, def, term_to_atom_index(field_name));
        }
        term_put_record_value(dst, k, value);
    }

    if (term_is_nil(src)) {
        // A field without a default must be provided.
        for (size_t i = 0; i < num_fields; i++) {
            if (def->fields[i].default_encoded != NULL) {
                continue;
            }
            bool provided = false;
            for (uint32_t j = 0; j < num_pairs && !provided; j++) {
                provided = kv[j * 2] == def->fields[i].name;
            }
            if (!provided) {
                if (has_fail_label) {
                    return term_invalid_term();
                }
                return raise_novalue(ctx, def, term_to_atom_index(def->fields[i].name));
            }
        }
    }

    return dst;
}

static Context *jit_raise_error_tuple(Context *ctx, JITState *jit_state, jit_site_t site, term error_atom, term arg1)
{
    TRACE("jit_raise_error_tuple: ctx->process_id = %" PRId32 ", site = %p\n", ctx->process_id, (void *) (uintptr_t) site);
    // We can gc as we are raising
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, &arg1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, site, OUT_OF_MEMORY_ATOM);
        return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
    }

    term new_error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(new_error_tuple, 0, error_atom);
    term_put_tuple_element(new_error_tuple, 1, arg1);

    set_error(ctx, jit_state, site, new_error_tuple);
    return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
}

static Context *jit_raise(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term stacktrace, term exc_value)
{
    TRACE("jit_raise: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    context_set_exception_class(ctx, stacktrace_exception_class(stacktrace));
    ctx->exception_reason = exc_value;
    ctx->exception_stacktrace = stacktrace;
    return jit_handle_error(ctx, jit_state, jit_module_site(JIT_CURRENT_MODULE));
}

static Context *jit_raw_raise(Context *ctx, JITState *jit_state JIT_MODULE_PARAM)
{
    TRACE("jit_raw_raise: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    context_set_exception_class(ctx, ctx->x[0]);
    ctx->exception_reason = ctx->x[1];
    ctx->exception_stacktrace = ctx->x[2];
    return jit_handle_error(ctx, jit_state, jit_module_site(JIT_CURRENT_MODULE));
}

static void jit_merge_fragments(Context *ctx, size_t live);

// Native code does not store the x registers that it knows are not live, even
// when they are arguments: what they have in ctx->x can be a term that was
// collected. Make them valid roots, and return how many registers to consider.
// Extended registers are not in the mask: they always are roots.
static size_t jit_clear_dead_regs(Context *ctx, uint32_t live_mask)
{
    size_t live = 0;
    for (size_t i = 0; i < MAX_REG; i++) {
        if (live_mask & ((uint32_t) 1 << i)) {
            for (; live < i; live++) {
                ctx->x[live] = term_nil();
            }
            live++;
        }
    }
    return live;
}

// live_mask has a bit for every x register that is live where the process will
// resume, or is JIT_LIVE_UNKNOWN.
static Context *jit_schedule_next_cp(Context *ctx, JITState *jit_state, uint32_t live_mask)
{
    TRACE("jit_schedule_next_cp: ctx->process_id = %" PRId32 " live_mask=0x%" PRIx32 "\n", ctx->process_id, live_mask);
    ctx->saved_function_ptr = jit_state->continuation;
    ctx->saved_module = jit_continuation_module(ctx, jit_state);
    jit_state->remaining_reductions = 0;
    // A loop may have no receive, no frame and no test_heap, but it cannot run
    // for ever without coming here.
    if (UNLIKELY(ctx->fragments_size > FRAGMENTS_MERGE_THRESHOLD)) {
        if (LIKELY(live_mask != JIT_LIVE_UNKNOWN)) {
            jit_merge_fragments(ctx, jit_clear_dead_regs(ctx, live_mask));
        } else if (jit_state->caches->jumps_without_yield < DEFAULT_REDUCTIONS_AMOUNT) {
            // Go on until the next call: a loop with jumps could run out of
            // reductions on one of them every time. The compiler does not
            // generate loops that have only jumps, but they are valid, and
            // other processes have to run.
            jit_state->caches->jumps_without_yield++;
            jit_state->remaining_reductions = 1;
            return ctx;
        }
        jit_state->caches->jumps_without_yield = 0;
    }
    return scheduler_next(ctx->global, ctx);
}

static Context *jit_schedule_wait_cp(Context *ctx, JITState *jit_state)
{
    TRACE("jit_schedule_wait_cp: ctx->process_id = %" PRId32 "\n", ctx->process_id);
    ctx->saved_function_ptr = jit_state->continuation;
    ctx->saved_module = jit_continuation_module(ctx, jit_state);
    jit_state->remaining_reductions = 0;
    ctx->waits_in_receive = !context_get_flags(ctx, Trap);
    return scheduler_wait(ctx);
}

#ifdef AVM_NO_EMU
enum TrapAndLoadResult jit_trap_and_load(Context *ctx, Module *mod, uint32_t label)
{
    term code_server_pid = globalcontext_get_registered_process(ctx->global, CODE_SERVER_ATOM_INDEX);
    int code_server_process_id = 0;
    if (term_is_local_pid(code_server_pid)) {
        code_server_process_id = term_to_local_process_id(code_server_pid);
    } else {
        return TRAP_AND_LOAD_CODE_SERVER_NOT_FOUND;
    }
    // Commit the trap state before sending the load request: a fast code
    // server can send the resume signal before this process suspends, and a
    // resume processed while the trap state is not set yet would be
    // discarded as stale, leaving the process trapped forever.
    ctx->saved_module = mod;
    // We exceptionally store the label in this field, used by context_process_code_server_resume_signal
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
    ctx->saved_function_ptr = (NativeContinuation) (uintptr_t) label;
#pragma GCC diagnostic pop
    context_update_flags(ctx, ~NoFlags, Trap | TrapCodeServer);
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3), heap);
    term code_server_tuple = term_alloc_tuple(3, &heap);
    term_put_tuple_element(code_server_tuple, 0, LOAD_ATOM);
    term_put_tuple_element(code_server_tuple, 1, module_get_name(mod));
    term_put_tuple_element(code_server_tuple, 2, term_from_local_process_id(ctx->process_id));
    globalcontext_send_message(ctx->global, code_server_process_id, code_server_tuple);
    END_WITH_STACK_HEAP(heap, ctx->global);
    return TRAP_AND_LOAD_OK;
}
#else
// In a build with the emulator, a module that has no native code is emulated, and
// stays so: only builds without it compile modules at run time. So a call to it
// does not need the code server, but has to mark the module, as the emulator does
// when it enters one.
static Context *jit_enter_emulated_module(Context *ctx, JITState *jit_state, Module *module, uint32_t label)
{
    bool is_native = module_enter_emu(module);
    jit_state_set_module(jit_state, module);
    if (UNLIKELY(is_native)) {
        jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(module, label);
    } else {
        // The dispatcher goes on in the emulator, see jit_return
        jit_state->continuation_pc = module->labels[label];
    }
    return ctx;
}
#endif

// JIT_NATIVE_STAY: sentinel result for the *_direct call sites meaning "the
// continuation is this call site's own fall-through (its cp target): just
// continue inline". Bits 0 and 1 set so the native dispatch sequence can
// distinguish it from Context * results (8-aligned) and tagged code
// pointers (4-aligned | 1).
#define JIT_NATIVE_STAY ((Context *) 3)

static Context *jit_call_ext0(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int arity, int index, int n_words, bool allow_stay, const struct ExportedFunction *func)
{
    TRACE("jit_call_ext: arity=%d index=%d n_words=%d\n", arity, index, n_words);
    if (func == NULL) {
        func = module_resolve_function(JIT_CURRENT_MODULE, index, ctx->global);
    }
    if (IS_NULL_PTR(func)) {
        return jit_raise_undef_import(ctx, jit_state JIT_MODULE_ARG, site, index, arity);
    }

    // Acquire pairing with the in-place ModuleFunction -> ModuleNativeFunction
    // upgrade below: seeing ModuleNativeFunction must imply seeing the
    // entry_point written before the type.
#if defined(HAVE_ATOMIC)
    enum FunctionType func_type = atomic_load_explicit(
        (const _Atomic enum FunctionType *) &func->type, memory_order_acquire);
#else
    enum FunctionType func_type = func->type;
#endif
    switch (func_type) {
        case LeafNIFFunctionType:
        case NIFFunctionType: {
            const struct Nif *nif = EXPORTED_FUNCTION_TO_NIF(func);
            ctx->nif_call_arity = arity;
            term return_value = nif->nif_ptr(ctx, arity, ctx->x);
            ctx->nif_call_arity = 0;
            if (UNLIKELY(term_is_invalid_term(return_value))) {
                if (n_words == CALL_EXT_NO_DEALLOC_MFA) {
                    // CALL_EXT_NO_DEALLOC_MFA uses MFA enriched error handling
                    // like the emulator's
                    // PROCESS_MAYBE_TRAP_RETURN_VALUE_RESTORE_PC_INDEX_ARITY.
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST_MFA(
                        return_value, site, JIT_CURRENT_MODULE, index, arity);
                } else {
                    // CALL_EXT_NO_DEALLOC (CALL_EXT_ONLY) or n_words >= 0
                    // (CALL_EXT_LAST) use the regular error path.
                    if (n_words >= 0 && context_get_flags(ctx, Trap)) {
                        // The process resumes in the caller of this function,
                        // so deallocate before returning to it. Errors need
                        // the frame.
                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);
                    }
                    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, site);
                }
            }
            ctx->x[0] = return_value;

            // We deallocate after (instead of before) as a
            // workaround for issue
            // https://github.com/erlang/otp/issues/7152
            if (n_words >= 0) {
                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);
            }

            if (ctx->heap.root->next) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    return jit_raise_error(ctx, jit_state, jit_site_module_only(site), OUT_OF_MEMORY_ATOM);
                }
            }
            if (cp_is_terminate(ctx->cp)) {
                return 0;
            }

            if (allow_stay && n_words == CALL_EXT_NO_DEALLOC_MFA) {
                return JIT_NATIVE_STAY;
            }
            return jit_return(ctx, jit_state);
        }
        case ModuleFunction: {
            const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
            SMP_MODULE_LOCK(JIT_CURRENT_MODULE);
            // The type was read without the lock: another scheduler may have changed
            // the entry since, and label is then no longer there.
            if (func->type == ModuleFunction) {
                int target_label = jump->label;
                if (jump->target->native_code == NULL) {
                    SMP_MODULE_UNLOCK(JIT_CURRENT_MODULE);
                    // In the non-nif case, we can deallocate before
                    // (and it doesn't matter as the code below does
                    // not access ctx->e or ctx->cp)
                    if (n_words >= 0) {
                        ctx->cp = load_cp(ctx->e + n_words);
                        ctx->e += (n_words + CP_SIZE_IN_TERMS);
                    }
                    jit_encode_cp(ctx);
#ifndef AVM_NO_EMU
                    return jit_enter_emulated_module(ctx, jit_state, jump->target, target_label);
#else
                    if (UNLIKELY(jit_trap_and_load(ctx, jump->target, target_label) != TRAP_AND_LOAD_OK)) {
                        set_error(ctx, jit_state, 0, UNDEF_ATOM);
                        return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
                    }
                    // scheduler_wait can return this same context right away (a
                    // message made it Ready during this slice); zeroed reductions
                    // keep the dispatcher from resuming at the stale continuation
                    // while the process is trapped for the code server.
                    jit_state->remaining_reductions = 0; // force schedule_in
                    return scheduler_wait(ctx);
#endif
                }
                // Fix exported function for this call and the next ones
#ifndef JIT_JUMPTABLE_IS_DATA
                // label and entry_point are union, wasm uses label
                ((struct ModuleFunction *) jump)->entry_point = module_get_native_entry_point(jump->target, target_label);
#endif
                // Release so lock-free readers that observe the upgraded type
                // also observe the entry_point written above.
#if defined(HAVE_ATOMIC)
                atomic_store_explicit(
                    (_Atomic enum FunctionType *) &((struct ModuleFunction *) jump)->base.type,
                    ModuleNativeFunction, memory_order_release);
#else
                // The compiler has to take this for a read of all the memory, so it cannot
                // write the type before entry_point
                __asm__ volatile(""
                                 :
                                 :
                                 : "memory");
                ((struct ModuleFunction *) jump)->base.type = ModuleNativeFunction;
#endif
            }
            SMP_MODULE_UNLOCK(JIT_CURRENT_MODULE);
        }
        // fall through
        case ModuleNativeFunction: {
            if (n_words >= 0) {
                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);
            }

            const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
            jit_state_set_module(jit_state, jump->target);
#ifdef JIT_JUMPTABLE_IS_DATA
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(jump->target, jump->label);
#else
            jit_state->continuation = jump->entry_point;
#endif
            break;
        }
        case BIFFunctionType: {
            if (n_words >= 0) {
                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);
                site |= JIT_SITE_FRAMELESS;
            }

            const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
            term return_value;
            switch (arity) {
                case 0:
                    return_value = bif->bif0_ptr(ctx);
                    break;
                case 1:
                    return_value = bif->bif1_ptr(ctx, 0, ctx->x[0]);
                    break;
                case 2:
                    return_value = bif->bif2_ptr(ctx, 0, ctx->x[0], ctx->x[1]);
                    break;
                case 3:
                    return_value = bif->bif3_ptr(ctx, 0, ctx->x[0], ctx->x[1], ctx->x[2]);
                    break;
                default:
                    fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", (uint32_t) arity);
                    AVM_ABORT();
            }
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, site);
            ctx->x[0] = return_value;

            if (allow_stay && n_words == CALL_EXT_NO_DEALLOC_MFA) {
                return JIT_NATIVE_STAY;
            }
            return jit_return(ctx, jit_state);
        }
        case GCBIFFunctionType: {
            // Support compilers < OTP28 that generate CALL_EXT_ONLY or CALL_EXT_LAST
            // for binary_to_(existing_)atom/1,2 and list_to_(existing_)atom/1
            // functions.
            // Regular CALL_EXT_ONLYs to those functions are generated as well
            // even on OTP28, so it is required to allow calling them using
            // CALL_EXT_ONLY even on OTP28: BIFs are used for try ... catch.
            if (n_words >= 0) {
                ctx->cp = load_cp(ctx->e + n_words);
                ctx->e += (n_words + CP_SIZE_IN_TERMS);
                site |= JIT_SITE_FRAMELESS;
            }

            const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
            term return_value;
            switch (arity) {
                case 1:
                    return_value = gcbif->gcbif1_ptr(ctx, 0, 0, ctx->x[0]);
                    break;
                case 2:
                    return_value = gcbif->gcbif2_ptr(ctx, 0, 0, ctx->x[0], ctx->x[1]);
                    break;
                default:
                    fprintf(stderr, "Invalid arity %" PRIu32 " for bif\n", (uint32_t) arity);
                    AVM_ABORT();
            }
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, site);
            ctx->x[0] = return_value;

            if (allow_stay && n_words == CALL_EXT_NO_DEALLOC_MFA) {
                return JIT_NATIVE_STAY;
            }
            return jit_return(ctx, jit_state);
        }
        default: {
            AVM_ABORT();
        }
    }
    return ctx;
}

static Context *jit_call_ext(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int arity, int index, int n_words)
{
    return jit_call_ext0(ctx, jit_state JIT_MODULE_ARG, site, arity, index, n_words, false, NULL);
}

static term jit_module_get_atom_term_by_id(JITState *jit_state JIT_MODULE_PARAM, int atom_index)
{
    UNUSED(jit_state);
    TRACE("jit_module_get_atom_term_by_id: atom_index=%d\n", atom_index);
    return module_get_atom_term_by_id(JIT_CURRENT_MODULE, atom_index);
}

static bool jit_allocate(Context *ctx, JITState *jit_state, uint32_t stack_need, uint32_t heap_need, uint32_t live)
{
    TRACE("jit_allocate: ENTRY ctx=%p jit_state=%p stack_need=%" PRIu32 " heap_need=%" PRIu32 " live=%" PRIu32 "\n", (void *) ctx, (void *) jit_state, stack_need, heap_need, live);
    if (ctx->heap.root->next || ((ctx->heap.heap_ptr + heap_need > ctx->e - (stack_need + CP_SIZE_IN_TERMS)))) {
        TRIM_LIVE_REGS(live);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need + stack_need + CP_SIZE_IN_TERMS, live, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
    }
    ctx->e -= stack_need + CP_SIZE_IN_TERMS;
    store_cp(ctx->e + stack_need, ctx->cp);
    return true;
}

static BifImpl0 jit_get_imported_bif(JITState *jit_state JIT_MODULE_PARAM, uint32_t bif)
{
    UNUSED(jit_state);
    TRACE("jit_get_imported_bif: bif=%" PRIu32 "\n", bif);
    const struct ExportedFunction *exported_bif = JIT_CURRENT_MODULE->imported_funcs[bif];
    const BifImpl0 result = EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif0_ptr;
    return result;
}

// Resolve an imported BIF function pointer for an OP_GC_BIF{1,2,3} call site:
// first do the extended-register cleanup that the gc_bif would otherwise need
// (since the BIF can trigger GC and we must drop dead extended regs first),
// then return the BIF function pointer. Folding both into a single call avoids
// one caller-save push/pop sequence at every gc_bif call site.
static BifImpl0 jit_get_imported_gcbif(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, uint32_t live, uint32_t bif)
{
    UNUSED(jit_state);
    if (UNLIKELY(!list_is_empty(&ctx->extended_x_regs))) {
        destroy_extended_registers(ctx, live);
    }
    const struct ExportedFunction *exported_bif = JIT_CURRENT_MODULE->imported_funcs[bif];
    return EXPORTED_FUNCTION_TO_BIF(exported_bif)->bif0_ptr;
}

static TermCompareResult jit_term_compare(Context *ctx, JITState *jit_state, term t, term other, TermCompareOpts opts)
{
    TermCompareResult result = term_compare(t, other, opts, ctx->global);
    if (UNLIKELY(result == 0)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
    }
    TRACE("jit_term_compare: t=0x%lx other=0x%lx opts=%d result=%d\n", (unsigned long) t, (unsigned long) other, opts, result);
    return result;
}

static bool jit_test_heap(Context *ctx, JITState *jit_state, uint32_t heap_need, uint32_t live_registers)
{
    TRACE("jit_test_heap: heap_need=%" PRIu32 " live_registers=%" PRIu32 "\n", heap_need, live_registers);
    size_t heap_free = context_avail_free_memory(ctx);
    // if we need more heap space than is currently free, then try to GC the needed space
    if (heap_free < heap_need) {
        TRIM_LIVE_REGS(live_registers);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need, live_registers, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
        // otherwise, there is enough space for the needed heap, but there might
        // more more than necessary.  In that case, try to shrink the heap,
        // unless it was already tried since the last collection. (A smaller
        // heap_need can make it worth shrinking later; missing that merely
        // defers it to the next collection.)
        //
        // The backends that inline test_heap only call this when there is not
        // enough room, or when it can be worth looking at the heap.
    } else if (heap_free > heap_need * HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF && ctx->heap_slack_limit != HEAP_SLACK_LIMIT_CHECKED) {
        TRIM_LIVE_REGS(live_registers);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need * (HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF / 2), live_registers, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            TRACE("Unable to ensure free memory.  heap_need=%" PRIu32 "\n", heap_need);
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return false;
        }
        ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    }
    return true;
}

static term jit_put_list(Context *ctx, term head, term tail)
{
    TRACE("jit_put_list: head=%p tail=%p\n", (void *) head, (void *) tail);
    term *list_elem = term_list_alloc(&ctx->heap);
    return term_list_init_prepend(list_elem, head, tail);
}

static term jit_module_load_literal(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, int index)
{
    UNUSED(jit_state);
    TRACE("jit_module_load_literal: index=%d\n", index);
    return module_load_literal(JIT_CURRENT_MODULE, index, ctx);
}

static inline void jit_attach_fragment(Context *ctx, Heap *heap)
{
    memory_heap_append_heap(&ctx->heap, heap);
    context_fragment_attached(ctx);
}

static inline void jit_dispose_message(Context *ctx, Message *message)
{
    mailbox_message_dispose(&message->base, &ctx->heap);
    context_fragment_attached(ctx);
}

// Native code allocates stack frames without looking at the fragments of the
// heap, unlike emulated code, that merges them there. The other places where
// they are merged do not include tail calls, so a loop could keep every message
// it received.
//
// See memory_merge_fragments. To be called where no memory is reserved, and where
// only the first live x registers are.
static NOINLINE void jit_merge_fragments(Context *ctx, size_t live)
{
    if (UNLIKELY(memory_merge_fragments(ctx, live) != MEMORY_GC_OK)) {
        // Leave no room, so that the next allocation of the process tries
        // again and raises out_of_memory where it can be caught.
        ctx->heap.heap_ptr += context_avail_free_memory(ctx);
    }
}

static term jit_alloc_boxed_integer_fragment(Context *ctx, avm_int64_t value)
{
    TRACE("jit_alloc_boxed_integer_fragment: value=%lld\n", (long long) value);
#if BOXED_TERMS_REQUIRED_FOR_INT64 > 1
    if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT64_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        jit_attach_fragment(ctx, &heap);

        return term_make_boxed_int64(value, &heap);
    }
#endif
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, BOXED_INT_SIZE) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    jit_attach_fragment(ctx, &heap);

    return term_make_boxed_int(value, &heap);
}

static term maybe_alloc_boxed_integer_fragment(Context *ctx, avm_int64_t value)
{
#if BOXED_TERMS_REQUIRED_FOR_INT64 > 1
    if ((value < AVM_INT_MIN) || (value > AVM_INT_MAX)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT64_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        jit_attach_fragment(ctx, &heap);

        return term_make_boxed_int64(value, &heap);
    } else
#endif
        if ((value < MIN_NOT_BOXED_INT) || (value > MAX_NOT_BOXED_INT)) {
        Heap heap;
        if (UNLIKELY(memory_init_heap(&heap, BOXED_INT_SIZE) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        jit_attach_fragment(ctx, &heap);

        return term_make_boxed_int(value, &heap);
    } else {
        return term_from_int(value);
    }
}

// Native code calls this for the integers that are operands of an instruction.
// Never use the free space of the heap: test_heap reserved it for the terms that
// the instructions after it build, like the tuple this integer is an element of,
// and it does not count integers. There may be no more than what is reserved.
static term jit_alloc_big_integer_fragment(
    Context *ctx, size_t digits_len, term_integer_sign_t sign)
{
    TRACE("jit_alloc_big_integer_fragment: len=%lu sign=%i\n", (unsigned long) digits_len,
        (int) sign);
    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(digits_len, &intn_data_size, &rounded_res_len);

    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term bigint_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
    jit_attach_fragment(ctx, &heap);
    // Assumption: here we assume that bigints have standard boxed term layout
    // This code might need to be updated when changing bigint memory layout
    void *digits_mem = (void *) (term_to_const_term_ptr(bigint_term) + 1);
    // TODO: optimize: just initialize space that will not be used
    memset(digits_mem, 0, intn_data_size * sizeof(term));

    return bigint_term;
}

static term jit_term_alloc_tuple(Context *ctx, uint32_t size)
{
    TRACE("jit_term_alloc_tuple: size=%" PRIu32 "\n", size);
    return term_alloc_tuple(size, &ctx->heap);
}

static term jit_term_alloc_fun(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, uint32_t fun_index, uint32_t numfree)
{
    UNUSED(jit_state);
    TRACE("jit_term_alloc_fun: fun_index=%" PRIu32 " numfree=%" PRIu32 "\n", fun_index, numfree);
    size_t size = numfree + BOXED_FUN_SIZE;
    term *boxed_func = memory_heap_alloc(&ctx->heap, size);

    boxed_func[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
    boxed_func[1] = (term) JIT_CURRENT_MODULE;
    boxed_func[2] = term_from_int(fun_index);
    return ((term) boxed_func) | TERM_PRIMARY_BOXED;
}

// A forwarding receive hands the incoming message block to the next process
// instead of copying the term out of it. OP_REMOVE_MESSAGE takes the block out
// of the mailbox but keeps it here rather than folding it into the heap, so
// the send that follows can post it as it stands.
static void jit_remove_message_keep(Context *ctx)
{
    TRACE("jit_remove_message_keep\n");
    // The emitter has already run PRIM_CANCEL_TIMEOUT and
    // PRIM_PROCESS_SIGNAL_MESSAGES, exactly as for a plain OP_REMOVE_MESSAGE.
    MailboxMessage *taken = mailbox_take_message(&ctx->mailbox);
    ctx->mailbox.receive_has_match_clauses = false;
    if (UNLIKELY(taken == NULL)) {
        ctx->forward_pending = NULL;
        return;
    }
    ctx->forward_pending = CONTAINER_OF(taken, Message, base);
}

// Whether `outgoing' is `received' with only immediate-valued differences, so
// that patching those few words in the incoming block turns it into the
// outgoing message. Everything the two share travels without being copied.
static bool jit_message_is_patchable(term received, term outgoing)
{
    if (!term_is_tuple(received) || !term_is_tuple(outgoing)) {
        return false;
    }
    int arity = term_get_tuple_arity(received);
    if (arity != term_get_tuple_arity(outgoing)) {
        return false;
    }
    for (int i = 0; i < arity; i++) {
        term o = term_get_tuple_element(outgoing, i);
        if (o == term_get_tuple_element(received, i)) {
            continue;
        }
        if ((o & TERM_PRIMARY_MASK) != TERM_PRIMARY_IMMED) {
            return false;
        }
    }
    return true;
}

static bool jit_send(Context *ctx, JITState *jit_state)
{
    TRACE("jit_send: recipient=%p message=%p\n", (void *) ctx->x[0], (void *) ctx->x[1]);
    term recipient_term = ctx->x[0];
    if (UNLIKELY(term_is_external_pid(recipient_term) || term_is_tuple(recipient_term))) {
        term return_value = dist_send_message(recipient_term, ctx->x[1], ctx);
        if (UNLIKELY(term_is_invalid_term(return_value))) {
            return false;
        }
        ctx->x[0] = return_value;
    } else if (term_is_local_pid_or_port(recipient_term)) {
        int local_process_id = term_to_local_process_id(recipient_term);
        if (local_process_id == ctx->process_id && !ctx->native_handler) {
            // Send to self: no process-table lookup and no wakeup is needed,
            // the message is visible to this process's own upcoming receive
            // (enqueue happens-before on the same thread). Skipping
            // scheduler_make_ready also avoids one spurious reschedule.
            mailbox_send_no_signal(ctx, ctx->x[1]);
        } else {
            globalcontext_send_message(ctx->global, local_process_id, ctx->x[1]);
        }
        ctx->x[0] = ctx->x[1];
    } else if (term_is_atom(recipient_term)) {
        recipient_term = get_registered_process_cached(ctx->global, jit_state->caches, term_to_atom_index(recipient_term));
        if (UNLIKELY(recipient_term == UNDEFINED_ATOM)) {
            set_error(ctx, jit_state, 0, BADARG_ATOM);
            return false;
        }
        int local_process_id = term_to_local_process_id(recipient_term);
        if (local_process_id == ctx->process_id && !ctx->native_handler) {
            // Send to self: no process-table lookup and no wakeup is needed,
            // the message is visible to this process's own upcoming receive
            // (enqueue happens-before on the same thread). Skipping
            // scheduler_make_ready also avoids one spurious reschedule.
            mailbox_send_no_signal(ctx, ctx->x[1]);
        } else {
            globalcontext_send_message(ctx->global, local_process_id, ctx->x[1]);
        }
        ctx->x[0] = ctx->x[1];
    } else if (UNLIKELY(!term_is_reference(recipient_term))) {
        set_error(ctx, jit_state, 0, BADARG_ATOM);
        return false;
    } else if (term_is_process_reference(recipient_term)) {
        int32_t process_id = term_process_ref_to_process_id(recipient_term);
        globalcontext_send_message_to_alias(ctx->global, process_id, recipient_term, ctx->x[1]);
        ctx->x[0] = ctx->x[1];
    } else {
        // Drop the send but still return the message in x0, as OTP does for a non-active-alias
        // reference. Outbound distributed aliases are unsupported.
        ctx->x[0] = ctx->x[1];
    }

    return true;
}

// Send the message a forwarding receive is holding. Falls back to a normal
// send -- folding the held block into the heap first -- whenever the shape is
// not the one the analysis expected, or the recipient is anything other than a
// local process.
static bool jit_forward_message(Context *ctx, JITState *jit_state)
{
    Message *pending = ctx->forward_pending;
    ctx->forward_pending = NULL;
    term recipient = ctx->x[0];
    term outgoing = ctx->x[1];

    if (LIKELY(pending != NULL && term_is_local_pid(recipient)
            && jit_message_is_patchable(pending->message, outgoing))) {
        int32_t target_id = term_to_local_process_id(recipient);
        if (LIKELY(target_id != ctx->process_id)) {
            term received = pending->message;
            int arity = term_get_tuple_arity(received);
            for (int i = 0; i < arity; i++) {
                term o = term_get_tuple_element(outgoing, i);
                if (o != term_get_tuple_element(received, i)) {
                    term_put_tuple_element(received, i, o);
                }
            }
            Context *target = globalcontext_get_process_lock(ctx->global, target_id);
            if (LIKELY(target != NULL)) {
                mailbox_post_message(target, &pending->base);
                globalcontext_get_process_unlock(ctx->global, target);
            } else {
                mailbox_message_dispose_unsent(pending, ctx->global, false);
            }
            ctx->x[0] = outgoing;
            return true;
        }
    }

    if (pending != NULL) {
        jit_dispose_message(ctx, pending);
    }
    return jit_send(ctx, jit_state);
}

static term *jit_extended_register_ptr(Context *ctx, unsigned int index)
{
    TRACE("jit_extended_register_ptr: index=%u\n", index);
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

static Context *jit_process_signal_messages(Context *ctx, JITState *jit_state JIT_MODULE_PARAM)
{
    TRACE("jit_process_signal_messages\n");
    // This is called by the opcodes of a receive. x registers are live in
    // remove_message, that has clauses and a message to remove. They are not in
    // the first loop_rec, that comes before the clauses, nor at the end of the
    // mailbox, where the process waits. Other loop_rec and loop_rec_end look
    // like remove_message, so a request to collect garbage waits a bit longer.
    bool x_regs_live = ctx->mailbox.receive_has_match_clauses && mailbox_has_next(&ctx->mailbox);
    context_signals_begin(ctx);
    MailboxMessage *signal_message = mailbox_process_outer_list(ctx);
    bool handle_error = false;
    bool reprocess_outer = false;
    while (signal_message) {
        MailboxMessage *next = signal_message->next;
        bool dispose_signal = true;
        switch (signal_message->type) {
            case KillSignal: {
                struct TermSignal *kill_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_kill_signal(ctx, kill_signal);
                break;
            }
            case GCSignal: {
                if (UNLIKELY(!context_process_gc_signal(ctx, x_regs_live))) {
                    set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                    handle_error = true;
                }
                break;
            }
            case ProcessInfoRequestSignal: {
                struct ProcessInfoRequestSignal *request_signal
                    = CONTAINER_OF(signal_message, struct ProcessInfoRequestSignal, base);
                context_process_process_info_request_signal(ctx, request_signal, false);
                break;
            }
            case TrapAnswerSignal: {
                struct TermSignal *trap_answer
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_signal_trap_answer(ctx, trap_answer);
                break;
            }
            case TrapExceptionSignal: {
                struct ImmediateSignal *trap_exception
                    = CONTAINER_OF(signal_message, struct ImmediateSignal, base);
                context_update_flags(ctx, ~Trap, NoFlags);
                set_error(ctx, jit_state, 0, trap_exception->immediate);
                handle_error = true;
                break;
            }
            case FlushMonitorSignal:
            case FlushInfoMonitorSignal: {
                struct RefSignal *flush_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                bool info = signal_message->type == FlushInfoMonitorSignal;
                context_process_flush_monitor_signal(ctx, flush_signal->ref_ticks, info);
                break;
            }
            case SetGroupLeaderSignal: {
                struct TermSignal *group_leader
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_signal_set_group_leader(ctx, group_leader);
                break;
            }
            case UnlinkIDSignal: {
                struct ImmediateRefSignal *immediate_ref_signal
                    = CONTAINER_OF(signal_message, struct ImmediateRefSignal, base);
                context_ack_unlink(ctx, immediate_ref_signal->immediate, immediate_ref_signal->ref_ticks, false);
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
                context_ack_unlink(ctx, remote_pid, unlink_id, false);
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
            case LinkExitSignal: {
                struct TermSignal *link_exit_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                if (context_process_link_exit_signal(ctx, link_exit_signal)) {
                    reprocess_outer = true;
                }
                break;
            }
            case MonitorSignal: {
                struct Monitor *monitor
                    = CONTAINER_OF(signal_message, struct Monitor, monitor_signal);
                context_add_monitor(ctx, monitor);
                dispose_signal = false;
                break;
            }
            case DemonitorSignal: {
                struct RefSignal *ref_signal
                    = CONTAINER_OF(signal_message, struct RefSignal, base);
                context_demonitor(ctx, ref_signal->ref_ticks);
                break;
            }
            case MonitorDownSignal: {
                struct TermSignal *monitor_down_signal
                    = CONTAINER_OF(signal_message, struct TermSignal, base);
                context_process_monitor_down_signal(ctx, monitor_down_signal);
                reprocess_outer = true;
                break;
            }
            case CodeServerResumeSignal: {
                // Stale resume (the process re-trapped and got two resume
                // signals, already resumed, or trapped on another module):
                // context_process_code_server_resume_signal ignores it and
                // the continuation must be left untouched.
                struct ImmediateSignal *resume_signal
                    = CONTAINER_OF(signal_message, struct ImmediateSignal, base);
#ifdef JIT_JUMPTABLE_IS_DATA
                // WASM: saved_function_ptr contains raw label (set by jit_trap_and_load)
                // Save it before context_process_code_server_resume_signal converts it
                uint32_t resume_label = (uint32_t) ctx->saved_function_ptr;
#endif
                enum CodeServerResumeResult resume_result
                    = context_process_code_server_resume_signal(ctx, resume_signal->immediate);
                if (resume_result == CodeServerResumeUndef) {
                    set_error(ctx, jit_state, 0, UNDEF_ATOM);
                    handle_error = true;
                }
                if (resume_result != CodeServerResumeOk) {
                    break;
                }
#ifndef AVM_NO_EMU
                if (ctx->saved_module->native_code == NULL) {
                    // Resumed into an emulator-pinned module: hand off to
                    // the emulator (the dispatcher routes emulated targets
                    // via continuation_pc, see jit_return).
                    jit_state_set_module(jit_state, ctx->saved_module);
                    jit_state->continuation_pc = ctx->saved_ip;
                    break;
                }
#endif
#ifdef JIT_JUMPTABLE_IS_DATA
                // WASM: continuation expects (label + 1) encoding
                jit_state->continuation = (NativeContinuation) (resume_label + 1);
#else
                jit_state->continuation = ctx->saved_function_ptr;
#endif
                break;
            }
            case AliasMessageSignal:
            case NormalMessage: {
                UNREACHABLE();
            }
        }
        if (dispose_signal) {
            // Only some signals are attached to the heap.
            const HeapFragment *previous = ctx->heap.root->next;
            mailbox_message_dispose(signal_message, &ctx->heap);
            context_fragment_maybe_attached(ctx, previous);
        }
        signal_message = next;
        if (UNLIKELY(reprocess_outer && signal_message == NULL)) {
            reprocess_outer = false;
            signal_message = mailbox_process_outer_list(ctx);
        }
    }
    context_signals_end(ctx);
    if (context_get_flags(ctx, Killed)) {
        context_set_killed_x_regs(ctx);
        return jit_terminate_context(ctx, jit_state);
    }
    if (!x_regs_live && !handle_error && UNLIKELY(!context_collect_if_requested(ctx))) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        handle_error = true;
    }
    if (handle_error) {
        Context *next = jit_handle_error(ctx, jit_state, jit_module_site(JIT_CURRENT_MODULE));
        // The receive goes on if ctx is returned
        return next == ctx ? JIT_CONTEXT_ERROR_CAUGHT : next;
    }
    if (context_get_flags(ctx, Trap)) {
        return jit_schedule_wait_cp(ctx, jit_state);
    }
    // Without match clauses, this is called by the first loop_rec of a receive,
    // before the first message is looked at, or by a receive that only has a
    // timeout: x registers are not live. They are in remove_message.
    if (UNLIKELY(ctx->fragments_size > FRAGMENTS_MERGE_THRESHOLD) && !ctx->mailbox.receive_has_match_clauses) {
        jit_merge_fragments(ctx, 0);
    }
    return ctx;
}

static void jit_recv_marker_reserve(Context *ctx)
{
    TRACE("jit_recv_marker_reserve\n");
    mailbox_marker_reserve(&ctx->mailbox);
}

static void jit_recv_marker_use(Context *ctx)
{
    TRACE("jit_recv_marker_use\n");
    mailbox_marker_use(&ctx->mailbox);
}

static void jit_recv_marker_clear(Context *ctx)
{
    TRACE("jit_recv_marker_clear\n");
    mailbox_marker_clear(&ctx->mailbox);
}

static term jit_mailbox_peek(Context *ctx)
{
    TRACE("jit_mailbox_peek: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    ctx->mailbox.receive_has_match_clauses = true;
    term out = term_invalid_term();
    mailbox_peek(ctx, &out);
    return out;
}

static void jit_mailbox_remove_message(Context *ctx)
{
    TRACE("jit_mailbox_remove_message: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    MailboxMessage *removed = mailbox_take_message(&ctx->mailbox);
    if (LIKELY(removed != NULL)) {
        jit_dispose_message(ctx, CONTAINER_OF(removed, Message, base));
    }
    ctx->mailbox.receive_has_match_clauses = false;
}

static void jit_timeout(Context *ctx)
{
    TRACE("jit_timeout: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    context_update_flags(ctx, ~WaitingTimeoutExpired, NoFlags);
    mailbox_receive_end(&ctx->mailbox);
}

static void jit_mailbox_next(Context *ctx)
{
    TRACE("jit_mailbox_next: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    mailbox_next(&ctx->mailbox);
}

static void jit_cancel_timeout(Context *ctx)
{
    TRACE("jit_cancel_timeout: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    if (context_get_flags(ctx, WaitingTimeout | WaitingTimeoutExpired)) {
        scheduler_cancel_timeout(ctx);
    }
}

static void jit_clear_timeout_flag(Context *ctx)
{
    TRACE("jit_clear_timeout_flag: ctx->process_id=%" PRId32 "\n", ctx->process_id);
    context_update_flags(ctx, ~WaitingTimeoutExpired, NoFlags);
}

static Context *jit_wait_timeout(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term timeout, int label)
{
    TRACE("jit_wait_timeout: timeout=%p label=%d\n", (void *) timeout, label);
    avm_int64_t t = 0;
    if (term_is_any_integer(timeout)) {
        t = term_maybe_unbox_int64(timeout);
        if (UNLIKELY(t < 0)) {
            return jit_raise_error(ctx, jit_state, jit_module_site(JIT_CURRENT_MODULE), TIMEOUT_VALUE_ATOM);
        }
    } else if (UNLIKELY(timeout != INFINITY_ATOM)) {
        return jit_raise_error(ctx, jit_state, jit_module_site(JIT_CURRENT_MODULE), TIMEOUT_VALUE_ATOM);
    }

    Context *r = jit_process_signal_messages(ctx, jit_state JIT_MODULE_ARG);
    if (r != ctx) {
        return r;
    }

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
        // Signal processing may have moved messages to the inner list.
        // If there are match clauses (loop_rec was executed), jump to
        // loop_rec to scan them.
        if (ctx->mailbox.receive_has_match_clauses && mailbox_has_next(&ctx->mailbox)) {
            jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(JIT_CURRENT_MODULE, label);
            return ctx;
        }
        return jit_schedule_wait_cp(ctx, jit_state);
    }
    // else: timer expired, fall through to timeout
    // jit_state->continuation already points to the trap handler code
    return ctx;
}

static Context *jit_wait_timeout_trap_handler(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, int label)
{
    TRACE("jit_wait_timeout_trap_handler: label=%d\n", label);
    if (UNLIKELY(!mailbox_has_next(&ctx->mailbox))) {
        // No message is here.
        // We were signaled for another reason.
        jit_state->remaining_reductions = 0; // force schedule_in
        ctx->waits_in_receive = true;
        return scheduler_wait(ctx);
    }

    // Messages available, jump to loop_rec to scan them.
    jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(JIT_CURRENT_MODULE, label);
    return ctx;
}

#define MAXI(A, B) ((A > B) ? (A) : (B))
#define MINI(A, B) ((A > B) ? (B) : (A))

static Context *jit_call_fun(Context *ctx, JITState *jit_state, jit_site_t site, term fun, unsigned int args_count)
{
    TRACE("jit_call_fun: fun=%p args_count=%u\n", (void *) fun, args_count);
    // There is no tail call of a fun: cp is the one built for this call
    assert(!cp_is_native(ctx->cp));
    Module *fun_module;
    unsigned int fun_arity;
    uint32_t n_freeze = 0;
    uint32_t label;
    const term *boxed_value = term_to_const_term_ptr(fun);
    term index_or_function = boxed_value[2];
    if (term_is_atom(index_or_function)) {
        term module = boxed_value[1];
        fun_arity = term_to_int(boxed_value[3]);
        atom_index_t module_name = term_to_atom_index(module);
        atom_index_t function_name = term_to_atom_index(index_or_function);
        term return_value;
        if (maybe_call_native(ctx, module_name, function_name, fun_arity, &return_value)) {
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(return_value, site);
            ctx->x[0] = return_value;
            if (ctx->heap.root->next) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    return jit_raise_error(ctx, jit_state, jit_site_module_only(site), OUT_OF_MEMORY_ATOM);
                }
            }
            return jit_return(ctx, jit_state);
        } else {
            fun_module = globalcontext_get_module(ctx->global, module_name);
            if (IS_NULL_PTR(fun_module)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
            }
            label = module_search_exported_function(fun_module, function_name, fun_arity);
            if (UNLIKELY(label == 0)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
            }
        }
    } else {
        if (term_is_atom(boxed_value[1])) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
        }
        fun_module = (Module *) boxed_value[1];
        uint32_t fun_index = term_to_int(index_or_function);
        uint32_t fun_arity_and_freeze;
        module_get_fun(fun_module, fun_index, &label, &fun_arity_and_freeze, &n_freeze);
        fun_arity = fun_arity_and_freeze - n_freeze;
    }
    if (UNLIKELY(args_count != fun_arity)) {
        return jit_raise_error(ctx, jit_state, jit_site_module_only(site), BADARITY_ATOM);
    }
    uint32_t lim_freeze = MINI(fun_arity + n_freeze, MAX_REG);
    for (uint32_t i = fun_arity; i < lim_freeze; i++) {
        ctx->x[i] = boxed_value[i - fun_arity + 3];
    }
    uint32_t ext_fun_arity = MAXI(fun_arity, MAX_REG);
    for (uint32_t i = ext_fun_arity; i < fun_arity + n_freeze; i++) {
        term *ext_reg = jit_extended_register_ptr(ctx, i);
        *ext_reg = boxed_value[i - fun_arity + 3];
    }
    if (fun_module->native_code) {
        // JIT case
        jit_state_set_module(jit_state, fun_module);
        jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(fun_module, label);
    } else {
#ifndef AVM_NO_EMU
        return jit_enter_emulated_module(ctx, jit_state, fun_module, label);
#else
        // JIT case
        if (UNLIKELY(jit_trap_and_load(ctx, fun_module, label) != TRAP_AND_LOAD_OK)) {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
        }
        // See the code-server trap in jit_call_ext0: a same-context return
        // from scheduler_wait must not resume at the stale continuation.
        jit_state->remaining_reductions = 0; // force schedule_in
        return scheduler_wait(ctx);
#endif
    }
    return ctx;
}

// Shared tail for the *_direct primitives: after a resolving primitive
// returned ctx with a continuation, decide whether the call site can branch
// to the continuation directly (bit 0 set) instead of returning to the
// scheduler loop. Mirrors the dispatcher's own checks: same context, a
// continuation was set, reductions remain, and the target module is native.
// An emulated target sets continuation_pc instead of continuation and its
// module has native_code == NULL, so the native_code check both routes it
// through the dispatcher and guards against a stale .continuation left by
// an earlier direct call.
// Tagged "branch directly" result for the *_direct primitives. When
// jumptable entries are 4-aligned (aarch64), the entry itself is returned
// with bit 0 set. With unaligned entry strides (x86_64's 5-byte slots) a
// real entry address can carry any low bits, so the entry travels through
// jit_state->continuation instead and the bare sentinel 1 is returned; the
// call site branches to jit_state->continuation.
#if (JIT_JUMPTABLE_ENTRY_SIZE % 4) == 0
#define JIT_DIRECT_TAGGED(jit_state, cont) (((uintptr_t) (cont)) | 1)
#else
#define JIT_DIRECT_TAGGED(jit_state, cont) \
    ((jit_state)->continuation = (NativeContinuation) (cont), (uintptr_t) 1)
#endif

// The continuation check below is only sound if jit_state->continuation was
// set by the current primitive: the *_direct wrappers clear it on entry.
// Otherwise a path that suspends without resolving — e.g. jit_trap_and_load's
// scheduler_wait returning the same context because a message made it Ready
// during the call — would tag a continuation left over from an earlier call
// in the same scheduling slice, and the call site would branch back into
// stale code while the process is trapped.
static inline uintptr_t jit_direct_continuation(Context *ctx, JITState *jit_state, Context *result)
{
#ifndef JIT_JUMPTABLE_IS_DATA
    if (LIKELY(result == ctx
            && jit_state->continuation != NULL
            && jit_state->remaining_reductions > 0
            && jit_continuation_is_native(jit_state))) {
        if (UNLIKELY(jit_state->continuation_via_dispatcher)) {
            // Catch-handler continuation: return untagged so the call site
            // exits to the dispatcher, whose crossing re-seeds the VM x0-x3
            // home registers the handler reads. Set-and-consume: only
            // jit_handle_error sets it; a stale flag (an error path that
            // exited via a plain Context return) merely bounces the next
            // direct continuation through the dispatcher once.
            jit_state->continuation_via_dispatcher = false;
            return (uintptr_t) result;
        }
#ifdef JIT_STATE_HAS_CONSTANTS
        assert(jit_state->constants == jit_state->module->constants);
#endif
        return JIT_DIRECT_TAGGED(jit_state, jit_state->continuation);
    }
#endif
    return (uintptr_t) result;
}

// OP_CALL_FUN fast path: resolve a local fun and return its native entry
// point tagged with bit 0 set, so the call site branches to it directly and
// skips the scheduler-loop round trip (exit native frame, dispatcher reads
// continuation, re-enters native). Anything else — exported funs, arity
// mismatch, frozen vars beyond MAX_REG, target not native-loaded — falls
// back to jit_call_fun, whose ctx-with-continuation results (NIF returns,
// exported native functions) still continue directly when safe.
static uintptr_t jit_call_fun_direct(Context *ctx, JITState *jit_state, jit_site_t site, term fun, unsigned int args_count)
{
    jit_state->continuation = 0;
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
    // See CP_ENCODED
    assert(!cp_is_native(ctx->cp));
#endif
#ifndef JIT_JUMPTABLE_IS_DATA
    const term *boxed_value = term_to_const_term_ptr(fun);
    term index_or_function = boxed_value[2];
    if (LIKELY(term_is_integer(index_or_function) && !term_is_atom(boxed_value[1]))) {
        Module *fun_module = (Module *) boxed_value[1];
        uint32_t label;
        uint32_t fun_arity_and_freeze;
        uint32_t n_freeze;
        module_get_fun(fun_module, term_to_int(index_or_function), &label, &fun_arity_and_freeze, &n_freeze);
        uint32_t fun_arity = fun_arity_and_freeze - n_freeze;
        if (LIKELY(args_count == fun_arity && fun_arity_and_freeze <= MAX_REG
                && fun_module->native_code != NULL)) {
            for (uint32_t i = 0; i < n_freeze; i++) {
                ctx->x[fun_arity + i] = boxed_value[i + 3];
            }
            jit_state_set_module(jit_state, fun_module);
            uintptr_t target = (uintptr_t) JIT_CONTINUATION_FOR_LABEL(fun_module, label);
            return JIT_DIRECT_TAGGED(jit_state, target);
        }
    }
#endif
    // The function may be emulated
    jit_encode_cp(ctx);
    Context *result = jit_call_fun(ctx, jit_state, site, fun, args_count);
    return jit_direct_continuation(ctx, jit_state, result);
}

// OP_RETURN cross-module direct dispatch: resolve cp once in C, then let
// the call site branch straight to the caller's native code.
static uintptr_t jit_return_direct(Context *ctx, JITState *jit_state)
{
    jit_state->continuation = 0;
    Context *result = jit_return(ctx, jit_state);
    return jit_direct_continuation(ctx, jit_state, result);
}

// With JIT_CALL_EXT_RESUME_OFFSET, cp is not set for a call that is not a tail
// call, unless generated code branches to the called function by itself. Set it
// from the offset to resume at, for a process that waits or for a function that
// returns there, and get an offset of the call, for errors.
static inline jit_site_t jit_direct_set_cp(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site)
{
#ifdef JIT_CALL_EXT_RESUME_OFFSET
#ifdef JIT_NATIVE_CP
    UNUSED(jit_state);
    ctx->cp = make_cp(current_module, (unsigned int) (site - (uintptr_t) current_module->native_code));
#else
    ctx->cp = make_cp(jit_state->module, site);
#endif
    return site - JIT_CALL_EXT_RESUME_OFFSET;
#else
    UNUSED(ctx);
    UNUSED(jit_state);
    return site;
#endif
}

// OP_CALL_EXT/OP_CALL_EXT_ONLY/OP_CALL_EXT_LAST direct dispatch: same
// contract as call_fun_direct.
static NOINLINE Context *jit_direct_nif_error(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int index, int arity)
{
    site = jit_direct_set_cp(ctx, jit_state JIT_MODULE_ARG, site);
    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST_MFA(
        term_invalid_term(), site, JIT_CURRENT_MODULE, index, arity);
    UNREACHABLE();
}

// A NIF left heap fragments (MEMORY_NO_GC allocations): consolidate them
// before native code resumes, as jit_call_ext0 does. This is not the rule of
// memory_merge_fragments, that is for processes that run out of reductions.
static NOINLINE Context *jit_direct_nif_fragments(Context *ctx, JITState *jit_state, jit_site_t site)
{
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        return jit_raise_error(ctx, jit_state, jit_site_module_only(site), OUT_OF_MEMORY_ATOM);
    }
    return JIT_NATIVE_STAY;
}

// What follows a call of a NIF that is not a tail call
static JIT_INLINE_IN_SHIM uintptr_t jit_direct_nif_result(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term result, jit_site_t site, int arity, int index)
{
    if (UNLIKELY(term_is_invalid_term(result))) {
        Context *failed = jit_direct_nif_error(ctx, jit_state JIT_MODULE_ARG, site, index, arity);
        return jit_direct_continuation(ctx, jit_state, failed);
    }
    ctx->x[0] = result;
    if (UNLIKELY(ctx->heap.root->next != NULL)) {
        Context *consolidated = jit_direct_nif_fragments(ctx, jit_state, site);
        if (consolidated != JIT_NATIVE_STAY) {
            return jit_direct_continuation(ctx, jit_state, consolidated);
        }
    }
    if (UNLIKELY(cp_is_terminate(ctx->cp))) {
        return jit_direct_continuation(ctx, jit_state, NULL);
    }
    return (uintptr_t) JIT_NATIVE_STAY;
}

// Non-tail call of an ordinary NIF: the steps of the NIF case of
// jit_call_ext0, without its prologue and type dispatch, which cost as much
// as a small NIF. Out of line, its own call and prologue cost as much again.
static JIT_INLINE_IN_SHIM uintptr_t jit_call_nif_direct(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, const struct ExportedFunction *func, jit_site_t site, int arity, int index)
{
    ctx->nif_call_arity = arity;
    term result = EXPORTED_FUNCTION_TO_NIF(func)->nif_ptr(ctx, arity, ctx->x);
    ctx->nif_call_arity = 0;
    return jit_direct_nif_result(ctx, jit_state JIT_MODULE_ARG, result, site, arity, index);
}

// Error or trap of a NIF tail call: the generic path's handling for
// call_ext_only and call_ext_last, which has no MFA to add.
static NOINLINE Context *jit_direct_nif_last_error(Context *ctx, JITState *jit_state, jit_site_t site, int n_words)
{
    if (n_words >= 0 && context_get_flags(ctx, Trap)) {
        ctx->cp = load_cp(ctx->e + n_words);
        ctx->e += (n_words + CP_SIZE_IN_TERMS);
    }
    PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(term_invalid_term(), site);
    UNREACHABLE();
}

// What follows a tail call of a NIF
static inline __attribute__((always_inline)) uintptr_t jit_direct_nif_last_result(Context *ctx, JITState *jit_state, term result, jit_site_t site, int n_words)
{
    if (UNLIKELY(term_is_invalid_term(result))) {
        Context *failed = jit_direct_nif_last_error(ctx, jit_state, site, n_words);
        return jit_direct_continuation(ctx, jit_state, failed);
    }
    ctx->x[0] = result;
    // Deallocate after the call, as jit_call_ext0 does (OTP issue 7152).
    if (n_words >= 0) {
        ctx->cp = load_cp(ctx->e + n_words);
        ctx->e += (n_words + CP_SIZE_IN_TERMS);
    }
    if (UNLIKELY(ctx->heap.root->next != NULL)) {
        Context *consolidated = jit_direct_nif_fragments(ctx, jit_state, site);
        if (consolidated != JIT_NATIVE_STAY) {
            return jit_direct_continuation(ctx, jit_state, consolidated);
        }
    }
    if (UNLIKELY(cp_is_terminate(ctx->cp))) {
        return jit_direct_continuation(ctx, jit_state, NULL);
    }
    return jit_direct_continuation(ctx, jit_state, jit_return(ctx, jit_state));
}

// Tail call of a NIF (call_ext_only, or call_ext_last with n_words to
// deallocate): the steps of the NIF case of jit_call_ext0, returning to the
// caller's continuation.
static inline __attribute__((always_inline)) uintptr_t jit_call_nif_last_direct(Context *ctx, JITState *jit_state, const struct ExportedFunction *func, jit_site_t site, int arity, int n_words)
{
    ctx->nif_call_arity = arity;
    term result = EXPORTED_FUNCTION_TO_NIF(func)->nif_ptr(ctx, arity, ctx->x);
    ctx->nif_call_arity = 0;
    return jit_direct_nif_last_result(ctx, jit_state, result, site, n_words);
}

// Resolved import of the calling module, mod, with its type. Acquire pairing with
// the in-place ModuleFunction -> ModuleNativeFunction upgrade: seeing the new
// type must imply seeing what was written before it.
static inline const struct ExportedFunction *jit_imported_function(const Module *mod, int index, enum FunctionType *type)
{
#if defined(HAVE_ATOMIC)
    const struct ExportedFunction *func = atomic_load_explicit(
        (const struct ExportedFunction *_Atomic *) &mod->imported_funcs[index],
        memory_order_acquire);
    *type = atomic_load_explicit(
        (const _Atomic enum FunctionType *) &func->type, memory_order_acquire);
#else
    const struct ExportedFunction *func = mod->imported_funcs[index];
    *type = func->type;
#endif
    return func;
}

// Tail calls of jit_call_ext_direct. Out of line, so the non-tail path there
// compiles as before: sharing the import load with it changed its layout,
// and ESTONE's bif_dispatch, made of leaf NIF calls, got 3 to 9% slower.
// Tail calls pay no extra call for it: this replaces the call to
// jit_call_ext0.
static NOINLINE uintptr_t jit_call_ext_last_direct(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int arity, int index, int n_words)
{
    enum FunctionType type;
    const struct ExportedFunction *func = jit_imported_function(JIT_CURRENT_MODULE, index, &type);
    if ((type == LeafNIFFunctionType || type == NIFFunctionType) && ctx->heap.root->next == NULL) {
        return jit_call_nif_last_direct(ctx, jit_state, func, site, arity, n_words);
    }
    if (type == UnresolvedFunctionCall) {
        func = NULL;
    }
    Context *result = jit_call_ext0(ctx, jit_state JIT_MODULE_ARG, site, arity, index, n_words, true, func);
    return jit_direct_continuation(ctx, jit_state, result);
}

// Every call_ext goes through jit_call_ext_direct_pin: this must stay
// inlined in it, which the NIF branch would otherwise prevent.
static JIT_INLINE_IN_SHIM uintptr_t jit_call_ext_direct(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, jit_site_t site, int arity, int index, int n_words)
{
    jit_state->continuation = 0;
    const struct ExportedFunction *func = NULL;
    // A non-tail NIF call returns to the native caller directly, and a tail
    // one to the caller's continuation. Existing fragments require the
    // generic path's consolidation before native resume. No NIF arity roots
    // are needed under the leaf contract; ordinary NIFs go through
    // jit_call_nif_direct. Testing both types at once keeps the leaf test
    // first: testing for an ordinary NIF on its own made the compiler put it
    // first, and leaf calls 6% slower.
    if (n_words == CALL_EXT_NO_DEALLOC_MFA) {
        enum FunctionType type;
        func = jit_imported_function(JIT_CURRENT_MODULE, index, &type);
        if ((type == LeafNIFFunctionType || type == NIFFunctionType) && ctx->heap.root->next == NULL) {
            if (type == NIFFunctionType) {
                return jit_call_nif_direct(ctx, jit_state JIT_MODULE_ARG, func, site, arity, index);
            }
            term result = EXPORTED_FUNCTION_TO_NIF(func)->nif_ptr(ctx, arity, ctx->x);
            if (UNLIKELY(term_is_invalid_term(result))) {
                Context *failed = jit_direct_nif_error(ctx, jit_state JIT_MODULE_ARG, site, index, arity);
                return jit_direct_continuation(ctx, jit_state, failed);
            }
            ctx->x[0] = result;
            return (uintptr_t) JIT_NATIVE_STAY;
        }
        if (type == UnresolvedFunctionCall) {
            func = NULL;
        }
        site = jit_direct_set_cp(ctx, jit_state JIT_MODULE_ARG, site);
    } else {
        return jit_call_ext_last_direct(ctx, jit_state JIT_MODULE_ARG, site, arity, index, n_words);
    }
    Context *result = jit_call_ext0(ctx, jit_state JIT_MODULE_ARG, site, arity, index, n_words, true, func);
    if (result == JIT_NATIVE_STAY) {
        return (uintptr_t) JIT_NATIVE_STAY;
    }
    return jit_direct_continuation(ctx, jit_state, result);
}

// Entry of the primitives that generated code does not call, on this target or on
// any: some numbers no longer have a primitive, and are not used again as the others
// keep theirs. A call by mistake is easier to understand than a jump to NULL.
static void jit_unused_primitive(void)
{
    fprintf(stderr, "Native code called a primitive that is not used on this target.\n");
    AVM_ABORT();
}

#ifdef JIT_IMPORT_SLOTS
#ifdef AVM_IMPORT_SLOT_UPDATE_DELAY
// Debugging aid, see CMakeLists.txt. Number of calls that got the address of the
// shared code while the slot had the module of the function already.
static _Atomic unsigned int jit_half_updated_slots;

__attribute__((destructor)) static void jit_print_half_updated_slots(void)
{
    fprintf(stderr, "Calls with a slot that was half updated: %u\n", jit_half_updated_slots);
}
#endif

// Address that a slot has for a function with native code: the one of the function
// itself. That of its entry in the jump table, that branches there, is also right,
// with one more instruction for each call.
static inline uintptr_t jit_slot_entry_point(const struct ModuleFunction *jump)
{
    uintptr_t entry_point = (uintptr_t) jump->entry_point;
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
    uint32_t instruction;
    memcpy(&instruction, (const void *) entry_point, sizeof(instruction));
    entry_point = jit_aarch64_follow_branch(instruction, entry_point);
#elif JIT_ARCH_TARGET == JIT_ARCH_X86_64
    // This is a jump of the jump table: go where it goes, which is relative to the
    // next instruction
    const uint8_t *instruction = (const uint8_t *) entry_point;
    assert(instruction[0] == 0xE9);
    int32_t distance;
    memcpy(&distance, instruction + 1, sizeof(distance));
    entry_point += JIT_JUMPTABLE_ENTRY_SIZE + (intptr_t) distance;
#endif
    assert(module_contains_native_cp(jump->target, entry_point));
    return entry_point;
}

// Once an imported function is known to have native code, make the next calls
// branch to it. Several threads may do it at the same time: they write the same, as
// an entry with this type does not change any more, see struct ModuleFunction.
static inline void jit_update_import_slot(Module *mod, struct ImportSlot *slot, int index)
{
    enum FunctionType type;
    const struct ExportedFunction *func = jit_imported_function(mod, index, &type);
    if (type == ModuleNativeFunction) {
        const struct ModuleFunction *jump = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(func);
        uintptr_t entry_point = jit_slot_entry_point(jump);
#if defined(HAVE_ATOMIC)
        // See struct ImportSlot for the order
        atomic_store_explicit((Module * _Atomic *) &slot->module, jump->target, memory_order_relaxed);
#ifdef AVM_IMPORT_SLOT_UPDATE_DELAY
        atomic_thread_fence(memory_order_seq_cst);
        nanosleep(&(struct timespec){ .tv_nsec = AVM_IMPORT_SLOT_UPDATE_DELAY * 1000L }, NULL);
#endif
        atomic_store_explicit((_Atomic uintptr_t *) &slot->call, entry_point, memory_order_release);
        atomic_store_explicit((_Atomic uintptr_t *) &slot->tail_call, entry_point, memory_order_release);
#else
        slot->module = jump->target;
        slot->call = entry_point;
        slot->tail_call = entry_point;
#endif
    }
}

static inline int jit_import_slot_index(const Module *mod, const void *slot_field)
{
    return ((uintptr_t) slot_field - (uintptr_t) mod->import_slots) / sizeof(struct ImportSlot);
}

#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
// Tells whether result, for a tail call, is that the caller resumes where ctx->cp
// says. A result with bit 0 clear is another process, and this one may not exist any
// more.
static inline bool jit_import_returns(const Context *ctx, uintptr_t result)
{
    return (result & 1) != 0 && cp_is_native(ctx->cp) && (result & ~(uintptr_t) 3) == (uintptr_t) ctx->cp;
}
#endif

// What native code gives of a tail call through a slot: tail_site points to the 32
// bits that the backend emits after it, aligned or not: twice the number of words
// the code has removed from the stack, plus 1 if the function has no stack frame.
static inline jit_site_t jit_import_tail_site(const Module *mod, const uint8_t *tail_site, int *frame_size)
{
    uint32_t frame;
    memcpy(&frame, tail_site, sizeof(frame));
    *frame_size = frame >> 1;
#ifdef JIT_NATIVE_CP
    UNUSED(mod);
    jit_site_t site = (jit_site_t) tail_site - JIT_CALL_EXT_RESUME_OFFSET;
#else
    jit_site_t site = (uintptr_t) tail_site - (uintptr_t) mod->native_code - JIT_CALL_EXT_RESUME_OFFSET;
#endif
    if (frame & 1) {
        site |= JIT_SITE_FRAMELESS;
    }
    return site;
}

#ifdef JIT_NATIVE_CP
// Result for the code of import_stubs/1 to return to ctx->cp, that is
// return_address. On aarch64 this is with a return instruction, as it has the
// address of a call instruction.
static inline uintptr_t jit_return_after_import(JITState *jit_state, cp_t return_address)
{
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
    return JIT_DIRECT_TAGGED(jit_state, return_address);
#else
    UNUSED(jit_state);
    UNUSED(return_address);
    return (uintptr_t) JIT_NATIVE_STAY;
#endif
}
#endif

#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
// Find the field of the slot that the code of a call has read, from the instruction
// that has read it and branched, which has the distance to the field in its last 4
// bytes. This instruction is just before tail_site or, for a call that is not a tail
// call, just before ctx->cp.
static inline const void *jit_import_slot_field(const Context *ctx, const Module *mod, const uint8_t *tail_site)
{
    const uint8_t *end = tail_site != NULL ? tail_site : (const uint8_t *) (uintptr_t) ctx->cp;
    int32_t distance;
    memcpy(&distance, end - sizeof(distance), sizeof(distance));
    const uint8_t *slot_field = end + distance;
    assert(slot_field >= (const uint8_t *) mod->import_slots);
    UNUSED(mod);
    return slot_field;
}
#endif

// Call of an imported function that is not known to have native code: the first
// one, and all those of BIFs and functions of modules that are emulated. slot_field
// is the field of the slot that the code of the call has read. On x86_64, it is
// found with jit_import_slot_field.
//
// With JIT_NATIVE_CP, the result of a call that is not a tail call is that of
// jit_return_after_import if there is no function to branch to.
//
// For a tail call, tail_site is as described in jit_import_tail_site. For another
// call it is NULL, and ctx->cp is where it resumes.
//
// What the code has removed from the stack is still there: between the removal
// and this function there are only a few instructions, none of which writes to
// the memory of the process. It is put back before anything else, as a NIF or a
// BIF needs it: an error has the function in its stacktrace, and may find its
// catch there. The compiler does not always give the right number of words if the
// called function never returns, as described in
// https://github.com/erlang/otp/issues/7152: native code does not remove anything
// from the stack then.
static JIT_INLINE_IN_SHIM uintptr_t jit_call_import(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, JIT_SLOT_FIELD_PARAM_ const uint8_t *tail_site)
{
    Module *mod = JIT_CURRENT_MODULE;
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
    const void *slot_field = jit_import_slot_field(ctx, mod, tail_site);
#endif
    int index = jit_import_slot_index(mod, slot_field);
    struct ImportSlot *slot = &mod->import_slots[index];
    int arity = slot->arity;
#ifdef AVM_IMPORT_SLOT_UPDATE_DELAY
    if (slot->module != mod) {
        jit_half_updated_slots++;
    }
#endif
    uintptr_t result;
    if (tail_site == NULL) {
#ifdef JIT_NATIVE_CP
        cp_t return_address = ctx->cp;
        assert(module_contains_native_cp(mod, return_address));
        jit_site_t resume_site = (jit_site_t) return_address;
#else
        jit_site_t resume_site = cp_to_offset(ctx->cp);
#endif
        result = jit_call_ext_direct(ctx, jit_state JIT_MODULE_ARG, resume_site, arity, index, CALL_EXT_NO_DEALLOC_MFA);
        if (LIKELY(result == (uintptr_t) JIT_NATIVE_STAY)) {
            // A NIF or a BIF: the slot remains the same
#ifdef JIT_NATIVE_CP
            // jit_call_ext_direct has encoded it if the function was not
            // resolved, as if it were one to branch to
            ctx->cp = return_address;
            return jit_return_after_import(jit_state, return_address);
#else
            return JIT_DIRECT_TAGGED(jit_state, (uintptr_t) mod->native_code + resume_site);
#endif
        }
    } else {
        int frame_size;
        jit_site_t site = jit_import_tail_site(mod, tail_site, &frame_size);
        ctx->e -= frame_size;
        // The code has read the return address from the frame
        assert(frame_size == 0 || load_cp(ctx->e + frame_size - CP_SIZE_IN_TERMS) == ctx->cp);
        jit_state->continuation = 0;
        result = jit_call_ext_last_direct(ctx, jit_state JIT_MODULE_ARG, site, arity, index,
            frame_size > 0 ? frame_size - CP_SIZE_IN_TERMS : CALL_EXT_NO_DEALLOC);
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
        if (jit_import_returns(ctx, result)) {
            return (uintptr_t) JIT_NATIVE_STAY;
        }
#endif
    }
    jit_update_import_slot(mod, slot, index);
    return result;
}

_Static_assert(offsetof(Context, heap.root) == 0x8, "ctx->heap.root is 0x8 in jit/src/jit_{aarch64,x86_64}.erl");
_Static_assert(offsetof(HeapFragment, next) == 0x0, "the next heap fragment is the first field in jit/src/jit_{aarch64,x86_64}.erl");
_Static_assert(offsetof(Context, nif_call_arity) == 0x12C, "ctx->nif_call_arity is 0x12C in jit/src/jit_{aarch64,x86_64}.erl");

// In place of what a NIF returned. A list without an address is not a term.
#define JIT_NIF_NOT_CALLED ((term) TERM_PRIMARY_LIST)
_Static_assert(JIT_NIF_NOT_CALLED == 1, "NIF_NOT_CALLED is 1 in libs/jit/src/primitives.hrl");

// The code of import_stubs/1 of the backend calls the NIFs that are called through
// a slot, and returns to the caller, if all there is to do is to store the result
// in x0. Otherwise this function is called: the NIF raised an error, waits for a
// signal, or left heap fragments. ctx->cp and the stack are as they were for the
// NIF: the stack frame that is removed by a tail call is there.
//
// The parameters and the result are those of jit_call_import, and nif_result is
// what the NIF returned.
static NOINLINE uintptr_t jit_finish_import_nif(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, JIT_SLOT_FIELD_PARAM_ const uint8_t *tail_site, term nif_result)
{
    Module *mod = JIT_CURRENT_MODULE;
    assert(term_is_invalid_term(nif_result) || ctx->heap.root->next != NULL);

    jit_state->continuation = 0;
    if (tail_site == NULL) {
        cp_t return_address = ctx->cp;
        assert(module_contains_native_cp(mod, return_address));
#if JIT_ARCH_TARGET == JIT_ARCH_X86_64
        const void *slot_field = jit_import_slot_field(ctx, mod, tail_site);
#endif
        int index = jit_import_slot_index(mod, slot_field);
        uintptr_t result = jit_direct_nif_result(ctx, jit_state JIT_MODULE_ARG, nif_result, (jit_site_t) return_address, mod->import_slots[index].arity, index);
        return result == (uintptr_t) JIT_NATIVE_STAY ? jit_return_after_import(jit_state, return_address) : result;
    }
    int frame_size;
    jit_site_t site = jit_import_tail_site(mod, tail_site, &frame_size);
    assert(frame_size == 0 || load_cp(ctx->e + frame_size - CP_SIZE_IN_TERMS) == ctx->cp);
    uintptr_t result = jit_direct_nif_last_result(ctx, jit_state, nif_result, site,
        frame_size > 0 ? frame_size - CP_SIZE_IN_TERMS : CALL_EXT_NO_DEALLOC);
#if JIT_ARCH_TARGET == JIT_ARCH_AARCH64
    if (jit_import_returns(ctx, result)) {
        return (uintptr_t) JIT_NATIVE_STAY;
    }
#endif
    return result;
}
#else
static uintptr_t jit_call_import(Context *ctx, JITState *jit_state, const void *slot_field, const uint8_t *tail_site, term nif_result)
{
    UNUSED(nif_result);
    UNUSED(ctx);
    UNUSED(jit_state);
    UNUSED(slot_field);
    UNUSED(tail_site);
    jit_unused_primitive();
    return 0;
}
#endif

static void jit_ensure_fpregs(JITState *jit_state)
{
    if (UNLIKELY(jit_state->fr == NULL)) {
        jit_state->fr = (avm_float_t *) malloc(sizeof(avm_float_t) * MAX_REG);
        if (UNLIKELY(jit_state->fr == NULL)) {
            fprintf(stderr, "Could not allocate FP registers\n");
            AVM_ABORT();
        }
    }
}

static term jit_term_from_float(Context *ctx, JITState *jit_state, int freg)
{
    TRACE("jit_term_from_float: freg=%d -- float = %f\n", freg, jit_state->fr[freg]);
    return term_from_float(jit_state->fr[freg], &ctx->heap);
}

static void jit_term_conv_to_float(JITState *jit_state, term t, int freg)
{
    TRACE("jit_term_conv_to_float: t=%p freg=%d\n", (void *) t, freg);
    jit_state->fr[freg] = term_conv_to_float(t);
}

static bool jit_fadd(JITState *jit_state, int freg1, int freg2, int freg3)
{
    TRACE("jit_fadd: freg1=%d [%f] freg2=%d [%f] freg3=%d\n", freg1, jit_state->fr[freg1], freg2, jit_state->fr[freg2], freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    jit_state->fr[freg3] = jit_state->fr[freg1] + jit_state->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(jit_state->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fsub(JITState *jit_state, int freg1, int freg2, int freg3)
{
    TRACE("jit_fsub: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    jit_state->fr[freg3] = jit_state->fr[freg1] - jit_state->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(jit_state->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fmul(JITState *jit_state, int freg1, int freg2, int freg3)
{
    TRACE("jit_fmul: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW);
#endif
    jit_state->fr[freg3] = jit_state->fr[freg1] * jit_state->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW)) {
        return false;
    }
#else
    if (!isfinite(jit_state->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static bool jit_fdiv(JITState *jit_state, int freg1, int freg2, int freg3)
{
    TRACE("jit_fdiv: freg1=%d freg2=%d freg3=%d\n", freg1, freg2, freg3);
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
#pragma STDC FENV_ACCESS ON
    feclearexcept(FE_OVERFLOW | FE_DIVBYZERO);
#endif
    jit_state->fr[freg3] = jit_state->fr[freg1] / jit_state->fr[freg2];
#ifdef HAVE_PRAGMA_STDC_FENV_ACCESS
    if (fetestexcept(FE_OVERFLOW | FE_DIVBYZERO)) {
        return false;
    }
#else
    if (!isfinite(jit_state->fr[freg3])) {
        return false;
    }
#endif
    return true;
}

static void jit_fnegate(JITState *jit_state, int freg1, int freg2)
{
    TRACE("jit_fnegate: freg1=%d freg2=%d\n", freg1, freg2);
    jit_state->fr[freg2] = -jit_state->fr[freg1];
}

static bool jit_catch_end(Context *ctx, JITState *jit_state)
{
    TRACE("jit_catch_end\n");
    // C.f. https://www.erlang.org/doc/reference_manual/expressions.html#catch-and-throw
    if (!context_has_pending_exception(ctx)) {
        return true;
    }
    switch (term_to_atom_index(context_exception_class(ctx))) {
        case THROW_ATOM_INDEX:
            ctx->x[0] = ctx->x[1];
            break;

        case ERROR_ATOM_INDEX: {
            ctx->x[2] = stacktrace_build(ctx, &ctx->x[2], 3);
            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) * 2, 2, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return false;
            }
            term reason_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(reason_tuple, 0, ctx->x[1]);
            term_put_tuple_element(reason_tuple, 1, ctx->x[2]);
            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
            term_put_tuple_element(exit_tuple, 1, reason_tuple);
            ctx->x[0] = exit_tuple;

            break;
        }
        case LOWERCASE_EXIT_ATOM_INDEX: {
            // MEMORY_CAN_SHRINK because catch_end is classified as gc in beam_ssa_codegen.erl
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, ctx->x + 1, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                return false;
            }
            term exit_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
            term_put_tuple_element(exit_tuple, 1, ctx->x[1]);
            ctx->x[0] = exit_tuple;

            break;
        }
    }
    context_clear_exception(ctx);
    return true;
}

static void jit_try_case(Context *ctx)
{
    TRACE("jit_try_case\n");
    context_clear_exception(ctx);
}

static bool jit_memory_ensure_free_with_roots(Context *ctx, JITState *jit_state, int sz, int live, int flags)
{
    TRACE("jit_memory_ensure_free_with_roots: sz=%d live=%d flags=%d\n", sz, live, flags);
    if (flags & JIT_MEMORY_TRIM_LIVE_REGS) {
        flags &= ~JIT_MEMORY_TRIM_LIVE_REGS;
        TRIM_LIVE_REGS(live);
    }
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, sz, live, ctx->x, flags) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return false;
    }
    return true;
}

static term jit_term_alloc_bin_match_state(Context *ctx, term src, int slots)
{
    TRACE("jit_term_alloc_bin_match_state: src=%p slots=%d\n", (void *) src, slots);
    return term_alloc_bin_match_state(src, slots, &ctx->heap);
}

static term make_bigint_from_digits(
    Context *ctx, JITState *jit_state, intn_digit_t *bigint, intn_integer_sign_t sign, int count)
{
    count = (int) intn_count_digits(bigint, count);
    if (intn_fits_int64(bigint, count, sign)) {
        term t = maybe_alloc_boxed_integer_fragment(ctx, intn_to_int64(bigint, count, sign));
        if (UNLIKELY(term_is_invalid_term(t))) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return FALSE_ATOM;
        }
        return t;
    }

    size_t intn_data_size;
    size_t rounded_res_len;
    term_bigint_size_requirements(count, &intn_data_size, &rounded_res_len);

    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, BOXED_BIGINT_HEAP_SIZE(intn_data_size)) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return FALSE_ATOM;
    }

    term bigint_term
        = term_create_uninitialized_bigint(intn_data_size, (term_integer_sign_t) sign, &heap);
    term_initialize_bigint(bigint_term, bigint, count, rounded_res_len);

    jit_attach_fragment(ctx, &heap);

    return bigint_term;
}

static term extract_bigint(Context *ctx, JITState *jit_state, const uint8_t *bytes,
    size_t bytes_size, intn_from_integer_options_t opts)
{
    intn_integer_sign_t sign;
    intn_digit_t bigint[INTN_MAX_RES_LEN];
    int count = intn_from_integer_bytes(bytes, bytes_size, opts, bigint, &sign);
    // count will be always >= 0, caller ensures that bits <= INTN_MAX_UNSIGNED_BITS_SIZE

    return make_bigint_from_digits(ctx, jit_state, bigint, sign, count);
}

static term jit_bitstring_extract_integer(
    Context *ctx, JITState *jit_state, term *bin_ptr, size_t offset, size_t n, int bs_flags)
{
    TRACE("jit_bitstring_extract_integer: bin_ptr=%p offset=%d n=%d bs_flags=%d\n",
        (void *) bin_ptr, (int) offset, (int) n, bs_flags);
    if (n <= 64) {
        union maybe_unsigned_int64 value;
        bool status = bitstring_extract_integer(
            (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED), offset, n, bs_flags, &value);
        if (UNLIKELY(!status)) {
            return FALSE_ATOM;
        }

        term t;
        if ((bs_flags & SignedInteger) || (value.u <= INT64_MAX)) {
            t = maybe_alloc_boxed_integer_fragment(ctx, value.s);
        } else {
            intn_digit_t int_buf[INTN_UINT64_LEN];
            intn_from_uint64(value.u, int_buf);
            t = make_bigint_from_digits(
                ctx, jit_state, int_buf, IntNPositiveInteger, INTN_UINT64_LEN);
        }

        if (UNLIKELY(term_is_invalid_term(t))) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        }

        return t;
    } else {
        term bs_bin = (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED);
        size_t capacity_bits = term_bit_size(bs_bin);
        if (offset > capacity_bits || capacity_bits - offset < (size_t) n) {
            return FALSE_ATOM;
        }
        if (n <= INTN_MAX_UNSIGNED_BITS_SIZE) {
            uint8_t int_bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
            size_t int_bytes_size;
            bool status = bitstring_extract_bigint_bytes(bs_bin, offset, n, bs_flags, int_bytes, &int_bytes_size);
            assert(status);
            UNUSED(status);
            return extract_bigint(ctx, jit_state, int_bytes, int_bytes_size,
                bitstring_flags_to_intn_opts(bs_flags));
        }
        set_error(ctx, jit_state, 0, UNSUPPORTED_ATOM);
        return term_invalid_term();
    }
}

static term jit_bitstring_extract_float(Context *ctx, JITState *jit_state, term *match_state_ptr, size_t n, int bs_flags, int live)
{
    TRACE("jit_bitstring_extract_float: match_state_ptr=%p n=%d bs_flags=%d live=%d\n", (void *) match_state_ptr, (int) n, bs_flags, live);
    avm_int_t offset = (avm_int_t) match_state_ptr[2];
    avm_float_t value;
    bool status;
    switch (n) {
        case 16:
            status = bitstring_extract_f16(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        case 32:
            status = bitstring_extract_f32(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        case 64:
            status = bitstring_extract_f64(match_state_ptr[1], offset, n, bs_flags, &value);
            break;
        default:
            status = false;
    }
    if (UNLIKELY(!status)) {
        return FALSE_ATOM;
    }
    match_state_ptr[2] = (term) (offset + n);
    TRIM_LIVE_REGS(live);
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, FLOAT_SIZE, live, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return term_invalid_term();
    }
    return term_from_float(value, &ctx->heap);
}

static size_t jit_term_sub_binary_heap_size(term *bin_ptr, size_t size)
{
    term binary = (term) (((uintptr_t) bin_ptr) | TERM_PRIMARY_BOXED);
    TRACE("jit_term_sub_binary_heap_size: binary=%p size=%d\n", (void *) binary, (int) size);
    return term_sub_binary_heap_size(binary, size);
}

static term jit_term_maybe_create_sub_binary(Context *ctx, term binary, size_t offset, size_t len)
{
    TRACE("jit_term_maybe_create_sub_binary: binary=%p offset=%d len=%d\n", (void *) binary, (int) offset, (int) len);
    return term_maybe_create_sub_binary(binary, offset, len, &ctx->heap, ctx->global);
}

static size_t jit_bitstring_get_tail_heap_size(term *bs_bin_ptr, size_t bs_offset)
{
    term bs_bin = (term) (((uintptr_t) bs_bin_ptr) | TERM_PRIMARY_BOXED);
    return bitstring_get_tail_heap_size(bs_bin, bs_offset);
}

static term jit_bs_private_append(Context *ctx, term src, size_t total_bits)
{
    TRACE("jit_bs_private_append: src=%p, total_bits=%zu\n", (void *) src, total_bits);
    return bitstring_private_append(ctx, src, total_bits);
}

static term jit_bs_create_bin_wrap(Context *ctx, term byte_binary, size_t total_bits)
{
    if (total_bits % 8 == 0) {
        return byte_binary;
    }
    return term_alloc_sub_binary_bits(byte_binary, 0, total_bits / 8, (uint8_t) (total_bits % 8), &ctx->heap);
}

static term jit_bitstring_create_tail(Context *ctx, term bs_bin, size_t bs_offset)
{
    return bitstring_get_tail(bs_bin, bs_offset, &ctx->heap, ctx->global);
}

static size_t jit_bitstring_slice_heap_size(term *bs_bin_ptr, size_t offset, size_t len_bits)
{
    term bs_bin = (term) (((uintptr_t) bs_bin_ptr) | TERM_PRIMARY_BOXED);
    return bitstring_slice_heap_size(bs_bin, offset, len_bits);
}

// Heap is assumed already reserved (see jit_bitstring_slice_heap_size); does not GC.
static term jit_bitstring_slice(Context *ctx, term bs_bin, size_t offset, size_t len_bits)
{
    return bitstring_slice(bs_bin, offset, len_bits, &ctx->heap, ctx->global);
}

static bool jit_bitstring_is_multiple_of(size_t bits, size_t unit)
{
    return unit != 0 && bits % unit == 0;
}

static int jit_term_find_map_pos(Context *ctx, term map, term key)
{
    // Callers (OP_GET_MAP_ELEMENTS miss disambiguation, OP_HAS_MAP_FIELDS,
    // OP_PUT_MAP_ASSOC entry counting) only test the result against
    // TERM_MAP_NOT_FOUND / TERM_MAP_MEMORY_ALLOC_FAIL / found; the single-key
    // exact update is the only one that uses the position, and only that of a
    // flat map. For a hash-backed map a direct walk (term_map_hash_get)
    // answers presence with one hash, avoiding term_find_map_pos ->
    // termmap_champ_rank, which walks the whole trie to build the walk-order
    // position we would discard. The trie does not surface the compare-OOM, so
    // an absence there is simply not-found (matching is_map_key). 0 is returned
    // for "found" as an arbitrary non-negative, non-sentinel position.
    if (term_is_map_hash(map)) {
        return term_is_invalid_term(term_map_hash_get(map, key, ctx->global))
            ? TERM_MAP_NOT_FOUND
            : 0;
    }
    return term_find_map_pos(map, key, ctx->global);
}

static int jit_bitstring_utf8_size(avm_int_t c)
{
    size_t utf8_size;
    if (UNLIKELY(!bitstring_utf8_size(c, &utf8_size))) {
        return 0;
    }
    return utf8_size;
}

static int jit_bitstring_utf16_size(avm_int_t c)
{
    size_t utf16_size;
    if (UNLIKELY(!bitstring_utf16_size(c, &utf16_size))) {
        return 0;
    }
    return utf16_size;
}

static term jit_term_create_empty_binary(Context *ctx, size_t len)
{
    TRACE("jit_term_create_empty_binary: len=%d\n", (int) len);
    return term_create_empty_binary(len, &ctx->heap, ctx->global);
}

static term jit_term_reuse_binary(Context *ctx, term src, size_t len)
{
    TRACE("jit_term_reuse_binary: src=0x%lx, len=%d\n", src, (int) len);
    return term_reuse_binary(src, len, &ctx->heap, ctx->global);
}

static int jit_decode_flags_list(Context *ctx, JITState *jit_state, term flags)
{
    int flags_value = 0;
    while (term_is_nonempty_list(flags)) {
        switch (term_get_list_head(flags)) {
            case NATIVE_ATOM:
                flags_value |= NativeEndianInteger;
                break;
            case LITTLE_ATOM:
                flags_value |= LittleEndianInteger;
                break;
            case SIGNED_ATOM:
                flags_value |= SignedInteger;
                break;
            default:
                set_error(ctx, jit_state, 0, BADARG_ATOM);
                return -1;
        }
        flags = term_get_list_tail(flags);
    }
    if (UNLIKELY(!term_is_nil(flags))) {
        set_error(ctx, jit_state, 0, BADARG_ATOM);
        return -1;
    }
    return flags_value;
}

static int jit_bitstring_insert_utf8(term bin, size_t offset, avm_int_t c)
{
    size_t byte_size;
    bool result = bitstring_insert_utf8(bin, offset, c, &byte_size);
    if (UNLIKELY(!result)) {
        return 0;
    }
    return byte_size;
}

static int jit_bitstring_insert_utf16(term bin, size_t offset, avm_int_t c, enum BitstringFlags flags)
{
    size_t byte_size;
    bool result = bitstring_insert_utf16(bin, offset, c, flags, &byte_size);
    if (UNLIKELY(!result)) {
        return 0;
    }
    return byte_size;
}

static bool jit_bitstring_insert_integer(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags)
{
    if (term_is_int(value) || term_boxed_size(value) <= BOXED_TERMS_REQUIRED_FOR_INT64) {
        avm_uint64_t int_value = term_maybe_unbox_int64(value);
        return bitstring_insert_integer(bin, offset, int_value, n, flags);
    }

    const intn_digit_t *big_src_value = NULL;
    size_t big_len = 0;
    intn_integer_sign_t big_sign;

    term_to_bigint(value, &big_src_value, &big_len, &big_sign);

    return bitstring_insert_bigint(bin, offset, big_src_value, big_len, big_sign, n, flags);
}

static bool jit_bitstring_insert_float(term bin, size_t offset, term value, size_t n, enum BitstringFlags flags)
{
    avm_float_t float_value = term_conv_to_float(value);
    if (UNLIKELY(!isfinite(float_value))) {
        return false;
    }
    // n is the full field width (Size * Unit) and must be 16, 32 or 64.
    if (n == 16) {
        return bitstring_insert_f16(bin, offset, float_value, flags);
    } else if (n == 32) {
        return bitstring_insert_f32(bin, offset, float_value, flags);
    } else if (n == 64) {
        return bitstring_insert_f64(bin, offset, float_value, flags);
    } else {
        return false;
    }
}

static void jit_bitstring_copy_module_str(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term bin, size_t offset, int str_id, size_t len)
{
    UNUSED(jit_state);
    TRACE("jit_bitstring_copy_module_str: bin=%p offset=%d str_id=%d len=%d\n", (void *) bin, (int) offset, str_id, (int) len);
    UNUSED(ctx);
    uint8_t *dst = (uint8_t *) term_binary_data(bin);
    size_t remaining = 0;
    const uint8_t *str = module_get_str(JIT_CURRENT_MODULE, str_id, &remaining);
    bitstring_copy_bits(dst, offset, str, len);
}

static size_t jit_bitstring_copy_binary(term t, size_t offset, term src, term size)
{
    TRACE("jit_bitstring_copy_binary: t=%p offset=%d src=%p size=%p\n", (void *) t, (int) offset, (void *) src, (void *) size);
    uint8_t *dst = (uint8_t *) term_binary_data(t);
    const uint8_t *bin = (const uint8_t *) term_binary_data(src);
    size_t copy_bits = term_bit_size(src);
    if (size != ALL_ATOM) {
        copy_bits = (size_t) term_to_int(size);
    }
    bitstring_copy_bits(dst, offset, bin, copy_bits);
    return copy_bits;
}

static Context *jit_apply(Context *ctx, JITState *jit_state, jit_site_t site, term module, term function, unsigned int arity)
{
    TRACE("jit_apply: module=%p function=%p arity=%u\n", (void *) module, (void *) function, arity);
    atom_index_t module_name = term_to_atom_index(module);
    atom_index_t function_name = term_to_atom_index(function);

    const struct ExportedFunction *native;
    Module *target_module;
    int target_label;
    switch (apply_resolve_cached(ctx, jit_state->caches, module_name, function_name, arity, &native, &target_module, &target_label)) {
        case ApplyResolvedNative: {
            term native_return = native_call_invoke(ctx, native, arity);
            PROCESS_MAYBE_TRAP_RETURN_VALUE_LAST(native_return, site);
            ctx->x[0] = native_return;
            if (ctx->heap.root->next) {
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, 0, 1, ctx->x, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    return jit_raise_error(ctx, jit_state, jit_site_module_only(site), OUT_OF_MEMORY_ATOM);
                }
            }
            return jit_return(ctx, jit_state);
        }
        case ApplyResolvedModule: {
            if (target_module->native_code) {
                jit_state_set_module(jit_state, target_module);
                jit_state->continuation = JIT_CONTINUATION_FOR_LABEL(target_module, target_label);
                return ctx;
            }
            jit_encode_cp(ctx);
#ifndef AVM_NO_EMU
            return jit_enter_emulated_module(ctx, jit_state, target_module, target_label);
#else
            // JIT case
            if (UNLIKELY(jit_trap_and_load(ctx, target_module, target_label) != TRAP_AND_LOAD_OK)) {
                set_error(ctx, jit_state, 0, UNDEF_ATOM);
                return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
            }
            // See the code-server trap in jit_call_ext0: a same-context return
            // from scheduler_wait must not resume at the stale continuation.
            jit_state->remaining_reductions = 0; // force schedule_in
            return scheduler_wait(ctx);
#endif
        }
        default: {
            set_error(ctx, jit_state, 0, UNDEF_ATOM);
            return jit_handle_error(ctx, jit_state, jit_site_module_only(site));
        }
    }
}

static void *jit_malloc(Context *ctx, JITState *jit_state, size_t sz)
{
    TRACE("jit_malloc: sz=%d\n", (int) sz);
    void *ptr = malloc(sz);
    if (IS_NULL_PTR(ptr)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
    }
    return ptr;
}

// Bottom-up merge sort of the (key, value) pairs of a multi-key map update,
// in exact term order. Was a selection sort: O(n^2) term_compare calls.
// Identical encodings and two small integers are resolved without the call.
static bool sort_kv_pairs(term *kv, int size, GlobalContext *global)
{
    if (size < 2) {
        return true;
    }
    term *tmp = malloc(sizeof(term) * 2 * (size_t) size);
    if (IS_NULL_PTR(tmp)) {
        return false;
    }
    term *src = kv;
    term *dst = tmp;
    size_t n = (size_t) size;
    bool ok = true;
    for (size_t width = 1; width < n && ok; width *= 2) {
        for (size_t lo = 0; lo < n; lo += 2 * width) {
            size_t mid = (lo + width < n) ? lo + width : n;
            size_t hi = (lo + 2 * width < n) ? lo + 2 * width : n;
            size_t i = lo, j = mid, k = lo;
            while (i < mid && j < hi) {
                term x = src[i * 2];
                term y = src[j * 2];
                bool take_y;
                if (LIKELY(term_is_integer(x) && term_is_integer(y))) {
                    take_y = ((avm_int_t) x > (avm_int_t) y);
                } else {
                    TermCompareResult c = term_compare(x, y, TermCompareExact, global);
                    if (UNLIKELY(c == TermCompareMemoryAllocFail)) {
                        ok = false;
                        break;
                    }
                    take_y = (c == TermGreaterThan);
                }
                size_t from = take_y ? j++ : i++;
                dst[k * 2] = src[from * 2];
                dst[(k * 2) + 1] = src[(from * 2) + 1];
                k++;
            }
            while (i < mid) {
                dst[k * 2] = src[i * 2];
                dst[(k * 2) + 1] = src[(i * 2) + 1];
                k++;
                i++;
            }
            while (j < hi) {
                dst[k * 2] = src[j * 2];
                dst[(k * 2) + 1] = src[(j * 2) + 1];
                k++;
                j++;
            }
            if (!ok) {
                break;
            }
        }
        term *swap = src;
        src = dst;
        dst = swap;
    }
    if (ok && src != kv) {
        memcpy(kv, src, 2 * n * sizeof(term));
    }
    free(tmp);
    return ok;
}

// Number of free heap words jit_put_map_assoc may need. The codegen reserves
// this (via PRIM_PUT_MAP_HEAP_NEED) before the call, since a hash-backed result
// has a very different footprint than a flat one. Kept in lock-step with the
// allocation done by jit_put_map_assoc / jit_map_build_hash below.
size_t jit_put_map_heap_need(Context *ctx, term src, size_t new_entries, size_t num_elements)
{
    UNUSED(ctx);
    size_t src_size = term_get_map_size(src);
    size_t new_size = src_size + new_entries;
    if (new_size <= TERM_MAP_HASH_THRESHOLD && !term_is_map_hash(src)
        && (new_entries == 0 || new_size <= TERM_MAP_FLAT_GROW_MAX)) {
        // Flat result: a new values array (shared keys) for a pure update, or a
        // whole new flat map when the key set grows (up to the growth cutoff).
        if (new_entries == 0) {
            return TERM_MAP_SHARED_SIZE(src_size);
        }
        return TERM_MAP_SIZE(new_size);
    }
    // Hash result: convert a flat src in one O(src_size) build (skipped when
    // src is already hash-backed), then path-copy each inserted/updated key.
    // A freshly converted trie has no root to ask about collision nodes, so its
    // puts take the bound that allows for one.
    if (term_is_map_hash(src)) {
        return num_elements * termmap_champ_put_heap_size(term_get_map_hash_root(src), new_size)
            + (TERM_MAP_HASH_BOXED_ARITY + 1);
    }
    return termmap_champ_from_array_heap_size(src_size)
        + num_elements * termmap_champ_put_heap_size_max(new_size)
        + (TERM_MAP_HASH_BOXED_ARITY + 1);
}

// Worst-case free heap words for a single-key maps:put, assuming the key is
// new (a found-key update needs less). Unlike jit_put_map_heap_need this needs
// no new_entries pre-count, so the codegen can skip the sizing lookup — with
// two navigations (find_map_pos then the put) collapsed into one, at the cost
// of a bounded over-reservation.
size_t jit_put_map_one_heap_need(Context *ctx, term src)
{
    UNUSED(ctx);
    size_t src_size = term_get_map_size(src);
    size_t new_size = src_size + 1;
    if (new_size <= TERM_MAP_FLAT_GROW_MAX && !term_is_map_hash(src)) {
        return TERM_MAP_SIZE(new_size);
    }
    // Past the growth cutoff the outcome is either a flat-shared update
    // (found key) or a conversion to the hash form (new key); the hash sizing
    // dominates the shared-values copy, so it covers both.
    if (term_is_map_hash(src)) {
        return termmap_champ_put_heap_size(term_get_map_hash_root(src), new_size)
            + (TERM_MAP_HASH_BOXED_ARITY + 1);
    }
    return termmap_champ_from_array_heap_size(src_size)
        + termmap_champ_put_heap_size_max(new_size) + (TERM_MAP_HASH_BOXED_ARITY + 1);
}

// Build/extend the persistent trie backing a large map and wrap it. The caller
// has reserved jit_put_map_heap_need(...) words.
static term jit_map_build_hash(Context *ctx, term src, size_t src_size, size_t num_elements, term *kv)
{
    Heap *heap = &ctx->heap;
    GlobalContext *global = ctx->global;
    term root;
    if (term_is_map_hash(src)) {
        root = term_get_map_hash_root(src);
    } else {
        const term *src_keys = term_to_const_term_ptr(term_get_map_keys(src)) + 1;
        const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
        root = termmap_champ_from_array(heap, src_keys, src_vals, src_size, global);
    }
    // Counting the inserts as they happen is what keeps the wrapper's size
    // correct without a walk: the trie stores no subtree counts.
    size_t size = src_size;
    for (size_t i = 0; i < num_elements; i++) {
        bool added = false;
        root = termmap_champ_put(heap, root, kv[2 * i], kv[(2 * i) + 1], global, &added);
        size += added ? 1 : 0;
    }
    return term_alloc_map_hash(heap, root, size);
}

// Read a map value by the position returned by term_find_map_pos. Dispatches
// flat vs hash (a hash-backed position is a walk-order index, not an array offset), so
// the get_map_elements opcode cannot read the value with a raw array offset.
static term jit_map_get_value(Context *ctx, term map, int pos)
{
    UNUSED(ctx);
    return term_get_map_value(map, (avm_uint_t) pos);
}

// The value of a key, TERM_MAP_LOOKUP_NOT_FOUND or TERM_MAP_LOOKUP_OUT_OF_MEMORY.
// Native code compares the result with both, and raises in the last case.
static term jit_term_get_map_assoc(Context *ctx, term map, term key)
{
    return term_map_lookup(map, key, ctx->global);
}

static term jit_put_map_assoc(Context *ctx, JITState *jit_state, term src, size_t new_entries, size_t num_elements, term *kv)
{
    TRACE("jit_put_map_assoc: src=%p new_entries=%d num_elements=%d\n", (void *) src, (int) new_entries, (int) num_elements);
    size_t src_size = term_get_map_size(src);
    size_t new_map_size = src_size + new_entries;
    bool is_shared = new_entries == 0;

    // Large maps are backed by a persistent CHAMP trie (one hash and one key
    // comparison per put) rather than a flat sorted array (O(n) put); see
    // termmap_champ.h. Growing
    // inserts convert earlier (TERM_MAP_FLAT_GROW_MAX) than pure updates.
    if (term_is_map_hash(src) || new_map_size > TERM_MAP_HASH_THRESHOLD
        || (new_entries > 0 && new_map_size > TERM_MAP_FLAT_GROW_MAX)) {
        return jit_map_build_hash(ctx, src, src_size, num_elements, kv);
    }

    // Fast path for a single key (the common Map#{K => V}). Map keys are sorted
    // (term_compare(TermCompareExact) order), so binary-search the position and
    // block-copy, avoiding the O(n) per-element comparisons of the merge below.
    if (num_elements == 1) {
        term new_key = kv[0];
        term new_value = kv[1];
        size_t at = 0;
        int found = term_find_flat_map_pos_or_insert_pos(src, new_key, &at, ctx->global);
        if (UNLIKELY(found == TERM_MAP_MEMORY_ALLOC_FAIL)) {
            set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
            return term_invalid_term();
        }
        if (is_shared) {
            // Update of an existing key: share the keys tuple and bulk-copy the
            // values array (matching BEAM's erts_maps_put found_key path), then
            // overwrite the one value at `found`. The values are contiguous, so
            // a single memcpy replaces the O(n) per-element stores (which also
            // needlessly re-wrote the shared keys tuple).
            term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
            term *dst_vals = term_to_term_ptr(map) + term_get_map_value_offset();
            const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
            memcpy(dst_vals, src_vals, src_size * sizeof(term));
            if (LIKELY(found >= 0)) {
                dst_vals[found] = new_value;
            }
            return map;
        }
        // Insert of a new key at the binary-search insertion point. Keys
        // and values are each contiguous, so the unchanged head/tail ranges are
        // bulk-copied and only the inserted slot is written individually.
        term map = term_alloc_map(src_size + 1, &ctx->heap);
        term *dst_keys = term_to_term_ptr(term_get_map_keys(map));
        const term *src_keys = term_to_const_term_ptr(term_get_map_keys(src));
        term *dst_vals = term_to_term_ptr(map) + term_get_map_value_offset();
        const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
        // tuple elements start at offset 1 (after the arity header)
        memcpy(&dst_keys[1], &src_keys[1], at * sizeof(term));
        memcpy(dst_vals, src_vals, at * sizeof(term));
        dst_keys[1 + at] = new_key;
        dst_vals[at] = new_value;
        memcpy(&dst_keys[1 + at + 1], &src_keys[1 + at], (src_size - at) * sizeof(term));
        memcpy(&dst_vals[at + 1], &src_vals[at], (src_size - at) * sizeof(term));
        return map;
    }
    //
    //
    //
    if (UNLIKELY(!sort_kv_pairs(kv, num_elements, ctx->global))) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return term_invalid_term();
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
            term new_key = kv[2 * kv_pos];
            term new_value = kv[(2 * kv_pos) + 1];
            term_set_map_assoc(map, j, new_key, new_value);
            kv_pos++;
        } else if (kv_pos >= num_elements) {
            term src_key = term_get_map_key(src, src_pos);
            term src_value = term_get_map_value(src, src_pos);
            term_set_map_assoc(map, j, src_key, src_value);
            src_pos++;
        } else {
            term src_key = term_get_map_key(src, src_pos);
            term new_key = kv[2 * kv_pos];
            if (LIKELY(term_is_integer(src_key) && term_is_integer(new_key) && src_key != new_key)) {
                if ((avm_int_t) src_key < (avm_int_t) new_key) {
                    term src_value = term_get_map_value(src, src_pos);
                    term_set_map_assoc(map, j, src_key, src_value);
                    src_pos++;
                } else {
                    term new_value = kv[(2 * kv_pos) + 1];
                    term_set_map_assoc(map, j, new_key, new_value);
                    kv_pos++;
                }
                continue;
            }
            // TODO: not sure if exact is the right choice here
            switch (term_compare(src_key, new_key, TermCompareExact, ctx->global)) {
                case TermLessThan: {
                    term src_value = term_get_map_value(src, src_pos);
                    term_set_map_assoc(map, j, src_key, src_value);
                    src_pos++;
                    break;
                }

                case TermGreaterThan: {
                    term new_value = kv[(2 * kv_pos) + 1];
                    term_set_map_assoc(map, j, new_key, new_value);
                    kv_pos++;
                    break;
                }

                case TermEquals: {
                    term new_value = kv[(2 * kv_pos) + 1];
                    term_set_map_assoc(map, j, src_key, new_value);
                    src_pos++;
                    kv_pos++;
                    break;
                }

                case TermCompareMemoryAllocFail: {
                    set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
                    return term_invalid_term();
                }
            }
        }
    }
    return map;
}

// Heap words for a single-key exact (`:=`) map update: the key is known to
// exist, so a flat map shares its keys tuple and only needs a fresh values
// array. Tree-backed maps path-copy as usual.
size_t jit_put_map_exact_one_heap_need(Context *ctx, term src)
{
    UNUSED(ctx);
    size_t src_size = term_get_map_size(src);
    if (!term_is_map_hash(src)) {
        return TERM_MAP_SHARED_SIZE(src_size);
    }
    return termmap_champ_put_heap_size(term_get_map_hash_root(src), src_size)
        + (TERM_MAP_HASH_BOXED_ARITY + 1);
}

// Single-key exact (`:=`) map update at an already-known position. The
// OP_PUT_MAP_EXACT codegen must locate the key anyway to raise on a missing
// one, so it hands that position here instead of letting the update search
// the map a second time. `pos` is only meaningful for a flat map (for a
// trie, term_find_map_pos reports presence, not a usable rank), so hash maps
// take the ordinary keyed path. The caller reserved
// jit_put_map_exact_one_heap_need(...) words.
static term jit_put_map_exact_one(Context *ctx, JITState *jit_state, term src, int pos, term key, term value)
{
    UNUSED(jit_state);
    TRACE("jit_put_map_exact_one: src=%p pos=%d\n", (void *) src, pos);
    if (UNLIKELY(term_is_map_hash(src))) {
        term kv[2] = { key, value };
        return jit_map_build_hash(ctx, src, term_get_map_size(src), 1, kv);
    }
    size_t src_size = term_get_map_size(src);
    // Share the keys tuple (the key set is unchanged) and bulk-copy the
    // values, overwriting the one at pos.
    term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
    term *dst_vals = term_to_term_ptr(map) + term_get_map_value_offset();
    const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
    memcpy(dst_vals, src_vals, src_size * sizeof(term));
    dst_vals[pos] = value;
    return map;
}

// Single-key maps:put with no pre-counted new_entries: the caller reserved
// jit_put_map_one_heap_need(...) words (the worst case), and update-vs-insert
// is decided here from the one binary search / trie walk — the sizing
// find_map_pos pass and the per-call kv scratch array both disappear.
static term jit_put_map_assoc_one(Context *ctx, JITState *jit_state, term src, term key, term value)
{
    TRACE("jit_put_map_assoc_one: src=%p\n", (void *) src);
    size_t src_size = term_get_map_size(src);

    if (term_is_map_hash(src)) {
        term kv[2] = { key, value };
        return jit_map_build_hash(ctx, src, src_size, 1, kv);
    }

    // Flat map: binary-search the position, then block-copy (same layout
    // tricks as the num_elements == 1 path of jit_put_map_assoc).
    size_t at = 0;
    int found = term_find_flat_map_pos_or_insert_pos(src, key, &at, ctx->global);
    if (UNLIKELY(found == TERM_MAP_MEMORY_ALLOC_FAIL)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return term_invalid_term();
    }
    if (found >= 0) {
        // Update: share the keys tuple, bulk-copy values, overwrite one.
        term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
        term *dst_vals = term_to_term_ptr(map) + term_get_map_value_offset();
        const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
        memcpy(dst_vals, src_vals, src_size * sizeof(term));
        dst_vals[found] = value;
        return map;
    }
    // New key: a growing insert past the cutoff converts to the hash form
    // instead of paying the O(n) flat copy (updates above stayed flat).
    if (src_size + 1 > TERM_MAP_FLAT_GROW_MAX) {
        term kv[2] = { key, value };
        return jit_map_build_hash(ctx, src, src_size, 1, kv);
    }
    // Insert at the binary-search insertion point.
    term map = term_alloc_map(src_size + 1, &ctx->heap);
    term *dst_keys = term_to_term_ptr(term_get_map_keys(map));
    const term *src_keys = term_to_const_term_ptr(term_get_map_keys(src));
    term *dst_vals = term_to_term_ptr(map) + term_get_map_value_offset();
    const term *src_vals = term_to_const_term_ptr(src) + term_get_map_value_offset();
    // tuple elements start at offset 1 (after the arity header)
    memcpy(&dst_keys[1], &src_keys[1], at * sizeof(term));
    memcpy(dst_vals, src_vals, at * sizeof(term));
    dst_keys[1 + at] = key;
    dst_vals[at] = value;
    memcpy(&dst_keys[1 + at + 1], &src_keys[1 + at], (src_size - at) * sizeof(term));
    memcpy(&dst_vals[at + 1], &src_vals[at], (src_size - at) * sizeof(term));
    return map;
}

// Whether a single-key map update can go straight to the update: there is room
// for it, there are no fragments to merge, and no extended registers to trim.
//
// This keeps memory_ensure_free's shrinking policy: it returns false when the
// growth strategy was not asked whether to shrink the heap since the last
// collection, or when fragments were attached since then (see jit_test_heap).
static inline bool jit_put_map_one_has_room(Context *ctx, size_t heap_need)
{
    return ctx->heap_slack_limit == HEAP_SLACK_LIMIT_CHECKED && context_avail_free_memory(ctx) >= heap_need
        && list_is_empty(&ctx->extended_x_regs);
}

// The slow side of the above: trim the extended registers and make room, which
// may run a garbage collection.
//
// operands are the source, the key and the value of the update. They are C
// values here, and a collection moves what they refer to, so they have to be
// roots like the live x registers and be read back afterwards. Roots are one
// array and ctx->x has a single spare slot, hence the copy: the live registers
// followed by the operands. Live extended registers are roots of every
// collection by themselves.
static NOINLINE bool jit_put_map_one_make_room(Context *ctx, JITState *jit_state, size_t heap_need, uint32_t live, term operands[3])
{
    TRIM_LIVE_REGS(live);
    term roots[MAX_REG + 3];
    memcpy(roots, ctx->x, live * sizeof(term));
    memcpy(roots + live, operands, 3 * sizeof(term));
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, heap_need, live + 3, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return false;
    }
    memcpy(ctx->x, roots, live * sizeof(term));
    memcpy(operands, roots + live, 3 * sizeof(term));
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    return true;
}

// Map#{Key => Value}, whole: trim, make room, update. Returns the invalid term
// with the error set when out of memory.
static term jit_put_map_assoc_one_gc(Context *ctx, JITState *jit_state, term src, term key, term value, uint32_t live)
{
    TRACE("jit_put_map_assoc_one_gc: src=%p live=%" PRIu32 "\n", (void *) src, live);
    size_t heap_need = jit_put_map_one_heap_need(ctx, src);
    if (LIKELY(jit_put_map_one_has_room(ctx, heap_need))) {
        return jit_put_map_assoc_one(ctx, jit_state, src, key, value);
    }
    term operands[3] = { src, key, value };
    if (UNLIKELY(!jit_put_map_one_make_room(ctx, jit_state, heap_need, live, operands))) {
        return term_invalid_term();
    }
    return jit_put_map_assoc_one(ctx, jit_state, operands[0], operands[1], operands[2]);
}

// Map#{Key := Value}, whole. A missing key is not necessarily an error (the
// instruction has a fail label in a guard), so it is reported to the generated
// code rather than raised here; JIT_PUT_MAP_EXACT_ERROR means out of memory,
// with the error set. The room is made first, so that no collection can run
// between finding the position and using it.
static term jit_put_map_exact_one_gc(Context *ctx, JITState *jit_state, term src, term key, term value, uint32_t live)
{
    TRACE("jit_put_map_exact_one_gc: src=%p live=%" PRIu32 "\n", (void *) src, live);
    size_t heap_need = jit_put_map_exact_one_heap_need(ctx, src);
    if (UNLIKELY(!jit_put_map_one_has_room(ctx, heap_need))) {
        term operands[3] = { src, key, value };
        if (UNLIKELY(!jit_put_map_one_make_room(ctx, jit_state, heap_need, live, operands))) {
            return JIT_PUT_MAP_EXACT_ERROR;
        }
        src = operands[0];
        key = operands[1];
        value = operands[2];
    }
    int pos = jit_term_find_map_pos(ctx, src, key);
    if (UNLIKELY(pos == TERM_MAP_NOT_FOUND)) {
        return JIT_PUT_MAP_EXACT_KEY_NOT_FOUND;
    }
    if (UNLIKELY(pos == TERM_MAP_MEMORY_ALLOC_FAIL)) {
        set_error(ctx, jit_state, 0, OUT_OF_MEMORY_ATOM);
        return JIT_PUT_MAP_EXACT_ERROR;
    }
    return jit_put_map_exact_one(ctx, jit_state, src, pos, key, value);
}

static int jit_module_get_fun_arity(Module *fun_module, uint32_t fun_index)
{
    uint32_t fun_label;
    uint32_t fun_arity_and_freeze;
    uint32_t fun_n_freeze;

    module_get_fun(fun_module, fun_index, &fun_label, &fun_arity_and_freeze, &fun_n_freeze);
    return fun_arity_and_freeze - fun_n_freeze;
}

static bool jit_bitstring_match_module_str(Context *ctx, JITState *jit_state JIT_MODULE_PARAM, term bs_bin, size_t bs_offset, int str_id, size_t bits)
{
    UNUSED(jit_state);
    UNUSED(ctx);
    size_t remaining = 0;
    const uint8_t *str = module_get_str(JIT_CURRENT_MODULE, str_id, &remaining);

    size_t capacity_bits = term_bit_size(bs_bin);
    if (bs_offset > capacity_bits || capacity_bits - bs_offset < MIN(remaining * 8, bits)) {
        return false;
    }

    if (bits % 8 == 0 && bs_offset % 8 == 0) {
        avm_int_t bytes = bits / 8;
        avm_int_t byte_offset = bs_offset / 8;

        if (memcmp(term_binary_data(bs_bin) + byte_offset, str, MIN(remaining, (unsigned int) bytes)) != 0) {
            return false;
        }
        return true;
    }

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
            return false;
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
    return true;
}

static term jit_bitstring_get_utf8(term src)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    uint32_t val = 0;
    size_t out_size = 0;
    bool is_valid = bitstring_match_utf8(src_bin, (size_t) offset_bits, &val, &out_size);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + (out_size * 8));
        return term_from_int(val);
    }
}

static term jit_bitstring_get_utf16(term src, int flags_value)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    int32_t val = 0;
    size_t out_size = 0;
    bool is_valid = bitstring_match_utf16(src_bin, (size_t) offset_bits, &val, &out_size, flags_value);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + (out_size * 8));
        return term_from_int(val);
    }
}

static term jit_bitstring_get_utf32(term src, int flags_value)
{
    term src_bin = term_get_match_state_binary(src);
    avm_int_t offset_bits = term_get_match_state_offset(src);

    int32_t val = 0;
    bool is_valid = bitstring_match_utf32(src_bin, (size_t) offset_bits, &val, flags_value);

    if (!is_valid) {
        return term_invalid_term();
    } else {
        term_set_match_state_offset(src, offset_bits + 32);
        return term_from_int(val);
    }
}

static term term_copy_map(Context *ctx, term src)
{
    size_t src_size = term_get_map_size(src);
    term map = term_alloc_map_maybe_shared(src_size, term_get_map_keys(src), &ctx->heap);
    for (size_t j = 0; j < src_size; ++j) {
        term_set_map_assoc(map, j, term_get_map_key(src, j), term_get_map_value(src, j));
    }
    return map;
}

static term jit_stacktrace_build(Context *ctx)
{
    return stacktrace_build(ctx, ctx->x, 1);
}

static void jit_set_tuple_element(Context *ctx, term tuple, uint32_t position, term value)
{
    TRACE("jit_set_tuple_element: tuple=%p position=%u\n", (void *) tuple, (unsigned) position);
    term_put_tuple_element(tuple, position, value);
    // Generational write barrier: the destructive update may store a
    // young pointer into a promoted (old generation) tuple.
    memory_record_old_cell_write(ctx, term_to_term_ptr(tuple) + position + 1);
}

#if defined(JIT_PINNED_JIT_STATE) != defined(JIT_PINNED_CTX)
#error "The entry shims currently assume ctx and jit_state are pinned together"
#endif

#ifdef JIT_PINNED_JIT_STATE
// Entry shims for the pinned-register convention: generated code passes
// neither ctx nor jit_state, so each table entry reads them from the pinned
// callee-saved registers (seeded by the dispatch loop) and forwards to the
// parameterized implementation. C code must keep calling the
// implementations, never these shims: a C caller's compiled body may
// legally park its own locals in the pinned registers mid-frame
// (callee-saved only guarantees restore-on-return), so only generated-code
// entry points may read them.
// The constraint must be output-only ("=r"), never "+r". "+r" makes the
// variable an input as well, so the compiler has to materialize its current
// value into the pinned register before the asm -- and since the variable has
// no initializer, that means loading its (uninitialized) stack home over the
// live value the dispatch loop seeded. Optimized builds hide this because
// there is nothing to load, but at -O0 the shim really does emit
// `mov -0x18(%rbp), %r14' and hands the callee garbage. With "=r" the value
// only ever flows out of the register.
//
// This is correct only while nothing has written the pinned registers since
// the entry of the shim. A register variable does not reserve its register:
// outside of the asm statements that use it, the compiler can allocate that
// register to anything. Nothing comes before the read in an ordinary build,
// but instrumentation does. With -fprofile-generate -fprofile-update=atomic
// on aarch64, GCC calls __aarch64_ldadd8_relax to count the entry, and keeps
// the address of the counters and the arguments of the shim in callee-saved
// registers across that call, x19 and x21 included. JIT_ENTRY_SHIM keeps
// profile and coverage counters, -finstrument-functions, -pg, the address,
// thread and undefined behaviour sanitizers and sanitizer coverage out of the
// shims. An instrumented implementation is then inlined after the read, or
// called. -fstack-protector-all needs nothing: it only uses scratch registers.
//
// Not covered: clang with --coverage -fprofile-update=atomic where 64-bit
// atomics are library calls, as no macro tells that build from an ordinary
// one, and -fsanitize=hwaddress.
//
// A shim without counters has no profile either, which makes a PGO build with
// GCC worse: the implementations inlined before the profile is read lose
// theirs, and no shim is placed with the hot code. PGO builds with GCC should
// define JIT_ENTRY_SHIM as empty (-DJIT_ENTRY_SHIM=) both to generate and to
// use the profile, and reserve the pinned registers in the build that
// generates it, including when linking with LTO: on aarch64,
// -ffixed-x19 -ffixed-x21.
#define JS_READ()                                                   \
    register JITState *jit_state __asm__(JIT_PINNED_JIT_STATE_REG); \
    __asm__ volatile(""                                             \
                     : "=r"(jit_state))
#define CTX_READ()                                     \
    register Context *ctx __asm__(JIT_PINNED_CTX_REG); \
    __asm__ volatile(""                                \
                     : "=r"(ctx))

#if defined(__GNUC__) && !defined(__clang__)
// Nothing calls this function: GCC only has to compile it, and rejects it if a
// pinned register that C reads is the frame pointer, with this error, that
// names the register:
//
//     error: r7 cannot be used in 'asm' here
//
// (fp instead of r7 when it is r11. With LTO, the error comes at link time.)
// Without this function, such a register compiles without a warning, and the
// entry shims lose stores to ctx or jit_state: see jit.h, at the registers of
// arm32. Another register has to be chosen, or the value given to the
// primitives in another way.
//
// GCC only rejects the frame pointer in a function that needs one, hence the
// call to alloca. Compiling with -fno-omit-frame-pointer would not be enough:
// with it, GCC still accepts the frame pointer of aarch64. clang rejects such
// a variable by itself ("write to reserved register") when the frame pointer
// is in use, and keeps the stores when it is not.
__attribute__((used)) static void jit_check_pinned_registers(size_t size)
{
    void *block = __builtin_alloca(size);
    __asm__ volatile(""
                     :
                     : "r"(block));
    CTX_READ();
    JS_READ();
    UNUSED(ctx);
    UNUSED(jit_state);
}
#endif

static JIT_ENTRY_SHIM Context *jit_raise_error_pin(jit_site_t a1, term a2)
{
    CTX_READ();
    JS_READ();
    return jit_raise_error(ctx, jit_state, a1, a2);
}

static JIT_ENTRY_SHIM Context *jit_return_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_return(ctx, jit_state);
}

static JIT_ENTRY_SHIM Context *jit_schedule_next_cp_pin(uint32_t a1)
{
    CTX_READ();
    JS_READ();
    return jit_schedule_next_cp(ctx, jit_state, a1);
}

static JIT_ENTRY_SHIM Context *jit_call_ext_pin(MODP_ jit_site_t a1, int a2, int a3, int a4)
{
    CTX_READ();
    JS_READ();
    return jit_call_ext(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM bool jit_allocate_pin(uint32_t a1, uint32_t a2, uint32_t a3)
{
    CTX_READ();
    JS_READ();
    return jit_allocate(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM Context *jit_handle_error_pin(jit_site_t a1)
{
    CTX_READ();
    JS_READ();
    return jit_handle_error(ctx, jit_state, a1);
}

static JIT_ENTRY_SHIM Context *jit_terminate_context_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_terminate_context(ctx, jit_state);
}

static JIT_ENTRY_SHIM TermCompareResult jit_term_compare_pin(term a1, term a2, TermCompareOpts a3)
{
    CTX_READ();
    JS_READ();
    return jit_term_compare(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM bool jit_test_heap_pin(uint32_t a1, uint32_t a2)
{
    CTX_READ();
    JS_READ();
    return jit_test_heap(ctx, jit_state, a1, a2);
}

static JIT_ENTRY_SHIM term jit_module_load_literal_pin(MODP_ int a1)
{
    CTX_READ();
    JS_READ();
    return jit_module_load_literal(ctx, jit_state JIT_MODULE_ARG, a1);
}

static JIT_ENTRY_SHIM bool jit_send_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_send(ctx, jit_state);
}

static JIT_ENTRY_SHIM Context *jit_raise_error_tuple_pin(jit_site_t a1, term a2, term a3)
{
    CTX_READ();
    JS_READ();
    return jit_raise_error_tuple(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_term_alloc_fun_pin(MODP_ uint32_t a1, uint32_t a2)
{
    CTX_READ();
    JS_READ();
    return jit_term_alloc_fun(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM Context *jit_process_signal_messages_pin(CTX_JS_MOD_PARAMS)
{
    CTX_READ();
    JS_READ();
    return jit_process_signal_messages(ctx, jit_state JIT_MODULE_ARG);
}

static JIT_ENTRY_SHIM Context *jit_raise_pin(MODP_ term a1, term a2)
{
    CTX_READ();
    JS_READ();
    return jit_raise(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM Context *jit_schedule_wait_cp_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_schedule_wait_cp(ctx, jit_state);
}

static JIT_ENTRY_SHIM Context *jit_wait_timeout_pin(MODP_ term a1, int a2)
{
    CTX_READ();
    JS_READ();
    return jit_wait_timeout(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM Context *jit_wait_timeout_trap_handler_pin(MODP_ int a1)
{
    CTX_READ();
    JS_READ();
    return jit_wait_timeout_trap_handler(ctx, jit_state JIT_MODULE_ARG, a1);
}

static JIT_ENTRY_SHIM Context *jit_call_fun_pin(jit_site_t a1, term a2, unsigned int a3)
{
    CTX_READ();
    JS_READ();
    return jit_call_fun(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_term_from_float_pin(int a1)
{
    CTX_READ();
    JS_READ();
    return jit_term_from_float(ctx, jit_state, a1);
}

static JIT_ENTRY_SHIM bool jit_catch_end_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_catch_end(ctx, jit_state);
}

static JIT_ENTRY_SHIM bool jit_memory_ensure_free_with_roots_pin(int a1, int a2, int a3)
{
    CTX_READ();
    JS_READ();
    return jit_memory_ensure_free_with_roots(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_bitstring_extract_integer_pin(term *a1, size_t a2, size_t a3, int a4)
{
    CTX_READ();
    JS_READ();
    return jit_bitstring_extract_integer(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM int jit_decode_flags_list_pin(term a1)
{
    CTX_READ();
    JS_READ();
    return jit_decode_flags_list(ctx, jit_state, a1);
}

static JIT_ENTRY_SHIM void jit_bitstring_copy_module_str_pin(MODP_ term a1, size_t a2, int a3, size_t a4)
{
    CTX_READ();
    JS_READ();
    jit_bitstring_copy_module_str(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM Context *jit_apply_pin(jit_site_t a1, term a2, term a3, unsigned int a4)
{
    CTX_READ();
    JS_READ();
    return jit_apply(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM void *jit_malloc_pin(size_t a1)
{
    CTX_READ();
    JS_READ();
    return jit_malloc(ctx, jit_state, a1);
}

static JIT_ENTRY_SHIM term jit_put_map_assoc_pin(term a1, size_t a2, size_t a3, term *a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_map_assoc(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM bool jit_bitstring_match_module_str_pin(MODP_ term a1, size_t a2, int a3, size_t a4)
{
    CTX_READ();
    JS_READ();
    return jit_bitstring_match_module_str(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM Context *jit_raw_raise_pin(CTX_JS_MOD_PARAMS)
{
    CTX_READ();
    JS_READ();
    return jit_raw_raise(ctx, jit_state JIT_MODULE_ARG);
}

static JIT_ENTRY_SHIM Context *jit_raise_error_mfa_pin(jit_site_t a1, int a2, int a3)
{
    CTX_READ();
    JS_READ();
    return jit_raise_error_mfa(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM uint32_t jit_record_def_arity_pin(MODP_ term a1, term a2)
{
    CTX_READ();
    JS_READ();
    return jit_record_def_arity(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM term jit_put_record_pin(MODP_ term a1, term a2, uint32_t a3, term *a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_record(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM uint32_t jit_is_record_accessible_pin(MODP_ term a1, term a2)
{
    CTX_READ();
    JS_READ();
    return jit_is_record_accessible(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM term jit_put_record_resolved_pin(MODP_ uint32_t a1, term a2, uint32_t a3, term *a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_record_resolved(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM BifImpl0 jit_get_imported_gcbif_pin(MODP_ uint32_t a1, uint32_t a2)
{
    CTX_READ();
    JS_READ();
    return jit_get_imported_gcbif(ctx, jit_state JIT_MODULE_ARG, a1, a2);
}

static JIT_ENTRY_SHIM uintptr_t jit_call_fun_direct_pin(jit_site_t a1, term a2, unsigned int a3)
{
    CTX_READ();
    JS_READ();
    return jit_call_fun_direct(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM uintptr_t jit_call_ext_direct_pin(MODP_ jit_site_t a1, int a2, int a3, int a4)
{
    CTX_READ();
    JS_READ();
    return jit_call_ext_direct(ctx, jit_state JIT_MODULE_ARG, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM uintptr_t jit_call_import_pin(MODP_ JIT_SLOT_FIELD_PARAM_ const uint8_t *a1, term nif_result)
{
    CTX_READ();
    JS_READ();
#ifdef JIT_IMPORT_SLOTS
    if (nif_result != JIT_NIF_NOT_CALLED) {
        return jit_finish_import_nif(ctx, jit_state JIT_MODULE_ARG, JIT_SLOT_FIELD_ARG_ a1, nif_result);
    }
    return jit_call_import(ctx, jit_state JIT_MODULE_ARG, JIT_SLOT_FIELD_ARG_ a1);
#else
    return jit_call_import(ctx, jit_state, slot_field, a1, nif_result);
#endif
}

static JIT_ENTRY_SHIM uintptr_t jit_return_direct_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_return_direct(ctx, jit_state);
}

static JIT_ENTRY_SHIM void jit_trim_live_regs_pin(uint32_t a1)
{
    CTX_READ();
    jit_trim_live_regs(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_put_list_pin(term a1, term a2)
{
    CTX_READ();
    return jit_put_list(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_alloc_boxed_integer_fragment_pin(avm_int64_t a1)
{
    CTX_READ();
    return jit_alloc_boxed_integer_fragment(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_term_alloc_tuple_pin(uint32_t a1)
{
    CTX_READ();
    return jit_term_alloc_tuple(ctx, a1);
}

static JIT_ENTRY_SHIM term *jit_extended_register_ptr_pin(unsigned int a1)
{
    CTX_READ();
    return jit_extended_register_ptr(ctx, a1);
}

static JIT_ENTRY_SHIM void jit_recv_marker_reserve_pin(void)
{
    CTX_READ();
    jit_recv_marker_reserve(ctx);
}

static JIT_ENTRY_SHIM void jit_recv_marker_use_pin(void)
{
    CTX_READ();
    jit_recv_marker_use(ctx);
}

static JIT_ENTRY_SHIM void jit_recv_marker_clear_pin(void)
{
    CTX_READ();
    jit_recv_marker_clear(ctx);
}

static JIT_ENTRY_SHIM void jit_remove_message_keep_pin(void)
{
    CTX_READ();
    jit_remove_message_keep(ctx);
}

static JIT_ENTRY_SHIM bool jit_forward_message_pin(void)
{
    CTX_READ();
    JS_READ();
    return jit_forward_message(ctx, jit_state);
}

static JIT_ENTRY_SHIM term jit_mailbox_peek_pin(void)
{
    CTX_READ();
    return jit_mailbox_peek(ctx);
}

static JIT_ENTRY_SHIM void jit_mailbox_remove_message_pin(void)
{
    CTX_READ();
    jit_mailbox_remove_message(ctx);
}

static JIT_ENTRY_SHIM void jit_timeout_pin(void)
{
    CTX_READ();
    jit_timeout(ctx);
}

static JIT_ENTRY_SHIM void jit_mailbox_next_pin(void)
{
    CTX_READ();
    jit_mailbox_next(ctx);
}

static JIT_ENTRY_SHIM void jit_cancel_timeout_pin(void)
{
    CTX_READ();
    jit_cancel_timeout(ctx);
}

static JIT_ENTRY_SHIM void jit_clear_timeout_flag_pin(void)
{
    CTX_READ();
    jit_clear_timeout_flag(ctx);
}

static JIT_ENTRY_SHIM int context_get_flags_pin(int a1)
{
    CTX_READ();
    return context_get_flags(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_term_alloc_bin_match_state_pin(term a1, int a2)
{
    CTX_READ();
    return jit_term_alloc_bin_match_state(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_term_maybe_create_sub_binary_pin(term a1, size_t a2, size_t a3)
{
    CTX_READ();
    return jit_term_maybe_create_sub_binary(ctx, a1, a2, a3);
}

static JIT_ENTRY_SHIM int jit_term_find_map_pos_pin(term a1, term a2)
{
    CTX_READ();
    return jit_term_find_map_pos(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_term_create_empty_binary_pin(size_t a1)
{
    CTX_READ();
    return jit_term_create_empty_binary(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_bitstring_extract_float_pin(term *a1, size_t a2, int a3, int a4)
{
    CTX_READ();
    JS_READ();
    return jit_bitstring_extract_float(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM term term_copy_map_pin(term a1)
{
    CTX_READ();
    return term_copy_map(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_stacktrace_build_pin(void)
{
    CTX_READ();
    return jit_stacktrace_build(ctx);
}

static JIT_ENTRY_SHIM term jit_term_reuse_binary_pin(term a1, size_t a2)
{
    CTX_READ();
    return jit_term_reuse_binary(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_bs_private_append_pin(term a1, size_t a2)
{
    CTX_READ();
    return jit_bs_private_append(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_alloc_big_integer_fragment_pin(size_t a1, term_integer_sign_t a2)
{
    CTX_READ();
    return jit_alloc_big_integer_fragment(ctx, a1, a2);
}

static JIT_ENTRY_SHIM void jit_try_case_pin(void)
{
    CTX_READ();
    jit_try_case(ctx);
}

static JIT_ENTRY_SHIM term jit_get_record_field_pin(uint32_t a1, term a2, term a3, term a4)
{
    CTX_READ();
    JS_READ();
    return jit_get_record_field(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM void jit_set_tuple_element_pin(term a1, uint32_t a2, term a3)
{
    CTX_READ();
    jit_set_tuple_element(ctx, a1, a2, a3);
}

static JIT_ENTRY_SHIM size_t jit_put_map_exact_one_heap_need_pin(term a1)
{
    CTX_READ();
    return jit_put_map_exact_one_heap_need(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_put_map_exact_one_pin(term a1, int a2, term a3, term a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_map_exact_one(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM size_t jit_put_map_one_heap_need_pin(term a1)
{
    CTX_READ();
    return jit_put_map_one_heap_need(ctx, a1);
}

static JIT_ENTRY_SHIM term jit_put_map_assoc_one_pin(term a1, term a2, term a3)
{
    CTX_READ();
    JS_READ();
    return jit_put_map_assoc_one(ctx, jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_put_map_assoc_one_gc_pin(term a1, term a2, term a3, uint32_t a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_map_assoc_one_gc(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM term jit_put_map_exact_one_gc_pin(term a1, term a2, term a3, uint32_t a4)
{
    CTX_READ();
    JS_READ();
    return jit_put_map_exact_one_gc(ctx, jit_state, a1, a2, a3, a4);
}

static JIT_ENTRY_SHIM size_t jit_put_map_heap_need_pin(term a1, size_t a2, size_t a3)
{
    CTX_READ();
    return jit_put_map_heap_need(ctx, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_map_get_value_pin(term a1, int a2)
{
    CTX_READ();
    return jit_map_get_value(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_term_get_map_assoc_pin(term a1, term a2)
{
    CTX_READ();
    return jit_term_get_map_assoc(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_bitstring_create_tail_pin(term a1, size_t a2)
{
    CTX_READ();
    return jit_bitstring_create_tail(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_bs_create_bin_wrap_pin(term a1, size_t a2)
{
    CTX_READ();
    return jit_bs_create_bin_wrap(ctx, a1, a2);
}

static JIT_ENTRY_SHIM term jit_bitstring_slice_pin(term a1, size_t a2, size_t a3)
{
    CTX_READ();
    return jit_bitstring_slice(ctx, a1, a2, a3);
}

static JIT_ENTRY_SHIM term jit_module_get_atom_term_by_id_pin(MODP_ int a1)
{
    JS_READ();
    return jit_module_get_atom_term_by_id(jit_state JIT_MODULE_ARG, a1);
}

static JIT_ENTRY_SHIM BifImpl0 jit_get_imported_bif_pin(MODP_ uint32_t a1)
{
    JS_READ();
    return jit_get_imported_bif(jit_state JIT_MODULE_ARG, a1);
}

static JIT_ENTRY_SHIM void jit_ensure_fpregs_pin(void)
{
    JS_READ();
    jit_ensure_fpregs(jit_state);
}

static JIT_ENTRY_SHIM void jit_term_conv_to_float_pin(term a1, int a2)
{
    JS_READ();
    jit_term_conv_to_float(jit_state, a1, a2);
}

static JIT_ENTRY_SHIM bool jit_fadd_pin(int a1, int a2, int a3)
{
    JS_READ();
    return jit_fadd(jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM bool jit_fsub_pin(int a1, int a2, int a3)
{
    JS_READ();
    return jit_fsub(jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM bool jit_fmul_pin(int a1, int a2, int a3)
{
    JS_READ();
    return jit_fmul(jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM bool jit_fdiv_pin(int a1, int a2, int a3)
{
    JS_READ();
    return jit_fdiv(jit_state, a1, a2, a3);
}

static JIT_ENTRY_SHIM void jit_fnegate_pin(int a1, int a2)
{
    JS_READ();
    jit_fnegate(jit_state, a1, a2);
}

#define JS_ENTRY(name) name##_pin
#else
#define JS_ENTRY(name) name
#endif

const ModuleNativeInterface module_native_interface = {
    JS_ENTRY(jit_raise_error),
    JS_ENTRY(jit_return),
    JS_ENTRY(jit_schedule_next_cp),
    JS_ENTRY(jit_module_get_atom_term_by_id),
    JS_ENTRY(jit_call_ext),
    JS_ENTRY(jit_allocate),
    JS_ENTRY(jit_handle_error),
    JS_ENTRY(jit_trim_live_regs),
    JS_ENTRY(jit_get_imported_bif),
    jit_unused_primitive,
    JS_ENTRY(jit_terminate_context),
    JS_ENTRY(jit_term_compare),
    JS_ENTRY(jit_test_heap),
    JS_ENTRY(jit_put_list),
    JS_ENTRY(jit_module_load_literal),
    JS_ENTRY(jit_alloc_boxed_integer_fragment),
    JS_ENTRY(jit_term_alloc_tuple),
    JS_ENTRY(jit_send),
    JS_ENTRY(jit_extended_register_ptr),
    JS_ENTRY(jit_raise_error_tuple),
    JS_ENTRY(jit_term_alloc_fun),
    JS_ENTRY(jit_process_signal_messages),
    JS_ENTRY(jit_mailbox_peek),
    JS_ENTRY(jit_mailbox_remove_message),
    JS_ENTRY(jit_timeout),
    JS_ENTRY(jit_mailbox_next),
    JS_ENTRY(jit_cancel_timeout),
    JS_ENTRY(jit_clear_timeout_flag),
    JS_ENTRY(jit_raise),
    JS_ENTRY(jit_schedule_wait_cp),
    JS_ENTRY(jit_wait_timeout),
    JS_ENTRY(jit_wait_timeout_trap_handler),
    JS_ENTRY(jit_call_fun),
    JS_ENTRY(context_get_flags),
    JS_ENTRY(jit_ensure_fpregs),
    JS_ENTRY(jit_term_from_float),
    term_is_number,
    JS_ENTRY(jit_term_conv_to_float),
    JS_ENTRY(jit_fadd),
    JS_ENTRY(jit_fsub),
    JS_ENTRY(jit_fmul),
    JS_ENTRY(jit_fdiv),
    JS_ENTRY(jit_fnegate),
    JS_ENTRY(jit_catch_end),
    JS_ENTRY(jit_memory_ensure_free_with_roots),
    JS_ENTRY(jit_term_alloc_bin_match_state),
    JS_ENTRY(jit_bitstring_extract_integer),
    jit_term_sub_binary_heap_size,
    JS_ENTRY(jit_term_maybe_create_sub_binary),
    JS_ENTRY(jit_term_find_map_pos),
    jit_bitstring_utf8_size,
    jit_bitstring_utf16_size,
    JS_ENTRY(jit_term_create_empty_binary),
    JS_ENTRY(jit_decode_flags_list),
    jit_bitstring_insert_utf8,
    jit_bitstring_insert_utf16,
    bitstring_insert_utf32,
    jit_bitstring_insert_integer,
    JS_ENTRY(jit_bitstring_copy_module_str),
    jit_bitstring_copy_binary,
    JS_ENTRY(jit_apply),
    JS_ENTRY(jit_malloc),
    free,
    JS_ENTRY(jit_put_map_assoc),
    JS_ENTRY(jit_bitstring_extract_float),
    jit_module_get_fun_arity,
    JS_ENTRY(jit_bitstring_match_module_str),
    jit_bitstring_get_utf8,
    jit_bitstring_get_utf16,
    jit_bitstring_get_utf32,
    JS_ENTRY(term_copy_map),
    JS_ENTRY(jit_stacktrace_build),
    JS_ENTRY(jit_term_reuse_binary),
    JS_ENTRY(jit_alloc_big_integer_fragment),
    jit_bitstring_insert_float,
    JS_ENTRY(jit_raw_raise),
    JS_ENTRY(jit_raise_error_mfa),
    JS_ENTRY(jit_try_case),
    jit_bitstring_get_tail_heap_size,
    JS_ENTRY(jit_bitstring_create_tail),
    JS_ENTRY(jit_bs_create_bin_wrap),
    jit_bitstring_slice_heap_size,
    JS_ENTRY(jit_bitstring_slice),
    jit_bitstring_is_multiple_of,
    JS_ENTRY(jit_record_def_arity),
    jit_record_field_pos,
    JS_ENTRY(jit_put_record),
    jit_is_record_of,
    JS_ENTRY(jit_is_record_accessible),
    JS_ENTRY(jit_get_record_field),
    JS_ENTRY(jit_put_record_resolved),
    JS_ENTRY(jit_get_imported_gcbif),
    JS_ENTRY(jit_set_tuple_element),
    JS_ENTRY(jit_put_map_heap_need),
    JS_ENTRY(jit_map_get_value),
    JS_ENTRY(jit_term_get_map_assoc),
    jit_unused_primitive,
    JS_ENTRY(jit_call_fun_direct),
    JS_ENTRY(jit_call_ext_direct),
    JS_ENTRY(jit_return_direct),
    JS_ENTRY(jit_put_map_one_heap_need),
    JS_ENTRY(jit_put_map_assoc_one),
    JS_ENTRY(jit_put_map_exact_one_heap_need),
    JS_ENTRY(jit_put_map_exact_one),
    JS_ENTRY(jit_bs_private_append),
    JS_ENTRY(jit_recv_marker_reserve),
    JS_ENTRY(jit_recv_marker_use),
    JS_ENTRY(jit_recv_marker_clear),
    JS_ENTRY(jit_remove_message_keep),
    JS_ENTRY(jit_forward_message),
    JS_ENTRY(jit_put_map_assoc_one_gc),
    JS_ENTRY(jit_put_map_exact_one_gc),
    JS_ENTRY(jit_call_import)
};

#endif

#ifndef AVM_NO_JIT_DWARF

// GDB JIT interface structures and constants
typedef enum
{
    JIT_NOACTION = 0,
    JIT_REGISTER_FN,
    JIT_UNREGISTER_FN
} jit_actions_t;

struct jit_code_entry
{
    struct jit_code_entry *next_entry;
    struct jit_code_entry *prev_entry;
    const char *symfile_addr;
    uint64_t symfile_size;
};

struct jit_descriptor
{
    uint32_t version;
    uint32_t action_flag;
    struct jit_code_entry *relevant_entry;
    struct jit_code_entry *first_entry;
};

// Global GDB JIT interface descriptor
// This must have C linkage and specific symbol names for GDB to find it
struct jit_descriptor __jit_debug_descriptor = { 1, 0, NULL, NULL };

// GDB sets breakpoint on this function to be notified of new JIT code
void __attribute__((noinline)) __jit_debug_register_code(void)
{
    // GDB will set a breakpoint here
}

void jit_debug_register_code(Module *mod, const void *native_code, size_t native_size, ModuleNativeEntryPoint entry_point)
{
    UNUSED(mod);

    if (!native_code || native_size < 8) {
        return;
    }

    // Parse the NativeCodeChunk header to find where the ELF starts
    // READ_32_UNALIGNED reads big-endian and converts to native
    const uint8_t *data = (const uint8_t *) native_code;
    uint32_t info_size = READ_32_UNALIGNED(data);

    if (info_size + 4 > native_size) {
        return;
    }

    // The ELF is embedded right after the info header
    const uint8_t *elf_start = data + 4 + info_size;
    size_t remaining = native_size - (4 + info_size);

    if (remaining < sizeof(Elf_Ehdr)) {
        return;
    }

    // Check for ELF magic
    if (elf_start[0] != 0x7f || elf_start[1] != 'E' || elf_start[2] != 'L' || elf_start[3] != 'F') {
        return;
    }

    // Compute ELF size from its headers using memcpy to avoid unaligned access
    // (elf_start may not be properly aligned for struct access on Xtensa)
    Elf_Ehdr ehdr_copy;
    memcpy(&ehdr_copy, elf_start, sizeof(Elf_Ehdr));
    size_t elf_size = ehdr_copy.e_shoff + (size_t) ehdr_copy.e_shnum * ehdr_copy.e_shentsize;
    if (elf_size > remaining) {
        return;
    }

    // Relocation data follows the ELF: [count:32/little][offset0:32/little]...
    // These are byte offsets within the ELF of DWARF address fields that need
    // load_address added. Symbol addresses are NOT included — LLDB auto-relocates
    // those via .text sh_addr.
    const uint8_t *reloc_data = elf_start + elf_size;
    size_t reloc_remaining = remaining - elf_size;
    uint32_t reloc_count = 0;
    const uint32_t *reloc_offsets = NULL;

    if (reloc_remaining >= 4) {
        memcpy(&reloc_count, reloc_data, 4);
        if (reloc_remaining >= 4 + (size_t) reloc_count * 4) {
            reloc_offsets = (const uint32_t *) (reloc_data + 4);
        } else {
            reloc_count = 0;
        }
    }

    // Make a writable copy of the ELF for patching.
    // malloc returns aligned memory, so struct access on patched_elf is safe.
    uint8_t *patched_elf = (uint8_t *) malloc(elf_size);
    if (!patched_elf) {
        return;
    }
    memcpy(patched_elf, elf_start, elf_size);

    uintptr_t load_address = (uintptr_t) entry_point;

    // Patch .text section header: set sh_addr to load_address.
    // LLDB uses this to auto-relocate symbol table addresses.
    // Use memcpy to handle potentially unaligned section headers on Xtensa.
    uint8_t *shdrs_base = patched_elf + ehdr_copy.e_shoff;
    for (int i = 0; i < ehdr_copy.e_shnum; i++) {
        Elf_Shdr shdr;
        memcpy(&shdr, shdrs_base + (size_t) i * ehdr_copy.e_shentsize, sizeof(Elf_Shdr));
        if (shdr.sh_type == 1 && (shdr.sh_flags & 6) == 6) {
            shdr.sh_addr = load_address;
            memcpy(shdrs_base + (size_t) i * ehdr_copy.e_shentsize, &shdr, sizeof(Elf_Shdr));
            break;
        }
    }

    // Apply DWARF address relocations: add load_address to each listed offset
    for (uint32_t i = 0; i < reloc_count; i++) {
        uint32_t offset;
        memcpy(&offset, &reloc_offsets[i], 4);
        if (offset + TERM_BYTES <= elf_size) {
#if TERM_BYTES == 8
            uint64_t val;
            memcpy(&val, patched_elf + offset, 8);
            val += load_address;
            memcpy(patched_elf + offset, &val, 8);
#else
            uint32_t val;
            memcpy(&val, patched_elf + offset, 4);
            val += (uint32_t) load_address;
            memcpy(patched_elf + offset, &val, 4);
#endif
        }
    }

    // Register with GDB/LLDB JIT interface
    struct jit_code_entry *entry = malloc(sizeof(struct jit_code_entry));
    if (!entry) {
        free(patched_elf);
        return;
    }

    entry->next_entry = NULL;
    entry->prev_entry = NULL;
    entry->symfile_addr = (const char *) patched_elf;
    entry->symfile_size = elf_size;

    if (__jit_debug_descriptor.first_entry) {
        __jit_debug_descriptor.first_entry->prev_entry = entry;
        entry->next_entry = __jit_debug_descriptor.first_entry;
    }
    __jit_debug_descriptor.first_entry = entry;

    __jit_debug_descriptor.action_flag = JIT_REGISTER_FN;
    __jit_debug_descriptor.relevant_entry = entry;
    __jit_debug_register_code();
}

void jit_debug_unregister_code(Context *ctx, Module *mod)
{
    UNUSED(ctx);
    UNUSED(mod);

    // TODO: Implement unregistration
    // Need to store the jit_code_entry pointer in the module structure
    // and retrieve it here to properly unregister
}

#endif // AVM_NO_JIT_DWARF
