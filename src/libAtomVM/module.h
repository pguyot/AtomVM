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
 * @file module.h
 * @brief Module loading functions
 *
 * @details This header defines all the module loading functions and the Module struct.
 */

#ifndef _MODULE_H_
#define _MODULE_H_

#include <stdbool.h>
#include <stdint.h>

#if defined(HAVE_ATOMIC) && !defined(__cplusplus)
#include <stdatomic.h>
#endif

#include "atom.h"
#include "atom_table.h"
#include "context.h"
#include "exportedfunction.h"
#include "globalcontext.h"
#include "jit.h"
#include "term.h"

#ifdef __cplusplus
extern "C" {
#endif

#ifndef AVM_NO_SMP

#ifndef TYPEDEF_MUTEX
#define TYPEDEF_MUTEX
typedef struct Mutex Mutex;
#endif

#endif

#ifndef AVM_NO_SMP
#define SMP_MODULE_LOCK(mod) smp_mutex_lock(mod->mutex)
#define SMP_MODULE_UNLOCK(mod) smp_mutex_unlock(mod->mutex)
#else
#define SMP_MODULE_LOCK(mod)
#define SMP_MODULE_UNLOCK(mod)
#endif

typedef struct
{
    char magic[4];
    uint32_t size;
    uint32_t info_size;
    uint32_t version;
    uint32_t opcode_max;
    uint32_t labels;
    uint32_t functions_count;

    uint8_t code[1];
} __attribute__((packed)) CodeChunk;

typedef struct
{
    uint16_t architecture;
    uint16_t variant;
    uint32_t offset;
} __attribute__((packed)) NativeCodeArch;

typedef struct
{
    char magic[4];
    uint32_t size;
    uint32_t info_size;
    uint32_t labels;
    uint16_t version;
    uint16_t architectures_count;
    NativeCodeArch architectures[1];
    // The header, info_size bytes from labels, ends with the numbers of atoms,
    // imported functions and literals of the module the code was compiled for,
    // see struct ModuleConstantsCounts
} __attribute__((packed)) NativeCodeChunk;

#define NATIVE_CODE_COUNTS_SIZE (3 * sizeof(uint32_t))

struct ExportedFunction;

/**
 * @brief Numbers of atoms, imported functions and literals of a module
 *
 * @details They give the layout of the constants of the module, see
 * `struct Module`. Native code has the offsets of the constants it uses, so it
 * goes with the numbers it was compiled for.
 */
struct ModuleConstantsCounts
{
    uint32_t atoms;
    uint32_t imports;
    uint32_t literals;
};

struct RecordFieldDef
{
    term name;
    const uint8_t *default_encoded;
};

struct RecordDef
{
    term module;
    term name;
    bool is_exported;
    size_t num_fields;
    const struct RecordFieldDef *fields;
};

struct ModuleFilename
{
    uint8_t *data;
    size_t len;
};

struct Module
{
    // module_index and catch_labels_base are read by native code at offsets 0
    // and 4 on every architecture, see the static asserts in jit.c
    int module_index;
    unsigned int catch_labels_base;

    CodeChunk *code;
    void *import_table;
    void *export_table;
    void *local_table;
    void *atom_table;
    void *fun_table;
    void *str_table;
    size_t str_table_len;
    size_t line_refs_count;
    const uint8_t *line_refs_table;
    size_t locations_count;
    const uint8_t *locations_table;
    uint8_t *binary;
    size_t binary_size;
#ifndef AVM_NO_JIT
    ModuleNativeEntryPoint native_code;
#endif

    // Constants of the module, that native code reads at offsets that are known
    // when it is compiled (libs/jit/src/jit_constants.erl has the same layout):
    // - the terms of its atoms, 32 bits each. The first one is not used, atoms
    //   are numbered from 1
    // - the functions it imports, a pointer each, aligned as such
    // - its literals, a term each, term_invalid_term() until the literal is
    //   first loaded, see module_load_literal
    // imported_funcs and literals point to the last two parts.
    // With JIT_CONSTANTS_BEFORE_CODE, the constants of a module that has native
    // code are in the memory of this code, see struct NativeCodeMapHeader. They
    // have a struct ImportSlot for each imported function instead of a pointer,
    // and imported_funcs is allocated on its own.
    uint32_t *constants;

    unsigned int *line_refs_offsets;
    size_t line_refs_offsets_count;

    const struct ExportedFunction **imported_funcs;

    // UnresolvedFunctionCall entries replaced in imported_funcs, kept
    // allocated (chained here, freed at module destruction) so lock-free
    // readers of imported_funcs can safely inspect the type of a pointer
    // read concurrently with its resolution.
    struct UnresolvedFunctionCall *resolved_imports;

    const uint8_t **labels;

    void *literals_data;

    // Deserialized literals, part of the constants. Published with a release
    // store under Module.mutex and read with an acquire load on the lock-free
    // fast path of module_load_literal, or by generated code
    // (get_module_literal/2 of the JIT backends).
    term *literals;

    // Offset of the external term of every literal in literals_data. Its size
    // is just before.
    uint32_t *literals_offsets;

    // Pool of deserialized literal term trees, each its own never-collected,
    // never-moved fragment, referenced by the literals and shared
    // across every process. Freed at module destruction. Mutated only under
    // Module.mutex. Literal binaries are const (they reference literals_data),
    // so fragments hold no refc binaries and need no mso sweep at teardown.
    struct HeapFragment *literal_fragments;

    void *types_data;

    size_t records_count;
    const struct RecordDef *records_table;

    void *module_platform_data;

    unsigned int end_instruction_ii;

    uint32_t labels_count;

    unsigned int free_literals_data : 1;

#ifdef JIT_NATIVE_CP
    // Where native code starts and ends, for native continuation pointers
    uintptr_t native_code_start;
    uintptr_t native_code_end;
    // See globalcontext_get_module_by_native_cp
    Module *ATOMIC next_native_modules[NATIVE_MODULES_LEVELS];
#endif

#ifdef JIT_CONSTANTS_BEFORE_CODE
    // Constants to free with the module, NULL if they only are with its native
    // code
    uint32_t *allocated_constants;
    // One for each imported function, part of the constants
    struct ImportSlot *import_slots;
#endif

#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)
    // Monotonic execution mode: unknown until first executed, then pinned to
    // emulated (first entered by the emulator) or native (native code
    // published first). Continuation pointers store bytecode offsets for
    // emulated modules and native code offsets for native modules, so a
    // module must never switch mode once frames referencing it exist. See
    // module_enter_emu / nif_code_server_set_native_code. Guarded by the
    // module mutex; the final states are stable so unlocked reads that
    // observe them are safe.
    // (Kept after the fields whose offsets are pinned by the JIT backends,
    // see the static asserts in jit.c.)
    int execution_mode;
#endif

#ifndef AVM_NO_SMP
    Mutex *mutex;
#endif
};

#ifndef TYPEDEF_MODULE
#define TYPEDEF_MODULE
typedef struct Module Module;
#endif

#ifdef JIT_CONSTANTS_BEFORE_CODE
/**
 * @brief What native code reads to call a function that its module imports
 *
 * @details Native code reads one of the two addresses with acquire semantics,
 * then the module, makes it the current one, and branches to the address. This
 * is the code that import_stubs/1 of the backend emits in the module itself, that
 * calls jit_call_import, until the function is known to have native code. It is
 * the entry point of the function from then on.
 *
 * Another thread can be updating the slot: code that reads the address of the
 * function also reads its module, as the module is written first. Code that reads
 * the address of the stub reads any of the two modules, which is why the stub
 * makes its own module the current one again.
 *
 * libs/jit/src/jit_constants.erl has the same layout.
 */
struct ImportSlot
{
    uintptr_t call;
    uintptr_t tail_call;
    Module *module;
    // C function of a BIF, or NULL. It does not change.
    const void *function;
    uint32_t arity;
};

/**
 * @brief What native code reads of the module it belongs to
 *
 * @details It is between the constants of the module (see struct Module) and
 * struct NativeCodeMapHeader, at an offset from the start of the code that does
 * not depend on the module: see module_offset/1 in libs/jit/src/jit_constants.erl.
 */
struct ModuleCodeConstants
{
    Module *module;
    // The one of struct Module
    uint32_t catch_labels_base;
    // Bytes of code. The tables that follow it are not included.
    uint32_t code_size;
    // module_cp_base(module)
    uintptr_t cp_base;
};
#endif

enum ModuleLoadResult
{
    MODULE_LOAD_OK = 0,
    MODULE_ERROR_FAILED_ALLOCATION = 1,
    MODULE_ERROR_INVALID = 2
};

#ifdef ENABLE_ADVANCED_TRACE
/**
 * @brief Gets imported function module and name
 *
 * @details Gets imported function module and name given its import table index.
 * @param this_module the module on which the function will be searched.
 * @param index the modules import table offset to begin searching.
 * @param module_atom module name atom string.
 * @param function_atom function name atom string.
 * @param glb the global context.
 */
void module_get_imported_function_module_and_name(const Module *this_module, int index, AtomString *module_atom, AtomString *function_atom, GlobalContext *glb);
#endif

/**
 * @brief Gets imported function module and name atom
 *
 * @details Gets imported function module and name given its import table index.
 * @param this_module the module on which the function will be searched.
 * @param index the modules import table offset to begin searching.
 * @param module_atom module name atom
 * @param function_atom function name atom
 */
void module_get_imported_function_module_and_name_atoms(
    const Module *this_module, int index, term *module_atom, term *function_atom);

/**
 * @brief Count exported functions of a given module
 *
 * @details Get the number of exported functions.
 * This function is used to compute the required heap size of the list of
 * exported functions.
 *
 * @param this_module the module to count exported functions of
 * @return the number of exported functions
 */
size_t module_get_exported_functions_count(Module *this_module);

/**
 * @brief Gets exported function index by searching it by function name and arity
 *
 * @details Gets exported function index by searching it by function name and arity
 * @param this_module the module on which the function will be searched.
 * @param func_name function name atom string.
 * @param func_arity function arity.
 */
uint32_t module_search_exported_function(Module *this_module, atom_index_t func_name, int func_arity);

/**
 * @brief Determine heap size of exported functions list.
 *
 * @param this_module the module to count exported functions of
 * @return the size, in terms, of the exported function list
 */
static inline size_t module_get_exported_functions_list_size(Module *this_module)
{
    return (TUPLE_SIZE(2) + CONS_SIZE) * module_get_exported_functions_count(this_module);
}

/**
 * @brief Get the list of exported functions
 * @details Create a list of exported functions of the form `{FunctionName, Arity}`
 * To create this list, the heap must be grown by `module_get_exported_functions_list_size`
 * terms.
 *
 * @param this_module the module to count exported functions of
 * @param heap heap to allocate tuples
 * @return a list of exported functions
 */
term module_get_exported_functions(Module *this_module, Heap *heap);

/***
 * @brief Destroys an existing Module
 *
 * @details Destroys a module and free Module resources.
 * @param module the module that will be freed.
 */
void module_destroy(Module *module);

/**
 * @brief Parse a BEAM file and returns a Module
 *
 * @details Parse a BEAM file a returns a newly allocated and initialized Module struct.
 * @param global the global context.
 * @param iff_binary the IFF file data.
 * @param size the size of the buffer containing the IFF data.
 */
Module *module_new_from_iff_binary(GlobalContext *global, const void *iff_binary, unsigned long size);

/**
 * @brief Gets a literal stored on the literal table of the specified module
 *
 * @details Loads and deserialize a term stored in the literal table and returns a term.
 * @param mod The module that owns that is going to be loaded.
 * @param index a valid literal index.
 * @param ctx the target context.
 */
term module_load_literal(Module *mod, int index, Context *ctx);

/**
 * @brief Gets type information for the given type index
 *
 * @details Loads and parses type information from the Type chunk and returns the type.
 * @param mod The module that owns the type information.
 * @param type_index a valid type index.
 * @param ctx the target context.
 */
term module_get_type_by_index(const Module *mod, int type_index, Context *ctx);

/**
 * @brief Gets a term for the given local atom id
 *
 * @details Gets the term for the given local atom id, from the constants of the module.
 * @param mod the module that owns the atom.
 * @param local_atom_id module atom table index.
 * @return a term for the given module atom index.
 */
static inline term module_get_atom_term_by_id(const Module *mod, int local_atom_id)
{
    return (term) mod->constants[local_atom_id];
}

/**
 * @brief Gets the global index of the atom with the given local atom id
 *
 * @param mod the module that owns the atom.
 * @param local_atom_id module atom table index.
 * @return the index of the atom in the atom table
 */
static inline atom_index_t module_get_atom_index_by_id(const Module *mod, int local_atom_id)
{
    return term_to_atom_index(module_get_atom_term_by_id(mod, local_atom_id));
}

/**
 * @brief Gets the numbers of atoms, imported functions and literals of a module
 *
 * @param mod the module
 * @return the numbers, from the chunks of the module
 */
struct ModuleConstantsCounts module_get_constants_counts(const Module *mod);

/**
 * @brief Tells whether two modules have constants with the same layout
 */
static inline bool module_constants_counts_equal(struct ModuleConstantsCounts a, struct ModuleConstantsCounts b)
{
    return a.atoms == b.atoms && a.imports == b.imports && a.literals == b.literals;
}

const struct ExportedFunction *module_resolve_function0(Module *mod, int import_table_index, struct UnresolvedFunctionCall *unresolved, GlobalContext *glb);

/**
 * @brief Look up a native record definition by name atom in a single module.
 *
 * @param mod the module to search.
 * @param record_name the record name (atom term) to look up.
 * @return a pointer to the matching RecordDef, or NULL if not found.
 */
const struct RecordDef *module_find_record_def(const Module *mod, term record_name);

/**
 * @brief Look up a native record definition by (module, name) across all loaded modules.
 *
 * @details Resolves @c module_name through @c globalcontext_get_module (which may
 * lazy-load from AVM packs) and then searches the module's records table.
 *
 * @param global the global context.
 * @param module_name the defining-module atom term.
 * @param record_name the record name atom term.
 * @return a pointer to the matching RecordDef, or NULL if not found.
 */
const struct RecordDef *module_find_record_def_global(
    GlobalContext *global, term module_name, term record_name);

/**
 * @brief Decode a compact-term encoded default value from a record field.
 *
 * @details Mirrors the relevant arms of the interpreter's DECODE_COMPACT_TERM
 * macro for the subset of forms that the loader accepts inside the Recs chunk.
 * For literal references (COMPACT_EXTENDED_LITERAL), loads the underlying
 * literal via @c module_load_literal, which can allocate on the heap.
 *
 * @param mod the module that owns the encoded payload.
 * @param ctx the target context (used for literal materialization).
 * @param pc pointer to the first byte of the encoded value within the Recs
 *           chunk; must be a non-NULL field default pointer.
 * @return the decoded term, or @c term_invalid_term() on unsupported encodings.
 */
term module_decode_record_default(Module *mod, Context *ctx, const uint8_t *pc);

/**
 * @brief Get the module name, as an atom term.
 *
 * @param mod the module to get the name of
 * @return a term for the given module atom index.
 */
static inline term module_get_name(const Module *mod)
{
    // The module name always is the first atom, stored at index 1 for
    // historical reasons.
    return module_get_atom_term_by_id(mod, 1);
}

/**
 * @brief Resolves an unresolved function reference
 *
 * @details Resolves an unresolved function reference and it replaces the unresolved reference with a ModuleFunction struct,
 * also it loads the referenced module if it hasn't been loaded yet.
 * @param mod the module containing the function to resolve.
 * @param import_table_index the unresolved function index.
 * @param glb the global context
 */
static inline const struct ExportedFunction *module_resolve_function(Module *mod, int import_table_index, GlobalContext *glb)
{
#if defined(HAVE_ATOMIC) && !defined(__cplusplus)
    // Lock-free fast path: a slot is replaced exactly once (release store in
    // module_resolve_function0) and the replaced UnresolvedFunctionCall stays
    // allocated until module destruction (Module.resolved_imports), so the
    // type of a concurrently replaced entry can be inspected safely.
    const struct ExportedFunction *resolved = atomic_load_explicit(
        (const struct ExportedFunction *_Atomic *) &mod->imported_funcs[import_table_index],
        memory_order_acquire);
    if (LIKELY(resolved->type != UnresolvedFunctionCall)) {
        return resolved;
    }
#endif
    SMP_MODULE_LOCK(mod);
    const struct ExportedFunction *func = mod->imported_funcs[import_table_index];
    if (func->type != UnresolvedFunctionCall) {
        SMP_MODULE_UNLOCK(mod);
        return func;
    }
    struct UnresolvedFunctionCall *unresolved = EXPORTED_FUNCTION_TO_UNRESOLVED_FUNCTION_CALL(func);
    const struct ExportedFunction *result = module_resolve_function0(mod, import_table_index, unresolved, glb);
    SMP_MODULE_UNLOCK(mod);
    return result;
}

/*
 * Number of `term` stack slots occupied by a saved continuation pointer.
 * On 64-bit a cp fits in one slot; on 32-bit it spans two (offset + Module*).
 */
#if TERM_BITS == 64
#define CP_SIZE_IN_TERMS 1
#else
#define CP_SIZE_IN_TERMS 2
#endif

/*
 * The low word of a 32-bit cp locates the resume point within the module: a
 * bytecode offset << 2 for an emulated module. Where native return points are
 * word aligned, the absolute native address is stored there instead, which
 * turns a JIT return into a plain indirect branch -- no offset scaling and no
 * position-independent reconstruction of the module's code base. Modules whose
 * native code lives in flash are executed in place and can never be patched, so
 * this is the only form of "absolute address" available to the backends.
 *
 * A module's execution mode is pinned before any frame referencing it exists
 * (see Module.execution_mode), so mod->native_code tells the two forms apart:
 * an emulated module never has native code, and a native one is never entered
 * by the emulator. Backends whose return points carry a Thumb bit (odd
 * addresses) cannot opt in: the low word shares a GC-scanned stack slot and
 * must keep the TERM_PRIMARY_CP tag, i.e. its low two bits clear.
 */
#if TERM_BITS == 32 && !defined(AVM_NO_JIT) && !defined(JIT_JUMPTABLE_IS_DATA) \
    && JIT_ARCH_TARGET == JIT_ARCH_ARM32
#define AVM_CP_LOW_IS_NATIVE_PC 1
#endif

/*
 * With JIT_NATIVE_CP (see jit.h), a continuation pointer is one of:
 * - encoded, as built by make_cp(), with this bit set;
 * - native: the address a call instruction of native code returns to, with this
 *   bit clear as in any user space address.
 *
 * A native one does not tell which module it is in, which is found from the
 * address (see globalcontext_get_module_by_native_cp()). The code that returns
 * to it does not have to: if it is in another module, the code there makes this
 * module the current one again, as it follows a call to a function of another
 * module. The code that follows a call to a function of the same module does
 * not: before such a function calls one of another module as its last call, it
 * encodes the continuation pointer it leaves to it (see cp_encode()).
 *
 * Only call instructions make native ones, and only return instructions use
 * them, for the processor to predict the latter. A function that C code
 * resolves, and is then branched to, gets an encoded one.
 *
 * Both kinds have the TERM_PRIMARY_CP tag, as instructions are 4 bytes long.
 */
#ifdef JIT_NATIVE_CP
#define CP_ENCODED ((cp_t) 1 << 63)
#else
#define CP_ENCODED ((cp_t) 0)
#endif

#ifdef JIT_NATIVE_CP
/*
 * @brief Tells whether a native continuation pointer is in the code of a module.
 */
static inline bool module_contains_native_cp(const Module *mod, cp_t cp)
{
    return cp >= mod->native_code_start && cp < mod->native_code_end;
}
#endif

/*
 * @brief Builds a continuation pointer (return address) from a module and an instruction index.
 *
 * @details The continuation pointer encodes which module to resume and at which
 * code offset. The offset is shifted left by 2 (TERM_PRIMARY_CP tag, 0b00) so the
 * garbage collector skips it when it appears on the stack. The offset is mode-
 * interpreted at the destination module (BEAM bytecode offset when emulated,
 * native code offset when jit-compiled).
 *
 * On 64-bit, the module is identified by its index packed in the high bits (as
 * historically). On 32-bit, the Module pointer is stored directly in the high 32
 * bits: AtomVM never unloads modules so the pointer is stable, this removes the
 * 256-module ceiling of index packing, and the return path needs no index lookup.
 * A malloc-aligned Module pointer has its low 2 bits clear, so once stored in its
 * own stack slot it carries the TERM_PRIMARY_CP tag and is also skipped by the GC.
 *
 * @param mod the module to resume into
 * @param instruction_index the code offset (0 is the first module instruction)
 * @return the continuation pointer
 */
static inline cp_t make_cp(const Module *mod, unsigned int instruction_index)
{
#if TERM_BITS == 64
    return CP_ENCODED | ((cp_t) (unsigned int) mod->module_index << 24) | ((cp_t) instruction_index << 2);
#else
#ifdef AVM_CP_LOW_IS_NATIVE_PC
    uint32_t low = mod->native_code != NULL
        ? (uint32_t) ((uintptr_t) mod->native_code + instruction_index)
        : (uint32_t) (instruction_index << 2);
#else
    uint32_t low = (uint32_t) (instruction_index << 2);
#endif
    return ((cp_t) (uintptr_t) mod << 32) | (cp_t) low;
#endif
}

/*
 * @brief Builds a continuation pointer from a module index and instruction index.
 *
 * @details Cold-path counterpart of make_cp() for callers that only have a module
 * index (e.g. rebuilding a cp from a stored raw stacktrace). On 32-bit it resolves
 * the index to a Module pointer; on 64-bit it packs the index as make_cp() would.
 */
static inline cp_t make_cp_from_index(unsigned int module_index, unsigned int instruction_index, GlobalContext *global)
{
#if TERM_BITS == 64
    (void) global;
    return CP_ENCODED | ((cp_t) module_index << 24) | ((cp_t) instruction_index << 2);
#else
    Module *mod = globalcontext_get_module_by_index(global, (int) module_index);
    return make_cp(mod, instruction_index);
#endif
}

/*
 * @brief Returns what 64-bit native code adds offsets to, to build continuation
 * pointers as make_cp() does (jit_state->cp_base).
 */
static inline uintptr_t module_cp_base(const Module *mod)
{
    return (uintptr_t) CP_ENCODED | (((uintptr_t) (unsigned int) mod->module_index) << 24);
}

/*
 * @brief Stores a continuation pointer to a stack location (CP_SIZE_IN_TERMS slots).
 */
static inline void store_cp(term *dst, cp_t cp)
{
#if TERM_BITS == 64
    dst[0] = (term) cp;
#else
    dst[0] = (term) (uint32_t) cp; // resume point, word aligned (TERM_PRIMARY_CP tag)
    dst[1] = (term) (uintptr_t) (cp >> 32); // Module pointer (aligned, TERM_PRIMARY_CP tag)
#endif
}

/*
 * @brief Loads a continuation pointer previously saved with store_cp.
 */
static inline cp_t load_cp(const term *src)
{
#if TERM_BITS == 64
    return (cp_t) src[0];
#else
    return (cp_t) (uint32_t) src[0] | ((cp_t) (uintptr_t) src[1] << 32);
#endif
}

/*
 * @brief Tells whether a continuation pointer is the return address of a call
 * instruction, and not one built by make_cp().
 */
static inline bool cp_is_native(cp_t cp)
{
#ifdef JIT_NATIVE_CP
    return (cp & CP_ENCODED) == 0;
#else
    (void) cp;
    return false;
#endif
}

/*
 * @brief Encodes a continuation pointer if it is in the code of the current
 * module, before another one becomes the current one: the code it points to does
 * not make its module the current one again.
 *
 * @param cp the continuation pointer, encoded or native
 * @param mod the current module
 * @return the continuation pointer for a function of another module, that has
 * native code
 */
static inline cp_t cp_encode(cp_t cp, const Module *mod)
{
#ifdef JIT_NATIVE_CP
    if (cp_is_native(cp) && module_contains_native_cp(mod, cp)) {
        return make_cp(mod, (unsigned int) ((uintptr_t) cp - (uintptr_t) mod->native_code));
    }
#else
    (void) mod;
#endif
    return cp;
}

/*
 * @brief Returns the module a continuation pointer resumes into. It must not be
 * a native one.
 */
static inline Module *cp_to_module(cp_t cp, GlobalContext *global)
{
#if TERM_BITS == 64
    return globalcontext_get_module_by_index(global, (int) ((cp & ~CP_ENCODED) >> 24));
#else
    (void) global;
    return (Module *) (uintptr_t) (cp >> 32);
#endif
}

/*
 * @brief Returns the code offset a continuation pointer resumes at. It must not
 * be a native one.
 */
static inline unsigned int cp_to_offset(cp_t cp)
{
#if TERM_BITS == 64
    return (unsigned int) ((cp & 0xFFFFFF) >> 2);
#else
    return (unsigned int) ((uint32_t) cp >> 2);
#endif
}

/*
 * @brief Returns the code offset a continuation pointer resumes at, given the
 * module that owns it.
 *
 * @details Equivalent to cp_to_offset() unless the module stores native
 * addresses in the low word (AVM_CP_LOW_IS_NATIVE_PC), in which case the
 * module's code base is what turns the address back into an offset. Callers
 * that already hold the module should prefer this over cp_to_offset().
 */
static inline unsigned int cp_to_offset_in_module(cp_t cp, const Module *mod)
{
#ifdef AVM_CP_LOW_IS_NATIVE_PC
    if (mod->native_code != NULL) {
        return (unsigned int) ((uintptr_t) (uint32_t) cp - (uintptr_t) mod->native_code);
    }
#else
    (void) mod;
#endif
    return cp_to_offset(cp);
}

/*
 * @brief Tells whether a continuation pointer is the process-termination sentinel.
 */
static inline bool cp_is_terminate(cp_t cp)
{
    return ((int64_t) cp) == -1;
}

/**
 * @brief Builds the catch term installing an exception handler at a label.
 *
 * @details Exception handlers are identified on the stack by a catch id rather
 * than by a (module index, label) pair, so that neither the number of modules
 * nor the number of labels per module is capped by how the two would have to
 * share the bits of a 32-bit term.
 *
 * @param mod the module the handler belongs to
 * @param label the label of the handler
 * @return the catch term to store in the stack slot of the try/catch
 */
static inline term module_term_from_catch_label(const Module *mod, unsigned int label)
{
    return term_from_catch_id(mod->catch_labels_base + label);
}

static inline uint32_t module_get_fun_freeze(const Module *this_module, int fun_index)
{
    const uint8_t *table_data = (const uint8_t *) this_module->fun_table;
    int funs_count = READ_32_UNALIGNED(table_data + 8);

    if (UNLIKELY(fun_index >= funs_count)) {
        AVM_ABORT();
    }

    // fun atom index
    // arity
    // label
    // index
    uint32_t n_freeze = READ_32_UNALIGNED(table_data + fun_index * 24 + 16 + 12);
    // ouniq

    return n_freeze;
}

static inline uint32_t module_get_funs_count(const Module *this_module)
{
    // a module without funs has no FunT chunk
    if (IS_NULL_PTR(this_module->fun_table)) {
        return 0;
    }
    const uint8_t *table_data = (const uint8_t *) this_module->fun_table;
    return READ_32_UNALIGNED(table_data + 8);
}

static inline void module_get_fun_arity_old_index_uniq(const Module *this_module, int fun_index, uint32_t *arity, uint32_t *index, uint32_t *uniq)
{
    const uint8_t *table_data = (const uint8_t *) this_module->fun_table;
    int funs_count = READ_32_UNALIGNED(table_data + 8);
    UNUSED(funs_count);

    assert(fun_index < funs_count);
    UNUSED(funs_count);

    // fun atom index
    *arity = READ_32_UNALIGNED(table_data + fun_index * 24 + 4 + 12);
    // label
    *index = READ_32_UNALIGNED(table_data + fun_index * 24 + 12 + 12);
    // n_freeze
    *uniq = READ_32_UNALIGNED(table_data + fun_index * 24 + 20 + 12);
}

static inline void module_get_fun(const Module *this_module, int fun_index, uint32_t *label, uint32_t *arity, uint32_t *n_freeze)
{
    const uint8_t *table_data = (const uint8_t *) this_module->fun_table;
    int funs_count = READ_32_UNALIGNED(table_data + 8);

    if (UNLIKELY(fun_index >= funs_count)) {
        AVM_ABORT();
    }

    // fun atom index
    *arity = READ_32_UNALIGNED(table_data + fun_index * 24 + 4 + 12);
    *label = READ_32_UNALIGNED(table_data + fun_index * 24 + 8 + 12);
    // index
    *n_freeze = READ_32_UNALIGNED(table_data + fun_index * 24 + 16 + 12);
    // ouniq
}

static inline const uint8_t *module_get_str(Module *mod, size_t offset, size_t *remaining)
{
    if (offset >= mod->str_table_len) {
        return NULL;
    }
    *remaining = mod->str_table_len - offset;
    return ((const uint8_t *) mod->str_table) + 8 + offset;
}

/*
 * @brief Get the function name and arity of a function from a label.
 *
 * @details This function is used to get the function name and arity from a
 * given label inside the function. It is based the property of labels are
 * being allocated monotonously within functions.
 * @param mod the module
 * @param label the current label used to look up the function/arity
 * @param function_name (output) the function name, as an AtomString.
 * @param arity (output) the function arity
 */
bool module_get_function_from_label(Module *this_module, int label, atom_index_t *function_name, int *arity);

/**
 * @brief Get the entry point to native code for a given exported label
 *
 * @details This function is used to call native code.
 * @param module the module
 * @param exported_label label to get the native entry point to
 * @return the native entry point
 */
ModuleNativeEntryPoint module_get_native_entry_point(Module *module, int exported_label);

/*
 * @brief Insert the instruction offset for a given module at a line reference instruction.
 *
 * @details This function is used when loading a module.  When a line instruction is
 * scanned, this function is used to record the instruction offset at which the line
 * instruction occurred.
 *
 * Note that if the module (BEAM file) does not contain a Line chunk, then this function
 * is a no-op.
 *
 * @param mod the module
 * @param line_refs the list of line references to append to
 * @param line_ref the line reference (index)
 * @param offset the instruction offset at which the line instruction occurred.
 */
void module_insert_line_ref_offset(Module *mod, struct ListHead *line_refs, uint32_t line_ref, int offset);

/*
 * @brief Find the latest line reference (index) before or at which the instruction offset
 * occurs.
 *
 * @details This function searches for the most recent line instruction scanned during
 * code loading at or before the specified instruction offset.  This function is used to
 * locate the line number from a continuation pointer in a stack trace.
 *
 * @param mod the module
 * @param offset
 * @param line on output the line number or 0 for the undefined location
 * @param filename_len on output the length of the filename or NULL if it's default "module.erl"
 * @param filename on output the filename or NULL if it's module.erl. Can be NULL.
 * @return \c true if the line was found
 */
bool module_find_line(Module *mod, size_t offset, uint32_t *line, size_t *filename_len, const uint8_t **filename);

/**
 * @brief Resolve a line_ref (the raw operand of an OP_LINE/OP_EXECUTABLE_LINE
 * instruction, an index into the module's Line chunk -- not a source line
 * number itself) to the actual source line number.
 *
 * @param mod the module
 * @param line_ref the raw line_ref decoded from the instruction
 * @param out_line on output, the resolved source line number, or 0 if
 * line_ref is 0 (undefined location) or the module has no Line chunk
 * @return \c true if line_ref was resolved (including the "undefined" case)
 */
bool module_resolve_line_ref(Module *mod, uint16_t line_ref, uint32_t *out_line);

/**
 * @return true if the module has line information, false, otherwise.
 */
static inline bool module_has_line_chunk(Module *mod)
{
    return mod->line_refs_table != NULL;
}

/*
 * @brief Get the module, offset, label and label offset from module start from a continuation pointer.
 *
 * @param cp continuation pointer to parse
 * @param current module where a native cp is likely to be, to find it faster.
 * Can be any module or NULL.
 * @param cp_mod if not null, set to found module, or to NULL if cp is not in any
 * module, in which case nothing else is set. This is not possible for an encoded
 * one.
 * @param label if not null, set to found label
 * @param l_off if not null, set to offset of cp from resolved label
 * @param mod_offset if not null, set to offset of cp from module start
 * @param global the global context
 */
void module_cp_to_label_offset(cp_t cp, Module *current, Module **cp_mod, int *label, size_t *l_off, size_t *mod_offset, GlobalContext *global);

/**
 * @brief Get the offset of a given label from the beginning of the code, emulated or native
 *
 * @param mod the module
 * @param label the label to get the offset of
 * @return the offset to the label code
 */
uint32_t module_label_code_offset(Module *mod, int label);

/**
 * @brief set native code for given module, typically after it is jit-compiled
 *
 * @param mod the module to set native code for
 * @param labels_count number of labels
 * @param entry_point the native entry point
 * @param global the global context
 */
void module_set_native_code(Module *mod, uint32_t labels_count, ModuleNativeEntryPoint entry_point, GlobalContext *global);

#ifdef JIT_CONSTANTS_BEFORE_CODE
/**
 * @brief Move the constants of a module just before its native code
 *
 * @details To be called before `module_set_native_code`, with the module locked
 * if other processes can use it. The previous ones are not freed until the module
 * is destroyed, as other threads can be reading them.
 * @param mod the module
 * @param entry_point the native code, mapped with room for the constants
 * @return \c false if there is not enough room
 */
bool module_move_constants_before_code(Module *mod, ModuleNativeEntryPoint entry_point);

/**
 * @brief Set the constants that depend on the index of a module, that native
 * code reads: see struct ModuleCodeConstants
 *
 * @param mod the module, which has an index
 * @param entry_point its native code, that does not run yet
 */
void module_set_code_constants(Module *mod, ModuleNativeEntryPoint entry_point);
#endif

#if !defined(AVM_NO_JIT) && !defined(AVM_NO_EMU)

enum ModuleExecutionMode
{
    ModuleExecutionModeUnknown = 0,
    ModuleExecutionModeEmu = 1,
    ModuleExecutionModeNative = 2
};

/**
 * @brief Pin a module to emulated execution before the emulator enters it.
 *
 * @details Called by the emulator right before it starts executing a
 * module's bytecode. Once a module ran in the emulator, live frames hold
 * bytecode offsets in their continuation pointers, so a later publication of
 * native code would corrupt every return into the module: publication
 * (nif_code_server_set_native_code) is refused for emulator-pinned modules.
 * Conversely, if native code was published first, the module is pinned
 * native and the emulator must not enter it.
 *
 * @param mod the module the emulator is about to execute
 * @return false if the module is now pinned to emulated execution (the
 * caller proceeds in the emulator); true if native code won the race and the
 * caller must dispatch to the module's native entry point instead
 */
bool module_enter_emu(Module *mod);

/**
 * @brief Tells whether a module is pinned to emulated execution.
 */
static inline bool module_is_pinned_emu(const Module *mod)
{
    return mod->execution_mode == ModuleExecutionModeEmu;
}

#endif

#ifdef __cplusplus
}
#endif

#endif
