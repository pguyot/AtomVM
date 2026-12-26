/*
 * This file is part of AtomVM.
 *
 * Copyright 2018,2019 Davide Bettio <davide@uninstall.it>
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

#include "term.h"

#include "atom.h"
#include "atom_table.h"
#include "context.h"
#include "defaultatoms.h"
#include "interop.h"
#include "intn.h"
#include "module.h"
#include "tempstack.h"
#include "termmap_champ.h"
#include "utils.h"

#include <assert.h>
#include <ctype.h>
#include <inttypes.h>
#include <math.h>
#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

// intn doesn't depend on term
_Static_assert(
    (int) TermPositiveInteger == (int) IntNPositiveInteger, "term/intn definition mismatch");
_Static_assert(
    (int) TermNegativeInteger == (int) IntNNegativeInteger, "term/intn definition mismatch");

// Make sure avm_int_t can always fit into size_t
_Static_assert(SIZE_MAX >= AVM_INT_MAX, "SIZE_MAX < AVM_INT_MAX is an unsupported configuration.");

// Fields of a local fun. A fun decoded by binary_to_term when its module was
// not loaded keeps the module name, arity, old index and old uniq in the fun,
// followed by the free variables, instead of a pointer to the module.
struct LocalFun
{
    term module_name;
    uint32_t index;
    uint32_t old_index;
    uint32_t old_uniq;
    uint32_t num_freeze;
    const term *freeze;
};

static void term_get_local_fun(const term *boxed_value, struct LocalFun *fun)
{
    fun->index = term_to_int32(boxed_value[2]);
    if (term_is_atom(boxed_value[1])) {
        fun->module_name = boxed_value[1];
        fun->old_index = term_to_int32(boxed_value[4]);
        fun->old_uniq = term_to_int32(boxed_value[5]);
        fun->num_freeze = term_get_size_from_boxed_header(boxed_value[0]) - 5;
        fun->freeze = boxed_value + 6;
    } else {
        const Module *fun_module = (const Module *) boxed_value[1];
        uint32_t arity;
        fun->module_name = module_get_name(fun_module);
        module_get_fun_arity_old_index_uniq(fun_module, fun->index, &arity, &fun->old_index, &fun->old_uniq);
        fun->num_freeze = module_get_fun_freeze(fun_module, fun->index);
        fun->freeze = boxed_value + 3;
    }
}

enum TermTypeIndex
{
    TERM_TYPE_INDEX_INVALID = 0,
    TERM_TYPE_INDEX_INTEGER = 1,
    TERM_TYPE_INDEX_FLOAT = 2,
    TERM_TYPE_INDEX_ATOM = 3,
    TERM_TYPE_INDEX_REFERENCE = 4,
    TERM_TYPE_INDEX_FUNCTION = 5,
    TERM_TYPE_INDEX_PORT = 6,
    TERM_TYPE_INDEX_PID = 7,
    TERM_TYPE_INDEX_TUPLE = 8,
    TERM_TYPE_INDEX_RECORD = 9,
    TERM_TYPE_INDEX_MAP = 10,
    TERM_TYPE_INDEX_NIL = 11,
    TERM_TYPE_INDEX_NON_EMPTY_LIST = 12,
    TERM_TYPE_INDEX_BINARY = 13,
};

struct FprintfFun
{
    PrinterFun base;
    FILE *stream;
};

struct SnprintfFun
{
    PrinterFun base;
    int size;
    char *buf;
};

const term empty_tuple = 0;

int fprintf_printer(PrinterFun *fun, const char *fmt, ...)
{
    int ret;

    va_list args;
    va_start(args, fmt);

    FILE *stream = CONTAINER_OF(fun, struct FprintfFun, base)->stream;
    ret = vfprintf(stream, fmt, args);

    va_end(args);

    return ret;
}

int snprintf_printer(PrinterFun *fun, const char *fmt, ...)
{
    int ret;

    va_list args;
    va_start(args, fmt);

    struct SnprintfFun *snpf = CONTAINER_OF(fun, struct SnprintfFun, base);
    ret = vsnprintf(snpf->buf, snpf->size, fmt, args);
    snpf->buf += ret;
    snpf->size -= ret;

    va_end(args);

    return ret;
}

void term_display(FILE *fd, term t, const Context *ctx)
{
    term_fprint(fd, t, ctx->global);
}

int term_fprint(FILE *stream, term t, const GlobalContext *global)
{
    struct FprintfFun fprintf_fun = {
        .base = {
            .print = fprintf_printer },
        .stream = stream
    };

    return term_funprint(&fprintf_fun.base, t, global);
}

int term_snprint(char *buf, size_t size, term t, const GlobalContext *global)
{
    struct SnprintfFun snprintf_fun = {
        .base = {
            .print = snprintf_printer },
        .buf = buf,
        .size = size
    };

    return term_funprint(&snprintf_fun.base, t, global);
}

int term_funprint(PrinterFun *fun, term t, const GlobalContext *global)
{
    if (term_is_atom(t)) {
        atom_index_t atom_index = term_to_atom_index(t);
        size_t atom_len;
        const uint8_t *atom_data = atom_table_get_atom_string(global->atom_table, atom_index, &atom_len);
        return fun->print(fun, "%.*s", (int) atom_len, atom_data);

    } else if (term_is_integer(t)) {
        avm_int_t iv = term_to_int(t);
        return fun->print(fun, AVM_INT_FMT, iv);

    } else if (term_is_nil(t)) {
        return fun->print(fun, "[]");

    } else if (term_is_nonempty_list(t)) {
        int is_printable = 1;
        term list_item = t;
        while (term_is_nonempty_list(list_item)) {
            term head = term_get_list_head(list_item);
            is_printable = is_printable && term_is_uint8(head) && isprint(term_to_uint8(head));
            list_item = term_get_list_tail(list_item);
        }
        // improper lists are not printable
        if (!term_is_nil(list_item)) {
            is_printable = 0;
        }

        if (is_printable) {
            int ok;
            char *printable = interop_list_to_string(t, &ok);
            if (LIKELY(ok)) {
                int ret = fun->print(fun, "\"%s\"", printable);
                free(printable);
                return ret;
            } else {
                return fun->print(fun, "???");
            }

        } else {
            int ret = fun->print(fun, "[");
            if (UNLIKELY(ret < 0)) {
                return ret;
            }
            int display_separator = 0;
            while (term_is_nonempty_list(t)) {
                if (display_separator) {
                    ret += fun->print(fun, ",");
                } else {
                    display_separator = 1;
                }

                int printed = term_funprint(fun, term_get_list_head(t), global);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
                t = term_get_list_tail(t);
            }
            if (!term_is_nil(t)) {
                int printed = fun->print(fun, "|");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;

                printed = term_funprint(fun, t, global);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            int printed = fun->print(fun, "]");
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
            return ret;
        }
    } else if (term_is_local_pid(t)) {
        int32_t process_id = term_to_local_process_id(t);
        return fun->print(fun, "<0.%" PRIu32 ".0>", process_id);

    } else if (term_is_external_pid(t)) {
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint32_t number = term_get_external_pid_process_id(t);
        uint32_t serial = term_get_external_pid_serial(t);
        // creation is not printed
        return fun->print(fun, "<%" PRIu32 ".%" PRIu32 ".%" PRIu32 ">", node_atom_index, number, serial);

    } else if (term_is_local_port(t)) {
        // Update also PORT_AS_CSTRING_LEN when changing this format string
        int32_t process_id = term_to_local_process_id(t);
        return fun->print(fun, "#Port<0.%" PRIu32 ">", process_id);

    } else if (term_is_external_port(t)) {
        // Update also PORT_AS_CSTRING_LEN when changing this format string
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint64_t number = term_get_external_port_number(t);
        // creation is not printed
        return fun->print(fun, "#Port<%" PRIu32 ".%" PRIu64 ">", node_atom_index, number);

    } else if (term_is_function(t)) {
        const term *boxed_value = term_to_const_term_ptr(t);

        if (term_is_external_fun(t)) {
            term module_atom = boxed_value[1];
            term function_atom = boxed_value[2];
            int arity = term_to_int(boxed_value[3]);

            atom_index_t module_atom_index = term_to_atom_index(module_atom);
            size_t module_name_len;
            const uint8_t *module_name = atom_table_get_atom_string(global->atom_table, module_atom_index, &module_name_len);

            atom_index_t function_atom_index = term_to_atom_index(function_atom);
            size_t function_name_len;
            const uint8_t *function_name = atom_table_get_atom_string(global->atom_table, function_atom_index, &function_name_len);

            // fun m:f/a
            int ret = fun->print(fun, "fun %.*s:%.*s/%i", (int) module_name_len, module_name,
                (int) function_name_len, function_name, arity);
            return ret;

        } else {
            struct LocalFun local_fun;
            term_get_local_fun(boxed_value, &local_fun);

            atom_index_t module_atom_index = term_to_atom_index(local_fun.module_name);
            size_t module_name_len;
            const uint8_t *module_name = atom_table_get_atom_string(global->atom_table, module_atom_index, &module_name_len);
            int ret = fun->print(fun, "#Fun<%.*s.%" PRIu32 ".%" PRIu32 ">", (int) module_name_len,
                module_name, local_fun.old_index, local_fun.old_uniq);
            return ret;
        }

    } else if (term_is_record(t)) {
        const struct RecordDef *def = term_get_record_def(t);
        atom_index_t mod_idx = term_to_atom_index(def->module);
        atom_index_t name_idx = term_to_atom_index(def->name);
        size_t mod_len = 0;
        const uint8_t *mod_str = atom_table_get_atom_string(global->atom_table, mod_idx, &mod_len);
        size_t name_len = 0;
        const uint8_t *name_str = atom_table_get_atom_string(global->atom_table, name_idx, &name_len);
        int ret = fun->print(fun, "#%.*s:%.*s{",
            (int) mod_len, mod_str, (int) name_len, name_str);
        if (UNLIKELY(ret < 0)) {
            return ret;
        }
        size_t num_fields = term_get_record_num_fields(t);
        for (size_t i = 0; i < num_fields; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            atom_index_t key_idx = term_to_atom_index(def->fields[i].name);
            size_t key_len = 0;
            const uint8_t *key_str = atom_table_get_atom_string(global->atom_table, key_idx, &key_len);
            int printed = fun->print(fun, "%.*s=", (int) key_len, key_str);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
            printed = term_funprint(fun, term_get_record_value(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }
        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_tuple(t)) {
        int ret = fun->print(fun, "{");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        int tuple_size = term_get_tuple_arity(t);
        for (int i = 0; i < tuple_size; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
            int printed = term_funprint(fun, term_get_tuple_element(t, i), global);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }

        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_map(t)) {
        int ret = fun->print(fun, "#{");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        int map_size = term_get_map_size(t);
        // A hash-backed map's positional accessors each cost a walk and yield
        // hash order, so print from one sorted materialisation instead.
        term *entries = NULL;
        if (map_size > 0 && term_is_map_hash(t)) {
            // Sorting compares keys, and term_compare may fill the atom
            // table's comparison cache, hence the cast off a printer's const.
            entries = term_map_sorted_array(t, (GlobalContext *) global);
            if (IS_NULL_PTR(entries)) {
                return -1;
            }
        }
        for (int i = 0; i < map_size; i++) {
            if (i != 0) {
                int printed = fun->print(fun, ",");
                if (UNLIKELY(printed < 0)) {
                    free(entries);
                    return printed;
                }
                ret += printed;
            }
            int printed = term_funprint(
                fun, entries ? entries[2 * i] : term_get_map_key(t, i), global);
            if (UNLIKELY(printed < 0)) {
                free(entries);
                return printed;
            }
            ret += printed;

            printed = fun->print(fun, "=>");
            if (UNLIKELY(printed < 0)) {
                free(entries);
                return printed;
            }
            ret += printed;

            printed = term_funprint(
                fun, entries ? entries[2 * i + 1] : term_get_map_value(t, i), global);
            if (UNLIKELY(printed < 0)) {
                free(entries);
                return printed;
            }
            ret += printed;
        }
        free(entries);

        int printed = fun->print(fun, "}");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_bitstring(t)) {
        int len = term_binary_size(t);
        const unsigned char *binary_data = (const unsigned char *) term_binary_data(t);
        uint8_t trailing_bits = (uint8_t) (term_bit_size(t) % 8);

        // The empty binary has no printable form: OTP prints <<>>, not <<"">>.
        int is_printable = (trailing_bits == 0) && (len > 0);
        for (int i = 0; i < len; i++) {
            if (!isprint(binary_data[i])) {
                is_printable = 0;
                break;
            }
        }

        int ret = fun->print(fun, "<<");
        if (UNLIKELY(ret < 0)) {
            return ret;
        }

        if (is_printable) {
            int printed = fun->print(fun, "\"%.*s\"", len, binary_data);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;

        } else {
            int display_separator = 0;
            for (int i = 0; i < len; i++) {
                if (display_separator) {
                    int printed = fun->print(fun, ",");
                    if (UNLIKELY(printed < 0)) {
                        return printed;
                    }
                    ret += printed;
                } else {
                    display_separator = 1;
                }

                uint8_t c = (uint8_t) binary_data[i];
                int printed = fun->print(fun, "%i", (int) c);
                if (UNLIKELY(printed < 0)) {
                    return printed;
                }
                ret += printed;
            }
        }
        if (trailing_bits != 0) {
            uint8_t trailing_value = (uint8_t) (binary_data[len] >> (8 - trailing_bits));
            int printed = fun->print(fun, "%s%u:%u", len != 0 ? "," : "",
                (unsigned int) trailing_value, (unsigned int) trailing_bits);
            if (UNLIKELY(printed < 0)) {
                return printed;
            }
            ret += printed;
        }
        int printed = fun->print(fun, ">>");
        if (UNLIKELY(printed < 0)) {
            return printed;
        }
        ret += printed;
        return ret;

    } else if (term_is_resource_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        struct RefcBinary *refc_binary = term_resource_refc_binary_ptr(t);
        uint64_t resource_type_ptr = (uintptr_t) refc_binary->resource_type;
        uint64_t resource_ptr = (uintptr_t) refc_binary->data;
        return fun->print(fun, "#Ref<0.%" PRIu32 ".%" PRIu32 ".%" PRIu32 ".%" PRIu32 ">", (uint32_t) (resource_type_ptr >> 32), (uint32_t) resource_type_ptr, (uint32_t) (resource_ptr >> 32), (uint32_t) resource_ptr);

    } else if (term_is_process_reference(t)) {
        int32_t process_id = term_process_ref_to_process_id(t);
        uint64_t ref_ticks = term_to_ref_ticks(t);

        // Update also REF_AS_CSTRING_LEN when changing this format string
        return fun->print(fun, "#Ref<%" PRId32 ".%" PRIu32 ".%" PRIu32 ">", process_id, (uint32_t) (ref_ticks >> 32), (uint32_t) ref_ticks);
    } else if (term_is_local_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        uint64_t ref_ticks = term_to_ref_ticks(t);
        return fun->print(fun, "#Ref<0.%" PRIu32 ".%" PRIu32 ">", (uint32_t) (ref_ticks >> 32), (uint32_t) ref_ticks);

    } else if (term_is_external_reference(t)) {
        // Update also REF_AS_CSTRING_LEN when changing this format string
        uint32_t node_atom_index = term_to_atom_index(term_get_external_node(t));
        uint32_t len = term_get_external_reference_len(t);
        const uint32_t *data = term_get_external_reference_words(t);
        // creation is not printed
        int ret = fun->print(fun, "#Ref<%" PRIu32, node_atom_index);
        for (int i = len - 1; i >= 0; i--) {
            ret += fun->print(fun, ".%" PRIu32, data[i]);
        }
        ret += fun->print(fun, ">");
        return ret;

    } else if (term_is_boxed_integer(t)) {
        int size = term_boxed_size(t);
        switch (size) {
            case 1:
                return fun->print(fun, AVM_INT_FMT, term_unbox_int(t));

#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
            case 2:
                return fun->print(fun, AVM_INT64_FMT, term_unbox_int64(t));
#endif
            default: {
                const intn_digit_t *intn_data;
                size_t intn_data_len;
                intn_integer_sign_t sign;
                term_to_bigint(t, &intn_data, &intn_data_len, &sign);
                size_t unused_s_len;
                char *s = intn_to_string(intn_data, intn_data_len, sign, 10, &unused_s_len);
                if (IS_NULL_PTR(s)) {
                    return -1;
                }
                int print_res = fun->print(fun, "%s", s);
                free(s);
                return print_res;
            }
        }

    } else if (term_is_float(t)) {
        avm_float_t f = term_to_float(t);
        return fun->print(fun, AVM_FLOAT_FMT, f);

    } else {
        return fun->print(fun, "Unknown term type: %" TERM_U_FMT, t);
    }
}

static enum TermTypeIndex term_type_to_index(term t)
{
    switch (t & TERM_PRIMARY_MASK) {
        case TERM_PRIMARY_CP:
            // invalid term
            return TERM_TYPE_INDEX_INVALID;
        case TERM_PRIMARY_LIST:
            return TERM_TYPE_INDEX_NON_EMPTY_LIST;
        case TERM_PRIMARY_BOXED: {
            const term *boxed_value = term_to_const_term_ptr(t);

            switch (boxed_value[0] & TERM_BOXED_TAG_MASK) {
                case TERM_BOXED_TUPLE:
                    return TERM_TYPE_INDEX_TUPLE;
                case TERM_BOXED_RECORD:
                    return TERM_TYPE_INDEX_RECORD;
                case TERM_BOXED_POSITIVE_INTEGER:
                    return TERM_TYPE_INDEX_INTEGER;
                case TERM_BOXED_NEGATIVE_INTEGER:
                    return TERM_TYPE_INDEX_INTEGER;
                case TERM_BOXED_REF:
                    return TERM_TYPE_INDEX_REFERENCE;
                case TERM_BOXED_FUN:
                    return TERM_TYPE_INDEX_FUNCTION;
                case TERM_BOXED_FLOAT:
                    return TERM_TYPE_INDEX_FLOAT;
                case TERM_BOXED_REFC_BINARY:
                case TERM_BOXED_HEAP_BINARY:
                case TERM_BOXED_SUB_BINARY:
                    return TERM_TYPE_INDEX_BINARY;
                case TERM_BOXED_MAP:
                    return TERM_TYPE_INDEX_MAP;
                case TERM_BOXED_EXTERNAL_PID:
                    return TERM_TYPE_INDEX_PID;
                case TERM_BOXED_EXTERNAL_PORT:
                    return TERM_TYPE_INDEX_PORT;
                case TERM_BOXED_EXTERNAL_REF:
                    return TERM_TYPE_INDEX_REFERENCE;
                default:
                    UNREACHABLE();
            }
        } break;
        case TERM_PRIMARY_IMMED:
            switch (t & TERM_IMMED_TAG_MASK) {
                case TERM_PID_TAG:
                    return TERM_TYPE_INDEX_PID;
                case TERM_PORT_TAG:
                    return TERM_TYPE_INDEX_PORT;
                case TERM_IMMED2_TAG: {
                    switch (t & TERM_IMMED2_TAG_MASK) {
                        case TERM_IMMED2_ATOM:
                            return TERM_TYPE_INDEX_ATOM;
                        case TERM_NIL:
                            return TERM_TYPE_INDEX_NIL;
                        default:
                            UNREACHABLE();
                    }
                }
                case TERM_INTEGER_TAG:
                    return TERM_TYPE_INDEX_INTEGER;
                default:
                    UNREACHABLE();
            }
        default:
            UNREACHABLE();
    }
}

#define BEGIN_MAP_KEY TERM_RESERVED_MARKER(1)
#define END_MAP_KEY TERM_RESERVED_MARKER(0)

#define CMP_POP_AND_CONTINUE()               \
    other = temp_stack_pop(&temp_stack);     \
    if (other == BEGIN_MAP_KEY) {            \
        map_key_nesting++;                   \
        other = temp_stack_pop(&temp_stack); \
    } else if (other == END_MAP_KEY) {       \
        map_key_nesting--;                   \
        other = temp_stack_pop(&temp_stack); \
    }                                        \
    t = temp_stack_pop(&temp_stack);

// Equality-only comparison of two maps of the same size. Flat operands keep
// their keys in term_compare(TermCompareExact) order, so they are walked by
// index; two hash operands are walked in parallel by termmap_champ_equal, and a
// mixed pair looks each of the flat map's keys up in the trie. All three stop
// at the first differing pair -- unlike the ordering path,
// which materialises every key and value on the temp stack before comparing
// anything. Element pairs go to the generic comparator with plain
// TermCompareExact, exactly like the delegation below, so a nested map cannot
// recurse back into this walk and grow the C stack without bound.
//
// TermCompareMemoryAllocFail is returned when the pair is not answerable here,
// so the caller falls back to the generic comparator.
static TermCompareResult map_exact_equals(term t, term other, int size, GlobalContext *global)
{
    bool t_hash = term_is_map_hash(t);
    bool other_hash = term_is_map_hash(other);
    if (t_hash && other_hash) {
        switch (termmap_champ_equal(
            term_get_map_hash_root(t), term_get_map_hash_root(other), global, true)) {
            case 1:
                return TermEquals;
            case 0:
                return TermLessThan;
            default:
                return TermCompareMemoryAllocFail;
        }
    }
    if (t_hash || other_hash) {
        // One of each: the two representations order their entries differently,
        // so walk the flat one and look each key up in the trie.
        term flat = t_hash ? other : t;
        term root = term_get_map_hash_root(t_hash ? t : other);
        const term *keys = term_to_const_term_ptr(term_get_map_keys(flat)) + 1;
        const term *values = term_to_const_term_ptr(flat) + term_get_map_value_offset();
        for (int i = 0; i < size; i++) {
            term v = termmap_champ_get(root, keys[i], global);
            if (term_is_invalid_term(v)) {
                return TermLessThan;
            }
            if (v != values[i]
                && term_compare(v, values[i], TermCompareExact, global) != TermEquals) {
                return TermLessThan;
            }
        }
        return TermEquals;
    }
    for (int i = 0; i < size; i++) {
        term tk = term_get_map_key(t, i);
        term ok = term_get_map_key(other, i);
        if (tk != ok && term_compare(tk, ok, TermCompareExact, global) != TermEquals) {
            return TermLessThan;
        }
        term tv = term_get_map_value(t, i);
        term ov = term_get_map_value(other, i);
        if (tv != ov && term_compare(tv, ov, TermCompareExact, global) != TermEquals) {
            return TermLessThan;
        }
    }
    return TermEquals;
}

// Structural exact-equality walk for TermCompareExact | TermCompareEqualOnly:
// no ordering, so no type-index dispatch and no atom table. Immediates are
// equal only to themselves, lists and same-header tuples are walked inline,
// and the remaining boxed pairs (binaries, floats, big integers, maps, funs,
// external terms) are delegated per pair to the generic comparator.
static NOINLINE TermCompareResult term_exact_equals_general(term t, term other, GlobalContext *global);

// An answer that is certain, or ExactEqualsUndecided.
typedef enum
{
    ExactEqualsDifferent,
    ExactEqualsSame,
    ExactEqualsUndecided
} ExactEqualsAnswer;

static inline ExactEqualsAnswer exact_equals_shallow_answer(term t, term other)
{
    bool equal;
    if (!term_exact_equals_shallow(t, other, &equal)) {
        return ExactEqualsUndecided;
    }
    return equal ? ExactEqualsSame : ExactEqualsDifferent;
}

// How many elements of a tuple or of a list are compared by the functions below:
// as many as term_exact_equals_shallow does. This bounds what is lost if the
// general walk is needed after all.
#define EXACT_EQUALS_ONE_LEVEL_MAX 8

// Two lists that are not the same word.
static ExactEqualsAnswer exact_equals_lists_one_level(term t, term other)
{
    ExactEqualsAnswer answer = ExactEqualsSame;
    for (int i = 0; i < EXACT_EQUALS_ONE_LEVEL_MAX; i++) {
        const term *t_ptr = term_get_list_ptr(t);
        const term *other_ptr = term_get_list_ptr(other);
        ExactEqualsAnswer head
            = exact_equals_shallow_answer(t_ptr[LIST_HEAD_INDEX], other_ptr[LIST_HEAD_INDEX]);
        if (head == ExactEqualsDifferent) {
            return ExactEqualsDifferent;
        }
        if (head == ExactEqualsUndecided) {
            // The lists can still differ further
            answer = ExactEqualsUndecided;
        }
        t = t_ptr[LIST_TAIL_INDEX];
        other = other_ptr[LIST_TAIL_INDEX];
        if (t == other) {
            return answer;
        }
        if (((t ^ other) & TERM_PRIMARY_MASK) != 0
            || (t & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
            // One list is longer, or the tails are two distinct immediates
            return ExactEqualsDifferent;
        }
        if (!term_is_nonempty_list(t)) {
            return ExactEqualsUndecided;
        }
    }
    return ExactEqualsUndecided;
}

// Most pairs that term_exact_equals_shallow leaves are decided one level below:
// {b_local, {b_literal, Name}, Arity}, or {Op, [{b_var, N} | _]}. This looks at
// the elements of the elements, without recursion. The terms are both boxed or
// both lists, and are not the same word.
static NOINLINE ExactEqualsAnswer exact_equals_one_level(term t, term other)
{
    if (term_is_nonempty_list(t)) {
        return exact_equals_lists_one_level(t, other);
    }
    const term *t_ptr = term_to_const_term_ptr(t);
    const term *other_ptr = term_to_const_term_ptr(other);
    if (t_ptr[0] != other_ptr[0] || (t_ptr[0] & TERM_BOXED_TAG_MASK) != TERM_BOXED_TUPLE) {
        return ExactEqualsUndecided;
    }
    size_t arity = term_get_size_from_boxed_header(t_ptr[0]);
    ExactEqualsAnswer answer = ExactEqualsSame;
    if (arity > EXACT_EQUALS_ONE_LEVEL_MAX) {
        arity = EXACT_EQUALS_ONE_LEVEL_MAX;
        answer = ExactEqualsUndecided;
    }
    for (size_t i = 1; i <= arity; i++) {
        term a = t_ptr[i];
        term b = other_ptr[i];
        if (a == b) {
            continue;
        }
        ExactEqualsAnswer element = term_is_nonempty_list(a) && term_is_nonempty_list(b)
            ? exact_equals_lists_one_level(a, b)
            : exact_equals_shallow_answer(a, b);
        if (element == ExactEqualsDifferent) {
            return ExactEqualsDifferent;
        }
        if (element == ExactEqualsUndecided) {
            // The tuples can still differ further
            answer = ExactEqualsUndecided;
        }
    }
    return answer;
}

// The general walk pushes all the elements on its stack, and is only for the
// pairs that are not decided one level below. It is called from here and not from
// the function above, which would keep its frame on the C stack.
static inline TermCompareResult term_exact_equals_compound(term t, term other, GlobalContext *global)
{
    ExactEqualsAnswer answer = exact_equals_one_level(t, other);
    if (answer != ExactEqualsUndecided) {
        return answer == ExactEqualsSame ? TermEquals : TermLessThan;
    }
    return term_exact_equals_general(t, other, global);
}

static inline TermCompareResult term_exact_equals(term t, term other, GlobalContext *global)
{
    // Stackless prefix for the dominant shallow cases (the Erlang compiler
    // compares #b_var{}-style records constantly): identical terms, distinct
    // immediates/tags, and flat tuples whose element pairs resolve to
    // identical-or-immediate. Shared with the callers that run it inline
    // before deciding to call here at all (see term_exact_equals_shallow).
    ExactEqualsAnswer answer = exact_equals_shallow_answer(t, other);
    if (answer != ExactEqualsUndecided) {
        return answer == ExactEqualsSame ? TermEquals : TermLessThan;
    }
    return term_exact_equals_compound(t, other, global);
}

static NOINLINE TermCompareResult term_exact_equals_general(term t, term other, GlobalContext *global)
{
    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }
    if (UNLIKELY(temp_stack_push(&temp_stack, t) != TempStackOk)) {
        temp_stack_destroy(&temp_stack);
        return TermCompareMemoryAllocFail;
    }
    if (UNLIKELY(temp_stack_push(&temp_stack, other) != TempStackOk)) {
        temp_stack_destroy(&temp_stack);
        return TermCompareMemoryAllocFail;
    }

    TermCompareResult result = TermEquals;

    while (!temp_stack_is_empty(&temp_stack)) {
        if (t == other) {
            other = temp_stack_pop(&temp_stack);
            t = temp_stack_pop(&temp_stack);
            continue;
        }
        if (((t ^ other) & TERM_PRIMARY_MASK) != 0) {
            // Distinct primary tags are never exactly equal: boxed integers
            // are normalized, so no boxed term equals an immediate.
            result = TermLessThan;
            break;
        }
        switch (t & TERM_PRIMARY_MASK) {
            case TERM_PRIMARY_IMMED:
                // distinct immediates
                result = TermLessThan;
                goto done;
            case TERM_PRIMARY_LIST: {
                term *t_ptr = term_get_list_ptr(t);
                term *other_ptr = term_get_list_ptr(other);
                if (UNLIKELY(temp_stack_push(&temp_stack, t_ptr[0]) != TempStackOk)
                    || UNLIKELY(temp_stack_push(&temp_stack, other_ptr[0]) != TempStackOk)) {
                    temp_stack_destroy(&temp_stack);
                    return TermCompareMemoryAllocFail;
                }
                t = t_ptr[1];
                other = other_ptr[1];
                continue;
            }
            case TERM_PRIMARY_BOXED: {
                const term *t_ptr = term_to_const_term_ptr(t);
                const term *other_ptr = term_to_const_term_ptr(other);
                term t_header = t_ptr[0];
                term other_header = other_ptr[0];
                if (t_header == other_header
                    && ((t_header & TERM_BOXED_TAG_MASK) == TERM_BOXED_TUPLE)) {
                    int arity = term_get_size_from_boxed_header(t_header);
                    if (arity == 0) {
                        other = temp_stack_pop(&temp_stack);
                        t = temp_stack_pop(&temp_stack);
                        continue;
                    }
                    for (int i = arity; i >= 2; i--) {
                        if (UNLIKELY(temp_stack_push(&temp_stack, t_ptr[i]) != TempStackOk)
                            || UNLIKELY(temp_stack_push(&temp_stack, other_ptr[i]) != TempStackOk)) {
                            temp_stack_destroy(&temp_stack);
                            return TermCompareMemoryAllocFail;
                        }
                    }
                    t = t_ptr[1];
                    other = other_ptr[1];
                    continue;
                }
                term t_tag = t_header & TERM_BOXED_TAG_MASK;
                term other_tag = other_header & TERM_BOXED_TAG_MASK;
                bool t_is_bin = (t_tag == TERM_BOXED_REFC_BINARY)
                    || (t_tag == TERM_BOXED_HEAP_BINARY) || (t_tag == TERM_BOXED_SUB_BINARY);
                bool other_is_bin = (other_tag == TERM_BOXED_REFC_BINARY)
                    || (other_tag == TERM_BOXED_HEAP_BINARY) || (other_tag == TERM_BOXED_SUB_BINARY);
                if (t_tag != other_tag && !(t_is_bin && other_is_bin)) {
                    result = TermLessThan;
                    goto done;
                }
                // Same boxed class with differing headers or a non-tuple tag:
                // delegate this pair to the generic comparator (plain Exact,
                // not EqualOnly, so it is not routed back here). Maps are the
                // dominant case here and the ordering path is O(size) even when
                // the first entry already differs, so answer them directly.
                TermCompareResult pair;
                if (term_is_map(t) && term_is_map(other)) {
                    int t_size = term_get_map_size(t);
                    if (t_size != term_get_map_size(other)) {
                        result = TermLessThan;
                        goto done;
                    }
                    pair = map_exact_equals(t, other, t_size, global);
                    if (pair == TermCompareMemoryAllocFail) {
                        // Not answerable by the direct walk (operands in
                        // different representations, or a trie deeper than the
                        // cursor bound): let the generic comparator handle it.
                        pair = term_compare(t, other, TermCompareExact, global);
                    }
                } else {
                    pair = term_compare(t, other, TermCompareExact, global);
                }
                if (pair == TermEquals) {
                    other = temp_stack_pop(&temp_stack);
                    t = temp_stack_pop(&temp_stack);
                    continue;
                }
                if (UNLIKELY(pair == TermCompareMemoryAllocFail)) {
                    temp_stack_destroy(&temp_stack);
                    return TermCompareMemoryAllocFail;
                }
                result = TermLessThan;
                goto done;
            }
            default:
                UNREACHABLE();
        }
    }

done:
    temp_stack_destroy(&temp_stack);
    return result;
}

// Depth budget for resolving nested compound elements of the tuple fast
// path by C recursion (each level re-enters every scalar fast path). Bounded
// so pathologically deep terms keep the C stack shallow and fall back to the
// temp-stack walker, which recurses on the heap.
#define TERM_COMPARE_INLINE_DEPTH 6

static TermCompareResult term_compare0(term t, term other, TermCompareOpts opts, GlobalContext *global, int depth);
static NOINLINE TermCompareResult term_compare_general(term t, term other, TermCompareOpts opts, GlobalContext *global);

TermCompareResult term_compare(term t, term other, TermCompareOpts opts, GlobalContext *global)
{
    return term_compare0(t, other, opts, global, TERM_COMPARE_INLINE_DEPTH);
}

static TermCompareResult term_compare0(term t, term other, TermCompareOpts opts, GlobalContext *global, int depth)
{
    // Fast paths for the common scalar cases, avoiding the temp-stack machinery
    // below. Identical encodings are always equal (same immediate or same boxed
    // pointer), and two small integers compare numerically. These dominate hot
    // comparison loops (e.g. comparing cells/keys), so handling them inline is a
    // measurable win and is backend-agnostic.
    if (t == other) {
        return TermEquals;
    }
    if (term_is_integer(t) && term_is_integer(other)) {
        avm_int_t t_int = term_to_int(t);
        avm_int_t other_int = term_to_int(other);
        return (t_int > other_int) ? TermGreaterThan : TermLessThan;
    }
    // Before the atom branch below: a caller that only wants equal-or-not has
    // its answer for two distinct atoms already (t != other was checked
    // above, and no two distinct immediates are exactly equal), so ordering
    // them would pay two atom table node lookups for nothing. That is the
    // shape is_eq_exact, is_not_eq_exact and select_val arrive in.
    if ((opts & (TermCompareExact | TermCompareEqualOnly))
        == (TermCompareExact | TermCompareEqualOnly)) {
        return term_exact_equals(t, other, global);
    }
    // Two distinct atoms order by table lookup alone; resolving them here
    // skips the tuple/type-index dispatch below. Atom keys are a large share
    // of map/set probes in compiler-style workloads.
    if (term_is_atom(t) && term_is_atom(other)) {
        int c = atom_table_cmp_using_atom_index(
            global->atom_table, term_to_atom_index(t), term_to_atom_index(other));
        return (c > 0) ? TermGreaterThan : TermLessThan;
    }

    // Ordering fast path for tuples whose differing element is a scalar
    // (integer or atom). The Erlang compiler compares small tagged tuples
    // (e.g. #b_var{}) constantly; resolving them inline avoids the temp-stack
    // setup and the type-dispatch of the general path. Falls through to that
    // path if a differing element is compound (a list/tuple/map/etc.), so deep
    // nesting is still handled without C recursion.
    if (term_is_tuple(t) && term_is_tuple(other)) {
        int sz = term_get_tuple_arity(t);
        int other_sz = term_get_tuple_arity(other);
        if (sz != other_sz) {
            return (sz > other_sz) ? TermGreaterThan : TermLessThan;
        }
        bool resolved = true;
        TermCompareResult tuple_result = TermEquals;
        for (int i = 0; i < sz; i++) {
            term a = term_get_tuple_element(t, i);
            term b = term_get_tuple_element(other, i);
            if (a == b) {
                continue;
            }
            if (term_is_integer(a) && term_is_integer(b)) {
                tuple_result = (term_to_int(a) > term_to_int(b)) ? TermGreaterThan : TermLessThan;
                break;
            }
            if (term_is_atom(a) && term_is_atom(b)) {
                int c = atom_table_cmp_using_atom_index(
                    global->atom_table, term_to_atom_index(a), term_to_atom_index(b));
                tuple_result = (c > 0) ? TermGreaterThan : TermLessThan;
                break;
            }
            // Nested records are pervasive in compiler-style workloads: the
            // first non-identical element pair being compound used to send
            // the WHOLE outer tuple to the temp-stack walker. Recursing on
            // just that element pair re-enters the scalar fast paths one
            // level down; an equal pair (structurally equal, different
            // pointers) lets the scan continue.
            if (depth > 0) {
                TermCompareResult elem = term_compare0(a, b, opts, global, depth - 1);
                if (elem == TermEquals) {
                    continue;
                }
                tuple_result = elem;
                break;
            }
            // Out of inline depth: the full comparator takes over.
            resolved = false;
            break;
        }
        if (resolved) {
            return tuple_result;
        }
    }

    // Ordering fast path for lists whose deciding element pair is a scalar,
    // walking conses inline without the temp-stack machinery. The compiler
    // compares short lists of variables/atoms/integers constantly (argument
    // lists, sorted key lists). Identical heads advance; compound head pairs
    // recurse on the depth budget like the tuple path; anything unresolved
    // falls through to the general walker with the CURRENT pair — every
    // element before it has already compared equal, so the comparison is
    // compositional.
    while (term_is_nonempty_list(t) && term_is_nonempty_list(other)) {
        const term *t_ptr = term_get_list_ptr(t);
        const term *other_ptr = term_get_list_ptr(other);
        term a = t_ptr[1];
        term b = other_ptr[1];
        if (a != b) {
            if (term_is_integer(a) && term_is_integer(b)) {
                return (term_to_int(a) > term_to_int(b)) ? TermGreaterThan : TermLessThan;
            }
            if (term_is_atom(a) && term_is_atom(b)) {
                int c = atom_table_cmp_using_atom_index(
                    global->atom_table, term_to_atom_index(a), term_to_atom_index(b));
                return (c > 0) ? TermGreaterThan : TermLessThan;
            }
            if (depth > 0) {
                TermCompareResult elem = term_compare0(a, b, opts, global, depth - 1);
                if (elem != TermEquals) {
                    return elem;
                }
            } else {
                // Out of inline depth: the full comparator takes over from
                // this pair of lists.
                break;
            }
        }
        t = t_ptr[0];
        other = other_ptr[0];
        if (t == other) {
            // Shared tail (or both nil): all remaining elements are equal.
            return TermEquals;
        }
    }

    // Cross-type pairs order by type index alone — no structural walk — with
    // the one exception of mixed integer/float arithmetic comparison (non-
    // exact, outside map keys), mirroring the general loop below. Maps with
    // heterogeneous keys (the Erlang compiler's are full of integers mixed
    // with tuples) make these calls hot: resolving them here skips the
    // temp-stack setup entirely.
    {
        enum TermTypeIndex type_t = term_type_to_index(t);
        enum TermTypeIndex type_other = term_type_to_index(other);
        if (type_t != type_other) {
            if (((type_t == TERM_TYPE_INDEX_FLOAT && type_other == TERM_TYPE_INDEX_INTEGER)
                    || (type_t == TERM_TYPE_INDEX_INTEGER && type_other == TERM_TYPE_INDEX_FLOAT))
                && ((opts & TermCompareExact) != TermCompareExact)) {
                avm_float_t t_float = term_conv_to_float(t);
                avm_float_t other_float = term_conv_to_float(other);
                if (t_float == other_float) {
                    return TermEquals;
                }
                return (t_float > other_float) ? TermGreaterThan : TermLessThan;
            }
            return (type_t > type_other) ? TermGreaterThan : TermLessThan;
        }
    }

    return term_compare_general(t, other, opts, global);
}

// Keep the traversal stack and general dispatch out of the bounded recursive
// fast paths, so nested scalar records do not reserve the full walker's frame.
static NOINLINE TermCompareResult term_compare_general(term t, term other, TermCompareOpts opts, GlobalContext *global)
{
    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }

    if (UNLIKELY(temp_stack_push(&temp_stack, t) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }
    if (UNLIKELY(temp_stack_push(&temp_stack, other) != TempStackOk)) {
        return TermCompareMemoryAllocFail;
    }

    TermCompareResult result = TermEquals;
    int map_key_nesting = 0;

    while (!temp_stack_is_empty(&temp_stack)) {
        if (t == other) {
            CMP_POP_AND_CONTINUE();

        } else {
            enum TermTypeIndex type_t = term_type_to_index(t);
            enum TermTypeIndex type_other = term_type_to_index(other);
            if (type_t == type_other) {
                switch (type_t) {
                    case TERM_TYPE_INDEX_INTEGER: {
                        if (term_is_integer(t) && term_is_integer(other)) {
                            avm_int_t t_int = term_to_int(t);
                            avm_int_t other_int = term_to_int(other);
                            // They cannot be equal
                            result = (t_int > other_int) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        term_integer_sign_t t_sign;
                        size_t t_size;
                        if (term_is_boxed(t)) {
                            t_sign = term_boxed_integer_sign(t);
                            t_size = term_boxed_size(t);
                        } else {
                            t_sign = term_integer_sign_from_int(term_to_int(t));
                            t_size = 0;
                        }
                        term_integer_sign_t other_sign;
                        size_t other_size;
                        if (term_is_boxed(other)) {
                            other_sign = term_boxed_integer_sign(other);
                            other_size = term_boxed_size(other);
                        } else {
                            other_sign = term_integer_sign_from_int(term_to_int(other));
                            other_size = 0;
                        }

                        _Static_assert(
                            TermPositiveInteger < TermNegativeInteger, "Unexpected sign definition in term.h");
                        if (t_sign < other_sign) {
                            result = TermGreaterThan;
                            goto unequal;
                        } else if (t_sign > other_sign) {
                            result = TermLessThan;
                            goto unequal;
                        }

                        TermCompareResult more_digits_result;
                        TermCompareResult less_digits_result;
                        if (t_sign == TermPositiveInteger) {
                            more_digits_result = TermGreaterThan;
                            less_digits_result = TermLessThan;
                        } else {
                            more_digits_result = TermLessThan;
                            less_digits_result = TermGreaterThan;
                        }

                        if (t_size == other_size) {
                            const term *t_ptr = term_to_const_term_ptr(t);
                            const term *other_ptr = term_to_const_term_ptr(other);
                            if (t_size == 1) {
                                if (t_ptr[1] != other_ptr[1]) {
                                    result = (t_ptr[1] > other_ptr[1]) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
                            } else if (t_size == 2) {
                                avm_int64_t t64 = term_unbox_int64(t);
                                avm_int64_t other64 = term_unbox_int64(other);
                                if (t64 != other64) {
                                    result = (t64 > other64) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
#endif
                            } else {
#if __BYTE_ORDER__ == __ORDER_BIG_ENDIAN__
                                // on 64-bit big endian systems, term size is 64 bit, so a term
                                // contains 2 intn_digit_t
                                // however inside a big integer digits are in "little endian" order
                                // so comparison cannot be directly done in 64-bit chunks
                                intn_digit_t *t_digits = (intn_digit_t *) t_ptr;
                                intn_digit_t *other_digits = (intn_digit_t *) other_ptr;
                                size_t digits_per_term = (sizeof(term) / sizeof(intn_digit_t));
                                size_t digit_count = (1 + t_size) * digits_per_term;
                                // t_digits[0] ... t_digits[digits_per_term - 1] is the boxed header
                                for (size_t i = digit_count - 1; i >= digits_per_term; i--) {
                                    if (t_digits[i] != other_digits[i]) {
                                        result = (t_digits[i] > other_digits[i]) ? more_digits_result
                                                                                 : less_digits_result;
                                        goto unequal;
                                    }
                                }
#elif __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
                                for (size_t i = t_size; i >= 1; i--) {
                                    if (t_ptr[i] != other_ptr[i]) {
                                        result = (t_ptr[i] > other_ptr[i]) ? more_digits_result
                                                                           : less_digits_result;
                                        goto unequal;
                                    }
                                }
#else
#error "Unsupported endianness"
#endif
                            }
                            CMP_POP_AND_CONTINUE();
                            break;

                        } else if (t_size > other_size) {
                            result = more_digits_result;
                            goto unequal;
                        } else {
                            result = less_digits_result;
                            goto unequal;
                        }
                    }

                    case TERM_TYPE_INDEX_REFERENCE: {
                        if (!term_is_external(t) && !term_is_external(other)) {
                            uint32_t len, other_len;
                            if (term_is_resource_reference(t)) {
                                len = 4;
                            } else if (term_is_process_reference(t)) {
                                len = 3;
                            } else {
                                len = 2;
                            }
                            if (term_is_resource_reference(other)) {
                                other_len = 4;
                            } else if (term_is_process_reference(other)) {
                                other_len = 3;
                            } else {
                                other_len = 2;
                            }
                            if (len == other_len) {
                                uint32_t data[len];
                                uint32_t other_data[len];
                                if (len == 2) {
                                    int64_t t_ticks = term_to_ref_ticks(t);
                                    data[0] = t_ticks >> 32;
                                    data[1] = (uint32_t) t_ticks;
                                    int64_t other_ticks = term_to_ref_ticks(other);
                                    other_data[0] = other_ticks >> 32;
                                    other_data[1] = (uint32_t) other_ticks;
                                } else if (len == 3) {
                                    int64_t t_ticks = term_to_ref_ticks(t);
                                    data[0] = t_ticks >> 32;
                                    data[1] = (uint32_t) t_ticks;
                                    data[2] = term_process_ref_to_process_id(t);
                                    int64_t other_ticks = term_to_ref_ticks(other);
                                    other_data[0] = other_ticks >> 32;
                                    other_data[1] = (uint32_t) other_ticks;
                                    other_data[2] = term_process_ref_to_process_id(other);
                                } else {
                                    // len == 4
                                    struct RefcBinary *refc = term_resource_refc_binary_ptr(t);
                                    uint64_t resource_type = (uintptr_t) refc->resource_type;
                                    uint64_t resource = (uintptr_t) refc->data;
                                    data[0] = resource_type >> 32;
                                    data[1] = (uint32_t) resource_type;
                                    data[2] = resource >> 32;
                                    data[3] = (uint32_t) resource;
                                    refc = term_resource_refc_binary_ptr(other);
                                    resource_type = (uintptr_t) refc->resource_type;
                                    resource = (uintptr_t) refc->data;
                                    other_data[0] = resource_type >> 32;
                                    other_data[1] = (uint32_t) resource_type;
                                    other_data[2] = resource >> 32;
                                    other_data[3] = (uint32_t) resource;
                                }
                                // Comparison is done in reverse order
                                for (int i = len - 1; i >= 0; i--) {
                                    if (data[i] != other_data[i]) {
                                        result = (data[i] > other_data[i]) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                }
                                CMP_POP_AND_CONTINUE();
                                break;
                            } else {
                                result = (len > other_len) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                            term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                            if (node == other_node) {
                                uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                                uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                                if (creation == other_creation) {
                                    uint32_t len, other_len;
                                    if (term_is_external(t)) {
                                        len = term_get_external_reference_len(t);
                                    } else if (term_is_resource_reference(t)) {
                                        len = 4;
                                    } else if (term_is_process_reference(t)) {
                                        len = 3;
                                    } else {
                                        len = 2;
                                    }
                                    if (term_is_external(other)) {
                                        other_len = term_get_external_reference_len(other);
                                    } else if (term_is_resource_reference(other)) {
                                        other_len = 4;
                                    } else if (term_is_process_reference(other)) {
                                        other_len = 3;
                                    } else {
                                        other_len = 2;
                                    }
                                    if (len == other_len) {
                                        const uint32_t *data;
                                        const uint32_t *other_data;
                                        if (len == 2) {
                                            uint32_t local_data[2];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(t);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(other);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                other_data = local_data;
                                            }
                                        } else if (len == 3) {
                                            uint32_t local_data[3];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(t);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                local_data[2] = term_process_ref_to_process_id(t);
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                int64_t ref_ticks = term_to_ref_ticks(other);
                                                local_data[0] = ref_ticks >> 32;
                                                local_data[1] = (uint32_t) ref_ticks;
                                                local_data[2] = term_process_ref_to_process_id(other);
                                                other_data = local_data;
                                            }
                                        } else {
                                            // len == 4 (one is a resource)
                                            uint32_t local_data[4];
                                            if (term_is_external(t)) {
                                                data = term_get_external_reference_words(t);
                                            } else {
                                                struct RefcBinary *refc = term_resource_refc_binary_ptr(t);
                                                uint64_t resource_type = (uintptr_t) refc->resource_type;
                                                uint64_t resource = (uintptr_t) refc->data;
                                                local_data[0] = resource_type >> 32;
                                                local_data[1] = (uint32_t) resource_type;
                                                local_data[2] = resource >> 32;
                                                local_data[3] = (uint32_t) resource;
                                                data = local_data;
                                            }
                                            if (term_is_external(other)) {
                                                other_data = term_get_external_reference_words(other);
                                            } else {
                                                struct RefcBinary *refc = term_resource_refc_binary_ptr(other);
                                                uint64_t resource_type = (uintptr_t) refc->resource_type;
                                                uint64_t resource = (uintptr_t) refc->data;
                                                local_data[0] = resource_type >> 32;
                                                local_data[1] = (uint32_t) resource_type;
                                                local_data[2] = resource >> 32;
                                                local_data[3] = (uint32_t) resource;
                                                other_data = local_data;
                                            }
                                        }
                                        // Comparison is done in reverse order
                                        for (int i = len - 1; i >= 0; i--) {
                                            if (data[i] != other_data[i]) {
                                                result = (data[i] > other_data[i]) ? TermGreaterThan : TermLessThan;
                                                goto unequal;
                                            }
                                        }
                                        CMP_POP_AND_CONTINUE();
                                        break;
                                    } else {
                                        result = (len > other_len) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                } else {
                                    result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
                            } else {
                                t = node;
                                other = other_node;
                                break;
                            }
                        }
                    }
                    case TERM_TYPE_INDEX_FUNCTION: {
                        if (term_is_external_fun(t) && term_is_external_fun(other)) {
                            const term *boxed_value = term_to_const_term_ptr(t);
                            term module_atom = boxed_value[1];
                            term function_atom = boxed_value[2];
                            term arity = boxed_value[3];

                            const term *other_boxed_value = term_to_const_term_ptr(other);
                            term other_module_atom = other_boxed_value[1];
                            term other_function_atom = other_boxed_value[2];
                            term other_arity = other_boxed_value[3];

                            if (temp_stack_push(&temp_stack, arity) != TempStackOk
                                || temp_stack_push(&temp_stack, other_arity) != TempStackOk
                                || temp_stack_push(&temp_stack, function_atom) != TempStackOk
                                || temp_stack_push(&temp_stack, other_function_atom) != TempStackOk) {
                                return TermCompareMemoryAllocFail;
                            }

                            t = module_atom;
                            other = other_module_atom;
                        } else if (!term_is_external_fun(t) && !term_is_external_fun(other)) {
                            struct LocalFun local_fun;
                            term_get_local_fun(term_to_const_term_ptr(t), &local_fun);
                            atom_index_t module_atom_index = term_to_atom_index(local_fun.module_name);

                            struct LocalFun other_local_fun;
                            term_get_local_fun(term_to_const_term_ptr(other), &other_local_fun);
                            atom_index_t other_module_atom_index = term_to_atom_index(other_local_fun.module_name);

                            int module_cmp_result = atom_table_cmp_using_atom_index(
                                global->atom_table, module_atom_index, other_module_atom_index);

                            if (module_cmp_result != 0) {
                                result = (module_cmp_result > 0) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t fun_index = local_fun.index;
                            uint32_t other_fun_index = other_local_fun.index;

                            if (fun_index != other_fun_index) {
                                result = (fun_index > other_fun_index) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t old_uniq = local_fun.old_uniq;
                            uint32_t other_old_uniq = other_local_fun.old_uniq;

                            if (old_uniq != other_old_uniq) {
                                result = (old_uniq > other_old_uniq) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }

                            uint32_t num_freeze = local_fun.num_freeze;
                            uint32_t other_num_freeze = other_local_fun.num_freeze;

                            if (num_freeze != other_num_freeze) {
                                result = (num_freeze > other_num_freeze) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            } else if (num_freeze == 0) {
                                CMP_POP_AND_CONTINUE();
                            } else {
                                for (uint32_t i = num_freeze - 1; i >= 1; i--) {
                                    if (temp_stack_push(&temp_stack, local_fun.freeze[i]) != TempStackOk
                                        || temp_stack_push(&temp_stack, other_local_fun.freeze[i]) != TempStackOk) {
                                        return TermCompareMemoryAllocFail;
                                    }
                                }

                                t = local_fun.freeze[0];
                                other = other_local_fun.freeze[0];
                            }

                        } else {
                            result = term_is_external_fun(t) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        break;
                    }
                    case TERM_TYPE_INDEX_NON_EMPTY_LIST: {
                        // Tails are pushed as-is: nil orders between maps and
                        // lists (TERM_TYPE_INDEX_NIL), which yields both
                        // "a" < "ab" (nil vs cons) and BEAM's improper-tail
                        // ordering ([1|2] < [1,2]: 2 vs nil, number < nil).
                        // An older scheme substituted invalid-term as a
                        // bottom element for nil tails, which inverted the
                        // improper-tail case.
                        term t_tail = term_get_list_tail(t);
                        term other_tail = term_get_list_tail(other);
                        if (UNLIKELY(temp_stack_push(&temp_stack, t_tail) != TempStackOk)) {
                            return TermCompareMemoryAllocFail;
                        }
                        if (UNLIKELY(temp_stack_push(&temp_stack, other_tail) != TempStackOk)) {
                            return TermCompareMemoryAllocFail;
                        }
                        t = term_get_list_head(t);
                        other = term_get_list_head(other);
                        break;
                    }
                    case TERM_TYPE_INDEX_TUPLE: {
                        int tuple_size = term_get_tuple_arity(t);
                        int other_tuple_size = term_get_tuple_arity(other);

                        if (tuple_size != other_tuple_size) {
                            result = (tuple_size > other_tuple_size) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }

                        if (tuple_size > 0) {
                            for (int i = tuple_size - 1; i >= 1; i--) {
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_tuple_element(t, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_tuple_element(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            t = term_get_tuple_element(t, 0);
                            other = term_get_tuple_element(other, 0);

                        } else {
                            CMP_POP_AND_CONTINUE();
                        }
                        break;
                    }
                    case TERM_TYPE_INDEX_RECORD: {
                        const struct RecordDef *def_t = term_get_record_def(t);
                        const struct RecordDef *def_o = term_get_record_def(other);
                        if (def_t != def_o) {
                            if (def_t->module != def_o->module) {
                                TermCompareResult atom_cmp = term_compare(
                                    def_t->module, def_o->module, opts, global);
                                if (atom_cmp == TermCompareMemoryAllocFail) {
                                    return TermCompareMemoryAllocFail;
                                }
                                result = atom_cmp;
                                goto unequal;
                            }
                            if (def_t->name != def_o->name) {
                                TermCompareResult atom_cmp = term_compare(
                                    def_t->name, def_o->name, opts, global);
                                if (atom_cmp == TermCompareMemoryAllocFail) {
                                    return TermCompareMemoryAllocFail;
                                }
                                result = atom_cmp;
                                goto unequal;
                            }
                            if (def_t->is_exported != def_o->is_exported) {
                                // false < true
                                result = def_t->is_exported ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                            if (def_t->num_fields != def_o->num_fields) {
                                result = (def_t->num_fields > def_o->num_fields)
                                    ? TermGreaterThan
                                    : TermLessThan;
                                goto unequal;
                            }
                            for (size_t i = 0; i < def_t->num_fields; i++) {
                                if (def_t->fields[i].name != def_o->fields[i].name) {
                                    TermCompareResult key_cmp = term_compare(
                                        def_t->fields[i].name, def_o->fields[i].name, opts, global);
                                    if (key_cmp == TermCompareMemoryAllocFail) {
                                        return TermCompareMemoryAllocFail;
                                    }
                                    result = key_cmp;
                                    goto unequal;
                                }
                            }
                        }

                        size_t n = term_get_record_num_fields(t);
                        if (n > 0) {
                            for (size_t i = n - 1; i >= 1; i--) {
                                if (UNLIKELY(temp_stack_push(&temp_stack,
                                                 term_get_record_value(t, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack,
                                                 term_get_record_value(other, i))
                                        != TempStackOk)) {
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            t = term_get_record_value(t, 0);
                            other = term_get_record_value(other, 0);
                        } else {
                            CMP_POP_AND_CONTINUE();
                        }
                        break;
                    }
                    case TERM_TYPE_INDEX_BINARY: {
                        size_t t_bits = term_bit_size(t);
                        size_t other_bits = term_bit_size(other);

                        const unsigned char *t_data = (const unsigned char *) term_binary_data(t);
                        const unsigned char *other_data = (const unsigned char *) term_binary_data(other);

                        size_t cmp_bits = (t_bits > other_bits) ? other_bits : t_bits;
                        size_t cmp_bytes = cmp_bits / 8;

                        int memcmp_result = memcmp(t_data, other_data, cmp_bytes);
                        if (memcmp_result != 0) {
                            result = (memcmp_result > 0) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                        // Compare the trailing partial byte over its valid bits only.
                        size_t rem_bits = cmp_bits % 8;
                        if (rem_bits != 0) {
                            unsigned char mask = (unsigned char) (0xFF << (8 - rem_bits));
                            unsigned char tb = t_data[cmp_bytes] & mask;
                            unsigned char ob = other_data[cmp_bytes] & mask;
                            if (tb != ob) {
                                result = (tb > ob) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        }
                        if (t_bits == other_bits) {
                            CMP_POP_AND_CONTINUE();
                            break;
                        } else {
                            result = (t_bits > other_bits) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    }
                    case TERM_TYPE_INDEX_MAP: {
                        int t_size = term_get_map_size(t);
                        int other_size = term_get_map_size(other);

                        if (t_size != other_size) {
                            result = (t_size > other_size) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                        if (t_size > 0 && term_is_map_hash(t) && term_is_map_hash(other)) {
                            // Structural equality fast path: two maps with the
                            // same entries have the same trie shape, so a
                            // parallel walk that skips pointer-identical
                            // (shared) sub-nodes answers a map versus a
                            // path-copied update of itself in O(height)
                            // instead of materialising all n entries.
                            // 1 = equal, 0 = key/value differs, -1 = not
                            // answerable here (fall back to the sorted compare).
                            int se = termmap_champ_equal(
                                term_get_map_hash_root(t), term_get_map_hash_root(other), global, true);
                            if (se == 1) {
                                CMP_POP_AND_CONTINUE();
                                break;
                            }
                            // se == 0 means a key or value differs under
                            // EXACT equality, which only settles the
                            // comparison when the caller asked for exact
                            // semantics. `==' must still consider values that
                            // are equal without being identical (1 and 1.0),
                            // so it falls through to the compare below, which
                            // uses the caller's opts. (`=:=' never reaches
                            // here: TermCompareExact|TermCompareEqualOnly is
                            // answered by term_exact_equals at the top.)
                            if (se == 0 && (opts & TermCompareEqualOnly)
                                && (opts & TermCompareExact)) {
                                result = TermLessThan;
                                goto unequal;
                            }
                        }
                        if (t_size > 0) {
                            // Erlang orders maps by their keys, so a hash-backed
                            // operand is materialised into a sorted scratch
                            // array first; a flat one is already in key order
                            // and is read in place.
                            term *t_buf = NULL;
                            term *o_buf = NULL;
                            if (term_is_map_hash(t)) {
                                t_buf = malloc(2 * (size_t) t_size * sizeof(term));
                                if (IS_NULL_PTR(t_buf)
                                    || !termmap_champ_fill_array_sorted(
                                        term_get_map_hash_root(t), t_buf, (size_t) t_size, global)) {
                                    free(t_buf);
                                    return TermCompareMemoryAllocFail;
                                }
                            }
                            if (term_is_map_hash(other)) {
                                o_buf = malloc(2 * (size_t) other_size * sizeof(term));
                                if (IS_NULL_PTR(o_buf)
                                    || !termmap_champ_fill_array_sorted(term_get_map_hash_root(other),
                                        o_buf, (size_t) other_size, global)) {
                                    free(t_buf);
                                    free(o_buf);
                                    return TermCompareMemoryAllocFail;
                                }
                            }
#define TC_TKEY(i) (t_buf ? t_buf[2 * (i)] : term_get_map_key(t, (i)))
#define TC_TVAL(i) (t_buf ? t_buf[2 * (i) + 1] : term_get_map_value(t, (i)))
#define TC_OKEY(i) (o_buf ? o_buf[2 * (i)] : term_get_map_key(other, (i)))
#define TC_OVAL(i) (o_buf ? o_buf[2 * (i) + 1] : term_get_map_value(other, (i)))
                            bool push_ok = true;
                            for (int i = t_size - 1; i >= 1 && push_ok; i--) {
                                push_ok = temp_stack_push(&temp_stack, TC_TVAL(i)) == TempStackOk
                                    && temp_stack_push(&temp_stack, TC_OVAL(i)) == TempStackOk
                                    && temp_stack_push(&temp_stack, END_MAP_KEY) == TempStackOk
                                    && temp_stack_push(&temp_stack, TC_TKEY(i)) == TempStackOk
                                    && temp_stack_push(&temp_stack, TC_OKEY(i)) == TempStackOk
                                    && temp_stack_push(&temp_stack, BEGIN_MAP_KEY) == TempStackOk;
                            }
                            if (push_ok) {
                                push_ok = temp_stack_push(&temp_stack, TC_TVAL(0)) == TempStackOk
                                    && temp_stack_push(&temp_stack, TC_OVAL(0)) == TempStackOk
                                    && temp_stack_push(&temp_stack, END_MAP_KEY) == TempStackOk;
                            }
                            term t_key0 = push_ok ? TC_TKEY(0) : term_nil();
                            term other_key0 = push_ok ? TC_OKEY(0) : term_nil();
#undef TC_TKEY
#undef TC_TVAL
#undef TC_OKEY
#undef TC_OVAL
                            free(t_buf);
                            free(o_buf);
                            if (UNLIKELY(!push_ok)) {
                                return TermCompareMemoryAllocFail;
                            }
                            map_key_nesting++;
                            t = t_key0;
                            other = other_key0;
                        } else {
                            CMP_POP_AND_CONTINUE();
                            break;
                        }
                    } break;
                    case TERM_TYPE_INDEX_FLOAT: {
                        avm_float_t t_float = term_to_float(t);
                        avm_float_t other_float = term_to_float(other);
                        if (t_float == other_float) {
                            // As on OTP 27+, 0.0 and -0.0 are equal for ==
                            // but distinct for =:= (and exact-ordered with
                            // -0.0 first, giving map keys a total order).
                            if (UNLIKELY((opts & TermCompareExact)
                                    && signbit(t_float) != signbit(other_float))) {
                                result = signbit(t_float) ? TermLessThan : TermGreaterThan;
                                goto unequal;
                            }
                            CMP_POP_AND_CONTINUE();
                            break;
                        } else {
                            result = (t_float > other_float) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    } break;
                    case TERM_TYPE_INDEX_ATOM: {
                        // it cannot be equal since we check for term equality as first thing
                        if (opts & TermCompareEqualOnly) {
                            result = TermLessThan;
                            goto unequal;
                        }
                        int t_atom_index = term_to_atom_index(t);
                        int other_atom_index = term_to_atom_index(other);

                        // so let's ignore 0
                        int atom_cmp_result = atom_table_cmp_using_atom_index(
                            global->atom_table, t_atom_index, other_atom_index);
                        result = (atom_cmp_result > 0) ? TermGreaterThan : TermLessThan;
                        goto unequal;
                    }
                    case TERM_TYPE_INDEX_PID: {
                        uint32_t process_id = term_is_external(t) ? term_get_external_pid_process_id(t) : (uint32_t) term_to_local_process_id(t);
                        uint32_t other_process_id = term_is_external(other) ? term_get_external_pid_process_id(other) : (uint32_t) term_to_local_process_id(other);
                        if (process_id == other_process_id) {
                            uint32_t serial = term_is_external(t) ? term_get_external_pid_serial(t) : 0;
                            uint32_t other_serial = term_is_external(other) ? term_get_external_pid_serial(other) : 0;
                            if (serial == other_serial) {
                                term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                                term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                                if (node == other_node) {
                                    uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                                    uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                                    if (creation == other_creation) {
                                        CMP_POP_AND_CONTINUE();
                                        break;
                                    } else {
                                        result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                        goto unequal;
                                    }
                                } else {
                                    t = node;
                                    other = other_node;
                                    break;
                                }
                            } else {
                                result = (serial > other_serial) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            result = (process_id > other_process_id) ? TermGreaterThan : TermLessThan;
                            goto unequal;
                        }
                    }
                    case TERM_TYPE_INDEX_PORT: {
                        term node = term_is_external(t) ? term_get_external_node(t) : NONODE_AT_NOHOST_ATOM;
                        term other_node = term_is_external(other) ? term_get_external_node(other) : NONODE_AT_NOHOST_ATOM;
                        if (node == other_node) {
                            uint32_t creation = term_is_external(t) ? term_get_external_node_creation(t) : 0;
                            uint32_t other_creation = term_is_external(other) ? term_get_external_node_creation(other) : 0;
                            if (creation == other_creation) {
                                uint64_t port_number = term_is_external(t) ? term_get_external_port_number(t) : (uint64_t) term_to_local_process_id(t);
                                uint64_t other_port_number = term_is_external(other) ? term_get_external_port_number(other) : (uint64_t) term_to_local_process_id(other);
                                if (port_number == other_port_number) {
                                    CMP_POP_AND_CONTINUE();
                                    break;
                                } else {
                                    result = (port_number > other_port_number) ? TermGreaterThan : TermLessThan;
                                    goto unequal;
                                }
                            } else {
                                result = (creation > other_creation) ? TermGreaterThan : TermLessThan;
                                goto unequal;
                            }
                        } else {
                            t = node;
                            other = other_node;
                            break;
                        }
                    }
                    default:
                        UNREACHABLE();
                }
            } else if ((((type_t == TERM_TYPE_INDEX_FLOAT && type_other == TERM_TYPE_INDEX_INTEGER)
                           || (type_t == TERM_TYPE_INDEX_INTEGER && type_other == TERM_TYPE_INDEX_FLOAT)))
                && ((opts & TermCompareExact) != TermCompareExact) && (map_key_nesting == 0)) {
                avm_float_t t_float = term_conv_to_float(t);
                avm_float_t other_float = term_conv_to_float(other);
                if (t_float == other_float) {
                    CMP_POP_AND_CONTINUE();
                } else {
                    result = (t_float > other_float) ? TermGreaterThan : TermLessThan;
                    break;
                }
            } else {
                result = (type_t > type_other) ? TermGreaterThan : TermLessThan;
                break;
            }
        }
    }

unequal:
    temp_stack_destroy(&temp_stack);

    return result;
}

void term_get_function_mfa(term fun, term *m, term *f, term *a)
{
    TERM_DEBUG_ASSERT(term_is_fun(fun));

    const term *boxed_value = term_to_const_term_ptr(fun);
    if (term_is_external_fun(fun)) {
        if (m != NULL) {
            *m = boxed_value[1];
        }
        if (f != NULL) {
            *f = boxed_value[2];
        }
        if (a != NULL) {
            *a = boxed_value[3];
        }
        return;
    }
    if (term_is_atom(boxed_value[1])) {
        // fun decoded when its module was not loaded, its name is not known
        if (m != NULL) {
            *m = boxed_value[1];
        }
        if (f != NULL) {
            *f = term_nil();
        }
        if (a != NULL) {
            *a = boxed_value[3];
        }
        return;
    }

    Module *module = (Module *) boxed_value[1];
    if (m != NULL) {
        *m = module_get_name(module);
    }
    if (f != NULL) {
        uint32_t fun_index = term_to_int32(boxed_value[2]);

        uint32_t label, arity, n_freeze;
        module_get_fun(module, fun_index, &label, &arity, &n_freeze);

        atom_index_t fun_name;
        bool has_local_name = module_get_function_from_label(module, label, &fun_name, (int *) &arity);

        *f = has_local_name ? term_from_atom_index(fun_name) : term_nil();
    }
    if (a != NULL) {
        uint32_t fun_index = term_to_int32(boxed_value[2]);

        uint32_t label, arity, n_freeze;
        module_get_fun(module, fun_index, &label, &arity, &n_freeze);
        TERM_DEBUG_ASSERT(arity <= 255);

        *a = term_from_int11((int16_t) arity);
    }
}

term term_alloc_refc_binary(size_t size, bool is_const, Heap *heap, GlobalContext *glb)
{
    if (UNLIKELY(size > TERM_MAX_BINARY_SIZE)) {
        return term_invalid_term();
    }
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) size;
    boxed_value[2] = (term) is_const ? RefcBinaryIsConst : RefcNoFlags;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    if (is_const) {
        boxed_value[3] = (term) NULL;
        // TODO Consider making const refc binaries 4 words instead of 6
        boxed_value[4] = term_nil(); // mso_list is not used
        boxed_value[5] = term_nil(); // for const binaries
    } else {
        struct RefcBinary *refc = refc_binary_create_refc(size);
        if (IS_NULL_PTR(refc)) {
            // TODO propagate error to callers of this function, e.g., as an invalid term
            fprintf(stderr, "memory_create_refc_binary: Unable to allocate %zu bytes for refc_binary.\n", size);
            return term_invalid_term();
        }
        boxed_value[3] = (term) refc;
        refc->ref_count = 1; // added to mso list, increment ref count
        heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
        synclist_append(&glb->refc_binaries, &refc->head);
    }
    return ret;
}

term term_from_refc_binary(struct RefcBinary *refc, Heap *heap, GlobalContext *glb)
{
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) refc->size;
    boxed_value[2] = RefcNoFlags;
    boxed_value[3] = (term) refc;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    refc->ref_count = 1; // this heap's MSO list owns it from here
    heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
    synclist_append(&glb->refc_binaries, &refc->head);
    return ret;
}

// Slack kept past the requested size when growing a reused binary, so a
// sequence of appends reallocates (and takes the global refc-binaries lock)
// O(log n) times instead of on every call: doubling, capped so a large binary
// never holds more than this many spare bytes.
#define REUSE_BINARY_MAX_SLACK 4096

bool term_is_reusable_binary(term src)
{
    if (term_is_sub_binary(src)) {
        src = term_get_sub_binary_ref(src);
    }
    if (!term_is_refc_binary(src) || term_refc_binary_is_const(src)) {
        return false;
    }
    const term *boxed_value = term_to_const_term_ptr(src);
    return ((const struct RefcBinary *) boxed_value[3])->ref_count == 1;
}

term term_reuse_binary(term src, size_t size, Heap *heap, GlobalContext *glb)
{
    if (term_is_sub_binary(src)) {
        // OTP compiler only emits private_append for bitstrings with offset at 0
        assert(term_get_sub_binary_offset(src) == 0);
        src = term_get_sub_binary_ref(src);
    }
    if (term_is_refc_binary(src) && !term_refc_binary_is_const(src)) {
        term *boxed_value = term_to_term_ptr(src);
        struct RefcBinary *old_refc = (struct RefcBinary *) boxed_value[3];
        size_t old_size = term_binary_size(src);

        // Only reuse if refcount is 1 (only this term references it)
        if (old_refc->ref_count == 1) {
            // refc->size is the allocated capacity and can exceed the logical
            // size stored in the boxed term: when the new size fits, just
            // expose more of the allocation.
            if (size <= old_refc->size) {
                if (size > old_size) {
                    // Bit-level inserts OR into partially written bytes, so
                    // newly exposed bytes must read as zero.
                    memset((char *) &old_refc->data + old_size, 0, size - old_size);
                }
                boxed_value[1] = (term) size;
                return src;
            }

            size_t capacity = size + MINI(size, (size_t) REUSE_BINARY_MAX_SLACK);

            // Lock the list of refc binaries while we're trying to realloc.
            struct ListHead *refc_binaries = synclist_wrlock(&glb->refc_binaries);

            // Remove from list before realloc because realloc might move the memory
            list_remove(&old_refc->head);

            // Realloc to the new capacity; if the slack doesn't fit (tight
            // MCU heaps), retry with the exact requested size.
            // Some versions of gcc don't know that if allocation fails,
            // the original pointer is still valid
#pragma GCC diagnostic push
#if (defined(__GNUC__) && !defined(__clang__) && __GNUC__ >= 12)
#pragma GCC diagnostic ignored "-Wuse-after-free"
#endif
            size_t n = sizeof(struct RefcBinary) + capacity;
            struct RefcBinary *new_refc = realloc(old_refc, n);
            if (IS_NULL_PTR(new_refc) && capacity != size) {
                capacity = size;
                n = sizeof(struct RefcBinary) + capacity;
                new_refc = realloc(old_refc, n);
            }
            if (IS_NULL_PTR(new_refc)) {
                // Re-add to list before unlocking
                list_append(refc_binaries, &old_refc->head);
#pragma GCC diagnostic pop
                synclist_unlock(&glb->refc_binaries);
                fprintf(stderr, "term_reuse_binary: Unable to reallocate %zu bytes for refc_binary.\n", size);
                return term_invalid_term();
            }

            // Update capacity
            new_refc->size = capacity;

            // Zero the newly exposed part if size increased
            if (LIKELY(size > old_size)) {
                memset((char *) &new_refc->data + old_size, 0, size - old_size);
            }

            // Update the boxed value to point to the new refc BEFORE unlocking
            // so other threads see a consistent state
            boxed_value[1] = (term) size;
            boxed_value[3] = (term) new_refc;

            // Re-add to list after realloc (whether pointer changed or not)
            list_append(refc_binaries, &new_refc->head);

            // Unlock the list of refc binaries
            synclist_unlock(&glb->refc_binaries);

            // Return the same term (boxed_value pointer hasn't changed)
            return src;
        }
    }
    // Not a refc binary or it's a const refc binary - create a new one
    size_t src_size = term_binary_size(src);
    term t = term_create_empty_binary(size, heap, glb);
    if (UNLIKELY(term_is_invalid_term(t))) {
        return t;
    }
    // Copy the source data (up to the smaller of src_size and size)
    size_t copy_size = src_size < size ? src_size : size;
    memcpy((void *) term_binary_data(t), (void *) term_binary_data(src), copy_size);
    return t;
}

static term find_binary(term binary_or_state)
{
    term t = binary_or_state;
    while (term_is_match_state(t) || term_is_sub_binary(t)) {
        if (term_is_match_state(t)) {
            t = term_get_match_state_binary(t);
        } else { // term_is_sub_binary
            t = term_get_sub_binary_ref(t);
        }
    }
    return t;
}

term term_alloc_sub_binary(term binary_or_state, size_t offset, size_t len, Heap *heap)
{
    return term_alloc_sub_binary_bits(binary_or_state, offset, len, 0, heap);
}

// boxed[2] packs the byte offset and the trailing bit count in a single word.
// Binaries are capped at TERM_MAX_BINARY_SIZE bytes so that no valid offset can
// be truncated by the shift, and so that term_bit_size cannot wrap.
_Static_assert(((TERM_MAX_BINARY_SIZE << 3) | 0x7) >> 3 == TERM_MAX_BINARY_SIZE,
    "the largest binary offset must round-trip through the packed encoding");
_Static_assert(TERM_MAX_BINARY_SIZE <= (SIZE_MAX - 7) / 8,
    "term_bit_size must not overflow for the largest binary");

term term_alloc_sub_binary_bits(term binary_or_state, size_t offset, size_t len, uint8_t trailing_bits, Heap *heap)
{
    term *boxed = memory_heap_alloc(heap, TERM_BOXED_SUB_BINARY_SIZE);
    term binary = find_binary(binary_or_state);

    boxed[0] = ((TERM_BOXED_SUB_BINARY_SIZE - 1) << 6) | TERM_BOXED_SUB_BINARY;
    boxed[1] = (term) len;
    boxed[2] = (term) ((offset << 3) | trailing_bits);
    boxed[3] = binary;

    return ((term) boxed) | TERM_PRIMARY_BOXED;
}

// --- Search of a key in a flat map ---------------------------------------
// The keys of a flat map are sorted in term_compare(TermCompareExact) order.
// The functions below read them as the words that follow the header of the keys
// tuple.

// Two different small integers. Both words have the same tag, in their low bits,
// so that they have the order of their values when compared as signed integers.
// This is false for any other type of immediate, see term_type_to_index.
static inline TermCompareResult small_integers_order(term a, term b)
{
    return (avm_int_t) a < (avm_int_t) b ? TermLessThan : TermGreaterThan;
}

// The words of a boxed term. Unlike term_to_const_term_ptr, this is part of the
// offset of the loads that follow.
static inline const term *boxed_words(term t)
{
    return (const term *) (t - TERM_PRIMARY_BOXED);
}

// Compare as term_compare(k, key, TermCompareExact, global) does, for
// - small integers, or a small integer and an atom,
// - tuples, if their sizes are different, if they have the same elements, or if
//   the first two elements that are different words are as above.
// Return false for other terms, which need term_compare.
// key_tuple is the words of key if it is a tuple, or NULL.
static inline bool flat_map_compare_keys(term k, term key, const term *key_tuple, TermCompareResult *result)
{
    if (k == key) {
        *result = TermEquals;
        return true;
    }
    if (key_tuple) {
        if (!term_is_boxed(k)) {
            return false;
        }
        const term *k_words = boxed_words(k);
        if (k_words[0] != key_tuple[0]) {
            // A smaller tuple comes first, and the size is in the high bits.
            *result = k_words[0] < key_tuple[0] ? TermLessThan : TermGreaterThan;
            return (k_words[0] & TERM_BOXED_TAG_MASK) == TERM_BOXED_TUPLE;
        }
        size_t arity = term_get_size_from_boxed_header(key_tuple[0]);
        size_t i = 1;
        while (i <= arity && k_words[i] == key_tuple[i]) {
            i++;
        }
        if (i > arity) {
            *result = TermEquals;
            return true;
        }
        k = k_words[i];
        key = key_tuple[i];
    }
    if (term_is_integer(k)) {
        if (term_is_integer(key)) {
            *result = small_integers_order(k, key);
            return true;
        }
        *result = TermLessThan;
        return term_is_atom(key);
    }
    *result = TermGreaterThan;
    return term_is_atom(k) && term_is_integer(key);
}

// Search keys[low] to keys[high - 1]. insert_pos may be NULL.
static NOINLINE int flat_map_binary_search_any_key(const term *keys, size_t low, size_t high, term key, size_t *insert_pos, GlobalContext *global)
{
    const term *key_tuple = term_is_tuple(key) ? boxed_words(key) : NULL;
    while (low < high) {
        size_t mid = low + (high - low) / 2;
        TermCompareResult result;
        if (!flat_map_compare_keys(keys[mid], key, key_tuple, &result)) {
            result = term_compare(keys[mid], key, TermCompareExact, global);
        }
        switch (result) {
            case TermLessThan:
                low = mid + 1;
                break;
            case TermGreaterThan:
                high = mid;
                break;
            case TermEquals:
                return (int) mid - 1;
            default:
                return TERM_MAP_MEMORY_ALLOC_FAIL;
        }
    }
    if (insert_pos) {
        *insert_pos = low - 1;
    }
    return TERM_MAP_NOT_FOUND;
}

// Same as above for all the keys, but this does not call any function and does
// not use the stack as long as term_compare is not needed. The search then
// continues above, from the range that is left.
static NOINLINE int flat_map_binary_search(const term *keys, size_t size, term key, size_t *insert_pos, GlobalContext *global)
{
    const term *key_tuple = term_is_tuple(key) ? boxed_words(key) : NULL;
    size_t low = 1;
    size_t high = size + 1;
    while (low < high) {
        size_t mid = low + (high - low) / 2;
        TermCompareResult result;
        if (!flat_map_compare_keys(keys[mid], key, key_tuple, &result)) {
            return flat_map_binary_search_any_key(keys, low, high, key, insert_pos, global);
        }
        if (result == TermEquals) {
            return (int) mid - 1;
        }
        if (result == TermLessThan) {
            low = mid + 1;
        } else {
            high = mid;
        }
    }
    if (insert_pos) {
        *insert_pos = low - 1;
    }
    return TERM_MAP_NOT_FOUND;
}

int term_find_flat_map_pos_or_insert_pos(term map, term key, size_t *insert_pos, GlobalContext *global)
{
    TERM_DEBUG_ASSERT(!term_is_map_hash(map));

    const term *keys = term_to_const_term_ptr(term_get_map_keys(map));
    return flat_map_binary_search(keys, term_get_size_from_boxed_header(keys[0]), key, insert_pos, global);
}

// Any key, in a small map
static NOINLINE int flat_map_scan(const term *keys, size_t size, term key, GlobalContext *global)
{
    bool key_is_tuple = term_is_tuple(key);
    size_t key_arity = key_is_tuple ? (size_t) term_get_tuple_arity(key) : 0;

    for (size_t i = 1; i <= size; i++) {
        term k = keys[i];
        if (k == key) {
            return (int) i - 1;
        }
        // Exact equality of distinct terms requires the same primary tag.
        if (((k ^ key) & TERM_PRIMARY_MASK) != 0) {
            continue;
        }
        if (key_is_tuple) {
            // Tuple keys (e.g. compiler records) resolve element-wise without
            // the generic comparator: a differing header (tag or arity)
            // rejects, identical elements accept, and a differing element
            // pair with an immediate on either side rejects (immediates are
            // exactly equal only to themselves). Only a differing pair of
            // boxed/list elements needs to be looked into.
            const term *key_ptr = term_to_const_term_ptr(key);
            const term *k_ptr = term_to_const_term_ptr(k);
            if (key_ptr[0] != k_ptr[0]) {
                continue;
            }
            size_t j = 1;
            while (j <= key_arity && key_ptr[j] == k_ptr[j]) {
                j++;
            }
            if (j > key_arity) {
                return (int) i - 1;
            }
            if ((key_ptr[j] & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED
                || (k_ptr[j] & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
                continue;
            }
        }
        TermCompareResult result = term_exact_equals_compound(key, k, global);
        if (result == TermEquals) {
            return (int) i - 1;
        } else if (UNLIKELY(result == TermCompareMemoryAllocFail)) {
            return TERM_MAP_MEMORY_ALLOC_FAIL;
        }
    }

    return TERM_MAP_NOT_FOUND;
}

static inline bool is_tuple_of_two(term t)
{
    return term_is_boxed(t) && boxed_words(t)[0] == ((2 << 6) | TERM_BOXED_TUPLE);
}

// term_map_lookup is what native code calls for every key that a map is matched
// with: the search is worth a second copy, unless size matters more than speed.
#ifdef __OPTIMIZE_SIZE__
#define INLINE_FIND_FLAT_MAP_POS
#else
#define INLINE_FIND_FLAT_MAP_POS inline __attribute__((always_inline))
#endif

static INLINE_FIND_FLAT_MAP_POS int find_flat_map_pos(term map, term key, GlobalContext *global)
{
    // The first key is keys[1], and the last one is keys[size].
    const term *keys = term_to_const_term_ptr(term_get_map_keys(map));
    size_t size = term_get_size_from_boxed_header(keys[0]);
    if (size == 0) {
        return TERM_MAP_NOT_FOUND;
    }

    if ((key & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
        if (term_is_integer(key)) {
            if (size > TERM_MAP_LINEAR_SCAN_MAX) {
                return flat_map_binary_search(keys, size, key, NULL, global);
            }
            // Stop at the first word that is not less than the key, or at the
            // last one if there is none. If this is another small integer, the
            // key is not in the map, as small integers are sorted. Words of other
            // types tell nothing, and all the keys have to be looked at.
            const term *k = keys + size;
            if ((avm_int_t) *k >= (avm_int_t) key) {
                k = keys + 1;
                while ((avm_int_t) *k < (avm_int_t) key) {
                    k++;
                }
            }
            if (*k == key) {
                return (int) (k - keys) - 1;
            }
            if (term_is_integer(*k)) {
                return TERM_MAP_NOT_FOUND;
            }
        }
        // An immediate is exactly equal only to the same word.
        for (const term *k = keys + size; k != keys; k--) {
            if (*k == key) {
                return (int) (k - keys) - 1;
            }
        }
        return TERM_MAP_NOT_FOUND;
    }

    if (size > TERM_MAP_LINEAR_SCAN_MAX) {
        return flat_map_binary_search(keys, size, key, NULL, global);
    }

    // Keys such as {Tag, N}, which are frequent in the maps of a compiler.
    //
    // If the first and the last keys are tuples of two elements, all of them are.
    // Terms are ordered by type first, and tuples by size before their elements,
    // so that a term between two tuples of two elements can only be another one.
    // The loop relies on this to read the elements of every key without looking
    // at its type.
    if (is_tuple_of_two(key) && is_tuple_of_two(keys[1]) && is_tuple_of_two(keys[size])) {
        term first = boxed_words(key)[1];
        term second = boxed_words(key)[2];
        // Both are immediates if both have all the bits of the primary tag.
        if ((first & second & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
            for (const term *k = keys + size; k != keys; k--) {
                TERM_DEBUG_ASSERT(is_tuple_of_two(*k));
                const term *k_ptr = boxed_words(*k);
                // The second elements are more often different.
                if (k_ptr[2] == second && k_ptr[1] == first) {
                    return (int) (k - keys) - 1;
                }
            }
            return TERM_MAP_NOT_FOUND;
        }
    }

    return flat_map_scan(keys, size, key, global);
}

int term_find_map_pos(term map, term key, GlobalContext *global)
{
    if (UNLIKELY(term_is_map_hash(map))) {
        return term_map_hash_find_pos(map, key, global);
    }
    return find_flat_map_pos(map, key, global);
}

term term_map_lookup(term map, term key, GlobalContext *global)
{
    // A single walk to the key, when its position (a rank) and the value at this
    // position would each take one. It returns the invalid term, which is
    // TERM_MAP_LOOKUP_NOT_FOUND, if there is no such key.
    if (UNLIKELY(term_is_map_hash(map))) {
        return term_map_hash_get(map, key, global);
    }
    int pos = find_flat_map_pos(map, key, global);
    if (pos < 0) {
        return pos == TERM_MAP_NOT_FOUND ? TERM_MAP_LOOKUP_NOT_FOUND : TERM_MAP_LOOKUP_OUT_OF_MEMORY;
    }
    return boxed_words(map)[term_get_map_value_offset() + pos];
}

term term_get_map_assoc(term map, term key, GlobalContext *glb)
{
    term value = term_map_lookup(map, key, glb);
    if (UNLIKELY(value == TERM_MAP_LOOKUP_OUT_OF_MEMORY)) {
        // TODO: do not AVM_ABORT, return out of memory error
        AVM_ABORT();
    }
    return value;
}

avm_float_t term_conv_to_float(term t)
{
    if (term_is_float(t)) {
        return term_to_float(t);
    } else if (term_is_integer(t)) {
        return term_to_int(t);
    } else if (term_is_boxed_integer(t)) {
        size_t boxed_size = term_boxed_size(t);
        switch (boxed_size) {
            case 0:
                UNREACHABLE();
            case 1:
                return term_unbox_int(t);
#if BOXED_TERMS_REQUIRED_FOR_INT64 == 2
            case 2:
                return term_unbox_int64(t);
#endif
            default: {
                const intn_digit_t *num;
                size_t num_len;
                intn_integer_sign_t num_sign;
                term_to_bigint(t, &num, &num_len, &num_sign);

                return intn_to_double(num, num_len, num_sign);
            }
        }
    } else {
        UNREACHABLE();
    }
}

term term_from_resource_type_and_serialize_ref(uint64_t resource_type_ptr, uint64_t resource_serialize_key, Heap *heap, GlobalContext *glb)
{
#if UINTPTR_MAX == UINT32_MAX
    if ((resource_type_ptr >> 32) == 0) {
#endif
        struct ResourceType *resource_type = NULL;
        void *resource_ptr = NULL;
        struct ListHead *item;
        struct ListHead *resource_types = synclist_rdlock(&glb->resource_types);
        LIST_FOR_EACH (item, resource_types) {
            resource_type = GET_LIST_ENTRY(item, struct ResourceType, head);
            if ((uint64_t) (uintptr_t) resource_type == resource_type_ptr) {
                break;
            }
            resource_type = NULL;
        }
        synclist_unlock(&glb->resource_types);
        if (resource_type) {
            resource_ptr = resource_unserialize(resource_type, resource_serialize_key);
            if (resource_ptr) {
                return term_from_resource(resource_ptr, heap);
            }
        }
#if UINTPTR_MAX == UINT32_MAX
    }
#endif
    // Return a local ref as a stale resource
    uint64_t ref_ticks = globalcontext_get_ref_ticks(glb);
    return term_from_ref_ticks(ref_ticks, heap);
}

term term_from_resource_binary(void *obj, const void *data, size_t size, Heap *heap, GlobalContext *glb)
{
    struct ResourceBinary *resource_binary = enif_alloc_resource(glb->resource_binary_resource_type, sizeof(struct ResourceBinary));
    resource_binary->managing_resource = refc_binary_from_data(obj);
    resource_binary->data = data;

    struct RefcBinary *refc = refc_binary_from_data(resource_binary);
    term *boxed_value = memory_heap_alloc(heap, TERM_BOXED_REFC_BINARY_SIZE);
    boxed_value[0] = ((TERM_BOXED_REFC_BINARY_SIZE - 1) << 6) | TERM_BOXED_REFC_BINARY;
    boxed_value[1] = (term) size;
    boxed_value[2] = (term) RefcBinaryIsResourceManaged;
    boxed_value[3] = (term) refc;
    term ret = ((term) boxed_value) | TERM_PRIMARY_BOXED;
    // Add the resource to the mso list
    refc_binary_add_refcount(refc, 1);
    heap->root->mso_list = term_list_init_prepend(boxed_value + REFC_BINARY_CONS_OFFSET, ret, heap->root->mso_list);
    refc_binary_increment_refcount(resource_binary->managing_resource);

    refc_binary_decrement_refcount(refc, glb);
    return ret;
}

// --- Large (hash-backed) map accessor bridges ----------------------------
// term.h dispatches the position-based map accessors here for hash maps,
// keeping termmap_champ.h out of that widely-included header. A hash map's
// boxed payload is [ marker | root | size ]. Positions index the trie's walk
// order, which is stable but is not the key order: only the legacy positional
// iterators use them, and each costs a walk, so new callers should look the
// key up (term_map_hash_get) or iterate with a cursor instead.

term term_map_hash_value_at(term map, avm_uint_t pos)
{
    return termmap_champ_select_value(term_get_map_hash_root(map), (size_t) pos);
}

term term_map_hash_key_at(term map, avm_uint_t pos)
{
    return termmap_champ_select_key(term_get_map_hash_root(map), (size_t) pos);
}

int term_map_hash_find_pos(term map, term key, GlobalContext *global)
{
    int rank = termmap_champ_rank(term_get_map_hash_root(map), key, global);
    return rank < 0 ? TERM_MAP_NOT_FOUND : rank;
}

term term_map_hash_get(term map, term key, GlobalContext *global)
{
    return termmap_champ_get(term_get_map_hash_root(map), key, global);
}

term *term_map_sorted_array(term map, GlobalContext *global)
{
    int size = term_get_map_size(map);
    term *arr = malloc(2 * (size_t) size * sizeof(term));
    if (IS_NULL_PTR(arr)) {
        return NULL;
    }
    if (term_is_map_hash(map)) {
        if (UNLIKELY(!termmap_champ_fill_array_sorted(
                term_get_map_hash_root(map), arr, (size_t) size, global))) {
            free(arr);
            return NULL;
        }
        return arr;
    }
    const term *keys = term_to_const_term_ptr(term_get_map_keys(map)) + 1;
    const term *values = term_to_const_term_ptr(map) + term_get_map_value_offset();
    for (int i = 0; i < size; i++) {
        arr[2 * i] = keys[i];
        arr[2 * i + 1] = values[i];
    }
    return arr;
}
