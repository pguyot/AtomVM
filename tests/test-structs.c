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

// Assertions are the point of this suite: keep them in every build type.
#undef NDEBUG
#include <assert.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifndef AVM_NO_SMP
#include <pthread.h>
#include <unistd.h>
#endif

#include "atom_table.h"
#include "module.h"
#include "term.h"
#include "utils.h"
#include "valueshashtable.h"

// clang-format off
static const char *const false_atom = "\x05" "false";
static const char *const true_atom = "\x04" "true";

static const char *const ok_atom = "\x2" "ok";
static const char *const error_atom = "\x5" "error";

static const char *const undefined_atom = "\x9" "undefined";

static const char *const badarg_atom = "\x6" "badarg";
static const char *const badarith_atom = "\x08" "badarith";
static const char *const badarity_atom = "\x08" "badarity";
static const char *const badfun_atom = "\x06" "badfun";
static const char *const system_limit_atom = "\xC" "system_limit";
static const char *const function_clause_atom = "\x0F" "function_clause";
static const char *const try_clause_atom = "\xA" "try_clause";
static const char *const out_of_memory_atom = "\xD" "out_of_memory";
static const char *const overflow_atom = "\x8" "overflow";

static const char *const flush_atom = "\x5" "flush";
static const char *const heap_size_atom = "\x9" "heap_size";
static const char *const latin1_atom = "\x6" "latin1";
static const char *const max_heap_size_atom = "\xD" "max_heap_size";
static const char *const memory_atom = "\x6" "memory";
static const char *const message_queue_len_atom = "\x11" "message_queue_len";
static const char *const puts_atom = "\x4" "puts";
static const char *const stack_size_atom = "\xA" "stack_size";
static const char *const min_heap_size_atom = "\xD" "min_heap_size";
static const char *const process_count_atom = "\xD" "process_count";
static const char *const port_count_atom = "\xA" "port_count";
static const char *const atom_count_atom = "\xA" "atom_count";
static const char *const system_architecture_atom = "\x13" "system_architecture";
static const char *const wordsize_atom = "\x8" "wordsize";

static const char *const decimals_atom = "\x8" "decimals";
static const char *const scientific_atom = "\xA" "scientific";
static const char *const compact_atom = "\x7" "compact";

static const char *const badmatch_atom = "\x8" "badmatch";
static const char *const case_clause_atom = "\xB" "case_clause";
static const char *const if_clause_atom = "\x9" "if_clause";
static const char *const throw_atom = "\x5" "throw";
static const char *const low_entropy_atom = "\xB" "low_entropy";
static const char *const unsupported_atom = "\xB" "unsupported";
static const char *const used_atom = "\x4" "used";
static const char *const all_atom = "\x3" "all";
static const char *const start_atom = "\x5" "start";

static const char *const undef_atom = "\x5" "undef";
static const char *const vm_abort_atom = "\x8" "vm_abort";

static const char *const link_atom = "\x4" "link";
static const char *const monitor_atom = "\x7" "monitor";
static const char *const normal_atom = "\x6" "normal";
static const char *const down_atom = "\x4" "DOWN";
static const char *const process_atom = "\x7" "process";
static const char *const nocatch_atom = "\x7" "nocatch";
static const char *const refc_binary_info_atom = "\x10" "refc_binary_info";
static const char *const noproc_atom = "\x6" "noproc";
static const char *const trap_exit_atom = "\x9" "trap_exit";
static const char *const exit_atom = "\x4" "EXIT";

static const char *const badmap_atom = "\x6" "badmap";
static const char *const badkey_atom = "\x6" "badkey";
static const char *const none_atom = "\x4" "none";

static const char *const io_request_atom = "\xA" "io_request";
static const char *const io_reply_atom = "\x8" "io_reply";
static const char *const put_chars_atom = "\x9" "put_chars";

static const char *const lowercase_exit_atom = "\x4" "exit";
static const char *const atomvm_version_atom = "\xE" "atomvm_version";

static const char *const second_atom = "\x6" "second";
static const char *const millisecond_atom = "\xB" "millisecond";
static const char *const microsecond_atom = "\xB" "microsecond";

static const char *const infinity_atom = "\x8" "infinity";
static const char *const timeout_value_atom = "\xD" "timeout_value";

static const char *const schedulers_atom = "\xA" "schedulers";
static const char *const schedulers_online_atom = "\x11" "schedulers_online";

static const char *const append_atom = "\x6" "append";
static const char *const private_append_atom = "\xE" "private_append";
static const char *const binary_atom = "\x6" "binary";
static const char *const integer_atom = "\x7" "integer";
static const char *const little_atom = "\x6" "little";
static const char *const native_atom = "\x6" "native";
static const char *const string_atom = "\x6" "string";
static const char *const utf8_atom = "\x4" "utf8";
static const char *const utf16_atom = "\x5" "utf16";
static const char *const utf32_atom = "\x5" "utf32";
static const char *const badrecord_atom = "\x9" "badrecord";

static const char *const copy_atom = "\x4" "copy";
static const char *const reuse_atom = "\x5" "reuse";
static const char *const ensure_at_least_atom = "\xF" "ensure_at_least";
static const char *const ensure_exactly_atom = "\xE" "ensure_exactly";
static const char *const skip_atom = "\x4" "skip";
static const char *const get_tail_atom = "\x8" "get_tail";
static const char *const equal_colon_equal_atom = "\x3" "=:=";
static const char *const signed_atom = "\x6" "signed";

static const char *const machine_atom = "\x7" "machine";
static const char *const avm_floatsize_atom = "\xD" "avm_floatsize";

static const char *const close_atom = "\x5" "close";
static const char *const closed_atom = "\x6" "closed";
static const char *const port_atom = "\x4" "port";

static const char *const info_atom = "\x4" "info";

static const char *const module_atom = "\x06" "module";

static const char *const select_atom = "\x6" "select";
static const char *const ready_input_atom = "\xB" "ready_input";
static const char *const ready_output_atom = "\xC" "ready_output";

static const char *const attributes_atom = "\xA" "attributes";
static const char *const compile_atom = "\x7" "compile";
static const char *const exports_atom = "\x7" "exports";

static const char *const incomplete_atom = "\xA" "incomplete";

static const char *const kill_atom = "\x4" "kill";
static const char *const killed_atom = "\x6" "killed";
static const char *const links_atom = "\x5" "links";

static const char *const total_heap_size_atom = "\xF" "total_heap_size";
static const char *const atomvm_heap_growth_atom = "\x12" "atomvm_heap_growth";
static const char *const bounded_free_atom = "\xC" "bounded_free";
static const char *const minimum_atom = "\x7" "minimum";
static const char *const fibonacci_atom = "\x9" "fibonacci";
// clang-format on

void test_valueshashtable(void)
{
    struct ValuesHashTable *htable = valueshashtable_new();
    assert(valueshashtable_insert(htable, 0xABCDEF01, 0x12345678) == 1);
    assert(valueshashtable_get_value(htable, 0xBBCDEF01, 0xCAFEBABE) == 0xCAFEBABE);
    assert(valueshashtable_get_value(htable, 0xABCDEF01, 0xCAFEBABE) == 0x12345678);

    assert(valueshashtable_insert(htable, 0xBBCDEF01, 0x11223344) == 1);
    assert(valueshashtable_get_value(htable, 0xBBCDEF01, 0xCAFEBABE) == 0x11223344);
    assert(valueshashtable_get_value(htable, 0xABCDEF01, 0xCAFEBABE) == 0x12345678);

    for (unsigned long i = 0; i < 2000; i++) {
        assert(valueshashtable_insert(htable, 0xBBDDBBDD + i, 0xEEFFEEFF + i) == 1);
    }

    for (unsigned long i = 0; i < 2000; i++) {
        assert(valueshashtable_get_value(htable, 0xBBDDBBDD + i, 0xCAFEBABE) == 0xEEFFEEFFL + i);
        assert(valueshashtable_get_value(htable, 0xABDDBBDD + i, 0xCAFEBABE) == 0xCAFEBABE);
    }

    valueshashtable_destroy(htable);
}

atom_index_t insert_atoms_into_atom_table(struct AtomTable *table)
{
    atom_index_t global_atom_index;
    atom_index_t decimals_index;
    enum AtomTableEnsureAtomResult r;

    r = atom_table_ensure_atom(table, (const uint8_t *) false_atom + 1, false_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) true_atom + 1, true_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) ok_atom + 1, ok_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) error_atom + 1, error_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) undefined_atom + 1, undefined_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badarg_atom + 1, badarg_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badarith_atom + 1, badarith_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badarity_atom + 1, badarity_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badfun_atom + 1, badfun_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) function_clause_atom + 1, function_clause_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) try_clause_atom + 1, try_clause_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) out_of_memory_atom + 1, out_of_memory_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) overflow_atom + 1, overflow_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) system_limit_atom + 1, system_limit_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) flush_atom + 1, flush_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) heap_size_atom + 1, heap_size_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) latin1_atom + 1, latin1_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) max_heap_size_atom + 1, max_heap_size_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) memory_atom + 1, memory_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) message_queue_len_atom + 1, message_queue_len_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) puts_atom + 1, puts_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) stack_size_atom + 1, stack_size_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) min_heap_size_atom + 1, min_heap_size_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) process_count_atom + 1, process_count_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) port_count_atom + 1, port_count_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) atom_count_atom + 1, atom_count_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) system_architecture_atom + 1, system_architecture_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) wordsize_atom + 1, wordsize_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) decimals_atom + 1, decimals_atom[0], AtomTableNoOpts, &decimals_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) scientific_atom + 1, scientific_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) compact_atom + 1, compact_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badmatch_atom + 1, badmatch_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) case_clause_atom + 1, case_clause_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) if_clause_atom + 1, if_clause_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) throw_atom + 1, throw_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) low_entropy_atom + 1, low_entropy_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) unsupported_atom + 1, unsupported_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) used_atom + 1, used_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) all_atom + 1, all_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) start_atom + 1, start_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) undef_atom + 1, undef_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) vm_abort_atom + 1, vm_abort_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) link_atom + 1, link_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) monitor_atom + 1, monitor_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) normal_atom + 1, normal_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) down_atom + 1, down_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) process_atom + 1, process_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) nocatch_atom + 1, nocatch_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) refc_binary_info_atom + 1, refc_binary_info_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) noproc_atom + 1, noproc_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) trap_exit_atom + 1, trap_exit_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) exit_atom + 1, exit_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badmap_atom + 1, badmap_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badkey_atom + 1, badkey_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) none_atom + 1, none_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) io_request_atom + 1, io_request_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) io_reply_atom + 1, io_reply_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) put_chars_atom + 1, put_chars_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) lowercase_exit_atom + 1, lowercase_exit_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) atomvm_version_atom + 1, atomvm_version_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) second_atom + 1, second_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) millisecond_atom + 1, millisecond_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) microsecond_atom + 1, microsecond_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) infinity_atom + 1, infinity_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) timeout_value_atom + 1, timeout_value_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) schedulers_atom + 1, schedulers_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) schedulers_online_atom + 1, schedulers_online_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) append_atom + 1, append_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) private_append_atom + 1, private_append_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) binary_atom + 1, binary_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) integer_atom + 1, integer_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) little_atom + 1, little_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) native_atom + 1, native_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) string_atom + 1, string_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) utf8_atom + 1, utf8_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) utf16_atom + 1, utf16_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) utf32_atom + 1, utf32_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) badrecord_atom + 1, badrecord_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) copy_atom + 1, copy_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) reuse_atom + 1, reuse_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) ensure_at_least_atom + 1, ensure_at_least_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) ensure_exactly_atom + 1, ensure_exactly_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) skip_atom + 1, skip_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) get_tail_atom + 1, get_tail_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) equal_colon_equal_atom + 1, equal_colon_equal_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) signed_atom + 1, signed_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) machine_atom + 1, machine_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) avm_floatsize_atom + 1, avm_floatsize_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) close_atom + 1, close_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) closed_atom + 1, closed_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) port_atom + 1, port_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) info_atom + 1, info_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) module_atom + 1, module_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) select_atom + 1, select_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) ready_input_atom + 1, ready_input_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) ready_output_atom + 1, ready_output_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) attributes_atom + 1, attributes_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) compile_atom + 1, compile_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) exports_atom + 1, exports_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) incomplete_atom + 1, incomplete_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) kill_atom + 1, kill_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) killed_atom + 1, killed_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) links_atom + 1, links_atom[0], AtomTableNoOpts, &global_atom_index);

    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) total_heap_size_atom + 1, total_heap_size_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) atomvm_heap_growth_atom + 1, atomvm_heap_growth_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) bounded_free_atom + 1, bounded_free_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) minimum_atom + 1, minimum_atom[0], AtomTableNoOpts, &global_atom_index);
    assert(r == AtomTableEnsureAtomOk);
    r = atom_table_ensure_atom(table, (const uint8_t *) fibonacci_atom + 1, fibonacci_atom[0], AtomTableNoOpts, &global_atom_index);

    return decimals_index;
}

// Compare ordering must hold across node-group boundaries (groups are
// chained as the table grows) and stay consistent with a direct
// memcmp-style oracle on the atom names.
void test_atom_table_cmp_many(void)
{
    struct AtomTable *table = atom_table_new();
    enum
    {
        N = 3000
    };
    static char names[N][16];
    static size_t lens[N];
    atom_index_t idx[N];
    for (int i = 0; i < N; i++) {
        lens[i] = (size_t) snprintf(names[i], sizeof(names[i]), "a%d_%d", i % 7, i);
        enum AtomTableEnsureAtomResult r = atom_table_ensure_atom(
            table, (const uint8_t *) names[i], lens[i], AtomTableNoOpts, &idx[i]);
        assert(r == AtomTableEnsureAtomOk);
    }
    unsigned seed = 42;
    for (int t = 0; t < 20000; t++) {
        seed = seed * 1103515245 + 12345;
        int a = (seed >> 8) % N;
        seed = seed * 1103515245 + 12345;
        int b = (seed >> 8) % N;
        size_t min_len = lens[a] < lens[b] ? lens[a] : lens[b];
        int oracle = memcmp(names[a], names[b], min_len);
        if (oracle == 0 && lens[a] != lens[b]) {
            oracle = lens[a] > lens[b] ? 1 : -1;
        }
        int got = atom_table_cmp_using_atom_index(table, idx[a], idx[b]);
        assert((oracle == 0 && got == 0) || (oracle < 0 && got < 0) || (oracle > 0 && got > 0));
    }
    atom_table_destroy(table);
}

void test_atom_table(void)
{
    struct AtomTable *table = atom_table_new();

    enum AtomTableEnsureAtomResult r;
    atom_index_t new_index;
    r = atom_table_ensure_atom(table, (const uint8_t *) "ciao", 4, AtomTableAlreadyExisting, &new_index);
    assert(r == AtomTableEnsureAtomNotFound);

    r = atom_table_ensure_atom(table, (const uint8_t *) "bar", 3, AtomTableNoOpts, &new_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(new_index == 0);

    atom_index_t ciao_index;
    r = atom_table_ensure_atom(table, (const uint8_t *) "ciao", 4, AtomTableNoOpts, &ciao_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(ciao_index == 1);

    atom_index_t foo_index;
    r = atom_table_ensure_atom(table, (const uint8_t *) "foo", 3, AtomTableNoOpts, &foo_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(foo_index == 2);

    r = atom_table_ensure_atom(table, (const uint8_t *) "foo", 3, AtomTableNoOpts, &foo_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(foo_index == 2);

    r = atom_table_ensure_atom(table, (const uint8_t *) "ciao", 4, AtomTableAlreadyExisting, &ciao_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(ciao_index == 1);

    size_t atom_len_0;
    const uint8_t *atom_data_0 = atom_table_get_atom_string(table, 0, &atom_len_0);
    UNUSED(atom_data_0);
    assert(atom_len_0 == 3);

    atom_index_t decimals_index = insert_atoms_into_atom_table(table);

    r = atom_table_ensure_atom(table, (const uint8_t *) "decimals", 8, AtomTableNoOpts, &new_index);
    assert(r == AtomTableEnsureAtomOk);
    assert(new_index == decimals_index);

    atom_table_destroy(table);
}

static atom_index_t ensure_atom(struct AtomTable *table, const char *name)
{
    atom_index_t index;
    enum AtomTableEnsureAtomResult r
        = atom_table_ensure_atom(table, (const uint8_t *) name, strlen(name), AtomTableNoOpts, &index);
    assert(r == AtomTableEnsureAtomOk);
    return index;
}

// On 64-bit systems the hash of an atom only depends on its text. Elsewhere it
// is computed from its index, so that it differs for all atoms.
static void test_atom_table_hash(void)
{
    // The last two have the same hash
    static const char *const names[] = { "", "a", "ok", "hello_world", "ktree_get", "activate_connection" };
    const int count = sizeof(names) / sizeof(names[0]);

    struct AtomTable *table1 = atom_table_new();
    struct AtomTable *table2 = atom_table_new();

    uint8_t bulk[64];
    size_t bulk_len = 0;
    for (int i = 0; i < count; i++) {
        ensure_atom(table1, names[i]);
        size_t len = strlen(names[i]);
        bulk[bulk_len++] = (uint8_t) len;
        memcpy(bulk + bulk_len, names[i], len);
        bulk_len += len;
    }
    assert(bulk_len <= sizeof(bulk));

    // Other indexes, atoms that are added at once, and a table that grew
    ensure_atom(table2, "another_atom");
    atom_index_t indexes[sizeof(names) / sizeof(names[0])];
    enum AtomTableEnsureAtomResult r = atom_table_ensure_atoms(table2, bulk, count, indexes, 0);
    assert(r == AtomTableEnsureAtomOk);
    char other_names[500][16];
    for (int i = 0; i < 500; i++) {
        snprintf(other_names[i], sizeof(other_names[i]), "other_%d", i);
        ensure_atom(table2, other_names[i]);
    }

    for (int i = 0; i < count; i++) {
        atom_index_t index1 = ensure_atom(table1, names[i]);
        atom_index_t index2 = ensure_atom(table2, names[i]);
        assert(index1 != index2 && index2 == indexes[i]);
        uint32_t hash1 = atom_table_get_atom_hash(table1, index1);
        uint32_t hash2 = atom_table_get_atom_hash(table2, index2);
#if UINTPTR_MAX > UINT32_MAX
        assert(hash1 == hash2);
#else
        assert(hash1 != hash2);
#endif
        for (int j = 0; j < i; j++) {
            bool same = atom_table_get_atom_hash(table1, ensure_atom(table1, names[j])) == hash1;
#if UINTPTR_MAX > UINT32_MAX
            assert(same == (i == count - 1 && j == count - 2));
#else
            assert(!same);
#endif
        }
    }

    atom_table_destroy(table1);
    atom_table_destroy(table2);
}

static void test_atom_table_bulk_grow(void)
{
    struct AtomTable *table = atom_table_new();

    const int batches = 40;
#define PER_BATCH 17
    int next_id = 0;

    // Bulk atom_table_ensure_atoms does not copy the atom bytes: the stored keys
    // point into the supplied buffer (modules keep their binary alive). Use a
    // single buffer that outlives the table for all batches.
    uint8_t *buf = malloc(batches * PER_BATCH * 64);
    assert(buf != NULL);
    uint8_t *p = buf;

    for (int b = 0; b < batches; b++) {
        uint8_t *batch_start = p;
        char name[64];
        for (int i = 0; i < PER_BATCH; i++) {
            int len = snprintf(name, sizeof(name), "bulk_atom_%d", next_id++);
            *p++ = (uint8_t) len;
            memcpy(p, name, len);
            p += len;
        }
        atom_index_t translate[PER_BATCH];
        enum AtomTableEnsureAtomResult r
            = atom_table_ensure_atoms(table, batch_start, PER_BATCH, translate, 0);
        assert(r == AtomTableEnsureAtomOk);
    }

    int total = batches * PER_BATCH;
    assert((int) atom_table_count(table) == total);

    // Every atom must still be retrievable both by index and by name.
    for (int id = 0; id < total; id++) {
        char name[64];
        int len = snprintf(name, sizeof(name), "bulk_atom_%d", id);

        size_t got_len;
        const uint8_t *got = atom_table_get_atom_string(table, id, &got_len);
        assert(got != NULL);
        assert((int) got_len == len);
        assert(memcmp(got, name, len) == 0);

        atom_index_t found;
        enum AtomTableEnsureAtomResult r = atom_table_ensure_atom(
            table, (const uint8_t *) name, len, AtomTableAlreadyExisting, &found);
        assert(r == AtomTableEnsureAtomOk);
        assert((int) found == id);
    }

    atom_table_destroy(table);
    free(buf);
#undef PER_BATCH
}

#if !defined(AVM_NO_SMP) && !defined(_WIN32)
// Regression: an out-of-range index lookup must not leave the table lock
// held (atom_table_get_atom_ptr_and_len used to re-lock instead of unlock
// on the NULL path, deadlocking the next writer).
static void test_atom_table_oob_index_then_insert(void)
{
    struct AtomTable *table = atom_table_new();

    size_t len;
    atom_ref_t ref = atom_table_get_atom_ptr_and_len(table, 12345, &len);
    assert(ref == NULL);

    alarm(5); // deadlock watchdog: SIGALRM kills the test if insert blocks
    atom_index_t idx;
    enum AtomTableEnsureAtomResult r
        = atom_table_ensure_atom(table, (const uint8_t *) "after_oob", 9, AtomTableNoOpts, &idx);
    alarm(0);
    assert(r == AtomTableEnsureAtomOk);
    assert(idx == 0);

    atom_table_destroy(table);
}

enum
{
    CONC_ATOMS = 30000
};

struct ConcurrentAtomTableCtx
{
    struct AtomTable *table;
    volatile int writer_done;
};

static void concurrent_atom_name(int id, char *buf, size_t *out_len)
{
    *out_len = (size_t) snprintf(buf, 32, "conc_%d", id);
}

static void *concurrent_atoms_writer(void *arg)
{
    struct ConcurrentAtomTableCtx *ctx = arg;
    for (int i = 0; i < CONC_ATOMS; i++) {
        char name[32];
        size_t len;
        concurrent_atom_name(i, name, &len);
        atom_index_t idx;
        enum AtomTableEnsureAtomResult r = atom_table_ensure_atom(
            ctx->table, (const uint8_t *) name, len, AtomTableCopyAtom, &idx);
        assert(r == AtomTableEnsureAtomOk);
        assert((int) idx == i);
    }
    ctx->writer_done = 1;
    return NULL;
}

static void *concurrent_atoms_reader(void *arg)
{
    struct ConcurrentAtomTableCtx *ctx = arg;
    unsigned seed = (unsigned) (uintptr_t) &arg;
    while (!ctx->writer_done) {
        size_t n = atom_table_count(ctx->table);
        if (n < 2) {
            continue;
        }
        seed = seed * 1103515245 + 12345;
        int a = (seed >> 8) % n;
        seed = seed * 1103515245 + 12345;
        int b = (seed >> 8) % n;

        char name_a[32], name_b[32];
        size_t len_a, len_b;
        concurrent_atom_name(a, name_a, &len_a);
        concurrent_atom_name(b, name_b, &len_b);

        size_t min_len = len_a < len_b ? len_a : len_b;
        int oracle = memcmp(name_a, name_b, min_len);
        if (oracle == 0 && len_a != len_b) {
            oracle = len_a > len_b ? 1 : -1;
        }
        int got = atom_table_cmp_using_atom_index(ctx->table, a, b);
        assert((oracle == 0 && got == 0) || (oracle < 0 && got < 0) || (oracle > 0 && got > 0));

        size_t got_len;
        const uint8_t *got_str = atom_table_get_atom_string(ctx->table, a, &got_len);
        assert(got_str != NULL);
        assert(got_len == len_a);
        assert(memcmp(got_str, name_a, len_a) == 0);
    }
    return NULL;
}

// Readers race index-based lookups against a writer growing the table
// through many index-array growth steps and bucket rehashes.
static void test_atom_table_concurrent_reads(void)
{
    struct AtomTable *table = atom_table_new();
    struct ConcurrentAtomTableCtx ctx = { .table = table, .writer_done = 0 };

    pthread_t writer;
    pthread_t readers[3];
    int r = pthread_create(&writer, NULL, concurrent_atoms_writer, &ctx);
    assert(r == 0);
    for (int i = 0; i < 3; i++) {
        r = pthread_create(&readers[i], NULL, concurrent_atoms_reader, &ctx);
        assert(r == 0);
    }
    pthread_join(writer, NULL);
    for (int i = 0; i < 3; i++) {
        pthread_join(readers[i], NULL);
    }
    assert(atom_table_count(table) == CONC_ATOMS);
    atom_table_destroy(table);
}
#endif

static void test_cp_encoding(void)
{
    // A stack Module is suitably aligned; only module_index is read by make_cp.
    Module m;
    memset(&m, 0, sizeof(m));
    m.module_index = 300; // >= 256: the case the old 8-bit packing overflowed.

    // Offsets up to the 64-bit packing limit (offset << 2 must fit in 24 bits).
    unsigned int offsets[] = { 0, 4, 1000, (1u << 20), (1u << 22) - 4 };
    for (size_t i = 0; i < sizeof(offsets) / sizeof(offsets[0]); i++) {
        unsigned int off = offsets[i];
        cp_t cp = make_cp(&m, off);

        // Offset round-trips.
        assert(cp_to_offset(cp) == off);

        // Module identity round-trips.
#if TERM_BITS == 64
        // 64-bit: the module index is packed in the high bits.
        assert((unsigned int) (cp >> 24) == 300u);
#else
        // 32-bit: the Module pointer is stored directly (no index lookup).
        assert(cp_to_module(cp, NULL) == &m);
#endif

        // store_cp/load_cp round-trip across the on-stack representation.
        term slots[2] = { 0, 0 };
        store_cp(slots, cp);
        assert(load_cp(slots) == cp);

        // Every stored slot must be GC-safe (low 2 bits clear => TERM_PRIMARY_CP),
        // so the collector skips it instead of following it as a pointer.
        for (int s = 0; s < CP_SIZE_IN_TERMS; s++) {
            assert((slots[s] & TERM_PRIMARY_MASK) == TERM_PRIMARY_CP);
        }
    }

    // The process-termination sentinel is recognized; a real cp is not.
    assert(cp_is_terminate((cp_t) -1));
    assert(!cp_is_terminate(make_cp(&m, 0)));
}

static void test_catch_encoding(void)
{
    _Static_assert(offsetof(Module, module_index) == 0, "module_index must be at offset 0");
    _Static_assert(offsetof(Module, catch_labels_base) == 4, "catch_labels_base must be at offset 4");

    Module m;
    memset(&m, 0, sizeof(m));
    m.catch_labels_base = 300u * 512u;

    unsigned int labels[] = { 0, 1, 42, 511 };
    for (size_t i = 0; i < sizeof(labels) / sizeof(labels[0]); i++) {
        term catch_term = module_term_from_catch_label(&m, labels[i]);

        assert(term_is_catch_label(catch_term));
        assert(term_to_catch_id(catch_term) == m.catch_labels_base + labels[i]);

        assert(!term_is_cp(catch_term));
    }

    term max_catch = term_from_catch_id(TERM_MAX_CATCH_ID);
    assert(term_is_catch_label(max_catch));
    assert(term_to_catch_id(max_catch) == TERM_MAX_CATCH_ID);
}

#ifdef JIT_NATIVE_CP
enum
{
    NATIVE_MODULES = 2000, // 2 ^ 4 * 5 ^ 3
    NATIVE_MODULES_START = 0x10000,
    NATIVE_MODULES_SPACING = 0x100,
    NATIVE_MODULES_SIZE = 0x80
};

struct NativeModulesCtx
{
    GlobalContext *global;
    Module *modules;
    // Position in memory of the n-th module that is loaded: n * step
    unsigned int step;
    int ATOMIC inserted;
};

static unsigned int native_module_position(const struct NativeModulesCtx *ctx, int n)
{
    return (unsigned int) (((uint64_t) n * ctx->step) % NATIVE_MODULES);
}

static cp_t native_module_start(const struct NativeModulesCtx *ctx, int n)
{
    return NATIVE_MODULES_START + (cp_t) native_module_position(ctx, n) * NATIVE_MODULES_SPACING;
}

static void insert_native_modules(struct NativeModulesCtx *ctx)
{
    for (int n = 0; n < NATIVE_MODULES; n++) {
        Module *mod = &ctx->modules[n];
        mod->native_code_start = native_module_start(ctx, n);
        mod->native_code_end = mod->native_code_start + NATIVE_MODULES_SIZE;
        globalcontext_insert_native_module(ctx->global, mod);
        ctx->inserted = n + 1;
    }
}

static void check_native_module(const struct NativeModulesCtx *ctx, int n)
{
    cp_t start = native_module_start(ctx, n);
    Module *mod = &ctx->modules[n];
    assert(globalcontext_get_module_by_native_cp(ctx->global, start) == mod);
    assert(globalcontext_get_module_by_native_cp(ctx->global, start + NATIVE_MODULES_SIZE - 4) == mod);
    assert(globalcontext_get_module_by_native_cp(ctx->global, start + NATIVE_MODULES_SIZE) == NULL);
    assert(globalcontext_get_module_by_native_cp(ctx->global, start - 4) == NULL);
}

#ifndef AVM_NO_SMP
static void *native_modules_reader(void *arg)
{
    const struct NativeModulesCtx *ctx = arg;
    unsigned int seed = (unsigned int) (uintptr_t) &arg;
    int inserted;
    do {
        inserted = ctx->inserted;
        if (inserted > 0) {
            seed = seed * 1103515245 + 12345;
            check_native_module(ctx, (int) ((seed >> 8) % (unsigned int) inserted));
            // The last one that was inserted
            check_native_module(ctx, inserted - 1);
        }
    } while (inserted < NATIVE_MODULES);
    return NULL;
}
#endif

static void test_native_modules_step(unsigned int step)
{
    struct NativeModulesCtx ctx = { .step = step, .inserted = 0 };
    ctx.global = globalcontext_new();
    assert(ctx.global != NULL);
    ctx.modules = calloc(NATIVE_MODULES, sizeof(Module));
    assert(ctx.modules != NULL);

    assert(globalcontext_get_module_by_native_cp(ctx.global, NATIVE_MODULES_START) == NULL);

#ifndef AVM_NO_SMP
    // Modules are found while others are inserted
    pthread_t readers[3];
    for (int i = 0; i < 3; i++) {
        int r = pthread_create(&readers[i], NULL, native_modules_reader, &ctx);
        assert(r == 0);
    }
#endif
    insert_native_modules(&ctx);
#ifndef AVM_NO_SMP
    for (int i = 0; i < 3; i++) {
        pthread_join(readers[i], NULL);
    }
#endif

    for (int n = 0; n < NATIVE_MODULES; n++) {
        check_native_module(&ctx, n);
    }
    assert(globalcontext_get_module_by_native_cp(ctx.global, 0) == NULL);
    assert(globalcontext_get_module_by_native_cp(ctx.global, NATIVE_MODULES_START + (cp_t) NATIVE_MODULES * NATIVE_MODULES_SPACING) == NULL);

    globalcontext_destroy(ctx.global);
    free(ctx.modules);
}

static void test_native_modules(void)
{
    // By increasing address, by decreasing one and in no order. Steps have no
    // common divisor with the number of modules.
    test_native_modules_step(1);
    test_native_modules_step(NATIVE_MODULES - 1);
    test_native_modules_step(1237);
}
#endif

#ifndef AVM_NO_JIT
static void test_aarch64_follow_branch(void)
{
    const uintptr_t address = 0x10000000;

    // b
    assert(jit_aarch64_follow_branch(0x14000000, address) == address);
    assert(jit_aarch64_follow_branch(0x14000001, address) == address + 4);
    assert(jit_aarch64_follow_branch(0x14000123, address) == address + 0x48C);
    assert(jit_aarch64_follow_branch(0x17FFFFFF, address) == address - 4);
    assert(jit_aarch64_follow_branch(0x17FFFEDD, address) == address - 0x48C);
    // The furthest ones: 128 MiB, less one instruction forward
    assert(jit_aarch64_follow_branch(0x15FFFFFF, address) == address + 0x7FFFFFC);
    assert(jit_aarch64_follow_branch(0x16000000, address) == address - 0x8000000);

    // Other instructions, with the same distance
    const uint32_t others[] = {
        0x94000123, // bl
        0x97FFFEDD, // bl, backward
        0x54002460, // b.eq
        0x5400246E, // b.al
        0x54002470, // bc.eq
        0xB4002460, // cbz x0
        0x36002460, // tbz w0, #0
        0xD61F0200, // br x16
        0xD65F03C0, // ret
        0xD503201F, // nop
        0x10000123, // adr x3
        0x18000123, // ldr w3, literal
        0x34000123, // cbz w3
        0x00000000, // udf #0
        0xFFFFFFFF // not allocated, what erased flash has
    };
    for (size_t i = 0; i < sizeof(others) / sizeof(others[0]); i++) {
        assert(jit_aarch64_follow_branch(others[i], address) == address);
    }
}
#endif

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_valueshashtable();
    test_atom_table();
    test_atom_table_hash();
    test_atom_table_bulk_grow();
    test_atom_table_cmp_many();
#if !defined(AVM_NO_SMP) && !defined(_WIN32)
    test_atom_table_oob_index_then_insert();
    test_atom_table_concurrent_reads();
#endif
    test_cp_encoding();
    test_catch_encoding();
#ifdef JIT_NATIVE_CP
    test_native_modules();
#endif
#ifndef AVM_NO_JIT
    test_aarch64_follow_branch();
#endif

    return EXIT_SUCCESS;
}
