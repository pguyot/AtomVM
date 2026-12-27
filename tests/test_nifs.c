/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

// NIFs that only test-erlang has: this is linked instead of the file that it
// includes, that is in the platform library.
#define platform_nifs_get_nif generic_unix_get_nif
#include "platform_nifs.c"
#undef platform_nifs_get_nif

#include "context.h"

const struct Nif *platform_nifs_get_nif(const char *nifname);

// No NIF of the VM raises an error with its arguments in the stacktrace after it has
// collected garbage. This is allowed, as they are roots: see VALIDATE_ARG in nifs.c.
//
// The test needs all the arguments to be at other addresses than before the call. The
// collection does not ensure it: the heap is copied twice, and the second copy can be
// where the heap was, as this was freed after the first one. So the NIF also puts new
// tuples in place of its arguments.
static term nif_collect_and_fail(Context *ctx, int argc, term argv[])
{
    term before[4];
    if (UNLIKELY(argc != 4)) {
        RAISE_ERROR(BADARITY_ATOM);
    }
    for (int i = 0; i < argc; i++) {
        before[i] = argv[i];
    }
    // Two tuples for each argument, see below
    if (UNLIKELY(memory_ensure_free_opt(ctx, 2 * 4 * TUPLE_SIZE(2), MEMORY_FORCE_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    for (int i = 0; i < argc; i++) {
        term moved;
        do {
            moved = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(moved, 0, term_from_int(term_to_int(term_get_tuple_element(argv[i], 0)) + 1));
            term_put_tuple_element(moved, 1, term_get_tuple_element(argv[i], 1));
            // If this is where the argument was, the next one is not.
            // NOLINT(term-use-after-gc) only the addresses are compared
        } while (moved == before[i]);
        argv[i] = moved;
    }
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);
    ctx->exception_reason = BADARG_ATOM;
    return term_invalid_term();
}

static const struct Nif collect_and_fail_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_collect_and_fail
};

const struct Nif *platform_nifs_get_nif(const char *nifname)
{
    if (strcmp("test_nifs:collect_and_fail/4", nifname) == 0) {
        return &collect_and_fail_nif;
    }
    return generic_unix_get_nif(nifname);
}
