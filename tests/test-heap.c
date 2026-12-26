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

// Assertions are the point of this suite: keep them in every build type.
#undef NDEBUG
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>

#include "context.h"
#include "defaultatoms.h"
#include "globalcontext.h"
#include "memory.h"
#include "refc_binary.h"
#include "term.h"
#include "termmap_champ.h"
#include "utils.h"

void test_memory_ensure_free(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;
    enum MemoryGCResult res = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    size_t memory_size = memory_heap_memory_size(&ctx->heap);
    assert(memory_size == 0);

    res = memory_ensure_free(ctx, TUPLE_SIZE(3));
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == TUPLE_SIZE(3));

    term tuple = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(tuple, 0, OK_ATOM);
    term_put_tuple_element(tuple, 1, TRUE_ATOM);
    term_put_tuple_element(tuple, 2, FALSE_ATOM);

    res = memory_ensure_free_with_roots(ctx, 0, 1, &tuple, MEMORY_FORCE_SHRINK);
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == TUPLE_SIZE(3));

    res = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == 0);
}

void test_gc_ref_count(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;
    enum MemoryGCResult res = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    size_t memory_size = memory_heap_memory_size(&ctx->heap);
    assert(memory_size == 0);

    struct ListHead *refc_binaries = synclist_nolock(&glb->refc_binaries);
    assert(list_is_empty(refc_binaries));

    res = memory_ensure_free(ctx, TUPLE_SIZE(2) + 2 * TERM_BOXED_REFC_BINARY_SIZE);
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == TUPLE_SIZE(2) + 2 * TERM_BOXED_REFC_BINARY_SIZE);

    term refc_one = term_alloc_refc_binary(42, false, &ctx->heap, glb);
    struct RefcBinary *refc_one_ptr = term_refc_binary_ptr(refc_one);
    term refc_two = term_alloc_refc_binary(43, false, &ctx->heap, glb);
    struct RefcBinary *refc_two_ptr = term_refc_binary_ptr(refc_two);

    term tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple, 0, refc_one);
    term_put_tuple_element(tuple, 1, refc_two);

    term roots[2];
    roots[0] = tuple;
    roots[1] = refc_two;

    res = memory_ensure_free_with_roots(ctx, 0, 2, roots, MEMORY_FORCE_SHRINK);
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == TUPLE_SIZE(2) + 2 * TERM_BOXED_REFC_BINARY_SIZE);

    assert(refc_one_ptr->ref_count == 1);
    assert(refc_two_ptr->ref_count == 1);

    res = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    memory_size = memory_heap_memory_size(&ctx->heap);
    assert(res == MEMORY_GC_OK);
    assert(memory_size == 0);

    refc_binaries = synclist_nolock(&glb->refc_binaries);
    assert(list_is_empty(refc_binaries));
}

void test_generational_gc_basic(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    // Allocate a tuple and GC to set HWM
    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(42));
    term_put_tuple_element(tuple1, 1, term_from_int(43));

    term roots[2];
    roots[0] = tuple1;
    roots[1] = term_nil();

    // First GC sets HWM
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.high_water_mark != NULL);
    tuple1 = roots[0];
    assert(term_get_tuple_arity(tuple1) == 2);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(42));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(43));

    // Allocate more data above HWM
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(100));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[1] = tuple2;

    // Second GC should be minor (HWM is set, gc_count < fullsweep_after)
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    tuple1 = roots[0];
    tuple2 = roots[1];

    // Verify data survived
    assert(term_get_tuple_arity(tuple1) == 2);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(42));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(43));
    assert(term_get_tuple_arity(tuple2) == 2);
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(100));
    assert(term_get_tuple_element(tuple2, 1) == tuple1);

    // Verify heap is usable after GC
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, term_from_int(200));
    term_put_tuple_element(tuple3, 1, tuple2);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_generational_gc_promotion(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    // Allocate and GC to promote data to mature
    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(1));
    term_put_tuple_element(tuple1, 1, term_from_int(2));

    term roots[1];
    roots[0] = tuple1;

    // First GC: sets HWM
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    tuple1 = roots[0];

    // Allocate young data
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(3));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;

    // Second GC: minor GC should promote tuple1 to old heap
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start != NULL);
    assert(ctx->heap.old_heap_ptr > ctx->heap.old_heap_start);

    // Verify data is intact
    tuple2 = roots[0];
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(3));
    tuple1 = term_get_tuple_element(tuple2, 1);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(1));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(2));

    // Verify heap is usable after GC
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, term_from_int(4));
    term_put_tuple_element(tuple3, 1, tuple2);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_generational_gc_major_on_force_shrink(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    // Build up an old heap
    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(1));
    term_put_tuple_element(tuple1, 1, term_from_int(2));

    term roots[1];
    roots[0] = tuple1;

    // First GC: sets HWM
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    tuple1 = roots[0];

    // Allocate young, then minor GC to promote
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(3));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;

    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start != NULL);

    // Verify heap is usable after minor GC
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, term_from_int(4));
    term_put_tuple_element(tuple3, 1, roots[0]);

    // FORCE_SHRINK triggers major GC which frees old heap
    roots[0] = tuple3;
    res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);

    // Data should still be intact
    tuple3 = roots[0];
    tuple2 = term_get_tuple_element(tuple3, 1);
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(3));
    tuple1 = term_get_tuple_element(tuple2, 1);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(1));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(2));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_generational_gc_mso(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    struct ListHead *refc_binaries = synclist_nolock(&glb->refc_binaries);
    assert(list_is_empty(refc_binaries));

    // Allocate a refc binary and GC to set HWM
    enum MemoryGCResult res = memory_ensure_free(ctx, TERM_BOXED_REFC_BINARY_SIZE + TUPLE_SIZE(1));
    assert(res == MEMORY_GC_OK);

    term refc = term_alloc_refc_binary(42, false, &ctx->heap, glb);
    struct RefcBinary *refc_ptr = term_refc_binary_ptr(refc);
    assert(refc_ptr->ref_count == 1);

    term tuple1 = term_alloc_tuple(1, &ctx->heap);
    term_put_tuple_element(tuple1, 0, refc);

    term roots[2];
    roots[0] = tuple1;
    roots[1] = term_nil();

    // First GC: sets HWM, tuple1+refc are below HWM after this
    res = memory_ensure_free_with_roots(ctx, TERM_BOXED_REFC_BINARY_SIZE + TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(refc_ptr->ref_count == 1);
    tuple1 = roots[0];

    // Allocate a second refc binary (young) and a tuple referencing both
    term refc2 = term_alloc_refc_binary(43, false, &ctx->heap, glb);
    struct RefcBinary *refc2_ptr = term_refc_binary_ptr(refc2);

    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, refc2);
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;
    roots[1] = term_nil();

    // Minor GC: refc (via tuple1) should be promoted to old heap, refc2 stays young
    res = memory_ensure_free_with_roots(ctx, TERM_BOXED_REFC_BINARY_SIZE + TUPLE_SIZE(2), 2, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(refc_ptr->ref_count == 1);
    assert(refc2_ptr->ref_count == 1);
    assert(ctx->heap.old_heap_start != NULL);

    // Drop refc2: keep only tuple1 (from old heap) via a new young tuple
    tuple2 = roots[0];
    tuple1 = term_get_tuple_element(tuple2, 1);

    // Verify heap is usable after minor GC
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, tuple1);
    term_put_tuple_element(tuple3, 1, term_from_int(99));

    roots[0] = tuple3;
    roots[1] = term_nil();
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(1), 2, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);

    // refc should still be alive in old heap
    assert(refc_ptr->ref_count == 1);

    // Verify heap is usable
    tuple3 = roots[0];
    term tuple4 = term_alloc_tuple(1, &ctx->heap);
    term_put_tuple_element(tuple4, 0, tuple3);

    // Major GC: drop everything
    roots[0] = term_nil();
    res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);

    refc_binaries = synclist_nolock(&glb->refc_binaries);
    assert(list_is_empty(refc_binaries));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_fullsweep_after_zero(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 0;

    // Allocate and GC
    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(42));
    term_put_tuple_element(tuple1, 1, term_from_int(43));

    term roots[1];
    roots[0] = tuple1;

    // With fullsweep_after=0, GC should always be full, never creating old heap
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);

    tuple1 = roots[0];
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(100));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;

    // Second GC: still full sweep
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);

    // Verify data intact
    tuple2 = roots[0];
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(100));
    tuple1 = term_get_tuple_element(tuple2, 1);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(42));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(43));

    // Verify heap is usable after GC
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, term_from_int(200));
    term_put_tuple_element(tuple3, 1, tuple2);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// Build a long list incrementally across many minor GCs, keeping the whole
// list live throughout. Each iteration conses a fresh young cell onto a list
// whose tail has already been promoted to the old generation, so the old
// generation accumulates and is re-scanned by every subsequent minor GC. This
// exercises repeated promotion, old-heap growth and the dual-scan fixpoint on
// a realistic structure, and would catch corruption (e.g. a list rewritten
// into a cycle) that the round-trip-only flag test cannot.
void test_generational_gc_incremental_list(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    // Large threshold so collections are minor (not full) sweeps.
    ctx->fullsweep_after = 1000000;

    const int count = 500;
    term list = term_nil();
    term roots[1];

    for (int i = 0; i < count; i++) {
        roots[0] = list;
        // CONS_SIZE words for the new cell, forcing a GC most iterations.
        // MEMORY_NO_SHRINK keeps the post-GC shrink pass (a full GC) from
        // collapsing the old generation we want to accumulate and re-scan.
        enum MemoryGCResult res = memory_ensure_free_with_roots(
            ctx, CONS_SIZE, 1, roots, MEMORY_NO_SHRINK);
        assert(res == MEMORY_GC_OK);
        list = roots[0];

        term cell = term_list_prepend(term_from_int(i), list, &ctx->heap);
        list = cell;
    }

    // After many minor GCs an old generation must exist.
    assert(ctx->heap.old_heap_start != NULL);

    // Walk the whole list: every element must be intact and in order, and the
    // walk must terminate (a corrupted tail would loop forever / read garbage).
    term l = list;
    for (int i = count - 1; i >= 0; i--) {
        assert(term_is_nonempty_list(l));
        assert(term_get_list_head(l) == term_from_int(i));
        l = term_get_list_tail(l);
    }
    assert(term_is_nil(l));

    // Force a full GC and re-verify, confirming the old generation collapses
    // back into the young heap without corruption.
    roots[0] = list;
    enum MemoryGCResult res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);
    list = roots[0];

    l = list;
    for (int i = count - 1; i >= 0; i--) {
        assert(term_is_nonempty_list(l));
        assert(term_get_list_head(l) == term_from_int(i));
        l = term_get_list_tail(l);
    }
    assert(term_is_nil(l));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// With MEMORY_CAN_SHRINK — the mode used by virtually every GC-capable
// opcode — the post-GC shrink pass must not collapse the old generation a
// minor GC just built: collapsing it forces the next minor GC to re-promote
// the entire live set, so every collection copies the whole heap twice and the
// generational GC degenerates into a pathologically slow full-sweep collector
// (observed as a ~10x slowdown of test_estdlib's test_json, timing out CI on
// slower runners).
void test_generational_gc_can_shrink_keeps_old_heap(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
    ctx->fullsweep_after = 65535;

    // Allocate a large tuple that will become the mature data.
    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(200));
    assert(res == MEMORY_GC_OK);
    term tuple1 = term_alloc_tuple(200, &ctx->heap);
    for (int i = 0; i < 200; i++) {
        term_put_tuple_element(tuple1, i, term_from_int(i));
    }

    term roots[1];
    roots[0] = tuple1;

    // Full GC (FORCE_SHRINK) sets the high water mark: tuple1 is now mature.
    res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);
    tuple1 = roots[0];

    // Allocate young data referencing the mature tuple.
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);
    tuple1 = roots[0];
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(1000));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;

    // This allocation request triggers a minor GC that promotes tuple1 to the
    // old generation. The old generation must still be there when
    // memory_ensure_free_with_roots returns, even with MEMORY_CAN_SHRINK.
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(50), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start != NULL);
    size_t old_used = ctx->heap.old_heap_ptr - ctx->heap.old_heap_start;
    assert(old_used >= TUPLE_SIZE(200));

    // Verify data is intact.
    tuple2 = roots[0];
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(1000));
    tuple1 = term_get_tuple_element(tuple2, 1);
    for (int i = 0; i < 200; i++) {
        assert(term_get_tuple_element(tuple1, i) == term_from_int(i));
    }

    // A further minor GC must reuse the old generation: tuple2 (now mature)
    // is promoted into it, and tuple1 is not re-promoted.
    term *old_heap_start = ctx->heap.old_heap_start;
    term tuple3 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple3, 0, term_from_int(2000));
    term_put_tuple_element(tuple3, 1, tuple2);
    roots[0] = tuple3;

    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(50), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == old_heap_start);
    assert((size_t) (ctx->heap.old_heap_ptr - ctx->heap.old_heap_start)
        == old_used + TUPLE_SIZE(2));

    // Verify data is intact through both generations.
    tuple3 = roots[0];
    assert(term_get_tuple_element(tuple3, 0) == term_from_int(2000));
    tuple2 = term_get_tuple_element(tuple3, 1);
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(1000));
    tuple1 = term_get_tuple_element(tuple2, 1);
    for (int i = 0; i < 200; i++) {
        assert(term_get_tuple_element(tuple1, i) == term_from_int(i));
    }

    // A forced shrink still collapses the old generation.
    roots[0] = tuple3;
    res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.old_heap_start == NULL);

    tuple3 = roots[0];
    assert(term_get_tuple_element(tuple3, 0) == term_from_int(2000));
    tuple2 = term_get_tuple_element(tuple3, 1);
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(1000));
    tuple1 = term_get_tuple_element(tuple2, 1);
    for (int i = 0; i < 200; i++) {
        assert(term_get_tuple_element(tuple1, i) == term_from_int(i));
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// A very large fullsweep_after must not be truncated into forcing a full GC on
// every collection. With a multiple of 2^32 (a regression case when the field
// was a 32-bit unsigned int) minor GCs must still happen, i.e. an old
// generation must be created.
void test_fullsweep_after_large(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
#if SIZE_MAX > UINT32_MAX
    // 2^32: truncating to unsigned int yields 0, which would force full GC.
    ctx->fullsweep_after = ((size_t) 1) << 32;
#else
    // 2^32 is not representable in a 32-bit size_t; use the largest value to
    // check that a huge threshold still permits minor GCs.
    ctx->fullsweep_after = SIZE_MAX;
#endif
    // The value must survive round-tripping through the heap word size.
    assert(ctx->fullsweep_after != 0);

    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(1));
    term_put_tuple_element(tuple1, 1, term_from_int(2));

    term roots[1];
    roots[0] = tuple1;

    // First GC sets HWM.
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);

    // Allocate young data referencing the now-mature tuple, then GC again.
    tuple1 = roots[0];
    term tuple2 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple2, 0, term_from_int(3));
    term_put_tuple_element(tuple2, 1, tuple1);
    roots[0] = tuple2;

    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, roots, MEMORY_NO_SHRINK);
    assert(res == MEMORY_GC_OK);
    // A minor GC must have run (data promoted), proving the threshold was not
    // truncated to 0.
    assert(ctx->heap.old_heap_start != NULL);

    tuple2 = roots[0];
    assert(term_get_tuple_element(tuple2, 0) == term_from_int(3));
    tuple1 = term_get_tuple_element(tuple2, 1);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(1));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(2));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// A fragment swap (memory_heap_alloc growing the heap into a fresh root
// fragment) strands high_water_mark in the swapped-out fragment, where it
// no longer delimits a mature region of the current root. The swap must
// clear it so the next minor collection runs with an empty mature region;
// comparing the stale pointer against the new root's range (as memory_gc used to do) is
// undefined behaviour and spuriously enabled a minor GC with a garbage
// mature region, corrupting the heap.
void test_generational_gc_fragment_swap(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    enum MemoryGCResult res = memory_ensure_free(ctx, TUPLE_SIZE(2));
    assert(res == MEMORY_GC_OK);

    term tuple1 = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple1, 0, term_from_int(42));
    term_put_tuple_element(tuple1, 1, term_from_int(43));

    term roots[2];
    roots[0] = tuple1;
    roots[1] = term_nil();

    // First GC sets HWM
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.high_water_mark != NULL);
    tuple1 = roots[0];

    // A no-GC allocation larger than the free space swaps in a new root
    // fragment (the path NIFs take when they cannot GC)
    size_t free_space = context_avail_free_memory(ctx);
    res = memory_ensure_free_opt(ctx, free_space + 16, MEMORY_NO_GC);
    assert(res == MEMORY_GC_OK);

    // high_water_mark no longer belongs to the root fragment: it must be
    // cleared so the next minor GC runs with an empty mature region
    assert(ctx->heap.high_water_mark == NULL);

    // The next collection must preserve the data reachable from roots
    res = memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 2, roots, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    tuple1 = roots[0];
    assert(term_get_tuple_arity(tuple1) == 2);
    assert(term_get_tuple_element(tuple1, 0) == term_from_int(42));
    assert(term_get_tuple_element(tuple1, 1) == term_from_int(43));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

struct ChampWalk
{
    const term *expected;
    size_t visited;
};

static void check_champ_entry(term key, term value, void *arg)
{
    struct ChampWalk *walk = arg;
    assert(term_to_int(value) == term_to_int(key) * 10 + 1);
    if (walk->expected) {
        assert(walk->expected[2 * walk->visited] == key);
        assert(walk->expected[2 * walk->visited + 1] == value);
    }
    walk->visited++;
}

// Exercise the persistent CHAMP trie backing large maps: inserts in scrambled
// order, lookups, removals down to empty, value updates, and a bulk build. GC
// runs between inserts (the root is passed as a root), so this also checks the
// nodes survive collection. Keys deliberately include tuples, whose hashes
// spread differently from small integers'.
void test_termmap_champ(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    ctx->fullsweep_after = 65535;

    const int n = 2000;
    term root = termmap_champ_empty();
    assert(termmap_champ_count(root) == 0);

    // Insert keys in a scrambled order (LCG over a power-of-two-ish range),
    // value = key * 10 + 1. Each distinct key inserted exactly once.
    bool seen[2000] = { false };
    uint32_t x = 12345;
    int inserted = 0;
    while (inserted < n) {
        x = x * 1103515245u + 12345u;
        int key = (int) ((x >> 8) % (uint32_t) n);
        if (seen[key]) {
            continue;
        }
        seen[key] = true;
        inserted++;

        enum MemoryGCResult res = memory_ensure_free_with_roots(ctx,
            termmap_champ_put_heap_size(root, (size_t) inserted), 1, &root, MEMORY_CAN_SHRINK);
        assert(res == MEMORY_GC_OK);
        bool added = false;
        root = termmap_champ_put(
            &ctx->heap, root, term_from_int(key), term_from_int(key * 10 + 1), glb, &added);
        assert(added);
        assert(termmap_champ_count(root) == (size_t) inserted);
    }
    assert(termmap_champ_count(root) == (size_t) n);

    // Every key present with the right value.
    for (int key = 0; key < n; key++) {
        term v = termmap_champ_get(root, term_from_int(key), glb);
        assert(!term_is_invalid_term(v));
        assert(term_to_int(v) == key * 10 + 1);
    }
    // An absent key is reported as such.
    assert(term_is_invalid_term(termmap_champ_get(root, term_from_int(n + 7), glb)));

    // The walk visits every entry exactly once, in an order the sorted
    // materialization then puts back into key order.
    term *arr = malloc(2 * (size_t) n * sizeof(term));
    assert(arr != NULL);
    assert(termmap_champ_fill_array_sorted(root, arr, (size_t) n, glb));
    for (int i = 0; i < n; i++) {
        assert(term_to_int(arr[2 * i]) == i);
        assert(term_to_int(arr[2 * i + 1]) == i * 10 + 1);
    }

    // Stopping and resuming the walk, whatever the number of entries visited at
    // once, visits the same entries in the same order.
    termmap_champ_fill_array(root, arr);
    const size_t steps[] = { 1, 2, 7, 32, 1999, 2000, 2001 };
    for (size_t s = 0; s < sizeof(steps) / sizeof(steps[0]); s++) {
        struct ChampWalk walk = { .expected = arr, .visited = 0 };
        avm_int64_t path = 0;
        do {
            size_t before = walk.visited;
            avm_int64_t start = path;
            bool valid = termmap_champ_foreach_from(root, &path, steps[s], check_champ_entry, &walk);
            assert(valid);
            assert(path != 0);
            size_t left = (size_t) n - before;
            size_t expected = left < steps[s] ? left : steps[s];
            assert(walk.visited - before == expected);
            // A path can be used again
            walk.visited = before;
            valid = termmap_champ_foreach_from(root, &start, steps[s], check_champ_entry, &walk);
            assert(valid);
            assert(start == path);
        } while (path != -1);
        assert(walk.visited == (size_t) n);
    }
    // Anything can be passed as a path: it is rejected without visiting entries,
    // or it is the path of an entry.
    for (int i = 0; i < 100000; i++) {
        x = x * 1103515245u + 12345u;
        avm_int64_t path = i < 50000 ? (avm_int64_t) i : (avm_int64_t) (((uint64_t) x) << (x >> 27));
        struct ChampWalk walk = { .expected = NULL, .visited = 0 };
        bool valid = termmap_champ_foreach_from(root, &path, 3, check_champ_entry, &walk);
        assert(walk.visited <= 3);
        assert(valid == (walk.visited > 0));
    }
    avm_int64_t bad_paths[] = { -1, INT64_MIN, INT64_MAX };
    for (size_t i = 0; i < sizeof(bad_paths) / sizeof(bad_paths[0]); i++) {
        bool valid = termmap_champ_foreach_from(root, &bad_paths[i], 1, check_champ_entry, NULL);
        assert(!valid);
    }
    free(arr);

    // Update existing keys (value = key * 2), size unchanged.
    for (int key = 0; key < n; key += 3) {
        enum MemoryGCResult res = memory_ensure_free_with_roots(
            ctx, termmap_champ_put_heap_size(root, (size_t) n), 1, &root, MEMORY_CAN_SHRINK);
        assert(res == MEMORY_GC_OK);
        bool added = true;
        root = termmap_champ_put(
            &ctx->heap, root, term_from_int(key), term_from_int(key * 2), glb, &added);
        assert(!added);
    }
    assert(termmap_champ_count(root) == (size_t) n);
    for (int key = 0; key < n; key++) {
        term v = termmap_champ_get(root, term_from_int(key), glb);
        int expected = (key % 3 == 0) ? key * 2 : key * 10 + 1;
        assert(term_to_int(v) == expected);
    }

    // Remove every key, one at a time, down to the empty trie. The canonical
    // form is what makes the last removal give back NIL rather than a chain of
    // one-entry nodes.
    for (int key = 0; key < n; key++) {
        enum MemoryGCResult res = memory_ensure_free_with_roots(ctx,
            termmap_champ_remove_heap_size(root, (size_t) (n - key)), 1, &root, MEMORY_CAN_SHRINK);
        assert(res == MEMORY_GC_OK);
        bool found = false;
        root = termmap_champ_remove(&ctx->heap, root, term_from_int(key), glb, &found);
        assert(found);
        assert(termmap_champ_count(root) == (size_t) (n - key - 1));
        // Removing it again finds nothing and changes nothing.
        term again = termmap_champ_remove(&ctx->heap, root, term_from_int(key), glb, &found);
        assert(!found);
        assert(again == root);
    }
    assert(term_is_nil(root));

    // Bulk build, and the same entries inserted one at a time, must agree: the
    // representation is canonical, so they are structurally equal.
    enum MemoryGCResult res
        = memory_ensure_free(ctx, termmap_champ_from_array_heap_size(64) + 64 * 8);
    assert(res == MEMORY_GC_OK);
    term keys[64];
    term vals[64];
    for (int i = 0; i < 64; i++) {
        keys[i] = term_from_int(i * 2);
        vals[i] = term_from_int(i * 2 + 100);
    }
    term built = termmap_champ_from_array(&ctx->heap, keys, vals, 64, glb);
    assert(termmap_champ_count(built) == 64);
    for (int i = 0; i < 64; i++) {
        assert(term_to_int(termmap_champ_get(built, term_from_int(i * 2), glb)) == i * 2 + 100);
    }

    term roots[2] = { termmap_champ_empty(), built };
    for (int i = 63; i >= 0; i--) {
        enum MemoryGCResult r = memory_ensure_free_with_roots(
            ctx, termmap_champ_put_heap_size(roots[0], 64), 2, roots, MEMORY_CAN_SHRINK);
        assert(r == MEMORY_GC_OK);
        bool added = false;
        roots[0] = termmap_champ_put(
            &ctx->heap, roots[0], term_from_int(i * 2), term_from_int(i * 2 + 100), glb, &added);
        assert(added);
    }
    assert(termmap_champ_count(roots[0]) == 64);
    assert(termmap_champ_equal(roots[0], roots[1], glb, true) == 1);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void attach_fragment(Context *ctx, size_t size)
{
    Heap fragment;
    enum MemoryGCResult res = memory_init_heap(&fragment, size);
    assert(res == MEMORY_GC_OK);
    memory_heap_append_heap(&ctx->heap, &fragment);
    context_fragment_attached(ctx);
}

// heap_slack_limit is what native code tests to skip the primitive: if it was
// not set after a collection or when a fragment is attached, the heap would not
// be shrunk or the fragment would not be merged.
static void test_heap_slack_limit(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;

    // test_heap shrinks a heap where more than 64 times what it needs is free,
    // and it needs at least two words.
    const size_t threshold = 2 * HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF;
    assert((threshold - 2) * sizeof(term) < HEAP_SLACK_LIMIT_UNCHECKED);
    assert((threshold + 1 - 2) * sizeof(term) >= HEAP_SLACK_LIMIT_UNCHECKED);
    for (size_t need = 2; need < 1000; need++) {
        assert((HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF * need + 1 - need) * sizeof(term) >= HEAP_SLACK_LIMIT_UNCHECKED);
    }
    // There is not enough room when the difference is negative
    assert(((uintptr_t) 0) - sizeof(term) >= HEAP_SLACK_LIMIT_CHECKED);
    assert(HEAP_SLACK_LIMIT_CHECKED > HEAP_SLACK_LIMIT_UNCHECKED);

    // New heap
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // Full collection
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    ctx->fullsweep_after = 0;
    enum MemoryGCResult res = memory_ensure_free(ctx, 200);
    assert(res == MEMORY_GC_OK);
    assert(ctx->gc_count == 0);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // No collection
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    res = memory_ensure_free(ctx, 100);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_CHECKED);

    // Minor collection
    ctx->fullsweep_after = 65535;
    res = memory_ensure_free(ctx, 400);
    assert(res == MEMORY_GC_OK);
    assert(ctx->gc_count == 1);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // Collection that shrinks the heap
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    ctx->fullsweep_after = 0;
    res = memory_ensure_free_opt(ctx, 300, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(context_avail_free_memory(ctx) == 300);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // Forced collection, as with erlang:garbage_collect/0
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    res = memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // Attached fragment
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_CHECKED;
    attach_fragment(ctx, 3);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    // New root fragment: the stack is in another one
    res = memory_ensure_free_opt(ctx, 1, MEMORY_NO_GC);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next != NULL);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_NO_STACK);
    attach_fragment(ctx, 3);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_NO_STACK);
    res = memory_ensure_free(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next == NULL);
    assert(ctx->heap_slack_limit == HEAP_SLACK_LIMIT_UNCHECKED);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_fragments_size(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    attach_fragment(ctx, 3);
    assert(ctx->fragments_size == 3);
    attach_fragment(ctx, 4);
    assert(ctx->fragments_size == 7);

    // A function that attached nothing
    context_fragment_maybe_attached(ctx, ctx->heap.root->next);
    assert(ctx->fragments_size == 7);

    // Fragments that a collection merged do not count any more
    enum MemoryGCResult res = memory_ensure_free(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next == NULL);
    context_fragment_maybe_attached(ctx, NULL);
    attach_fragment(ctx, 5);
    assert(ctx->fragments_size == 5);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// Make a tuple of size words the only term of the process, in x[0]
static void set_live_tuple(Context *ctx, size_t size)
{
    enum MemoryGCResult res = memory_ensure_free_opt(ctx, size, MEMORY_FORCE_SHRINK);
    assert(res == MEMORY_GC_OK);
    term tuple = term_alloc_tuple(size - 1, &ctx->heap);
    for (size_t i = 0; i < size - 1; i++) {
        term_put_tuple_element(tuple, i, term_nil());
    }
    ctx->x[0] = tuple;
}

static void test_merge_fragments(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    set_live_tuple(ctx, 400);

    // Not enough words
    attach_fragment(ctx, FRAGMENTS_MERGE_THRESHOLD);
    enum MemoryGCResult res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next != NULL);

    // Not more than the rest of the heap
    attach_fragment(ctx, 400 - FRAGMENTS_MERGE_THRESHOLD);
    res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next != NULL);
    assert(ctx->fragments_size == 400);

    // More than the rest of the heap: full sweep that shrinks the heap
    attach_fragment(ctx, 100);
    res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next == NULL);
    assert(ctx->fragments_size == 0);
    assert(ctx->heap.old_heap_start == NULL);
    assert(memory_heap_memory_size(&ctx->heap) < 500);
    assert(term_get_tuple_arity(ctx->x[0]) == 399);

    // Fragments merged by another collection
    attach_fragment(ctx, 1000);
    res = memory_ensure_free_with_roots(ctx, 1, 1, ctx->x, MEMORY_CAN_SHRINK);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next == NULL);
    size_t gc_count = ctx->gc_count;
    res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->gc_count == gc_count);
    assert(ctx->fragments_size == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_merge_fragments_max_heap_size(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    set_live_tuple(ctx, 1000);
    ctx->has_max_heap_size = true;

    // A collection would still fit with as many words of fragments again
    ctx->max_heap_size = 1700;
    attach_fragment(ctx, 300);
    enum MemoryGCResult res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next != NULL);

    // It would not
    ctx->max_heap_size = 1500;
    res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_OK);
    assert(ctx->heap.root->next == NULL);
    assert(term_get_tuple_arity(ctx->x[0]) == 999);

    // It already does not
    attach_fragment(ctx, 600);
    res = memory_merge_fragments(ctx, 1);
    assert(res == MEMORY_GC_DENIED_ALLOCATION);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_termmap_champ();

    test_memory_ensure_free();
    test_gc_ref_count();
    test_generational_gc_basic();
    test_generational_gc_promotion();
    test_generational_gc_major_on_force_shrink();
    test_generational_gc_mso();
    test_fullsweep_after_zero();
    test_generational_gc_incremental_list();
    test_generational_gc_can_shrink_keeps_old_heap();
    test_fullsweep_after_large();
    test_generational_gc_fragment_swap();
    test_heap_slack_limit();
    test_fragments_size();
    test_merge_fragments();
    test_merge_fragments_max_heap_size();

    return EXIT_SUCCESS;
}
