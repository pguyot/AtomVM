/*
 * This file is part of AtomVM.
 *
 * Copyright 2018 Davide Bettio <davide@uninstall.it>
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

#include <limits.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "context.h"
#include "debug.h"
#include "dictionary.h"
#include "erl_nif_priv.h"
#include "globalcontext.h"
#include "list.h"
#include "memory.h"
#include "msacc.h"
#include "refc_binary.h"
#include "tempstack.h"
#include "term.h"

// #define ENABLE_TRACE

#include "trace.h"
#include "utils.h"

#ifndef MAX
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#endif

#ifdef ENABLE_REALLOC_GC
#define MEMORY_SHRINK memory_shrink
#else
#define MEMORY_SHRINK memory_full_gc
#endif

static void memory_scan_and_copy(HeapFragment *old_fragment, term *mem_start, const term *mem_end, term **new_heap_pos, term *mso_list, bool move);
static term memory_shallow_copy_term(HeapFragment *old_fragment, term t, term **new_heap, bool move);
static inline bool memory_is_in_old_heap(const Heap *heap, const term *ptr);
static term memory_shallow_copy_term_generational(HeapFragment *old_fragment, const Heap *heap, term t, term **new_young_heap, term **old_heap_ptr);
static inline term memory_shallow_copy_term_impl(HeapFragment *old_fragment, const Heap *heap, term t, term **new_heap, term **old_heap_ptr, bool move, bool generational, bool promote_children);
static enum MemoryGCResult memory_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots);
static enum MemoryGCResult memory_full_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots);
static enum MemoryGCResult memory_minor_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots);
static enum MemoryGCResult memory_young_shrink(Context *ctx, size_t young_size, size_t num_roots, term *roots);
#ifdef ENABLE_REALLOC_GC
static enum MemoryGCResult memory_shrink(Context *ctx, size_t new_size, size_t num_roots, term *roots);
static void memory_scan_and_rewrite(size_t count, term *terms, const term *old_start, const term *old_end, intptr_t delta, bool is_heap);
static inline term *memory_rewrite_pointer(term *ptr, const term *old_start, const term *old_end, intptr_t delta);
#endif

// Per-thread cache of heap blocks, keyed by the allocator's usable size:
// every collection allocates a new heap block and releases the old one, and
// funnelling those through the global allocator means lock traffic on SMP
// (and page churn) on the hottest path in the VM. A handful of recently
// released blocks per scheduler thread covers the steady state, where
// processes cycle through the same few heap sizes. First-fit on usable size
// can return a slightly larger block than requested, which is harmless: the
// heap's capacity is defined by heap_end, computed from the requested size.
#if defined(__APPLE__)
#include <malloc/malloc.h>
#define HEAP_BLOCK_USABLE_SIZE(ptr) malloc_size(ptr)
#elif defined(__GLIBC__)
#include <malloc.h>
#define HEAP_BLOCK_USABLE_SIZE(ptr) malloc_usable_size(ptr)
#endif

#if defined(HEAP_BLOCK_USABLE_SIZE) && !defined(AVM_DISABLE_HEAP_BLOCK_CACHE) \
    && (defined(__GNUC__) || defined(__clang__))

#if defined(__x86_64__) || defined(__aarch64__)
// Desktop-class: compiler-sized workloads cycle multi-megabyte young heaps
// through GC; letting those blocks recycle keeps them out of the allocator's
// large-block path (mmap/madvise churn).
#define HEAP_BLOCK_CACHE_SLOTS 12
#define HEAP_BLOCK_CACHE_MAX_PER_SLOT 4
#define HEAP_BLOCK_CACHE_MIN_BYTES 256
#define HEAP_BLOCK_CACHE_MAX_BYTES (8 * 1024 * 1024)
#define HEAP_BLOCK_CACHE_TOTAL_BYTES (16 * 1024 * 1024)
#else
#define HEAP_BLOCK_CACHE_SLOTS 8
#define HEAP_BLOCK_CACHE_MAX_PER_SLOT 4
#define HEAP_BLOCK_CACHE_MIN_BYTES 256
#define HEAP_BLOCK_CACHE_MAX_BYTES 65536
#define HEAP_BLOCK_CACHE_TOTAL_BYTES (512 * 1024)
#endif

struct HeapBlockCacheEntry
{
    struct HeapBlockCacheEntry *next;
};

static __thread struct
{
    size_t size;
    uint8_t count;
    struct HeapBlockCacheEntry *head;
} heap_block_cache[HEAP_BLOCK_CACHE_SLOTS];
static __thread size_t heap_block_cache_bytes = 0;

void *memory_heap_block_alloc(size_t size_bytes)
{
    // Best fit, bounded waste: a much-larger cached block must not be pinned
    // under a small heap (with multi-MB slots a first fit could park 8 MB
    // under a 1 KB request for the fragment's whole lifetime).
    int best = -1;
    for (int i = 0; i < HEAP_BLOCK_CACHE_SLOTS; i++) {
        if (heap_block_cache[i].head != NULL && heap_block_cache[i].size >= size_bytes
            && (best < 0 || heap_block_cache[i].size < heap_block_cache[best].size)) {
            best = i;
        }
    }
    if (best >= 0 && heap_block_cache[best].size / 2 <= size_bytes) {
        struct HeapBlockCacheEntry *entry = heap_block_cache[best].head;
        heap_block_cache[best].head = entry->next;
        heap_block_cache[best].count--;
        heap_block_cache_bytes -= heap_block_cache[best].size;
        return entry;
    }
    return malloc(size_bytes);
}

void memory_heap_block_free(void *ptr)
{
    size_t usable = HEAP_BLOCK_USABLE_SIZE(ptr);
    if (usable >= HEAP_BLOCK_CACHE_MIN_BYTES && usable <= HEAP_BLOCK_CACHE_MAX_BYTES
        && heap_block_cache_bytes + usable <= HEAP_BLOCK_CACHE_TOTAL_BYTES) {
        int empty = -1;
        for (int i = 0; i < HEAP_BLOCK_CACHE_SLOTS; i++) {
            if (heap_block_cache[i].size == usable) {
                if (heap_block_cache[i].count < HEAP_BLOCK_CACHE_MAX_PER_SLOT) {
                    struct HeapBlockCacheEntry *entry = (struct HeapBlockCacheEntry *) ptr;
                    entry->next = heap_block_cache[i].head;
                    heap_block_cache[i].head = entry;
                    heap_block_cache[i].count++;
                    heap_block_cache_bytes += usable;
                    return;
                }
                free(ptr);
                return;
            }
            if (empty < 0 && heap_block_cache[i].head == NULL) {
                empty = i;
            }
        }
        if (empty >= 0) {
            struct HeapBlockCacheEntry *entry = (struct HeapBlockCacheEntry *) ptr;
            entry->next = NULL;
            heap_block_cache[empty].size = usable;
            heap_block_cache[empty].head = entry;
            heap_block_cache[empty].count = 1;
            heap_block_cache_bytes += usable;
            return;
        }
    }
    free(ptr);
}

void memory_heap_block_cache_clear(void)
{
    for (int i = 0; i < HEAP_BLOCK_CACHE_SLOTS; i++) {
        struct HeapBlockCacheEntry *entry = heap_block_cache[i].head;
        while (entry != NULL) {
            struct HeapBlockCacheEntry *next = entry->next;
            free(entry);
            entry = next;
        }
        heap_block_cache[i].head = NULL;
        heap_block_cache[i].count = 0;
        heap_block_cache[i].size = 0;
    }
    heap_block_cache_bytes = 0;
}

#else

void *memory_heap_block_alloc(size_t size_bytes)
{
    return malloc(size_bytes);
}

void memory_heap_block_free(void *ptr)
{
    free(ptr);
}

void memory_heap_block_cache_clear(void)
{
}

#endif

enum MemoryGCResult memory_init_heap(Heap *heap, size_t size)
{
    HeapFragment *fragment = (HeapFragment *) memory_heap_block_alloc(sizeof(HeapFragment) + size * sizeof(term));
    if (IS_NULL_PTR(fragment)) {
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }
    memory_init_heap_root_fragment(heap, fragment, size);
    return MEMORY_GC_OK;
}

void memory_init_heap_root_fragment(Heap *heap, HeapFragment *root, size_t size)
{
    heap->root = root;
    root->next = NULL;
    root->mso_list = term_nil();
    heap->heap_start = root->storage;
    heap->heap_ptr = heap->heap_start;
    heap->heap_end = heap->heap_start + size;
    heap->high_water_mark = NULL;
    heap->old_heap_start = NULL;
    heap->old_heap_ptr = NULL;
    heap->old_heap_end = NULL;
    heap->old_mso_list = term_nil();
}

#ifdef ENABLE_REALLOC_GC
static inline enum MemoryGCResult memory_realloc_heap_root(Heap *heap, size_t size)
{
    uintptr_t used_size = heap->heap_ptr - heap->heap_start;
    HeapFragment *new_root = (HeapFragment *) realloc(heap->root, sizeof(HeapFragment) + size * sizeof(term));
    if (IS_NULL_PTR(new_root)) {
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }
    heap->root = new_root;
    heap->heap_start = new_root->storage;
    heap->heap_ptr = heap->heap_start + used_size;
    heap->heap_end = heap->heap_start + size;
    return MEMORY_GC_OK;
}
#endif

static inline enum MemoryGCResult memory_heap_alloc_new_fragment(Heap *heap, size_t size)
{
    HeapFragment *root_fragment = heap->root;
    term *old_end = heap->heap_end;
    term mso_list = root_fragment->mso_list;
    term *old_old_heap_start = heap->old_heap_start;
    term *old_old_heap_ptr = heap->old_heap_ptr;
    term *old_old_heap_end = heap->old_heap_end;
    term old_old_mso_list = heap->old_mso_list;
    if (UNLIKELY(memory_init_heap(heap, size) != MEMORY_GC_OK)) {
        TRACE("Unable to allocate memory fragment.  size=%u\n", (unsigned int) size);
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }
    // The swap strands the mature region in the old root fragment (now
    // root->next): high_water_mark no longer delimits anything in the new
    // root, so clear it to force the next collection to be a full GC.
    // Comparing the stale pointer against the new root's range would be
    // undefined behaviour and can spuriously enable a minor GC with a
    // garbage mature region.
    heap->high_water_mark = NULL;
    heap->old_heap_start = old_old_heap_start;
    heap->old_heap_ptr = old_old_heap_ptr;
    heap->old_heap_end = old_old_heap_end;
    heap->old_mso_list = old_old_mso_list;
    // Convert root fragment to non-root fragment.
    root_fragment->heap_end = old_end; // used to hold mso_list when it was the root fragment
    heap->root->next = root_fragment;
    heap->root->mso_list = mso_list;
    return MEMORY_GC_OK;
}

enum MemoryGCResult memory_erl_nif_env_ensure_free(ErlNifEnv *env, size_t size)
{
    if (erl_nif_env_is_context(env)) {
        return memory_ensure_free_opt((Context *) env, size, MEMORY_NO_GC);
    } else {
        // Check if we have a heap.
        if (env->heap.root) {
            // We have no stack pointer, free memory is the difference.
            size_t free_space = env->heap.heap_end - env->heap.heap_ptr;
            if (free_space < size) {
                return memory_heap_alloc_new_fragment(&env->heap, size);
            }
        } else {
            if (UNLIKELY(memory_init_heap(&env->heap, size) != MEMORY_GC_OK)) {
                TRACE("Unable to allocate memory fragment.  size=%u\n", (unsigned int) size);
                return MEMORY_GC_ERROR_FAILED_ALLOCATION;
            }
        }
    }
    return MEMORY_GC_OK;
}

// Follow Erlang/OTP 18 fibonacci series.
static size_t next_fibonacci_heap_size(size_t size)
{
    static const size_t fib_seq[] = { 12, 38, 51, 90, 142, 233, 376, 610, 987, 1598, 2586, 4185, 6772, 10958,
        17731, 28690, 46422, 75113, 121536, 196650, 318187, 514838, 833026,
        1347865, 2180892, 3528758, 5709651 };
    for (size_t i = 0; i < sizeof(fib_seq) / sizeof(fib_seq[0]); i++) {
        if (size <= fib_seq[i]) {
            return fib_seq[i];
        }
    }
    return size + size / 5;
}

#define FIBONACCI_HEAP_GROWTH_REDUCTION_THRESHOLD 10000
// Young heaps up to this size are left as a minor collection sized them:
// fewer collections pay for them (list and sudoku benchmarks lose 20% at a
// 10000-word threshold, 50000 still loses on lists) and they stay in cache.
#define FIBONACCI_YOUNG_SHRINK_THRESHOLD 100000

// Size of the heap that a collection allocates when it has to leave size words
// free, used being the words that could all survive.
static size_t heap_target_size(enum HeapGrowthStrategy strategy, size_t used, size_t size)
{
    switch (strategy) {
        case BoundedFreeHeapGrowth:
            return used + 2 * (size + MIN_FREE_SPACE_SIZE);
        case MinimumHeapGrowth:
            return used + size;
        case FibonacciHeapGrowth: {
            // Pick the step so at least a quarter of the new heap is
            // free after the collection: fib(needed) alone can land
            // in the bucket the heap is already in, leaving only the
            // bucket-boundary gap as headroom and triggering a full
            // collection every few hundred allocated words.
            size_t needed = used + size;
            return next_fibonacci_heap_size(needed + needed / 3);
        }
        default:
            UNREACHABLE();
    }
}

enum MemoryGCResult memory_ensure_free_with_roots(Context *c, size_t size, size_t num_roots, term *roots, enum MemoryAllocMode alloc_mode)
{
    size_t free_space = context_avail_free_memory(c);
    if (alloc_mode == MEMORY_NO_GC) {
        if (free_space < size) {
            c->heap_slack_limit = HEAP_SLACK_LIMIT_NO_STACK;
            return memory_heap_alloc_new_fragment(&c->heap, size);
        }
    } else {
        // Signals are processed where the live registers are not known, see
        // context_signals_begin.
        assert(!c->processes_signals);
        if (UNLIKELY(c->gc_requested)) {
            // The process did not collect garbage when it was asked, as its
            // roots were not known then. They are now.
            c->gc_requested = false;
            alloc_mode = MEMORY_FORCE_SHRINK;
        }
        // Target heap size depends on:
        // - alloc_mode (MEMORY_FORCE_SHRINK takes precedence)
        // - heap growth strategy
        bool should_gc = free_space < size || (alloc_mode == MEMORY_FORCE_SHRINK) || c->heap.root->next != NULL;
        size_t memory_size = 0;
        if (!should_gc) {
            switch (c->heap_growth_strategy) {
                case BoundedFreeHeapGrowth: {
                    size_t maximum_free_space = 2 * (size + MIN_FREE_SPACE_SIZE);
                    should_gc = ((alloc_mode == MEMORY_CAN_SHRINK) && free_space - size > maximum_free_space);
                } break;
                case MinimumHeapGrowth:
                    should_gc = ((alloc_mode == MEMORY_CAN_SHRINK) && free_space > size);
                    break;
                case FibonacciHeapGrowth: {
                    memory_size = memory_heap_memory_size(&c->heap);
                    // A shrink-motivated collection only pays off if the young
                    // heap can actually end up smaller. min_heap_size pins a
                    // floor the young heap cannot cross, so when it already sits
                    // at that floor the GC would copy the whole live set for
                    // zero reclaimed space; skip it (a process that pins a large
                    // min_heap_size and frees most of it back would otherwise run
                    // a no-op shrink GC on nearly every allocation).
                    size_t young_size = memory_heap_youngest_size(&c->heap);
                    size_t min_floor = c->has_min_heap_size ? c->min_heap_size : 0;
                    should_gc = ((alloc_mode == MEMORY_CAN_SHRINK)
                        && free_space - size > 3 * memory_size / 4
                        && young_size > min_floor);
                    break;
                }
            }
        }
        if (should_gc) {
            if (memory_size == 0) {
                memory_size = memory_heap_memory_size(&c->heap);
            }
            size_t target_size;
            if (c->heap_growth_strategy == BoundedFreeHeapGrowth && free_space < size) {
                target_size = memory_size + size + MIN_FREE_SPACE_SIZE;
            } else {
                target_size = heap_target_size(c->heap_growth_strategy, memory_size - free_space, size);
            }
            target_size = MAX(c->has_min_heap_size ? c->min_heap_size : 0, target_size);
            // target_size derives from memory_heap_memory_size, which already
            // includes the old generation capacity: do not add it again.
            if (UNLIKELY(c->has_max_heap_size && target_size > c->max_heap_size)) {
                return MEMORY_GC_DENIED_ALLOCATION;
            }
            msacc_transition_current(c->global, MsaccStateGC);
            enum MemoryGCResult gc_result;
            if (alloc_mode == MEMORY_FORCE_SHRINK) {
                gc_result = memory_full_gc(c, target_size, num_roots, roots);
                if (gc_result == MEMORY_GC_OK) {
                    c->heap.high_water_mark = c->heap.heap_ptr;
                    c->gc_count = 0;
                }
            } else {
                gc_result = memory_gc(c, target_size, num_roots, roots);
            }
            if (UNLIKELY(gc_result != MEMORY_GC_OK)) {
                // TODO: handle this more gracefully
                TRACE("Unable to allocate memory for GC.  target_size=%zu\n", target_size);
                msacc_transition_current(c->global, MsaccStateEmulator);
                return MEMORY_GC_ERROR_FAILED_ALLOCATION;
            }
            // After a minor GC (gc_count > 0; every full GC path resets it to
            // 0), skip the shrink pass: MEMORY_SHRINK is a full GC that would
            // collapse the old generation the minor GC just built, forcing the
            // next minor GC to re-promote the entire live set. Every
            // allocation-triggered GC would then copy the whole heap twice,
            // degenerating the generational collector into a pathologically
            // slow full-sweep one. An oversized young heap left by a minor GC
            // is shrunk on its own instead (see below). (After
            // MEMORY_FORCE_SHRINK's full GC, gc_count is 0 as well.)
            if (c->gc_count == 0) {
                should_gc = alloc_mode == MEMORY_FORCE_SHRINK;
                size_t new_memory_size = memory_heap_memory_size(&c->heap);
                size_t new_free_space = context_avail_free_memory(c);
                size_t new_target_size = new_memory_size;
                switch (c->heap_growth_strategy) {
                    case BoundedFreeHeapGrowth: {
                        size_t maximum_free_space = 2 * (size + MIN_FREE_SPACE_SIZE);
                        should_gc = should_gc || (alloc_mode != MEMORY_NO_SHRINK && new_free_space > maximum_free_space);
                        if (should_gc) {
                            new_target_size = (new_memory_size - new_free_space) + maximum_free_space;
                        }
                    } break;
                    case MinimumHeapGrowth:
                        should_gc = should_gc || (alloc_mode != MEMORY_NO_SHRINK && new_free_space > 0);
                        if (should_gc) {
                            new_target_size = new_memory_size - new_free_space + size;
                        }
                        break;
                    case FibonacciHeapGrowth:
                        should_gc = should_gc || (new_memory_size > FIBONACCI_HEAP_GROWTH_REDUCTION_THRESHOLD && new_free_space >= 3 * new_memory_size / 4);
                        if (should_gc) {
                            new_target_size = next_fibonacci_heap_size(new_memory_size - new_free_space + size);
                        }
                        break;
                }
                if (should_gc) {
                    new_target_size = MAX(c->has_min_heap_size ? c->min_heap_size : 0, new_target_size);
                    if (new_target_size != new_memory_size) {
                        if (UNLIKELY(MEMORY_SHRINK(c, new_target_size, num_roots, roots) != MEMORY_GC_OK)) {
                            TRACE("Unable to allocate memory for GC shrink.  new_memory_size=%zu new_free_space=%zu size=%u\n", new_memory_size, new_free_space, (unsigned int) size);
                            msacc_transition_current(c->global, MsaccStateEmulator);
                            return MEMORY_GC_ERROR_FAILED_ALLOCATION;
                        }
                        c->heap.high_water_mark = c->heap.heap_ptr;
                    }
                }
            } else if (c->heap_growth_strategy == FibonacciHeapGrowth && alloc_mode != MEMORY_NO_SHRINK) {
                // The young heap was sized for every young word surviving,
                // plus growth headroom. When most of it died, leaving it that
                // size is not harmless: the next collection sizes from it
                // again and grows it further, and allocation sites that skip
                // this function while the heap has room (lists:reverse,
                // setelement, boxed integers) never reach the shrink test at
                // the top. Collect the young generation again when less than
                // a sixteenth of it is needed, into eight times what is
                // needed: this copies only that sixteenth. Every collection
                // that finds the heap full grows it, so the young heap
                // oscillates between the two; BEAM's ratios (a quarter, three
                // times) make it oscillate often enough that a process
                // building 10000-element lists runs 1.5 times slower.
                size_t young_size = memory_heap_youngest_size(&c->heap);
                size_t young_needed = young_size - context_avail_free_memory(c) + size;
                if (young_size > FIBONACCI_YOUNG_SHRINK_THRESHOLD && 16 * young_needed < young_size) {
                    size_t young_target = next_fibonacci_heap_size(8 * young_needed);
                    young_target = MAX(c->has_min_heap_size ? c->min_heap_size : 0, young_target);
                    if (young_target < young_size
                        && UNLIKELY(memory_young_shrink(c, young_target, num_roots, roots) != MEMORY_GC_OK)) {
                        TRACE("Unable to allocate memory for young shrink.  young_size=%zu young_needed=%zu\n", young_size, young_needed);
                        msacc_transition_current(c->global, MsaccStateEmulator);
                        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
                    }
                }
            }
            msacc_transition_current(c->global, MsaccStateEmulator);
        }
    }

    return MEMORY_GC_OK;
}

// A process must not be refused memory because of fragments that a collection
// would have freed, as long as this collection fits in the maximum heap size: the
// size it asks for counts them, as if they all were to survive. So do not wait if
// the collection would no longer fit with as many words of fragments again.
//
// This is enough if no more words are attached in the next time slice than since
// the last merge. A time slice can attach 1024 integers: this is at most 3072
// words on 64-bit platforms and 4096 on 32-bit ones for integers of 64 bits, but
// there is no limit for larger integers and for messages. A process that has less
// than twice this free may still run out of memory.
//
// Do not always merge when there is a maximum either: this is a full sweep, that
// would copy all the live terms of the process in every time slice.
static bool can_wait_to_merge_fragments(const Context *ctx, size_t young_used)
{
    if (!ctx->has_max_heap_size) {
        return true;
    }
    // Like a collection does, count all the old generation, used or not.
    size_t used = young_used + memory_heap_old_size(&ctx->heap) + 2 * ctx->fragments_size;
    return heap_target_size(ctx->heap_growth_strategy, used, MIN_FREE_SPACE_SIZE) <= ctx->max_heap_size;
}

enum MemoryGCResult memory_merge_fragments(Context *ctx, size_t live)
{
    if (ctx->heap.root->next == NULL) {
        // Another collection merged what was counted.
        ctx->fragments_size = 0;
        return MEMORY_GC_OK;
    }
    if (ctx->fragments_size <= FRAGMENTS_MERGE_THRESHOLD) {
        return MEMORY_GC_OK;
    }
    size_t young_used = memory_heap_youngest_size(&ctx->heap) - context_avail_free_memory(ctx);
    size_t used = young_used;
    if (ctx->heap.old_heap_start != NULL) {
        used += ctx->heap.old_heap_ptr - ctx->heap.old_heap_start;
    }
    if (ctx->fragments_size <= used && can_wait_to_merge_fragments(ctx, young_used)) {
        return MEMORY_GC_OK;
    }
    ctx->fragments_size = 0;
    return memory_ensure_free_with_roots(ctx, MIN_FREE_SPACE_SIZE, live, ctx->x, MEMORY_FORCE_SHRINK);
}

static inline void push_to_stack(term **stack, term value)
{
    *stack = (*stack) - 1;
    **stack = value;
}

static enum MemoryGCResult memory_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots)
{
    // Minor GC promotes the mature region [heap_start, high_water_mark) out of
    // the root fragment, which requires high_water_mark to still lie inside it.
    // Message delivery (memory_heap_append_fragment) preserves this: it links
    // the message as root->next without moving the root or high_water_mark, and
    // minor GC's pointer-driven copy already walks the whole fragment chain.
    // memory_heap_alloc_new_fragment swaps the root, making the mature range
    // meaningless; it clears high_water_mark and the minor GC below runs with
    // an empty mature region (chain fragments are still promoted when reached
    // from the old generation, and the remembered set covers the rest).
    bool force_full = ctx->fullsweep_after == 0 || ctx->gc_count >= ctx->fullsweep_after
        || ctx->gc_remembered_overflow;
    if (force_full) {
        enum MemoryGCResult result = memory_full_gc(ctx, new_size, num_roots, roots);
        if (result == MEMORY_GC_OK) {
            ctx->heap.high_water_mark = ctx->heap.heap_ptr;
            ctx->gc_count = 0;
        }
        return result;
    }
    return memory_minor_gc(ctx, new_size, num_roots, roots);
}

static enum MemoryGCResult memory_young_shrink(Context *ctx, size_t young_size, size_t num_roots, term *roots)
{
    // With no mature region, a minor collection copies the young survivors
    // into the new young heap instead of promoting them, and the old
    // generation stays in place. The survivors keep their age: they are all
    // behind high_water_mark again afterwards, as after the collection that
    // just ran. That one already counted towards fullsweep_after.
    size_t gc_count = ctx->gc_count;
    ctx->heap.high_water_mark = NULL;
    enum MemoryGCResult result = memory_minor_gc(ctx, young_size + memory_heap_old_size(&ctx->heap), num_roots, roots);
    if (result == MEMORY_GC_OK && ctx->gc_count != 0) {
        ctx->gc_count = gc_count;
    }
    return result;
}

// Append an old-generation cell holding a young pointer to the remembered
// set. Returns false on allocation failure (caller falls back to a full GC,
// which clears the set).
static bool remembered_set_add(Context *ctx, term *cell)
{
    // Consecutive spills often target the same cell: cheap dedup.
    if (ctx->gc_remembered_size > 0
        && ctx->gc_remembered_set[ctx->gc_remembered_size - 1] == cell) {
        return true;
    }
    if (ctx->gc_remembered_size == ctx->gc_remembered_capacity) {
        size_t new_cap = ctx->gc_remembered_capacity == 0 ? 16 : 2 * ctx->gc_remembered_capacity;
        term **new_set = realloc(ctx->gc_remembered_set, new_cap * sizeof(term *));
        if (IS_NULL_PTR(new_set)) {
            return false;
        }
        ctx->gc_remembered_set = new_set;
        ctx->gc_remembered_capacity = new_cap;
    }
    ctx->gc_remembered_set[ctx->gc_remembered_size++] = cell;
    return true;
}

void memory_record_old_cell_write(Context *ctx, term *cell)
{
    if (ctx->heap.old_heap_start == NULL
        || cell < ctx->heap.old_heap_start || cell >= ctx->heap.old_heap_ptr) {
        return;
    }
    term v = *cell;
    if ((v & TERM_PRIMARY_MASK) != TERM_PRIMARY_BOXED
        && (v & TERM_PRIMARY_MASK) != TERM_PRIMARY_LIST) {
        return;
    }
    if (UNLIKELY(!remembered_set_add(ctx, cell))) {
        ctx->gc_remembered_overflow = true;
    }
}

static enum MemoryGCResult memory_full_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots)
{
    TRACE("Going to perform full gc on process %i\n", ctx->process_id);
    term old_mso_list = ctx->heap.root->mso_list;
    term old_old_mso_list = ctx->heap.old_mso_list;
    term *old_stack_ptr = context_stack_base(ctx);
    term *old_heap_end = ctx->heap.heap_end;
    HeapFragment *old_root_fragment = ctx->heap.root;

    // Chain old heap into fragment list so all terms are from-space
    HeapFragment *old_chain_tail = NULL;
    if (ctx->heap.old_heap_start) {
        HeapFragment *old_heap_fragment = OLD_HEAP_TO_FRAGMENT(ctx->heap.old_heap_start);
        old_heap_fragment->heap_end = ctx->heap.old_heap_ptr;
        old_heap_fragment->next = NULL;
        // Append at the end of the fragment chain
        old_chain_tail = old_root_fragment;
        while (old_chain_tail->next != NULL) {
            old_chain_tail = old_chain_tail->next;
        }
        old_chain_tail->next = old_heap_fragment;
    }

    if (UNLIKELY(memory_init_heap(&ctx->heap, new_size) != MEMORY_GC_OK)) {
        // Undo fragment chain modification so the context remains consistent
        if (old_chain_tail) {
            old_chain_tail->next = NULL;
        }
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }
    // Only now that the new heap exists is the old generation really gone
    // and the remembered old-to-young cells meaningless. Clearing them
    // before the allocation would leave the intact old generation untracked
    // if the caller caught the out-of-memory error and kept running.
    ctx->gc_remembered_size = 0;
    ctx->gc_remembered_overflow = false;
    // We need old heap fragment to only copy terms that were in the heap (as opposed to in messages)
    old_root_fragment->heap_end = old_heap_end;

    term *new_heap = ctx->heap.heap_start;
    TRACE("- Allocated %i words for new heap at address 0x%p\n", (int) new_size, (void *) new_heap);

    TRACE("- Running copy GC on stack (stack size: %i)\n", (int) (old_stack_ptr - ctx->e));
    term *stack_ptr = new_heap + new_size;
    while (old_stack_ptr > ctx->e) {
        term new_root = memory_shallow_copy_term(old_root_fragment, *(--old_stack_ptr), &ctx->heap.heap_ptr, true);
        push_to_stack(&stack_ptr, new_root);
    }
    ctx->e = stack_ptr;

    struct ListHead *item;
    TRACE("- Running copy GC on process dictionary\n");
    LIST_FOR_EACH (item, &ctx->dictionary) {
        struct DictEntry *entry = GET_LIST_ENTRY(item, struct DictEntry, head);
        entry->key = memory_shallow_copy_term(old_root_fragment, entry->key, &ctx->heap.heap_ptr, true);
        entry->value = memory_shallow_copy_term(old_root_fragment, entry->value, &ctx->heap.heap_ptr, true);
    }

    TRACE("- Running copy GC on process extended registers\n");
    LIST_FOR_EACH (item, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        ext_reg->value = memory_shallow_copy_term(
            old_root_fragment, ext_reg->value, &ctx->heap.heap_ptr, true);
    }

    TRACE("- Running copy GC on exit reason\n");
    ctx->exit_reason = memory_shallow_copy_term(old_root_fragment, ctx->exit_reason, &ctx->heap.heap_ptr, true);

    TRACE("- Running copy GC on group leader\n");
    ctx->group_leader = memory_shallow_copy_term(old_root_fragment, ctx->group_leader, &ctx->heap.heap_ptr, true);

    TRACE("- Running copy GC on provided roots\n");
    for (size_t i = 0; i < num_roots; i++) {
        roots[i] = memory_shallow_copy_term(old_root_fragment, roots[i], &ctx->heap.heap_ptr, true);
    }

    // x registers referenced by a NIF call in progress: a collection
    // triggered from inside a NIF (memory_ensure_free with no explicit
    // roots) must not free terms the NIF still uses through argv. Copying
    // is idempotent with any explicit root above thanks to moved markers.
    for (int i = 0; i < ctx->nif_call_arity; i++) {
        ctx->x[i] = memory_shallow_copy_term(old_root_fragment, ctx->x[i], &ctx->heap.heap_ptr, true);
    }

    term *temp_start = new_heap;
    term *temp_end = ctx->heap.heap_ptr;
    term new_mso_list = term_nil();
    do {
        term *next_end = temp_end;
        TRACE("- Running scan and copy GC from %p to %p\n", (void *) temp_start, (void *) temp_end);
        memory_scan_and_copy(old_root_fragment, temp_start, temp_end, &next_end, &new_mso_list, true);
        temp_start = temp_end;
        temp_end = next_end;
    } while (temp_start != temp_end);

    ctx->heap.heap_ptr = temp_end;

    memory_sweep_mso_list(old_mso_list, ctx->global, false);
    memory_sweep_mso_list(old_old_mso_list, ctx->global, false);
    ctx->heap.root->mso_list = new_mso_list;

    // old heap fragment is already chained into old_root_fragment, freed together
    memory_destroy_heap_fragment(old_root_fragment);

    // Reset old generation
    ctx->heap.old_heap_start = NULL;
    ctx->heap.old_heap_ptr = NULL;
    ctx->heap.old_heap_end = NULL;
    ctx->heap.old_mso_list = term_nil();
    ctx->heap_slack_limit = HEAP_SLACK_LIMIT_UNCHECKED;

    return MEMORY_GC_OK;
}

#ifdef ENABLE_REALLOC_GC
static enum MemoryGCResult memory_shrink(Context *ctx, size_t new_size, size_t num_roots, term *roots)
{
    TRACE("Going to perform shrink on process %i\n", ctx->process_id);

    // First, move stack up.
    term *old_stack_ptr = context_stack_base(ctx);
    size_t stack_size = old_stack_ptr - ctx->e;
    term *new_ctx_e = ctx->heap.heap_start + new_size - stack_size;
    memmove(new_ctx_e, ctx->e, stack_size * sizeof(term));
    ctx->e = new_ctx_e;

    term *old_heap_root = ctx->heap.root->storage;
    term *old_end = ctx->heap.heap_ptr;

    if (UNLIKELY(memory_realloc_heap_root(&ctx->heap, new_size) != MEMORY_GC_OK)) {
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }

    term *new_heap_root = ctx->heap.root->storage;
    intptr_t delta = new_heap_root - old_heap_root;
    ctx->e += delta;

    if (delta == 0) {
        return MEMORY_GC_OK;
    }

    // Rewrite all boxed pointers...
    // ...in stack
    memory_scan_and_rewrite(ctx->heap.heap_end - ctx->e, ctx->e, old_heap_root, old_end, delta, false);
    // ...in heap
    memory_scan_and_rewrite(old_end - old_heap_root, new_heap_root, old_heap_root, old_end, delta, true);
    // ...in roots
    memory_scan_and_rewrite(num_roots, roots, old_heap_root, old_end, delta, true);
    // ...in process dictionary
    struct ListHead *item;
    LIST_FOR_EACH (item, &ctx->dictionary) {
        struct DictEntry *entry = GET_LIST_ENTRY(item, struct DictEntry, head);
        memory_scan_and_rewrite(2, &entry->key, old_heap_root, old_end, delta, true);
    }
    // ...in extended x registers
    LIST_FOR_EACH (item, &ctx->extended_x_regs) {
        struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
        memory_scan_and_rewrite(1, &ext_reg->value, old_heap_root, old_end, delta, true);
    }
    // ...exit_reason
    memory_scan_and_rewrite(1, &ctx->exit_reason, old_heap_root, old_end, delta, true);
    // ...group_leader
    memory_scan_and_rewrite(1, &ctx->group_leader, old_heap_root, old_end, delta, true);
    // ...and MSO list.
    term *mso_ptr = &ctx->heap.root->mso_list;
    while (!term_is_nil(*mso_ptr)) {
        term *list_ptr = term_get_list_ptr(*mso_ptr);
        term *new_list_ptr = memory_rewrite_pointer(list_ptr, old_heap_root, old_end, delta);
        if (list_ptr != new_list_ptr) {
            *mso_ptr = ((term) new_list_ptr) | 0x1;
        }
        // Process head.
        term head = new_list_ptr[1];
        if (UNLIKELY(!term_is_boxed(head))) {
            fprintf(stderr, "Expected a boxed term, got %" TERM_X_FMT "\n", head);
            AVM_ABORT();
        }
        term *boxed_ptr = term_to_term_ptr(head);
        term *new_boxed_ptr = memory_rewrite_pointer(boxed_ptr, old_heap_root, old_end, delta);
        if (boxed_ptr != new_boxed_ptr) {
            new_list_ptr[1] = ((term) new_boxed_ptr) | TERM_PRIMARY_BOXED;
        }
        // Loop with tail.
        mso_ptr = new_list_ptr;
    }

    return MEMORY_GC_OK;
}
#endif

static inline bool memory_is_moved_marker(term *t)
{
    // 0x2B is an unused tag
    return *t == 0x2B;
}

static inline void memory_replace_with_moved_marker(term *to_be_replaced, term replace_with)
{
    to_be_replaced[0] = 0x2B;
    to_be_replaced[1] = replace_with;
}

static inline term memory_dereference_moved_marker(const term *moved_marker)
{
    return moved_marker[1];
}

static term memory_copy_term_tree_internal(term **heap_ptr, term *mso_list, term t)
{
    TRACE("Copy term tree: %p, heap_ptr: %p\n", (void *) t, (void *) *heap_ptr);

    term *temp_start = *heap_ptr;
    term copied_term = memory_shallow_copy_term(NULL, t, heap_ptr, false);
    term *temp_end = *heap_ptr;

    do {
        term *next_end = temp_end;
        memory_scan_and_copy(NULL, temp_start, temp_end, &next_end, mso_list, false);
        temp_start = temp_end;
        temp_end = next_end;
    } while (temp_start != temp_end);

    *heap_ptr = temp_end;

    return copied_term;
}

term memory_copy_term_tree(Heap *new_heap, term t)
{
    return memory_copy_term_tree_internal(&new_heap->heap_ptr, &new_heap->root->mso_list, t);
}

term memory_copy_term_tree_to_storage(term *storage, term **heap_end, term t)
{
    term *heap_ptr = storage + STORAGE_HEAP_START_INDEX;
    storage[STORAGE_MSO_LIST_INDEX] = term_nil(); // mso_list
    term result = memory_copy_term_tree_internal(&heap_ptr, &storage[STORAGE_MSO_LIST_INDEX], t);
    *heap_end = heap_ptr;
    return result;
}

// Nesting depth beyond which a term is copied by the general path instead.
// Bounds the recursion below, which runs on the caller's C stack.
#define SHALLOW_MAX_DEPTH 8

// A boxed term whose words hold no pointer into the sending heap and no
// off-heap (mso list) linkage. It can be sized from its header alone and
// copied as a run of words, so it needs neither a traversal nor a depth
// budget. Everything else -- tuples, maps, funs, sub binaries, refcounted
// binaries and resource references -- needs the general path.
static inline bool memory_boxed_is_self_contained(term t)
{
    const term *boxed_value = term_to_const_term_ptr(t);
    switch (boxed_value[0] & TERM_BOXED_TAG_MASK) {
        case TERM_BOXED_POSITIVE_INTEGER:
        case TERM_BOXED_NEGATIVE_INTEGER:
        case TERM_BOXED_FLOAT:
        case TERM_BOXED_HEAP_BINARY:
        case TERM_BOXED_EXTERNAL_PID:
        case TERM_BOXED_EXTERNAL_PORT:
        case TERM_BOXED_EXTERNAL_REF:
            return true;
        case TERM_BOXED_REF:
            // A resource reference is refcounted and joins the mso list.
            return boxed_value[0] != TERM_BOXED_REFERENCE_RESOURCE_HEADER;
        case TERM_BOXED_REFC_BINARY:
            // A const (literal) refc binary is not refcounted either.
            return (boxed_value[2] & RefcBinaryIsConst) != 0;
        default:
            return false;
    }
}

static bool memory_estimate_shallow(term t, unsigned long *acc, unsigned int depth)
{
    if ((t & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
        return true;
    }
    if (term_is_nonempty_list(t)) {
        if (depth == 0) {
            return false;
        }
        do {
            if (UNLIKELY(*acc > ULONG_MAX - CONS_SIZE)) {
                return false;
            }
            *acc += CONS_SIZE;
            term head = term_get_list_head(t);
            if ((head & TERM_PRIMARY_MASK) != TERM_PRIMARY_IMMED
                && !memory_estimate_shallow(head, acc, depth - 1)) {
                return false;
            }
            t = term_get_list_tail(t);
        } while (term_is_nonempty_list(t));
        // Improper lists are allowed, as long as the tail is an immediate.
        return (t & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED;
    }
    if (!term_is_tuple(t)) {
        if ((t & TERM_PRIMARY_MASK) != TERM_PRIMARY_BOXED
            || !memory_boxed_is_self_contained(t)) {
            return false;
        }
        unsigned long words = (unsigned long) term_boxed_size(t) + 1;
        if (UNLIKELY(*acc > ULONG_MAX - words)) {
            return false;
        }
        *acc += words;
        return true;
    }
    if (depth == 0) {
        return false;
    }
    unsigned long arity = (unsigned long) term_get_tuple_arity(t);
    if (UNLIKELY(*acc > ULONG_MAX - arity - 1)) {
        return false;
    }
    *acc += arity + 1;
    for (unsigned long i = 0; i < arity; i++) {
        term element = term_get_tuple_element(t, (int) i);
        if ((element & TERM_PRIMARY_MASK) != TERM_PRIMARY_IMMED
            && !memory_estimate_shallow(element, acc, depth - 1)) {
            return false;
        }
    }
    return true;
}

bool memory_estimate_shallow_usage(term t, unsigned long *size)
{
    unsigned long words = 0;
    if (!memory_estimate_shallow(t, &words, SHALLOW_MAX_DEPTH)) {
        return false;
    }
    *size = words;
    return true;
}

// Mirrors memory_estimate_shallow, allocating exactly the words it counted.
static term memory_copy_shallow(term t, term **heap_ptr)
{
    if ((t & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
        return t;
    }
    if (term_is_nonempty_list(t)) {
        term *cons = *heap_ptr;
        *heap_ptr += CONS_SIZE;
        term result = ((term) cons) | TERM_PRIMARY_LIST;
        for (;;) {
            term head = term_get_list_head(t);
            cons[LIST_HEAD_INDEX] = (head & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED
                ? head
                : memory_copy_shallow(head, heap_ptr);
            t = term_get_list_tail(t);
            if (!term_is_nonempty_list(t)) {
                cons[LIST_TAIL_INDEX] = t;
                return result;
            }
            term *next = *heap_ptr;
            *heap_ptr += CONS_SIZE;
            cons[LIST_TAIL_INDEX] = ((term) next) | TERM_PRIMARY_LIST;
            cons = next;
        }
    }
    if (!term_is_tuple(t)) {
        // A self-contained boxed leaf, already validated by
        // memory_estimate_shallow: copy its words and keep the tag.
        const term *src = term_to_const_term_ptr(t);
        size_t words = term_get_size_from_boxed_header(src[0]) + 1;
        term *dest = *heap_ptr;
        *heap_ptr += words;
        memcpy(dest, src, words * sizeof(term));
        return ((term) dest) | TERM_PRIMARY_BOXED;
    }
    term *tuple = *heap_ptr;
    int arity = term_get_tuple_arity(t);
    *heap_ptr += arity + 1;
    tuple[0] = ((term) arity << 6) | TERM_BOXED_TUPLE;
    for (int i = 0; i < arity; i++) {
        term element = term_get_tuple_element(t, i);
        tuple[i + 1] = (element & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED
            ? element
            : memory_copy_shallow(element, heap_ptr);
    }
    return ((term) tuple) | TERM_PRIMARY_BOXED;
}

term memory_copy_shallow_term_to_storage(term *storage, term **heap_end, term t)
{
    term *heap_ptr = storage + STORAGE_HEAP_START_INDEX;
    // A shallow term holds no refcounted off-heap binary and no resource
    // reference, so the mso list stays empty.
    storage[STORAGE_MSO_LIST_INDEX] = term_nil();
    term result = memory_copy_shallow(t, &heap_ptr);
    *heap_end = heap_ptr;
    return result;
}

unsigned long memory_estimate_usage(term t)
{
    unsigned long acc = 0;

    // An immediate occupies no storage of its own and is by far the most
    // common argument: answer without setting up a traversal stack.
    if ((t & TERM_PRIMARY_MASK) == TERM_PRIMARY_IMMED) {
        return 0;
    }

    struct TempStack temp_stack;
    if (UNLIKELY(temp_stack_init(&temp_stack) != TempStackOk)) {
        // TODO: handle failed malloc
        AVM_ABORT();
    }

    if (UNLIKELY(temp_stack_push(&temp_stack, t) != TempStackOk)) {
        // TODO: handle failed malloc
        AVM_ABORT();
    }

    while (!temp_stack_is_empty(&temp_stack)) {
        switch (t & TERM_PRIMARY_MASK) {
            case TERM_PRIMARY_IMMED:
                t = temp_stack_pop(&temp_stack);
                break;
            case TERM_PRIMARY_LIST:
                acc += 2;
                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_list_tail(t)) != TempStackOk)) {
                    // TODO: handle failed malloc
                    AVM_ABORT();
                }
                t = term_get_list_head(t);
                break;
            case TERM_PRIMARY_BOXED: {
                const term *boxed_value = term_to_const_term_ptr(t);
                term boxed_value_0 = boxed_value[0];
                switch (boxed_value_0 & TERM_BOXED_TAG_MASK) {
                    case TERM_BOXED_TUPLE: {
                        int tuple_size = term_get_size_from_boxed_header(boxed_value_0);
                        acc += tuple_size + 1;

                        if (tuple_size > 0) {
                            for (int i = 1; i < tuple_size; i++) {
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_tuple_element(t, i)) != TempStackOk)) {
                                    // TODO: handle failed malloc
                                    AVM_ABORT();
                                }
                            }
                            t = term_get_tuple_element(t, 0);

                        } else {
                            t = term_nil();
                        }
                    } break;

                    case TERM_BOXED_RECORD: {
                        // header arity = num_fields + 1 (definition pointer slot)
                        int header_arity = term_get_size_from_boxed_header(boxed_value_0);
                        acc += header_arity + 1;
                        size_t num_fields = (size_t) header_arity - 1;
                        if (num_fields > 0) {
                            for (size_t i = 1; i < num_fields; i++) {
                                if (UNLIKELY(temp_stack_push(&temp_stack,
                                                 term_get_record_value(t, i))
                                        != TempStackOk)) {
                                    // TODO: handle failed malloc
                                    AVM_ABORT();
                                }
                            }
                            t = term_get_record_value(t, 0);
                        } else {
                            t = term_nil();
                        }
                    } break;

                    case TERM_BOXED_MAP: {
                        if (term_is_map_hash(t)) {
                            // Hash-backed map: a fixed 4-word wrapper (header +
                            // marker + root + size); the trie nodes are ordinary
                            // tuples accounted for by recursing into the root.
                            acc += TERM_MAP_HASH_BOXED_ARITY + 1;
                            t = term_get_map_hash_root(t);
                            break;
                        }
                        int map_size = term_get_map_size(t);
                        acc += term_map_size_in_terms(map_size);
                        if (map_size > 0) {
                            for (int i = 1; i < map_size; i++) {
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_key(t, i)) != TempStackOk)) {
                                    // TODO: handle failed malloc
                                    AVM_ABORT();
                                }
                                if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(t, i)) != TempStackOk)) {
                                    // TODO: handle failed malloc
                                    AVM_ABORT();
                                }
                            }
                            if (UNLIKELY(temp_stack_push(&temp_stack, term_get_map_value(t, 0)) != TempStackOk)) {
                                // TODO: handle failed malloc
                                AVM_ABORT();
                            }
                            t = term_get_map_key(t, 0);

                        } else {
                            t = term_nil();
                        }
                    } break;

                    case TERM_BOXED_FUN: {
                        int boxed_size = term_get_size_from_boxed_header(boxed_value_0);
                        acc += boxed_size + 1;

                        // We skip the first two elements:
                        // First is either a module atom or a pointer to a Module
                        // Second is either a function atom or a function index
                        // Third would be arity as a term int (external function) or
                        // the first argument (if built with make_fun3) which we should
                        // estimate.
                        for (int i = 2; i < boxed_size; i++) {
                            if (UNLIKELY(temp_stack_push(&temp_stack, boxed_value[i + 1]) != TempStackOk)) {
                                // TODO: handle failed malloc
                                AVM_ABORT();
                            }
                        }
                        t = boxed_value[2];
                    } break;

                    case TERM_BOXED_SUB_BINARY: {
                        int boxed_size = term_get_size_from_boxed_header(boxed_value_0);
                        acc += boxed_size + 1;
                        t = term_get_sub_binary_ref(t);
                    } break;

                    default: {
                        // Default type of boxed terms
                        int boxed_size = term_get_size_from_boxed_header(boxed_value_0);
                        acc += boxed_size + 1;
                        t = temp_stack_pop(&temp_stack);
                    }
                }
            } break;

            default:
                UNREACHABLE();
        }
    }

    temp_stack_destroy(&temp_stack);

    return acc;
}

// Core scan-and-copy primitive shared by the full GC and the generational
// (minor) GC. It walks [mem_start, mem_end), copying each child term via the
// shared shallow-copy primitive and registering refc/resource boxed terms on
// the appropriate mso list.
//
// The two callers differ only in:
//  - which shallow-copy specialisation is used (full vs generational), and
//  - mso-list routing: the full GC uses a single list (young_mso_list, with
//    old_mso_list == NULL); the minor GC routes each entry to the young or old
//    list depending on whether the container already lives in the old heap.
//
// `generational` is a compile-time constant in both wrappers, so each
// specialisation strips the unused branches.
// Record `cell` in the remembered set when it holds a pointer that is not
// in the old generation: an old cell referencing the young to-space (a
// moved-marker dereference of a term another path already copied young)
// must be revisited by the next minor collection. Over-approximation
// (e.g. literals) is fine: the next collection re-copies idempotently and
// drops the entry.
static inline void memory_remember_if_young(Context *remember_ctx, const Heap *heap, term *cell)
{
    UNUSED(heap);
    term v = *cell;
    if ((v & TERM_PRIMARY_MASK) == TERM_PRIMARY_BOXED
        || (v & TERM_PRIMARY_MASK) == TERM_PRIMARY_LIST) {
        // remember_ctx->heap is the to-space being built: anything in its
        // root fragment is young. Literals, messages and old-generation
        // targets fall outside and need no remembering.
        const term *tgt = (const term *) (v & ~((term) TERM_PRIMARY_MASK));
        if (tgt >= remember_ctx->heap.heap_start && tgt < remember_ctx->heap.heap_end) {
            if (UNLIKELY(!remembered_set_add(remember_ctx, cell))) {
                remember_ctx->gc_remembered_overflow = true;
            }
        }
    }
}

HOT_FUNC static inline void memory_scan_and_copy_impl(
    HeapFragment *old_fragment, const Heap *heap,
    term *mem_start, const term *mem_end,
    term **new_heap_pos, term **old_heap_ptr,
    term *young_mso_list, term *old_mso_list, bool move, bool generational,
    bool promote_children, Context *remember_ctx)
{
    term *ptr = mem_start;

    while (ptr < mem_end) {
        term t = *ptr;
        switch (t & TERM_PRIMARY_MASK) {
            case TERM_PRIMARY_IMMED:
                TRACE("Found immediate (%" TERM_X_FMT ")\n", t);
                ptr++;
                break;
            case TERM_PRIMARY_CP: {
                TRACE("Found boxed header (%" TERM_X_FMT ")\n", t);

                size_t arity = term_get_size_from_boxed_header(t);
                switch (t & TERM_BOXED_TAG_MASK) {
                    case TERM_BOXED_TUPLE: {
                        TRACE("- Boxed is tuple (%" TERM_X_FMT "), arity: %i\n", t, (int) arity);

                        for (size_t i = 1; i <= arity; i++) {
                            TRACE("-- Elem: %" TERM_X_FMT "\n", ptr[i]);
                            ptr[i] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[i], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                            if (generational && remember_ctx != NULL) {
                                memory_remember_if_young(remember_ctx, heap, &ptr[i]);
                            }
                        }
                        break;
                    }

                    case TERM_BOXED_RECORD: {
                        // ptr[1] is a raw RecordDef pointer (not a term); skip it.
                        // ptr[2 .. arity] are field values (declaration order).
                        TRACE("- Boxed is record, arity: %i\n", (int) arity);
                        for (size_t i = 2; i <= arity; i++) {
                            TRACE("-- Record field: %" TERM_X_FMT "\n", ptr[i]);
                            ptr[i] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[i], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                            if (generational && remember_ctx != NULL) {
                                memory_remember_if_young(remember_ctx, heap, &ptr[i]);
                            }
                        }
                        break;
                    }

                    case TERM_BOXED_BIN_MATCH_STATE: {
                        TRACE("- Found bin match state.\n");
                        ptr[1] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[1], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                        if (generational && remember_ctx != NULL) {
                            memory_remember_if_young(remember_ctx, heap, &ptr[1]);
                        }
                        break;
                    }

                    case TERM_BOXED_POSITIVE_INTEGER:
                        TRACE("- Found boxed pos int.\n");
                        break;

                    case TERM_BOXED_NEGATIVE_INTEGER:
                        TRACE("- Found boxed neg int.\n");
                        break;

                    case TERM_BOXED_REF:
                        TRACE("- Found ref.\n");
                        term ref = ((term) ptr) | TERM_PRIMARY_BOXED;
                        if (term_is_resource_reference(ref)) {
                            term *target_mso = (generational && memory_is_in_old_heap(heap, ptr)) ? old_mso_list : young_mso_list;
                            *target_mso = term_list_init_prepend(ptr + REFERENCE_RESOURCE_CONS_OFFSET, ref, *target_mso);
                            refc_binary_increment_refcount((struct RefcBinary *) term_resource_refc_binary_ptr(ref));
                        }
                        break;

                    case TERM_BOXED_EXTERNAL_PID:
                        TRACE("- Found external pid.\n");
                        break;

                    case TERM_BOXED_EXTERNAL_PORT:
                        TRACE("- Found external port.\n");
                        break;

                    case TERM_BOXED_EXTERNAL_REF:
                        TRACE("- Found external ref.\n");
                        break;

                    case TERM_BOXED_FUN: {
                        TRACE("- Found fun, size: %i.\n", (int) arity);

                        // first term is the boxed header, followed by module and fun index.

                        for (size_t i = 3; i <= arity; i++) {
                            TRACE("-- Frozen: %" TERM_X_FMT "\n", ptr[i]);
                            ptr[i] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[i], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                            if (generational && remember_ctx != NULL) {
                                memory_remember_if_young(remember_ctx, heap, &ptr[i]);
                            }
                        }
                        break;
                    }

                    case TERM_BOXED_FLOAT:
                        TRACE("- Found float.\n");
                        break;

                    case TERM_BOXED_REFC_BINARY: {
                        TRACE("- Found refc binary.\n");
                        term ref = ((term) ptr) | TERM_PRIMARY_BOXED;
                        if (!term_refc_binary_is_const(ref)) {
                            term *target_mso = (generational && memory_is_in_old_heap(heap, ptr)) ? old_mso_list : young_mso_list;
                            *target_mso = term_list_init_prepend(ptr + REFC_BINARY_CONS_OFFSET, ref, *target_mso);
                            refc_binary_increment_refcount((struct RefcBinary *) term_refc_binary_ptr(ref));
                        }
                        break;
                    }

                    case TERM_BOXED_SUB_BINARY: {
                        TRACE("- Found sub binary.\n");
                        ptr[3] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[3], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                        if (generational && remember_ctx != NULL) {
                            memory_remember_if_young(remember_ctx, heap, &ptr[3]);
                        }
                        break;
                    }

                    case TERM_BOXED_HEAP_BINARY:
                        TRACE("- Found binary.\n");
                        break;

                    case TERM_BOXED_MAP: {
                        TRACE("- Found map.\n");
                        size_t map_size = arity - 1;
                        size_t keys_offset = term_get_map_keys_offset();
                        size_t value_offset = term_get_map_value_offset();
                        TRACE("-- Map keys: %" TERM_X_FMT "\n", ptr[keys_offset]);
                        ptr[keys_offset] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[keys_offset], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                        if (generational && remember_ctx != NULL) {
                            memory_remember_if_young(remember_ctx, heap, &ptr[keys_offset]);
                        }
                        for (size_t i = value_offset; i < value_offset + map_size; ++i) {
                            TRACE("-- Map Value: %" TERM_X_FMT "\n", ptr[i]);
                            ptr[i] = memory_shallow_copy_term_impl(old_fragment, heap, ptr[i], new_heap_pos, old_heap_ptr, move, generational, promote_children);
                            if (generational && remember_ctx != NULL) {
                                memory_remember_if_young(remember_ctx, heap, &ptr[i]);
                            }
                        }
                    } break;

                    default:
                        fprintf(stderr, "- Found unknown boxed type: %" TERM_X_FMT "\n", (t >> 2) & 0xF);
                        AVM_ABORT();
                }

                ptr += arity + 1;
                break;
            }
            case TERM_PRIMARY_LIST:
                TRACE("Found nonempty list (%p)\n", (void *) t);
                *ptr = memory_shallow_copy_term_impl(old_fragment, heap, t, new_heap_pos, old_heap_ptr, move, generational, promote_children);
                if (generational && remember_ctx != NULL) {
                    memory_remember_if_young(remember_ctx, heap, ptr);
                }
                ptr++;
                break;
            case TERM_PRIMARY_BOXED:
                TRACE("Found boxed (%p)\n", (void *) t);
                *ptr = memory_shallow_copy_term_impl(old_fragment, heap, t, new_heap_pos, old_heap_ptr, move, generational, promote_children);
                if (generational && remember_ctx != NULL) {
                    memory_remember_if_young(remember_ctx, heap, ptr);
                }
                ptr++;
                break;
            default:
                UNREACHABLE();
        }
    }
}

static void memory_scan_and_copy(HeapFragment *old_fragment, term *mem_start, const term *mem_end, term **new_heap_pos, term *mso_list, bool move)
{
    memory_scan_and_copy_impl(old_fragment, NULL, mem_start, mem_end, new_heap_pos, NULL, mso_list, NULL, move, false, false, NULL);
}

#ifdef ENABLE_REALLOC_GC
static inline term *memory_rewrite_pointer(term *ptr, const term *old_start, const term *old_end, intptr_t delta)
{
    if (ptr >= old_start && ptr < old_end) {
        return ptr + delta;
    }
    return ptr;
}

static void memory_scan_and_rewrite(size_t count, term *terms, const term *old_start, const term *old_end, intptr_t delta, bool is_heap)
{
    term *ptr = terms;
    term *end = terms + count;
    while (ptr < end) {
        term t = *ptr++;
        if (is_heap && (t & 0x3) == 0x0) {
            switch (t & TERM_BOXED_TAG_MASK) {
                case TERM_BOXED_TUPLE:
                    // Skip header and process elements
                    break;

                case TERM_BOXED_RECORD:
                    // Skip header and the raw RecordDef* slot; field values follow as normal terms.
                    ptr++;
                    break;

                case TERM_BOXED_BIN_MATCH_STATE: {
                    // there is a boxed binary that needs to be rewritten and then it's integers.
                    term binary_or_state = *ptr;
                    if (UNLIKELY(!term_is_boxed(binary_or_state))) {
                        fprintf(stderr, "Expected a boxed term, got %" TERM_X_FMT "\n", binary_or_state);
                        AVM_ABORT();
                    }
                    term *boxed_ptr = term_to_term_ptr(binary_or_state);
                    term *new_boxed_ptr = memory_rewrite_pointer(boxed_ptr, old_start, old_end, delta);
                    if (boxed_ptr != new_boxed_ptr) {
                        *ptr = ((term) new_boxed_ptr) | TERM_PRIMARY_BOXED;
                    }
                    ptr += term_get_size_from_boxed_header(t);
                    break;
                }

                case TERM_BOXED_POSITIVE_INTEGER:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_NEGATIVE_INTEGER:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_REF:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_EXTERNAL_PID:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_EXTERNAL_PORT:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_EXTERNAL_REF:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_FUN:
                    // Skip header and module and process next terms
                    ptr++;
                    break;

                case TERM_BOXED_FLOAT:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_REFC_BINARY:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_SUB_BINARY:
                    // Skip to binary
                    ptr += 2;
                    break;

                case TERM_BOXED_HEAP_BINARY:
                    ptr += term_get_size_from_boxed_header(t);
                    break;

                case TERM_BOXED_MAP:
                    // Skip header and process next term
                    break;

                default:
                    fprintf(stderr, "- Found unknown boxed type: %" TERM_X_FMT "\n", t & TERM_BOXED_TAG_MASK);
                    AVM_ABORT();
            }
        } else if (term_is_nonempty_list(t)) {
            term *list_ptr = term_get_list_ptr(t);
            term *new_list_ptr = memory_rewrite_pointer(list_ptr, old_start, old_end, delta);
            if (list_ptr != new_list_ptr) {
                ptr[-1] = ((term) new_list_ptr) | 0x1;
            }

        } else if (term_is_boxed(t)) {
            term *boxed_ptr = term_to_term_ptr(t);
            term *new_boxed_ptr = memory_rewrite_pointer(boxed_ptr, old_start, old_end, delta);
            if (boxed_ptr != new_boxed_ptr) {
                ptr[-1] = ((term) new_boxed_ptr) | TERM_PRIMARY_BOXED;
            }
        }
    }
}
#endif

HOT_FUNC static inline bool memory_pointer_in_range(const term *ptr, const term *start, const term *end)
{
    TERM_DEBUG_ASSERT((uintptr_t) start <= (uintptr_t) end);
    uintptr_t offset = (uintptr_t) ptr - (uintptr_t) start;
    return offset < (uintptr_t) end - (uintptr_t) start;
}

HOT_FUNC static inline bool memory_heap_fragment_contains_pointer(HeapFragment *old_fragment, term *ptr)
{
    do {
        if (memory_pointer_in_range(ptr, old_fragment->storage, old_fragment->heap_end)) {
            return true;
        }
        old_fragment = old_fragment->next;
    } while (old_fragment);
    return false;
}

HOT_FUNC static inline bool memory_is_in_old_heap(const Heap *heap, const term *ptr)
{
    return memory_pointer_in_range(ptr, heap->old_heap_start, heap->old_heap_end);
}

// Core shallow-copy primitive shared by the full GC and the generational
// (minor) GC. The two callers differ only in destination selection:
//
//  - Full GC (generational == false): every copied term goes to a single
//    new heap (*new_heap); old-gen handling and promotion are irrelevant.
//    `move` selects whether a moved marker is left behind (false for the
//    deep-copy use in memory_copy_term_tree-style callers).
//
//  - Minor GC (generational == true): `heap` describes the from-space young
//    and old generations. Terms already living in the old heap are kept in
//    place; mature young terms (in [heap_start, high_water_mark)) are promoted
//    to *old_heap_ptr, the rest stay young in *new_heap. A moved marker is
//    always left behind so the dual scan dereferences it.
//
// `generational` is a compile-time constant in both wrappers, so each
// specialisation dead-code-eliminates the other path: no runtime overhead and
// a single source of truth for the empty-tuple and moved-marker protocols.
HOT_FUNC static inline term memory_shallow_copy_term_impl(
    HeapFragment *old_fragment, const Heap *heap, term t,
    term **new_heap, term **old_heap_ptr, bool move, bool generational, bool promote_children)
{
    switch (t & TERM_PRIMARY_MASK) {
        case TERM_PRIMARY_IMMED:
            return t;

        case TERM_PRIMARY_CP:
            // CP is valid only on stack
            // catch label is valid only on stack
            return t;

        case TERM_PRIMARY_BOXED: {
            term *boxed_value = term_to_term_ptr(t);

            // Old-gen terms are kept in place during a minor GC.
            if (generational && memory_is_in_old_heap(heap, boxed_value)) {
                return t;
            }

            // Do not GC terms from messages until the message is destroyed
            if (old_fragment != NULL && !memory_heap_fragment_contains_pointer(old_fragment, boxed_value)) {
                return t;
            }

            if (memory_is_moved_marker(boxed_value)) {
                return memory_dereference_moved_marker(boxed_value);
            }

            int boxed_size = term_boxed_size(t) + 1;

            // It must be an empty tuple, so we are not going to use moved markers.
            // Empty tuples memory is too small to store moved markers.
            // However it is also required to avoid boxed terms duplication.
            // So instead all empty tuples will reference the same boxed term.
            if (boxed_size == 1) {
                return ((term) &empty_tuple) | TERM_PRIMARY_BOXED;
            }

            term *dest;
            if (generational && *old_heap_ptr != NULL
                && (size_t) (heap->old_heap_end - *old_heap_ptr) >= (size_t) boxed_size
                && (promote_children
                    || memory_pointer_in_range(boxed_value, heap->heap_start, heap->high_water_mark)
                    || !memory_pointer_in_range(boxed_value, old_fragment->storage, old_fragment->heap_end))) {
                // Promote to the old generation: mature young terms, anything
                // reachable from an already-promoted container
                // (promote_children), and terms living in chained fragments
                // (messages appended to the heap, no-GC overflow
                // allocations, which carry no allocation-order relationship
                // with the high water mark). The old generation is not
                // rescanned by later minor collections, so it must never
                // reference the young one -- when the old heap is full the
                // term goes young instead and the referencing cells are
                // tracked by the remembered set.
                dest = *old_heap_ptr;
                *old_heap_ptr += boxed_size;
            } else {
                dest = *new_heap;
                *new_heap += boxed_size;
            }

            for (int i = 0; i < boxed_size; i++) {
                dest[i] = boxed_value[i];
            }

            term new_term = ((term) dest) | TERM_PRIMARY_BOXED;

            if (move) {
                memory_replace_with_moved_marker(boxed_value, new_term);
            }

            return new_term;
        }
        case TERM_PRIMARY_LIST: {
            term *list_ptr = term_get_list_ptr(t);

            if (generational && memory_is_in_old_heap(heap, list_ptr)) {
                return t;
            }

            if (old_fragment != NULL && !memory_heap_fragment_contains_pointer(old_fragment, list_ptr)) {
                return t;
            }

            if (memory_is_moved_marker(list_ptr)) {
                return memory_dereference_moved_marker(list_ptr);
            }

            term *dest;
            if (generational && *old_heap_ptr != NULL
                && (size_t) (heap->old_heap_end - *old_heap_ptr) >= 2
                && (promote_children
                    || memory_pointer_in_range(list_ptr, heap->heap_start, heap->high_water_mark)
                    || !memory_pointer_in_range(list_ptr, old_fragment->storage, old_fragment->heap_end))) {
                // See the boxed branch above.
                dest = *old_heap_ptr;
                *old_heap_ptr += 2;
            } else {
                dest = *new_heap;
                *new_heap += 2;
            }

            dest[0] = list_ptr[0];
            dest[1] = list_ptr[1];

            term new_term = ((term) dest) | 0x1;

            if (move) {
                memory_replace_with_moved_marker(list_ptr, new_term);
            }

            return new_term;
        }
        default:
            UNREACHABLE();
    }
}

HOT_FUNC static term memory_shallow_copy_term(HeapFragment *old_fragment, term t, term **new_heap, bool move)
{
    return memory_shallow_copy_term_impl(old_fragment, NULL, t, new_heap, NULL, move, false, false);
}

HOT_FUNC static term memory_shallow_copy_term_generational(
    HeapFragment *old_fragment, const Heap *heap, term t,
    term **new_young_heap, term **old_heap_ptr)
{
    return memory_shallow_copy_term_impl(old_fragment, heap, t, new_young_heap, old_heap_ptr, true, true, false);
}

static void memory_scan_and_copy_generational(
    HeapFragment *old_fragment, const Heap *heap,
    term *mem_start, const term *mem_end,
    term **new_young_heap, term **old_heap_ptr,
    term *young_mso_list, term *old_mso_list, bool promote_children,
    Context *remember_ctx)
{
    memory_scan_and_copy_impl(old_fragment, heap, mem_start, mem_end, new_young_heap, old_heap_ptr, young_mso_list, old_mso_list, true, true, promote_children, remember_ctx);
}

// Initial size of a freshly allocated old heap, given the amount of mature
// data being promoted into it this minor GC. Sizing it to exactly mature_size
// leaves no headroom: the next minor GC would immediately find the old heap
// full and fall back to a full GC, defeating the generational collector. The
// headroom follows the process heap growth strategy, mirroring how the young
// heap target is computed in memory_ensure_free_with_roots:
//  - MinimumHeapGrowth: no headroom (minimise footprint).
//  - BoundedFreeHeapGrowth: a bounded amount of free space.
//  - FibonacciHeapGrowth: round up the fibonacci series (geometric headroom).
static size_t initial_old_heap_size(enum HeapGrowthStrategy strategy, size_t mature_size)
{
    switch (strategy) {
        case MinimumHeapGrowth:
            return mature_size;
        case BoundedFreeHeapGrowth:
            return mature_size + 2 * MIN_FREE_SPACE_SIZE;
        case FibonacciHeapGrowth:
        default:
            return next_fibonacci_heap_size(3 * mature_size);
    }
}

static enum MemoryGCResult memory_minor_gc(Context *ctx, size_t new_size, size_t num_roots, term *roots)
{
    TRACE("Going to perform minor gc on process %i\n", ctx->process_id);

    term old_young_mso_list = ctx->heap.root->mso_list;
    term *old_stack_ptr = context_stack_base(ctx);
    term *old_heap_end = ctx->heap.heap_end;
    HeapFragment *old_root_fragment = ctx->heap.root;
    term *high_water_mark = ctx->heap.high_water_mark;

    size_t mature_size = high_water_mark != NULL ? (size_t) (high_water_mark - ctx->heap.heap_start) : 0;

    // Chained fragments (messages, no-GC overflow allocations) are promoted
    // wherever they are reached from, so account for them along with the
    // mature region. Children of promoted containers may need more space
    // still; when the old heap runs out, the copy spills into the young
    // to-space and the remembered set keeps the old generation sound.
    size_t expected_promotion = mature_size;
    for (HeapFragment *fragment = old_root_fragment->next; fragment != NULL;
         fragment = fragment->next) {
        expected_promotion += fragment->heap_end - fragment->storage;
    }

    // new_size was computed by memory_ensure_free_with_roots against the whole
    // heap, old generation included. A minor GC keeps the old generation in
    // place, so the new young heap must be sized without it; otherwise the
    // young heap is oversized by the old generation capacity on every minor
    // collection. The subtraction cannot underflow: every growth strategy
    // computes new_size as at least memory_size - free_space + requested size,
    // and memory_size includes the old generation capacity being subtracted.
    size_t young_size = new_size - memory_heap_old_size(&ctx->heap);

    // Save old heap state before memory_init_heap clears it
    term *saved_old_heap_start = ctx->heap.old_heap_start;
    term *saved_old_heap_ptr = ctx->heap.old_heap_ptr;
    term *saved_old_heap_end = ctx->heap.old_heap_end;
    term saved_old_mso_list = ctx->heap.old_mso_list;

    bool newly_allocated_old_heap = false;

    if (saved_old_heap_start == NULL) {
        if (mature_size > 0) {
            size_t old_heap_size = initial_old_heap_size(ctx->heap_growth_strategy, expected_promotion);
            if (ctx->has_max_heap_size && young_size + old_heap_size > ctx->max_heap_size) {
                if (young_size + expected_promotion > ctx->max_heap_size) {
                    // Not even the bare promotion fits the budget: a full
                    // sweep reclaims the most and respects max_heap_size.
                    goto fallback_full_gc;
                }
                old_heap_size = ctx->max_heap_size - young_size;
            }
            HeapFragment *old_fragment = (HeapFragment *) memory_heap_block_alloc(sizeof(HeapFragment) + old_heap_size * sizeof(term));
            if (IS_NULL_PTR(old_fragment)) {
                goto fallback_full_gc;
            }
            old_fragment->next = NULL;
            saved_old_heap_start = old_fragment->storage;
            saved_old_heap_ptr = old_fragment->storage;
            saved_old_heap_end = old_fragment->storage + old_heap_size;
            newly_allocated_old_heap = true;
        }
    } else {
        size_t old_free = saved_old_heap_end - saved_old_heap_ptr;
        if (old_free < expected_promotion) {
            goto fallback_full_gc;
        }
    }

    if (UNLIKELY(memory_init_heap(&ctx->heap, young_size) != MEMORY_GC_OK)) {
        if (newly_allocated_old_heap) {
            memory_heap_block_free(OLD_HEAP_TO_FRAGMENT(saved_old_heap_start));
        }
        return MEMORY_GC_ERROR_FAILED_ALLOCATION;
    }
    old_root_fragment->heap_end = old_heap_end;

    {
        Heap gen_heap = { 0 };
        gen_heap.heap_start = old_root_fragment->storage;
        gen_heap.high_water_mark = high_water_mark != NULL ? high_water_mark : gen_heap.heap_start;
        gen_heap.old_heap_start = saved_old_heap_start;
        gen_heap.old_heap_ptr = saved_old_heap_ptr;
        gen_heap.old_heap_end = saved_old_heap_end;

        term *new_young_heap = ctx->heap.heap_start;
        term *old_heap_ptr = saved_old_heap_ptr;

        // Remembered old-generation cells holding young pointers are
        // processed first, promoting their targets into the old generation
        // before any root path can copy them young; the set then drains
        // (new entries may be added back by the old-region scan below).
        // Appending to the array being drained is safe because iteration i
        // reads set[i] before its at most one append, which lands at index
        // gc_remembered_size >= i: no entry is read after being overwritten.
        // Keep memory_remember_if_young the only appender in this loop.
        {
            size_t remembered = ctx->gc_remembered_size;
            ctx->gc_remembered_size = 0;
            for (size_t i = 0; i < remembered; i++) {
                term *cell = ctx->gc_remembered_set[i];
                *cell = memory_shallow_copy_term_impl(
                    old_root_fragment, &gen_heap, *cell,
                    &ctx->heap.heap_ptr, &old_heap_ptr, true, true, true);
                memory_remember_if_young(ctx, &gen_heap, cell);
            }
        }

        // Root scanning: stack
        term *stack_ptr = new_young_heap + young_size;
        while (old_stack_ptr > ctx->e) {
            term new_root = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, *(--old_stack_ptr),
                &ctx->heap.heap_ptr, &old_heap_ptr);
            push_to_stack(&stack_ptr, new_root);
        }
        ctx->e = stack_ptr;

        struct ListHead *item;
        LIST_FOR_EACH (item, &ctx->dictionary) {
            struct DictEntry *entry = GET_LIST_ENTRY(item, struct DictEntry, head);
            entry->key = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, entry->key,
                &ctx->heap.heap_ptr, &old_heap_ptr);
            entry->value = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, entry->value,
                &ctx->heap.heap_ptr, &old_heap_ptr);
        }

        LIST_FOR_EACH (item, &ctx->extended_x_regs) {
            struct ExtendedRegister *ext_reg = GET_LIST_ENTRY(item, struct ExtendedRegister, head);
            ext_reg->value = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, ext_reg->value,
                &ctx->heap.heap_ptr, &old_heap_ptr);
        }

        ctx->exit_reason = memory_shallow_copy_term_generational(
            old_root_fragment, &gen_heap, ctx->exit_reason,
            &ctx->heap.heap_ptr, &old_heap_ptr);
        ctx->group_leader = memory_shallow_copy_term_generational(
            old_root_fragment, &gen_heap, ctx->group_leader,
            &ctx->heap.heap_ptr, &old_heap_ptr);

        for (size_t i = 0; i < num_roots; i++) {
            roots[i] = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, roots[i],
                &ctx->heap.heap_ptr, &old_heap_ptr);
        }

        // See memory_full_gc: argv of a NIF call in progress are roots.
        for (int i = 0; i < ctx->nif_call_arity; i++) {
            ctx->x[i] = memory_shallow_copy_term_generational(
                old_root_fragment, &gen_heap, ctx->x[i],
                &ctx->heap.heap_ptr, &old_heap_ptr);
        }

        // Dual scan loop on new young heap and promoted old region
        {
            term *young_scan = new_young_heap;
            term *young_end = ctx->heap.heap_ptr;
            term *old_scan = saved_old_heap_ptr;
            term *old_end = old_heap_ptr;
            term new_young_mso_list = term_nil();
            term new_old_mso_list = saved_old_mso_list;

            // Fixpoint: scanning either generation can copy fresh terms into
            // both the young heap (advancing young_end) and the old heap
            // (advancing old_heap_ptr/old_end). Keep scanning the newly-copied
            // regions of both until neither frontier moves.
            do {
                if (young_scan < young_end) {
                    term *scan_from = young_scan;
                    // young_scan must advance to the current frontier before the
                    // scan extends it, so the next iteration picks up new terms.
                    young_scan = young_end;
                    memory_scan_and_copy_generational(
                        old_root_fragment, &gen_heap,
                        scan_from, young_end,
                        &young_end, &old_heap_ptr,
                        &new_young_mso_list, &new_old_mso_list, false, NULL);
                    old_end = old_heap_ptr;
                }

                if (old_scan < old_end) {
                    term *scan_from = old_scan;
                    old_scan = old_end;
                    // Children of old-generation containers are promoted with
                    // them: the old generation is not rescanned by later
                    // minor collections, so it must never reference the young
                    // one.
                    memory_scan_and_copy_generational(
                        old_root_fragment, &gen_heap,
                        scan_from, old_end,
                        &young_end, &old_heap_ptr,
                        &new_young_mso_list, &new_old_mso_list, true, ctx);
                    old_end = old_heap_ptr;
                }
            } while (young_scan != young_end || old_scan != old_end);

            ctx->heap.heap_ptr = young_end;

            memory_sweep_mso_list(old_young_mso_list, ctx->global, false);
            ctx->heap.root->mso_list = new_young_mso_list;
            ctx->heap.old_mso_list = new_old_mso_list;
        }

        ctx->heap.old_heap_start = saved_old_heap_start;
        ctx->heap.old_heap_ptr = old_heap_ptr;
        ctx->heap.old_heap_end = saved_old_heap_end;
        ctx->heap.high_water_mark = ctx->heap.heap_ptr;
        ctx->gc_count++;
        ctx->heap_slack_limit = HEAP_SLACK_LIMIT_UNCHECKED;

        memory_destroy_heap_fragment(old_root_fragment);

        return MEMORY_GC_OK;
    }

fallback_full_gc:
    // Restore old heap pointers
    ctx->heap.old_heap_start = saved_old_heap_start;
    ctx->heap.old_heap_ptr = saved_old_heap_ptr;
    ctx->heap.old_heap_end = saved_old_heap_end;
    ctx->heap.old_mso_list = saved_old_mso_list;
    {
        enum MemoryGCResult result = memory_full_gc(ctx, new_size, num_roots, roots);
        if (result == MEMORY_GC_OK) {
            ctx->heap.high_water_mark = ctx->heap.heap_ptr;
            ctx->gc_count = 0;
        }
        return result;
    }
}

void memory_heap_append_fragment(Heap *heap, HeapFragment *fragment, term mso_list)
{
    // The fragment we are appending may have next fragments
    // So we take our current next and we add it to the tail of the passed list
    if (heap->root->next) {
        HeapFragment *tail = fragment;
        while (tail->next != NULL) {
            tail = tail->next;
        }
        tail->next = heap->root->next;
    }
    // The passed fragment is set as next, heap's root fragment is unmodified
    // as root fragment is different, holding the mso list
    heap->root->next = fragment;
    if (!term_is_nil(mso_list)) {
        // Suppose fragment mso_list is smaller and append heap mso at the end
        term old_mso = heap->root->mso_list;
        heap->root->mso_list = mso_list;
        do {
            term *list_ptr = term_get_list_ptr(mso_list);
            if (term_is_nonempty_list(*list_ptr)) {
                mso_list = *list_ptr;
            } else {
                *list_ptr = old_mso;
                break;
            }
        } while (true);
    }
}

void memory_sweep_mso_list(term mso_list, GlobalContext *global, bool from_task)
{
#ifndef AVM_TASK_DRIVER_ENABLED
    UNUSED(from_task)
#endif
    term l = mso_list;
    while (l != term_nil()) {
        term h = term_get_list_head(l);
        // the mso list only contains boxed values; each refc is unique
        TERM_DEBUG_ASSERT(term_is_boxed(h));
        term *boxed_value = term_to_term_ptr(h);
        if (memory_is_moved_marker(boxed_value)) {
            h = memory_dereference_moved_marker(boxed_value);
        }
        if (term_is_refc_binary(h) && !term_refc_binary_is_const(h)) {
            // unreferenced binary; decrement reference count
#ifdef AVM_TASK_DRIVER_ENABLED
            if (from_task) {
                globalcontext_refc_decrement_refcount_from_task(global, term_refc_binary_ptr(h));
            } else {
#endif
                refc_binary_decrement_refcount(term_refc_binary_ptr(h), global);
#ifdef AVM_TASK_DRIVER_ENABLED
            }
#endif
        }
        if (term_is_resource_reference(h)) {
            // unreferenced binary; decrement reference count
#ifdef AVM_TASK_DRIVER_ENABLED
            if (from_task) {
                globalcontext_refc_decrement_refcount_from_task(global, term_resource_refc_binary_ptr(h));
            } else {
#endif
                refc_binary_decrement_refcount(term_resource_refc_binary_ptr(h), global);
#ifdef AVM_TASK_DRIVER_ENABLED
            }
#endif
        }
        l = term_get_list_tail(l);
    }
}
