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

#ifndef _MEMORY_H_
#define _MEMORY_H_

// #define DEBUG_HEAP_ALLOC

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#ifdef DEBUG_HEAP_ALLOC
#include <stdio.h>
#endif

#include "erl_nif.h"
#include "term_typedef.h"
#include "utils.h"

#ifdef __cplusplus
extern "C" {
#endif

#define HEAP_NEED_GC_SHRINK_THRESHOLD_COEFF 64
#define MIN_FREE_SPACE_SIZE 16

// Words of fragments a process keeps before a receive, or running out of
// reductions, merges them into the heap, about the size of the heap of a small
// process with BEAM (233).
#define FRAGMENTS_MERGE_THRESHOLD 256

#ifndef TYPEDEF_CONTEXT
#define TYPEDEF_CONTEXT
typedef struct Context Context;
#endif

#ifndef TYPEDEF_GLOBALCONTEXT
#define TYPEDEF_GLOBALCONTEXT
typedef struct GlobalContext GlobalContext;
#endif

enum MemoryGCResult
{
    MEMORY_GC_OK = 0,
    MEMORY_GC_ERROR_FAILED_ALLOCATION = 1,
    MEMORY_GC_DENIED_ALLOCATION = 2
};

enum MemoryAllocMode
{
    MEMORY_NO_SHRINK = 0,
    MEMORY_CAN_SHRINK = 1,
    MEMORY_FORCE_SHRINK = 2,
    MEMORY_NO_GC = 3
};

struct HeapFragment;
typedef struct HeapFragment HeapFragment;

struct HeapFragment
{
    HeapFragment *next;
    union
    {
        term mso_list; // root fragment holds mso_list, with heap_end being in Heap
        term *heap_end; // other fragments hold their own heap_end
    };
    term storage[];
};

struct Heap
{
    HeapFragment *root;
    term *heap_start;
    term *heap_ptr;
    term *heap_end;
    term *high_water_mark;
    term *old_heap_start;
    term *old_heap_ptr;
    term *old_heap_end;
    term old_mso_list;
};

#ifndef TYPEDEF_HEAP
#define TYPEDEF_HEAP
typedef struct Heap Heap;
#endif

// Stack heap macros can be used from driver tasks.

#define BEGIN_WITH_STACK_HEAP(size, name) \
    struct                                \
    {                                     \
        HeapFragment *next;               \
        union                             \
        {                                 \
            term mso_list;                \
            term *heap_end;               \
        };                                \
        term storage[size];               \
    } name##__root__;                     \
    Heap name;                            \
    memory_init_heap_root_fragment(&name, (HeapFragment *) &(name##__root__), size);

#define END_WITH_STACK_HEAP(name, global)                     \
    memory_sweep_mso_list(name.root->mso_list, global, true); \
    if (name.root->next) {                                    \
        memory_destroy_heap_fragment(name.root->next);        \
    }

// mso_list is the first term for message storage
#define STORAGE_MSO_LIST_INDEX 0
#define STORAGE_HEAP_START_INDEX 1

/**
 * @brief Setup heap from its root.
 * Set the `mso_list` to NIL and initialize `heap_ptr`.
 *
 * @param heap heap to initialize.
 * @param root fragment root.
 * @param size capacity of the heap to create, not including the mso_list.
 */
void memory_init_heap_root_fragment(Heap *heap, HeapFragment *root, size_t size);

/**
 * @brief Largest heap capacity, in terms, that can be allocated.
 *
 * @details Allocating a heap multiplies the capacity by `sizeof(term)` and adds
 * the fragment header, so a capacity computed from a size that callers can
 * influence must be kept within this bound.
 */
#define MEMORY_HEAP_MAX_TERMS ((SIZE_MAX - sizeof(HeapFragment)) / sizeof(term))

/**
 * @brief Initialize a root heap.
 *
 * @details This function should be balanced with `memory_destroy_heap` or
 * `memory_destroy_heap_from_task` if the heap is created by a driver task.
 *
 * @param heap heap to initialize.
 * @param size capacity of the heap to create, not including the mso_list.
 * @returns MEMORY_GC_OK or MEMORY_GC_ERROR_FAILED_ALLOCATION depending on the outcome.
 */
enum MemoryGCResult memory_init_heap(Heap *heap, size_t size) MUST_CHECK;

/**
 * @brief return the total memory size of a heap fragment and its children.
 *
 * @param fragment the root fragment to get the size of
 * @returns the size in terms
 */
static inline size_t memory_heap_fragment_memory_size(const HeapFragment *fragment)
{
    size_t result = 0;
    do {
        result += fragment->heap_end - fragment->storage;
        fragment = fragment->next;
    } while (fragment);
    return result;
}

/**
 * @brief return the size of the youngest generation of the heap.
 * @details in some condition, this function returns the size of a fragment
 * where the stack is not.
 * @param heap the heap to get the youngest size of
 * @returns the size in terms
 */
static inline size_t memory_heap_youngest_size(const Heap *heap)
{
    return heap->heap_end - heap->heap_start;
}

/**
 * @brief return the total memory size of a heap, including fragments.
 *
 * @param heap the heap to get the size of
 * @returns the size in terms
 */
static inline size_t memory_heap_memory_size(const Heap *heap)
{
    size_t result = memory_heap_youngest_size(heap);
    if (heap->root->next) {
        result += memory_heap_fragment_memory_size(heap->root->next);
    }
    if (heap->old_heap_start) {
        result += heap->old_heap_end - heap->old_heap_start;
    }
    return result;
}

/**
 * @brief return the capacity of the old generation, in terms.
 *
 * @param heap the heap to get the old generation capacity of
 * @returns the size in terms (0 if there is no old generation)
 */
static inline size_t memory_heap_old_size(const Heap *heap)
{
    if (heap->old_heap_start) {
        return heap->old_heap_end - heap->old_heap_start;
    }
    return 0;
}

/**
 * @brief allocates space for a certain amount of terms on the heap
 *
 * @details allocates space for a certain amount of terms on the heap, GC will be performed when needed, any existing term might be invalid after this call.
 * @param heap heap to initialize.
 * @param size the amount of terms that will be allocated.
 * @returns a pointer to the newly allocated memory block.
 */
static inline MALLOC_LIKE term *memory_heap_alloc(Heap *heap, size_t size)
{
    term *allocated = heap->heap_ptr;
    heap->heap_ptr += size;
#ifdef DEBUG_HEAP_ALLOC
    if (UNLIKELY(heap->heap_ptr > heap->heap_end)) {
        fprintf(stderr, "Tried to allocate heap terms beyond end of heap, size=%u, overflow=%u, heap_size=%u\n", (unsigned) size, (unsigned) (heap->heap_ptr - heap->heap_end), (unsigned) (heap->heap_end - heap->heap_start));
        AVM_ABORT();
    }
#endif

    return allocated;
}

/**
 * @brief shrinks the heap by size units
 *
 * @details this function is used when resizing the last item allocated on the heap.
 * @param heap the heap that will be shrinked
 * @param size the number of terms that will be removed
 */
static inline void memory_heap_trim(Heap *heap, size_t size)
{
    heap->heap_ptr -= size;
}

// For the few functions that are worth a copy in each place that calls them,
// unless size matters more than speed.
#ifdef __OPTIMIZE_SIZE__
#define MEMORY_ALWAYS_INLINE inline
#else
#define MEMORY_ALWAYS_INLINE inline __attribute__((always_inline))
#endif

/**
 * @brief copies words from a term to another one
 *
 * @details same as \c memcpy, without a call for up to 8 words, which is what almost all terms have.
 * @param dest where words are copied, that must not overlap \c src
 * @param src the words to copy
 * @param count number of words, that can be 0
 */
static MEMORY_ALWAYS_INLINE void memory_copy_words(term *dest, const term *src, size_t count)
{
#ifndef __OPTIMIZE_SIZE__
    if (LIKELY(count <= 8)) {
        // A memcpy of a constant size is not a call. Copy two words from each
        // end, then the next two: they overlap if there are less than 4, or 8.
        if (count >= 2) {
            memcpy(dest, src, 2 * sizeof(term));
            memcpy(dest + count - 2, src + count - 2, 2 * sizeof(term));
            if (count > 4) {
                memcpy(dest + 2, src + 2, 2 * sizeof(term));
                memcpy(dest + count - 4, src + count - 4, 2 * sizeof(term));
            }
        } else if (count == 1) {
            dest[0] = src[0];
        }
        return;
    }
#endif
    memcpy(dest, src, count * sizeof(term));
}

/**
 * @brief copies a term to a destination heap
 *
 * @details deep copies a term to a destination heap, once finished old memory can be freed.
 * @param new_heap the destination heap where terms will be copied.
 * @param t term to copy
 * @returns a new term that is stored on the new heap.
 */
term memory_copy_term_tree(Heap *new_heap, term t);

/**
 * @brief makes sure that the given context has given free memory.
 *
 * @details this function makes sure at least size terms are available. Optionally,
 * it can allocate a fragment or shrink the heap to the specified size, depending
 * on allocation strategy.
 * The function can also be passed roots to update during any garbage collection.
 * @param ctx the target context.
 * @param size needed available memory.
 * @param num_roots number of roots
 * @param roots roots to preserve
 * @param alloc_mode constraint on allocation of additional memory
 */
enum MemoryGCResult memory_ensure_free_with_roots(Context *ctx, size_t size, size_t num_roots, term *roots, enum MemoryAllocMode alloc_mode) MUST_CHECK;

/**
 * @brief Merge the fragments of the heap of a process, if they are large enough
 *
 * @details To be called where a process runs out of reductions, in emulated and
 * in native code, and where native code starts a receive. The collection leaves
 * \c MIN_FREE_SPACE_SIZE words free: the process must not count on memory that it
 * ensured before.
 *
 * Fragments are merged when they have more than \c FRAGMENTS_MERGE_THRESHOLD
 * words, that \c context_fragment_attached counts, and more than the rest of the
 * heap: at worst they double the memory of the process, and as many words were
 * attached as the collection can copy. This is a full sweep that shrinks the
 * heap, as most fragments are garbage by then: with other collections, both
 * generations are sized for all of them to survive, whatever the growth strategy.
 * They are merged earlier in a process that has a maximum heap size and gets near
 * to it.
 *
 * Do not use it where functions return: they can return with fragments much more
 * often than once in a time slice, and a full sweep each time would always
 * collapse the old generation. \c MEMORY_CAN_SHRINK is right there.
 * @param ctx the target context.
 * @param live number of x registers that are roots, the other ones are not live
 * @returns \c MEMORY_GC_OK if fragments were merged or did not need to be
 */
enum MemoryGCResult memory_merge_fragments(Context *ctx, size_t live) MUST_CHECK;

/**
 * @brief Generational GC write barrier for destructive updates.
 *
 * @details An in-place update may store a young-generation pointer into a
 * tuple that has been promoted to the old generation, which is never
 * rescanned by minor collections. Record the mutated cell in the remembered
 * set in that case.
 */
void memory_record_old_cell_write(Context *ctx, term *cell);

/**
 * @brief makes sure that the given context has given free memory.
 *
 * @details this function makes sure at least size terms are available. Optionally,
 * it can shrink the heap to the specified size, depending on allocation strategy.
 * @param ctx the target context.
 * @param size needed available memory.
 * @param alloc_mode constraint on allocation of additional memory
 */
MUST_CHECK static inline enum MemoryGCResult memory_ensure_free_opt(Context *ctx, size_t size, enum MemoryAllocMode alloc_mode)
{
    return memory_ensure_free_with_roots(ctx, size, 0, NULL, alloc_mode);
}

/**
 * @brief makes sure that the given context has given free memory
 *
 * @details this function makes sure that at least size terms are available, when not available gc will be performed, any existing term might be invalid after this call.
 * It does not shrink the heap, so if this function is called with a given value N and it is later called with a smaller value n, the actual amount of available free
 * memory is N.
 * @param ctx the target context.
 * @param size needed available memory.
 */
MUST_CHECK static inline enum MemoryGCResult memory_ensure_free(Context *ctx, size_t size)
{
    return memory_ensure_free_opt(ctx, size, MEMORY_NO_SHRINK);
}

/**
 * @brief makes sure that the given nif environment has given free memory
 *
 * @details this function makes sure that at least size terms are available. When not available, a new fragment will be allocated.
 * @param env the target environment.
 * @param size needed available memory.
 */
MUST_CHECK enum MemoryGCResult memory_erl_nif_env_ensure_free(ErlNifEnv *env, size_t size);

/**
 * @brief copies a term to a storage, typically for mailbox messages
 *
 * @details deep copies a term to a destination heap, once finished old memory can be freed.
 * @param storage storage for the copied data, should be large enough
 * @param heap_end on output, pointer to the end of the term.
 * @param t term to copy
 * @returns a boxed term pointer to the new term content that is stored in the storage.
 */
term memory_copy_term_tree_to_storage(term *storage, term **heap_end, term t);

/**
 * @brief calculates term memory usage
 *
 * @details perform an used memory calculation using given term as root, shared memory (that is not part of the memory block) is not accounted.
 * @param t root term on which used memory calculation will be performed.
 * @returns used memory terms count in term units output parameter.
 */
unsigned long memory_estimate_usage(term t);

/**
 * @brief calculates the storage size of a shallow term
 *
 * @details a shallow term is built out of immediates, lists and tuples only,
 * nested no deeper than an internal limit. Such a term owns no boxed leaf,
 * hence no off-heap binary, and it can be copied in a single recursive pass
 * without a traversal stack and without building an mso list. This is the
 * shape of the vast majority of messages, `{From, {call, Args}}` included.
 * @param t root term to measure.
 * @param size on output and on success, the storage size in term units, not
 * counting the mso list slot.
 * @returns \c true when \c t is shallow, \c false when it must be copied with
 * memory_copy_term_tree_to_storage.
 */
bool memory_estimate_shallow_usage(term t, unsigned long *size);

/**
 * @brief copies a shallow term to a storage, typically for mailbox messages
 *
 * @details this is the single-pass counterpart of
 * memory_copy_term_tree_to_storage. It must only be called for a term that
 * memory_estimate_shallow_usage accepted, with a storage of the size it
 * returned plus the mso list slot.
 * @param storage storage for the copied data, should be large enough
 * @param heap_end on output, pointer to the end of the term.
 * @param t term to copy
 * @returns the new term, that is stored in the storage.
 */
term memory_copy_shallow_term_to_storage(term *storage, term **heap_end, term t);

/**
 * @brief append a fragment to a heap. The MSO list is merged. The fragment will then be owned by the heap.
 *
 * @param heap the heap to append the fragment to
 * @param fragment the fragment to add
 * @param mso_list associated mso list or nil
 */
void memory_heap_append_fragment(Heap *heap, HeapFragment *fragment, term mso_list);

/**
 * @brief append a heap to another heap. The MSO list is merged. The fragments
 * of the source heap will be owned by the target heap.
 *
 * @param target the heap to append the heap's fragments to
 * @param source the heap to add
 */
static inline void memory_heap_append_heap(Heap *target, Heap *source)
{
    // Convert root fragment to non-root
    HeapFragment *root = source->root;
    term mso_list = root->mso_list;
    root->heap_end = source->heap_end;
    memory_heap_append_fragment(target, root, mso_list);
}

/**
 * @brief Sweep any unreferenced binaries in the "Mark Sweep Object" (MSO) list
 *
 * @details The MSO list is a list of term (references) in a heap.  Currently,
 * the elements of this list are referenced to reference-counted binaries or
 * match binaries that themselves reference reference counted binaries.
 * This function will iterate over the binaries in this list, and decrement
 * the reference count of any elements that have not been marked for move
 * (e.g., into a new heap).  If the reference count reaches 0, then memory associated
 * with the referenced binary will be freed.In a typical GC event, the terms in this list are
 * within in the old heap or potentially in a heap fragment.  However, this
 * function may be called in a copy even, such as in a process spawn, or in
 * the copy of a term to or from a process mailbox.
 * @param mso_list the list of mark-sweep object in a heap "space"
 * @param global the global context
 * @param from_task boolean, true if called from a task, false otherwise
 */
void memory_sweep_mso_list(term mso_list, GlobalContext *global, bool from_task);

/**
 * @brief Allocate / release a heap block through the per-thread block cache.
 *
 * @details Heap blocks are allocated and released on every collection;
 * routing them through a small per-scheduler-thread cache avoids the global
 * allocator (and its locking) on the hot path. On platforms without the
 * cache these are plain malloc/free.
 */
void *memory_heap_block_alloc(size_t size_bytes);
void memory_heap_block_free(void *ptr);

/**
 * @brief Free the blocks kept in the block cache of the calling thread.
 *
 * @details This function has to be called before a scheduler thread exits, as
 * the blocks of its cache would be leaked otherwise.
 */
void memory_heap_block_cache_clear(void);

/**
 * @brief Destroy a chain of heap fragments.
 *
 * @param fragment fragment to destroy.
 */
static inline void memory_destroy_heap_fragment(HeapFragment *fragment)
{
    while (fragment->next) {
        HeapFragment *next = fragment->next;
        memory_heap_block_free((void *) fragment);
        fragment = next;
    }
    memory_heap_block_free((void *) fragment);
}

/**
 * @brief Recover the HeapFragment pointer from an old_heap_start pointer.
 */
#define OLD_HEAP_TO_FRAGMENT(ptr) \
    ((HeapFragment *) ((char *) (ptr) -offsetof(HeapFragment, storage)))

/**
 * @brief Destroy a root heap. First sweep its mso list.
 *
 * @details This function shall only be called from a scheduler thread
 * (native handler or listener) because it decrements the reference count of
 * refc binaries and may call resource destructors.
 *
 * @param heap the heap to destroy
 * @param global the global context
 */
static inline void memory_destroy_heap(Heap *heap, GlobalContext *global)
{
    memory_sweep_mso_list(heap->root->mso_list, global, false);
    if (heap->old_heap_start) {
        memory_sweep_mso_list(heap->old_mso_list, global, false);
        memory_heap_block_free(OLD_HEAP_TO_FRAGMENT(heap->old_heap_start));
    }
    memory_destroy_heap_fragment(heap->root);
}

#ifdef AVM_TASK_DRIVER_ENABLED
/**
 * @brief Destroy a root heap. First sweep its mso list.
 *
 * @details This variant is safer and is meant for driver tasks.
 *
 * @param heap the heap to destroy
 * @param global the global context
 */
static inline void memory_destroy_heap_from_task(Heap *heap, GlobalContext *global)
{
    memory_sweep_mso_list(heap->root->mso_list, global, true);
    if (heap->old_heap_start) {
        memory_sweep_mso_list(heap->old_mso_list, global, true);
        memory_heap_block_free(OLD_HEAP_TO_FRAGMENT(heap->old_heap_start));
    }
    memory_destroy_heap_fragment(heap->root);
}
#endif

#ifdef __cplusplus
}
#endif

#endif
