/*
 * This file is part of AtomVM.
 *
 * Copyright 2023 Davide Bettio <davide@uninstall.it>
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

#include "atom_table.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "atom.h"
#include "smp.h"
#include "unicode.h"
#include "utils.h"

#ifndef AVM_NO_SMP
#define SMP_RDLOCK(htable) smp_rwlock_rdlock(htable->lock)
#define SMP_WRLOCK(htable) smp_rwlock_wrlock(htable->lock)
#define SMP_UNLOCK(htable) smp_rwlock_unlock(htable->lock)
#else
#define SMP_RDLOCK(htable) UNUSED(htable)
#define SMP_WRLOCK(htable) UNUSED(htable)
#define SMP_UNLOCK(htable) UNUSED(htable)
#endif

// Lock-free by-index reads: the index array is only replaced (never freed
// before table destruction) and entries/count are published with release
// stores, so hot readers (atom compare and name lookup, dominant in sorted-map
// workloads) need no rwlock round-trip. Writers stay serialized by the rwlock.
// Desktop-class 64-bit targets only: index-array growth retires the old
// array instead of freeing it (concurrent readers may still hold it), and
// that retention is measurable RAM on MCUs, where the rwlock round-trip is
// not a bottleneck anyway.
#if defined(HAVE_ATOMIC) && !defined(__cplusplus) && !defined(AVM_NO_SMP) \
    && (defined(__x86_64__) || defined(__aarch64__))
#include <stdatomic.h>
#define ATOM_TABLE_LOCKFREE_READS 1
#endif

#define DEFAULT_SIZE 8
#define CAPACITY_INCREASE 8
#define MAX_ATOM_LEN ((1 << 12) - 1)

#define ATOM_TABLE_THRESHOLD(capacity) (capacity + (capacity >> 2))
#define ATOM_TABLE_NEW_CAPACITY(new_count) (new_count + CAPACITY_INCREASE)

// Cache an 8-byte sort key per atom only where the footprint is cheap: the
// uint64_t's alignment doubles sizeof(struct HNode) on 32-bit targets (12 ->
// 24 bytes), which for thousands of atoms is tens of KB — enough to push
// small MCUs (esp32c3: TLS handshakes started failing on allocation) out of
// memory. The sorted-map workloads it speeds up are desktop-class anyway.
#if UINTPTR_MAX > UINT32_MAX
#define ATOM_TABLE_SORT_KEY_CACHE 1
#else
#define ATOM_TABLE_SORT_KEY_CACHE 0
#endif

// Cache each atom's term_hash contribution for the same reason, and under the
// same condition: on 64-bit the uint32_t lands in the padding the bitfields
// already leave, so struct HNode does not grow at all (the assertion below
// holds it to that), while on 32-bit it would take the node from 12 to 16
// bytes -- the growth the sort key is compiled out to avoid. Hashing an index
// is only a handful of arithmetic operations, but they form a dependent chain
// of multiplies, and reading the answer instead measured faster on every
// application of the erlc corpus.
// As it is only computed once, what is cached is a hash of the text: the order
// of the entries of large maps does not depend on the number of atoms that
// were interned before. The Erlang compiler, for example, does more or less
// work depending on that order.
#if UINTPTR_MAX > UINT32_MAX
#define ATOM_TABLE_HASH_CACHE 1
#else
#define ATOM_TABLE_HASH_CACHE 0
#endif

struct HNode
{
    struct HNode *next;
    const uint8_t *key;
#if ATOM_TABLE_SORT_KEY_CACHE
    // First 8 bytes of the atom name, big-endian and zero-padded, so that
    // comparing two sort_keys as unsigned integers matches memcmp of the
    // names' first 8 bytes. Lets atom ordering (hot in sorted-map operations)
    // be a single integer compare, falling back to the full name comparison
    // only when the first 8 bytes tie.
    uint64_t sort_key;
#endif
    uint32_t index : 20;
    uint32_t bytes_len : 10;
#if ATOM_TABLE_HASH_CACHE
    // atom_table_mix_hash(sdbm_hash(text)), stored when the atom is interned.
    uint32_t hash;
#endif
};

#if ATOM_TABLE_HASH_CACHE
_Static_assert(sizeof(struct HNode) == 32,
    "the atom hash cache must fit the padding struct HNode already had");
#endif

#if ATOM_TABLE_SORT_KEY_CACHE
// The JIT aarch64 compare stub resolves atom-vs-atom ordering in generated
// code by reading this field directly (see jit_aarch64.erl,
// emit_compare_stub_body); keep in sync with ?HNODE_SORT_KEY there.
_Static_assert(offsetof(struct HNode, sort_key) == 0x10,
    "HNode->sort_key is 0x10 in jit/src/jit_aarch64.erl (compare stub)");
#endif

#if ATOM_TABLE_SORT_KEY_CACHE
static inline uint64_t atom_sort_key(const uint8_t *atom_data, size_t atom_len)
{
    uint64_t key = 0;
    size_t n = atom_len < 8 ? atom_len : 8;
    for (size_t i = 0; i < n; i++) {
        key |= ((uint64_t) atom_data[i]) << (56 - 8 * i);
    }
    return key;
}
#endif

struct HNodeGroup
{
    struct HNodeGroup *next;
    atom_index_t first_index;
    uint16_t len;

    struct HNode nodes[];
};

// Superseded index arrays, kept alive until table destruction so lock-free
// readers holding an old pointer never dereference freed memory. Total waste
// is bounded by the geometric growth (< one current-array size).
struct RetiredIndexArray
{
    struct RetiredIndexArray *next;
    struct HNode **array;
};

struct AtomTable
{
    size_t capacity;
    size_t count;
    int last_node_group_avail;
    struct HNode **buckets;

    // O(1) atom index -> node mapping, grown under the write lock and
    // published with a release store for lock-free readers. The JIT
    // aarch64 compare stub reads this field directly (see jit_aarch64.erl,
    // emit_compare_stub_body); keep in sync with ?ATOM_TABLE_INDEX_TO_NODE
    // there -- see the _Static_assert right after this struct.
    struct HNode **index_to_node;
    size_t index_capacity;
#ifdef ATOM_TABLE_LOCKFREE_READS
    struct RetiredIndexArray *retired_index_arrays;
#endif
#ifndef AVM_NO_SMP
    RWLock *lock;
#endif

    struct HNodeGroup *first_node_group;
    struct HNodeGroup *last_node_group;
};

#if UINTPTR_MAX > UINT32_MAX
_Static_assert(offsetof(struct AtomTable, index_to_node) == 0x20,
    "AtomTable->index_to_node is 0x20 in jit/src/jit_aarch64.erl (compare stub)");
#endif

// Publication protocol: init_node() fills the node, the index slot is
// written, then count is release-stored. A reader that acquire-loads count
// and sees index < count is therefore guaranteed to see the node pointer in
// whichever array it subsequently loads (a superseded array still holds all
// entries below its snapshot count; superseded arrays are never freed until
// destruction).
#ifdef ATOM_TABLE_LOCKFREE_READS
static inline struct HNode *get_published_node(struct AtomTable *table, atom_index_t index)
{
    size_t count = atomic_load_explicit((_Atomic size_t *) &table->count, memory_order_acquire);
    if (UNLIKELY(((size_t) index) >= count)) {
        return NULL;
    }
    struct HNode **array = atomic_load_explicit(
        (struct HNode * *_Atomic *) &table->index_to_node, memory_order_acquire);
    return array[index];
}
#endif

// Defined below, next to the rwlock-guarded lookups it belongs with; the
// hash getter above it is the one caller that needs it declared early.
#ifndef ATOM_TABLE_LOCKFREE_READS
static struct HNode *get_node_using_index(struct AtomTable *table, atom_index_t index);
#endif

uint32_t atom_table_get_atom_hash(struct AtomTable *table, atom_index_t index)
{
#if ATOM_TABLE_HASH_CACHE
#ifdef ATOM_TABLE_LOCKFREE_READS
    return get_published_node(table, index)->hash;
#else
    return get_node_using_index(table, index)->hash;
#endif
#else
    UNUSED(table);
    return atom_table_mix_hash((uint32_t) index);
#endif
}

static struct HNodeGroup *new_node_group(struct AtomTable *table, int len);

struct AtomTable *atom_table_new(void)
{
    struct AtomTable *htable = malloc(sizeof(struct AtomTable));
    if (IS_NULL_PTR(htable)) {
        return NULL;
    }
    htable->buckets = calloc(DEFAULT_SIZE, sizeof(struct HNode *));
    if (IS_NULL_PTR(htable->buckets)) {
        free(htable);
        return NULL;
    }

    htable->count = 0;
    htable->capacity = DEFAULT_SIZE;

    htable->index_to_node = malloc(DEFAULT_SIZE * sizeof(struct HNode *));
    if (IS_NULL_PTR(htable->index_to_node)) {
        free(htable->buckets);
        free(htable);
        return NULL;
    }
    htable->index_capacity = DEFAULT_SIZE;
#ifdef ATOM_TABLE_LOCKFREE_READS
    htable->retired_index_arrays = NULL;
#endif

    htable->last_node_group = NULL;
    htable->first_node_group = new_node_group(htable, DEFAULT_SIZE);

#ifndef AVM_NO_SMP
    htable->lock = smp_rwlock_create();
#endif

    return htable;
}

void atom_table_destroy(struct AtomTable *table)
{
    struct HNodeGroup *node_group = table->first_node_group;
    while (node_group) {
        struct HNodeGroup *next_group = node_group->next;
        free(node_group);
        node_group = next_group;
    }
#ifndef AVM_NO_SMP
    smp_rwlock_destroy(table->lock);
#endif
#ifdef ATOM_TABLE_LOCKFREE_READS
    struct RetiredIndexArray *retired = table->retired_index_arrays;
    while (retired) {
        struct RetiredIndexArray *next = retired->next;
        free(retired->array);
        free(retired);
        retired = next;
    }
#endif
    free(table->buckets);
    free(table->index_to_node);
    free(table);
}

size_t atom_table_count(struct AtomTable *table)
{
#ifdef ATOM_TABLE_LOCKFREE_READS
    return atomic_load_explicit((_Atomic size_t *) &table->count, memory_order_acquire);
#else
    SMP_RDLOCK(table);
    size_t count = table->count;
    SMP_UNLOCK(table);

    return count;
#endif
}

static struct HNodeGroup *new_node_group(struct AtomTable *table, int len)
{
    struct HNodeGroup *new_group = malloc(sizeof(struct HNodeGroup) + sizeof(struct HNode) * len);
    if (IS_NULL_PTR(new_group)) {
        return NULL;
    }
    new_group->next = NULL;
    new_group->first_index = table->count;
    new_group->len = len;

    size_t needed = (size_t) table->count + len;
    if (needed > table->index_capacity) {
        size_t new_capacity = table->index_capacity;
        while (new_capacity < needed) {
            new_capacity *= 2;
        }
#ifdef ATOM_TABLE_LOCKFREE_READS
        // Copy-and-publish instead of realloc: concurrent readers may still
        // hold the old array, so it is retired, not freed.
        struct RetiredIndexArray *retired = malloc(sizeof(struct RetiredIndexArray));
        if (IS_NULL_PTR(retired)) {
            free(new_group);
            return NULL;
        }
        struct HNode **new_array = malloc(new_capacity * sizeof(struct HNode *));
        if (IS_NULL_PTR(new_array)) {
            free(retired);
            free(new_group);
            return NULL;
        }
        memcpy(new_array, table->index_to_node, table->count * sizeof(struct HNode *));
        retired->array = table->index_to_node;
        retired->next = table->retired_index_arrays;
        table->retired_index_arrays = retired;
        atomic_store_explicit(
            (struct HNode * *_Atomic *) &table->index_to_node, new_array, memory_order_release);
#else
        struct HNode **new_array = realloc(table->index_to_node, new_capacity * sizeof(struct HNode *));
        if (IS_NULL_PTR(new_array)) {
            free(new_group);
            return NULL;
        }
        table->index_to_node = new_array;
#endif
        table->index_capacity = new_capacity;
    }

    if (LIKELY(table->last_node_group != NULL)) {
        table->last_node_group->next = new_group;
    }
    table->last_node_group = new_group;
    table->last_node_group_avail = len;

    return new_group;
}

static unsigned long sdbm_hash(const unsigned char *str, int len)
{
    unsigned long hash = len;
    int c;

    for (int i = 0; i < len; i++) {
        c = *str++;
        hash = c + (hash << 6) + (hash << 16) - hash;
    }

    return hash;
}

static inline struct HNode *get_node_from_bucket(
    const struct AtomTable *hash_table, unsigned long bucket_index, const uint8_t *string, size_t string_len)
{
    struct HNode *node = hash_table->buckets[bucket_index];
    while (node) {
        if (node->bytes_len == string_len && memcmp(node->key, string, string_len) == 0) {
            return node;
        }

        node = node->next;
    }

    return NULL;
}

static inline struct HNode *get_node_with_hash(
    const struct AtomTable *hash_table, const uint8_t *string, size_t string_len, unsigned long hash)
{
    unsigned long bucket_index = hash % hash_table->capacity;
    return get_node_from_bucket(hash_table, bucket_index, string, string_len);
}

static inline struct HNode *get_node(const struct AtomTable *hash_table, const uint8_t *string, size_t string_len)
{
    unsigned long hash = sdbm_hash(string, string_len);

    return get_node_with_hash(hash_table, string, string_len, hash);
}

#ifndef ATOM_TABLE_LOCKFREE_READS
static struct HNode *get_node_using_index(struct AtomTable *table, atom_index_t index)
{
    if (UNLIKELY(((size_t) index) >= table->count)) {
        return NULL;
    }

    return table->index_to_node[index];
}
#endif

const uint8_t *atom_table_get_atom_string(struct AtomTable *table, atom_index_t index, size_t *out_size)
{
#ifdef ATOM_TABLE_LOCKFREE_READS
    struct HNode *node = get_published_node(table, index);
    if (IS_NULL_PTR(node)) {
        return NULL;
    }
    *out_size = node->bytes_len;
    return node->key;
#else
    const uint8_t *result;
    SMP_RDLOCK(table);

    struct HNode *node = get_node_using_index(table, index);
    if (IS_NULL_PTR(node)) {
        SMP_UNLOCK(table);
        return NULL;
    }
    result = node->key;
    *out_size = node->bytes_len;

    SMP_UNLOCK(table);
    return result;
#endif
}

bool atom_table_is_equal_to_atom_string(struct AtomTable *table, atom_index_t t_atom_index, AtomString string)
{
    size_t t_atom_len;
    const uint8_t *t_atom_data = atom_table_get_atom_string(table, t_atom_index, &t_atom_len);
    if (IS_NULL_PTR(t_atom_data)) {
        return false;
    }

    return (t_atom_len == atom_string_len(string)) && (memcmp(t_atom_data, atom_string_data(string), t_atom_len) == 0);
}

int atom_table_cmp_using_atom_index(struct AtomTable *table, atom_index_t t_atom_index, atom_index_t other_atom_index)
{
#ifdef ATOM_TABLE_LOCKFREE_READS
    struct HNode *t_node = get_published_node(table, t_atom_index);
    struct HNode *other_node = get_published_node(table, other_atom_index);
#else
    SMP_RDLOCK(table);
    struct HNode *t_node = get_node_using_index(table, t_atom_index);
    struct HNode *other_node = get_node_using_index(table, other_atom_index);
    SMP_UNLOCK(table);
#endif
    if (IS_NULL_PTR(t_node)) {
        return -1;
    }
    if (IS_NULL_PTR(other_node)) {
        return 1;
    }
#if ATOM_TABLE_SORT_KEY_CACHE
    // Fast path: the first 8 bytes (as a big-endian integer) order most atom
    // pairs without touching the names. Only a tie needs the full comparison.
    uint64_t t_sort_key = t_node->sort_key;
    uint64_t other_sort_key = other_node->sort_key;
    if (t_sort_key != other_sort_key) {
        return (t_sort_key > other_sort_key) ? 1 : -1;
    }
#endif

    const uint8_t *t_atom_data = t_node->key;
    size_t t_atom_len = t_node->bytes_len;
    const uint8_t *other_atom_data = other_node->key;
    size_t other_atom_len = other_node->bytes_len;

    int cmp_size = (t_atom_len > other_atom_len) ? other_atom_len : t_atom_len;

    int memcmp_result = memcmp(t_atom_data, other_atom_data, cmp_size);

    if (memcmp_result == 0) {
        if (t_atom_len == other_atom_len) {
            return 0;
        } else {
            return (t_atom_len > other_atom_len) ? 1 : -1;
        }
    }

    return memcmp_result;
}

atom_ref_t atom_table_get_atom_ptr_and_len(struct AtomTable *table, atom_index_t index, size_t *out_len)
{
#ifdef ATOM_TABLE_LOCKFREE_READS
    struct HNode *node = get_published_node(table, index);
    if (IS_NULL_PTR(node)) {
        return NULL;
    }
    *out_len = node->bytes_len;
    return node;
#else
    SMP_RDLOCK(table);

    struct HNode *node = get_node_using_index(table, index);
    if (IS_NULL_PTR(node)) {
        SMP_UNLOCK(table);
        return NULL;
    }

    *out_len = node->bytes_len;

    SMP_UNLOCK(table);
    return node;
#endif
}

static inline void init_node(struct HNode *node, const uint8_t *atom_data, size_t atom_len, unsigned long hash, long index)
{
    node->key = atom_data;
    node->bytes_len = atom_len;
    node->index = index;
#if ATOM_TABLE_HASH_CACHE
    node->hash = atom_table_mix_hash((uint32_t) hash);
#else
    UNUSED(hash);
#endif
#if ATOM_TABLE_SORT_KEY_CACHE
    node->sort_key = atom_sort_key(atom_data, atom_len);
#endif
}

static inline void insert_node_into_bucket(
    struct AtomTable *table, int bucket_index, struct HNode *node)
{
    struct HNode *maybe_existing_node = table->buckets[bucket_index];
    table->buckets[bucket_index] = node;
    node->next = maybe_existing_node;
}

static inline atom_index_t insert_node(struct AtomTable *table, struct HNodeGroup *node_group,
    unsigned long hash, const uint8_t *atom_data, size_t atom_len)
{
    atom_index_t new_index = table->count;

    struct HNode *node = &node_group->nodes[new_index - node_group->first_index];
    table->last_node_group_avail--;
    init_node(node, atom_data, atom_len, hash, new_index);
    insert_node_into_bucket(table, hash % table->capacity, node);
    table->index_to_node[new_index] = node;
    // Publish the entry: count is release-stored only after the node and its
    // index slot are fully written, so lock-free readers checking
    // index < count always see initialized data.
#ifdef ATOM_TABLE_LOCKFREE_READS
    atomic_store_explicit((_Atomic size_t *) &table->count, new_index + 1, memory_order_release);
#else
    table->count = new_index + 1;
#endif

    return new_index;
}

static bool do_rehash(struct AtomTable *table, int new_capacity)
{
    int new_size_bytes = sizeof(struct HNode *) * new_capacity;
    struct HNode **new_buckets = realloc(table->buckets, new_size_bytes);
    if (IS_NULL_PTR(new_buckets)) {
        // Allocation failure can be ignored, the hash table will continue with the previous bucket
        return false;
    }
    memset(new_buckets, 0, new_size_bytes);
    table->buckets = new_buckets;
    table->capacity = new_capacity;

    struct HNodeGroup *group = table->first_node_group;

    while (group) {
        int group_count;
        if (group == table->last_node_group) {
            group_count = group->len - table->last_node_group_avail;
        } else {
            group_count = group->len;
        }

        for (int i = 0; i < group_count; i++) {
            struct HNode *node = &group->nodes[i];
            unsigned long hash = sdbm_hash(node->key, node->bytes_len);
            unsigned long bucket_index = hash % table->capacity;

            insert_node_into_bucket(table, bucket_index, node);
        }

        group = group->next;
    }

    return true;
}

static inline bool maybe_rehash(struct AtomTable *table, int new_entries)
{
    int new_count = table->count + new_entries;
    int threshold = ATOM_TABLE_THRESHOLD(table->capacity);
    if (new_count <= threshold) {
        return false;
    }

    int new_capacity = ATOM_TABLE_NEW_CAPACITY(new_count);
    return do_rehash(table, new_capacity);
}

enum AtomTableEnsureAtomResult atom_table_ensure_atom(struct AtomTable *table, const uint8_t *atom_data, size_t atom_len, enum AtomTableCopyOpt opts, atom_index_t *result)
{
    unsigned long hash = sdbm_hash(atom_data, atom_len);
    SMP_WRLOCK(table);
    unsigned long bucket_index = hash % table->capacity;

    struct HNode *node = get_node_from_bucket(table, bucket_index, atom_data, atom_len);
    if (node) {
        SMP_UNLOCK(table);
        *result = node->index;
        return AtomTableEnsureAtomOk;
    }
    if (opts & AtomTableAlreadyExisting) {
        SMP_UNLOCK(table);
        return AtomTableEnsureAtomNotFound;
    }

    struct HNodeGroup *node_group = table->last_node_group;
    if (!table->last_node_group_avail) {
        node_group = new_node_group(table, DEFAULT_SIZE);
        if (IS_NULL_PTR(node_group)) {
            SMP_UNLOCK(table);
            return AtomTableEnsureAtomAllocFail;
        }
    }

    if (opts & AtomTableCopyAtom) {
        uint8_t *buf = malloc(atom_len);
        if (atom_len > 0) {
            if (IS_NULL_PTR(buf)) {
                SMP_UNLOCK(table);
                return AtomTableEnsureAtomAllocFail;
            }
            memcpy(buf, atom_data, atom_len);
        }
        atom_data = buf;
    }

    maybe_rehash(table, 1);

    *result = insert_node(table, node_group, hash, atom_data, atom_len);

    SMP_UNLOCK(table);
    return AtomTableEnsureAtomOk;
}

static inline int read_encoded_len(const uint8_t **len_bytes)
{
    uint8_t byte0 = (*len_bytes)[0];

    if ((byte0 & 0x8) == 0) {
        (*len_bytes)++;
        return byte0 >> 4;

    } else if ((byte0 & 0x10) == 0) {
        uint8_t byte1 = (*len_bytes)[1];
        (*len_bytes) += 2;
        return ((byte0 >> 5) << 8) | byte1;

    } else {
        return -1;
    }
}

// -1 is not a valid atom index as we're limited to 2^20
#define ATOM_TABLE_NOT_FOUND_MARKER ((atom_index_t) -1)

enum AtomTableEnsureAtomResult atom_table_ensure_atoms(struct AtomTable *table, const void *atoms, size_t count,
    atom_index_t *translate_table, enum EnsureAtomsOpt opt)
{
    bool is_long_format = (opt & EnsureLongEncoding) != 0;

    SMP_WRLOCK(table);

    int new_atoms_count = 0;

    const uint8_t *current_atom = atoms;

    for (size_t i = 0; i < count; i++) {
        struct HNode *node;
        int atom_len;
        if (is_long_format) {
            atom_len = read_encoded_len(&current_atom);
            if (UNLIKELY(atom_len < 0 || atom_len > MAX_ATOM_LEN)) {
                fprintf(stderr, "Found invalid atom len.");
                SMP_UNLOCK(table);
                return AtomTableEnsureAtomInvalidLen;
            }
        } else {
            atom_len = current_atom[0];
            current_atom++;
        }
        node = get_node(table, current_atom, atom_len);
        current_atom += atom_len;

        if (node) {
            translate_table[i] = node->index;
        } else {
            new_atoms_count++;
            translate_table[i] = ATOM_TABLE_NOT_FOUND_MARKER;
        }
    }

    maybe_rehash(table, new_atoms_count);

    current_atom = atoms;
    int remaining_atoms = new_atoms_count;
    struct HNodeGroup *node_group = table->last_node_group;
    for (size_t i = 0; i < count; i++) {
        size_t atom_len;
        if (is_long_format) {
            // Size was checked above
            atom_len = (size_t) read_encoded_len(&current_atom);
        } else {
            atom_len = current_atom[0];
            current_atom++;
        }

        if (translate_table[i] == ATOM_TABLE_NOT_FOUND_MARKER) {
            if (!table->last_node_group_avail) {
                node_group = new_node_group(table, remaining_atoms);
                if (IS_NULL_PTR(node_group)) {
                    SMP_UNLOCK(table);
                    return AtomTableEnsureAtomAllocFail;
                }
            }

            unsigned long hash = sdbm_hash(current_atom, atom_len);

            translate_table[i] = insert_node(table, node_group, hash, current_atom, atom_len);
            remaining_atoms--;
            if (remaining_atoms == 0) {
                break;
            }
        }
        current_atom += atom_len;
    }

    SMP_UNLOCK(table);

    return AtomTableEnsureAtomOk;
}
