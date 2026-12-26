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

#ifndef AVM_NO_JIT

#include "native_code_map.h"

#include <errno.h>
#include <pthread.h>
#include <stdio.h>
#include <sys/mman.h>
#include <unistd.h>

uint8_t *native_code_map(size_t code_size, size_t constants_size, int prot, int flags)
{
    size_t code_offset = sizeof(struct NativeCodeMapHeader);
    if (constants_size > 0) {
        size_t page_size = (size_t) sysconf(_SC_PAGESIZE);
        code_offset = (code_offset + constants_size + page_size - 1) / page_size * page_size;
    }
    size_t map_size = code_offset + code_size;

    uint8_t *map = mmap(NULL, map_size, prot, MAP_PRIVATE | MAP_ANONYMOUS | flags, -1, 0);
    if (map == MAP_FAILED) {
        fprintf(stderr, "Could not allocate mmap for native code: size=%zu, errno=%d\n", map_size, errno);
        return NULL;
    }
    // Constants are written while the code runs, by threads that must not need
    // to change the protection of the code. Map other pages over the first ones:
    // macOS does not let mprotect(2) do that to pages mapped with MAP_JIT, nor
    // map pages with MAP_JIT over other ones.
    if (constants_size > 0
        && mmap(map, code_offset, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED, -1, 0) == MAP_FAILED) {
        fprintf(stderr, "Could not allocate mmap for constants: size=%zu, errno=%d\n", code_offset, errno);
        munmap(map, map_size);
        return NULL;
    }

    uint8_t *code = map + code_offset;
    struct NativeCodeMapHeader *header = ((struct NativeCodeMapHeader *) code) - 1;
#if HAVE_PTHREAD_JIT_WRITE_PROTECT_NP
    pthread_jit_write_protect_np(0);
#endif
    header->map = map;
    header->map_size = map_size;
#if HAVE_PTHREAD_JIT_WRITE_PROTECT_NP
    pthread_jit_write_protect_np(1);
#endif

    return code;
}

void native_code_unmap(uint8_t *code)
{
    const struct NativeCodeMapHeader *header = ((const struct NativeCodeMapHeader *) code) - 1;
    munmap(header->map, header->map_size);
}

#endif
