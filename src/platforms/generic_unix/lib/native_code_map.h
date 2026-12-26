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

/**
 * @file native_code_map.h
 * @brief Memory for native code, and for the constants it reads
 */

#ifndef _NATIVE_CODE_MAP_H_
#define _NATIVE_CODE_MAP_H_

#ifndef AVM_NO_JIT

#include "sys.h"

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/**
 * @brief Map memory for native code
 *
 * @details There is a `struct NativeCodeMapHeader` just before the code. If
 * there is room for constants, it is before this header, in pages that have
 * read and write permissions only, and the code starts on a page.
 * @param code_size size of the code
 * @param constants_size size of the constants, can be 0
 * @param prot memory protection of the pages of the code, that have PROT_WRITE
 * @param flags flags of mmap(2) for the code, in addition to MAP_PRIVATE and
 * MAP_ANONYMOUS
 * @return the address of the code, or \c NULL after a message is printed if
 * memory could not be mapped
 */
uint8_t *native_code_map(size_t code_size, size_t constants_size, int prot, int flags);

/**
 * @brief Unmap memory mapped by `native_code_map`
 * @param code the address of the code
 */
void native_code_unmap(uint8_t *code);

#ifdef __cplusplus
}
#endif

#endif

#endif
