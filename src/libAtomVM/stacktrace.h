/*
 * This file is part of AtomVM.
 *
 * Copyright 2022 Fred Dushin <fred@dushin.net>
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

#ifndef _STACKTRACE_H_
#define _STACKTRACE_H_

#include "context.h"
#include "module.h"
#include "term.h"

#ifdef __cplusplus
extern "C" {
#endif

term stacktrace_create_raw(Context *ctx, Module *mod, size_t current_offset);

term stacktrace_create_raw_mfa(Context *ctx, Module *mod, size_t current_offset, term module_atom,
    term function_atom, int arity);

/**
 * @brief What is known of the stack frame of a function that raises
 */
enum StacktraceFrame
{
    /** ctx->cp can be anything, and the function that called this one may be
     * missing from the stack */
    StacktraceFrameUnknown,
    /** The stack starts with the frame, ctx->cp can be anything */
    StacktraceFramePresent,
    /** There is no frame: ctx->cp resumes the function that called this one */
    StacktraceFrameNone
};

/**
 * @brief Create the raw stack trace of an exception raised by native code
 *
 * @param ctx               context
 * @param mod               module of the function that raises
 * @param current_offset    offset of the function that raises in the code of mod
 * @param frame             stack frame of the function that raises. If it is
 *                          known, the stack trace has the functions that
 *                          continuation pointers resume. Otherwise, it also has
 *                          the ones that catch exceptions, as this may be the
 *                          only thing that tells that they are there.
 * @param in_callee         \c true if the exception is raised by a function that
 *                          the one at \c current_offset calls, such as a NIF.
 *                          Both are in the stack trace, if \c frame is known.
 * @param module_atom       module that raises, or \c UNDEFINED_ATOM
 *                          to find module, function and arity from the offset
 * @param function_atom     function that raises
 * @param arity             arity of the function that raises
 * @return the raw stack trace
 */
term stacktrace_create_raw_native(Context *ctx, Module *mod, size_t current_offset,
    enum StacktraceFrame frame, bool in_callee, term module_atom, term function_atom, int arity);

/**
 * @brief Build a stack trace
 * @param ctx           context
 * @param stack_info    pointer to stack info tuple
 * @param live          number of x registers to preserve, which should include stack_info
 * @return the built stack trace
 */
term stacktrace_build(Context *ctx, term *stack_info, uint32_t live);
term stacktrace_exception_class(term stack_info);

#ifdef __cplusplus
}
#endif

#endif
