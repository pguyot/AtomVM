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

/**
 * @file mailbox.h
 * @brief Mailbox management functions such as send and receive functions.
 *
 * @details Mailbox management functions should be used to send messages to a certain process or
 * port and to receive them.
 */

#ifndef _MAILBOX_H_
#define _MAILBOX_H_

#include <stdbool.h>

#include "list.h"
#include "term_typedef.h"
#include "utils.h"

#ifdef HAVE_PLATFORM_ATOMIC_H
#include "platform_atomic.h"
#endif

#if defined(HAVE_ATOMIC) && !defined(__cplusplus)
#include <stdatomic.h>
#define ATOMIC _Atomic
#else
#define ATOMIC
#endif

#ifdef __cplusplus
extern "C" {
#endif

struct Context;
struct Monitor;

#ifndef TYPEDEF_CONTEXT
#define TYPEDEF_CONTEXT
typedef struct Context Context;
#endif

#ifndef TYPEDEF_GLOBALCONTEXT
#define TYPEDEF_GLOBALCONTEXT
typedef struct GlobalContext GlobalContext;
#endif

struct Heap;

#ifndef TYPEDEF_HEAP
#define TYPEDEF_HEAP
typedef struct Heap Heap;
#endif

#ifndef TYPEDEF_MAILBOXMESSAGE
#define TYPEDEF_MAILBOXMESSAGE
typedef struct MailboxMessage MailboxMessage;
#endif

#ifndef TYPEDEF_MESSAGE
#define TYPEDEF_MESSAGE
typedef struct Message Message;
#endif

enum MessageType
{
    NormalMessage,
    KillSignal,
    GCSignal,
    ProcessInfoRequestSignal,
    TrapAnswerSignal,
    TrapExceptionSignal,
    FlushMonitorSignal,
    FlushInfoMonitorSignal,
    SetGroupLeaderSignal,
    MonitorSignal,
    UnlinkIDSignal,
    UnlinkIDAckSignal,
    UnlinkRemoteIDSignal,
    UnlinkRemoteIDAckSignal,
    LinkExitSignal,
    DemonitorSignal,
    MonitorDownSignal,
    CodeServerResumeSignal,
    AliasMessageSignal,
};

struct MailboxMessage
{
    MailboxMessage *next;
    // Make sure MailboxMessage structure matches HeapFragment
    union
    {
        struct
        {
            enum MessageType type : 16;
            // Only for messages: see mailbox_receive_peek.
            unsigned int was_copied : 1;
        };
        term *heap_fragment_end;
    };
};

struct Message
{
    MailboxMessage base;

    term message;
    term *heap_end;
    term storage[];
};

struct TermSignal
{
    MailboxMessage base;

    term signal_term;
    term *heap_end;
    term storage[];
};

struct ImmediateSignal
{
    MailboxMessage base;

    term immediate;
};

typedef enum
{
    ProcessInfoSingle,
    ProcessInfoList,
} process_info_mode_t;

struct ProcessInfoRequestSignal
{
    MailboxMessage base;

    int32_t sender_pid;
    process_info_mode_t mode;
    size_t atoms_len;
    term atoms[];
};

struct RefSignal
{
    MailboxMessage base;

    uint64_t ref_ticks;
};

struct ImmediateRefSignal
{
    MailboxMessage base;

    term immediate;
    uint64_t ref_ticks;
};

typedef struct
{
    // Outer list is inserted into by other processes and protected by a CAS
    // Owner of mailbox perform deletion of all items (reversing the list into
    // the inner list)
    MailboxMessage *ATOMIC outer_first;
    MailboxMessage *inner_first;
    MailboxMessage *inner_last;
    // Receive pointers are on inner list items.
    MailboxMessage *receive_pointer;
    MailboxMessage *receive_pointer_prev;
    // Set by loop_rec, cleared by remove_message and timeout.
    // Used by wait_timeout to know if there are match clauses to try
    // when signal processing moved messages to the inner list.
    bool receive_has_match_clauses;
    // Whether the receive copied the message it looks at to the heap, and
    // whether it copied one that it did not take: see mailbox_receive_peek.
    bool receive_has_copy;
    bool receive_refused_copy;
    // Receive markers. The compiler brackets a reference-matching receive with
    // recv_marker_reserve/bind/use/clear: the reference is created after the
    // reserve, so no message already queued then can match, and the scan may
    // start after them instead of walking the whole mailbox every time.
    //
    // The marker is the last inner-list node at reserve time rather than a
    // node spliced into the list, so nothing that walks the mailbox has to
    // know about it. Removing that particular message drops the marker and the
    // receive falls back to a full scan, which is what it did before markers
    // existed; removing any other message leaves it valid, because the marker
    // only claims that what precedes it cannot match.
    //
    // A single marker is enough for the shape the compiler emits. A receive
    // that finds one already taken scans from the start, and one that inherits
    // an outer receive's marker starts earlier than it needed to -- both scan
    // more than necessary, never less.
    MailboxMessage *marker_node;
    bool marker_active;
} Mailbox;

// TODO: a lot of this code depends on Context * and should be decoupled
// where possible.

/**
 * @brief Initialize the mailbox
 *
 * @param mbox the mailbox to initialize.
 */
void mailbox_init(Mailbox *mbox);

/**
 * @brief Compute the mailbox length, in messages.
 *
 * @details To be called from the process only.
 * @param mbox the mailbox to get the length of.
 */
size_t mailbox_len(Mailbox *mbox);

/**
 * @brief Compute the number of queued messages in the mailbox, not counting
 * signals.
 *
 * @details This is what message_queue_len reports: normal messages plus
 * accepted alias messages not yet converted, which OTP counts as queued even
 * if the alias is deactivated before reception. To be called from the process
 * only.
 * @param mbox the mailbox to get the number of messages of.
 */
size_t mailbox_normal_message_len(Mailbox *mbox);

/**
 * @brief Compute the mailbox size, in bytes.
 *
 * @details To be called from the process only.
 * @param mbox the mailbox to get the size of.
 */
size_t mailbox_size(Mailbox *mbox);

/**
 * @brief Process the outer list of messages, ignoring aliases.
 *
 * @details Alias-blind variant of mailbox_process_outer_list, for callers that never own an
 * active alias: native (port) processes, context teardown and crashdump. To be called from the
 * process only.
 * @param mbox the mailbox to work with
 * @return the signal messages in received order.
 */
MailboxMessage *mailbox_process_outer_list_native(Mailbox *mbox);

/**
 * @brief Put signals detached from the outer list back.
 *
 * @details Signals are stored back behind any message enqueued since they were detached, so
 * they are processed again in received order. To be called from the process only.
 * @param mbox the mailbox to work with
 * @param signals the signal messages in received order, as returned by
 * mailbox_process_outer_list_native.
 */
void mailbox_requeue_outer_signals(Mailbox *mbox, MailboxMessage *signals);

/**
 * @brief Process the outer list of messages, delivering alias messages in send order.
 *
 * @details AliasMessageSignals are validated in ctx's own monitor list and, when the alias is
 * active, converted to normal messages in place so they keep send order relative to plain
 * messages from the same sender. To be called from the process only, while not holding the
 * processes table lock (the reply_demonitor path takes it).
 * @param ctx the context whose mailbox is processed
 * @return the remaining (non-alias) signal messages in received order.
 */
MailboxMessage *mailbox_process_outer_list(Context *ctx);

/**
 * @brief Sends a message to a certain mailbox.
 *
 * @details Sends a term to a certain process or port mailbox. Can be called
 * from another process. Cannot be called from a task or from ISR.
 * @param c the process context.
 * @param t the term that will be sent.
 */
void mailbox_send(Context *c, term t);

/**
 * @brief Send a message to a process without signaling the scheduler.
 *
 * @details Only valid when the sender can guarantee the recipient does not
 * need to be woken up, i.e. when a process sends a message to itself while
 * running: the enqueue happens-before its own next receive.
 *
 * @param c the process being executed, owned by this thread.
 * @param t the message term that will be copied to the mailbox.
 */
void mailbox_send_no_signal(Context *c, term t);

/**
 * @brief Sends a term-based signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 * @param t the term added to the message
 */
void mailbox_send_term_signal(Context *c, enum MessageType type, term t);

/**
 * @brief Sends an immediate signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 * @param immediate the immediate term to send (atom or pid)
 */
void mailbox_send_immediate_signal(Context *c, enum MessageType type, term immediate);

/**
 * @brief Sends a process info request signal to a certain mailbox.
 *
 * @param c the process context.
 * @param sender_pid the sender of the signal (to get the answer)
 * @param mode whether the answer is a single item tuple or a list of them
 * @param atoms array of atom terms to query
 * @param atoms_len number of atoms in the array
 * @return true if the signal was sent, false on allocation failure, in
 * which case no answer will ever be sent back
 */
bool mailbox_send_process_info_request_signal(
    Context *c, int32_t sender_pid, process_info_mode_t mode, const term atoms[], size_t atoms_len);

/**
 * @brief Sends a ref signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 * @param ref_ticks the ref
 */
void mailbox_send_ref_signal(Context *c, enum MessageType type, uint64_t ref_ticks);

/**
 * @brief Sends an immediate and ref signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 * @param immediate the immediate term to send (atom or pid)
 * @param ref_ticks the ref
 */
void mailbox_send_immediate_ref_signal(Context *c, enum MessageType type, term immediate, uint64_t ref_ticks);

/**
 * @brief Sends a monitor as an intrusive signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 * @param monitor ownership transferred to the receiving context
 */
void mailbox_send_monitor_signal(Context *c, enum MessageType type, struct Monitor *monitor);

/**
 * @brief Sends an empty body signal to a certain mailbox.
 *
 * @param c the process context.
 * @param type the type of the signal
 */
void mailbox_send_empty_body_signal(Context *c, enum MessageType type);

/**
 * @brief Post a message.
 *
 * @details Post a message to a given context. Context gets ownership of the
 * created message.
 *
 * @param c the process context.
 * @param m the mailbox message to send
 */
void mailbox_post_message(Context *c, MailboxMessage *m);

#ifdef AVM_TASK_DRIVER_ENABLED
/**
 * @brief Enqueue message
 *
 * @details This function does not signal the process to be ready and is only
 * meant to be called from a task by `globalcontext_send_message_from_task`.
 *
 * @param c the process context.
 * @param m the message to enqueue
 */
void mailbox_enqueue_message(Context *c, MailboxMessage *m);
#endif

/**
 * @brief Reset mailbox receive pointer.
 *
 * @details To be called from the process only.
 * @param mbox the mailbox to work with
 */
void mailbox_reset(Mailbox *mbox);

/**
 * @brief Get the next message that a receive looks at.
 *
 * @details The message can be copied to the heap of the process, so that the
 * block it came in can be freed when the receive takes the message. Otherwise
 * the block is attached to the heap as a fragment, and a process with a
 * fragment collects garbage the next time it needs memory.
 *
 * It is only copied if the heap of the process grows with the fibonacci strategy,
 * as copies make the heap larger, if there is room in the heap and if the heap is
 * not due for a collection, see memory_can_use_free_space. This function does not
 * collect garbage.
 *
 * If the receive does not take the message, the copy is garbage. So a receive
 * that did not take a message that was copied does not copy another one, and a
 * message is never copied twice: receives that look for a message in a long
 * queue do not fill the heap with copies.
 *
 * To be called from the process only, by the opcodes of a receive.
 * @param ctx the process
 * @param can_copy whether the message can be copied
 * @returns the message, or the invalid term if there is none
 */
term mailbox_receive_peek(Context *ctx, bool can_copy);

/**
 * @brief Skip the message that a receive looks at.
 *
 * @details To be called from the process only, by the opcodes of a receive.
 * @param mbox the mailbox to work with
 */
void mailbox_receive_next(Mailbox *mbox);

/**
 * @brief Take the message that a receive looks at.
 *
 * @details To be called from the process only, by the opcodes of a receive.
 * @param ctx the process
 * @returns the message that the caller has to attach to the heap or to send, or
 * NULL if there is none because the term is not in it. With other strategies
 * than fibonacci, it is always returned.
 */
Message *mailbox_receive_take(Context *ctx);

/**
 * @brief End a receive that does not take a message.
 *
 * @details The next receive starts from the first message. To be called from
 * the process only.
 * @param mbox the mailbox to work with
 */
void mailbox_receive_end(Mailbox *mbox);

/**
 * @brief Reserve the receive marker at the current end of the mailbox.
 * @returns true if the marker was taken; false when one is already live, in
 * which case the receive scans from the start as it always did.
 */
bool mailbox_marker_reserve(Mailbox *mbox);

/**
 * @brief Start the next receive at the reserved marker, or from the first
 * message when the marker did not survive.
 */
void mailbox_marker_use(Mailbox *mbox);

/** @brief Release the reserved marker. */
void mailbox_marker_clear(Mailbox *mbox);

/**
 * @brief Advance pointer to next message in a receive loop.
 *
 * @details To be called from the process only.
 * @param mbox the mailbox to work with
 */
void mailbox_next(Mailbox *mbox);

/**
 * @brief Determine if there is a next item in message list.
 *
 * @details To be called from the process only.
 * @param mbox the mailbox to test
 * @returns \c true if peek would succeed.
 */
static inline bool mailbox_has_next(Mailbox *mbox)
{
    return mbox->receive_pointer != NULL;
}

/**
 * @brief Gets next message from a mailbox (without removing it).
 *
 * @details Peek the mailbox and retrieve a term that has been previously
 * queued on a certain process or driver mailbox. To be called from the process
 * only.
 * @param ctx the calling context, owning the mailbox and where the message should be copied to.
 * @param out the allocated term.
 * @returns true if a term was available
 */
bool mailbox_peek(Context *ctx, term *out);

/**
 * @brief Take next message from mailbox.
 *
 * @details Remove the first message from the mailbox and return it.
 * To be called from the process only.
 * This function is intended for some corner cases, such as certain port drivers.
 * @param mbox the mailbox to take the next message from.
 */
MailboxMessage *mailbox_take_message(Mailbox *mbox);

/**
 * @brief Get first message from mailbox.
 *
 * @details Get the first message and sets the receive pointer to it so it can
 * be removed later. Used by ports & drivers. To be called from the process
 * only.
 * @param mbox the mailbox to get the current message from.
 * @returns first message or NULL.
 */
Message *mailbox_first(Mailbox *mbox);

/**
 * @brief Free memory associated with a mailbox.
 *
 * @details All messages in the mailbox will be freed or appended to the heap.
 * @param mbox the mailbox to free.
 * @param heap the heap to add messages to.
 */
void mailbox_destroy(Mailbox *mbox, Heap *heap);

/**
 * @brief Allocate and serialize a term to a mailbox message.
 *
 * @details Can be called from a task or even ISR (provided malloc works).
 * @param type the message type, can be NormalMessage or a signal type
 * @param t the term that will be sent
 */
MailboxMessage *mailbox_message_create_from_term(enum MessageType type, term t);

/**
 * @brief Dispose a (processed) mailbox message. The message will be freed or
 * appended to current heap and will be destroyed on garbage collect.
 * This function is called by mailbox_remove and is only needed for signal
 * messages.
 *
 * @param m the message to free.
 * @param heap heap to append the message to.
 */
void mailbox_message_dispose(MailboxMessage *m, Heap *heap);

/**
 * @brief Allocate and serialize a term to a normal message.
 *
 * @details Can be called from a task or even ISR (provided malloc works).
 * @param t the term that will be sent
 */
Message *mailbox_message_create_normal_message_from_term(term t);

/**
 * @brief Dispose an unsent normal message. The message will be freed.
 *
 * @param m the message to dispose.
 * @param global the global context
 * @param from_task boolean, true if called from a task, false otherwise
 */
void mailbox_message_dispose_unsent(Message *m, GlobalContext *global, bool from_task);

/**
 * @brief Remove next message from mailbox.
 *
 * @details Discard a term that has been previously queued on a certain process
 * or driver mailbox. To be called from the process only. Term messages are
 * actually added as fragments to the heap and will be gone at next GC.
 * @param mbox the mailbox to remove next message from.
 * @param heap the heap to add messages to.
 */
static inline void mailbox_remove_message(Mailbox *mbox, Heap *heap)
{
    MailboxMessage *removed = mailbox_take_message(mbox);
    if (LIKELY(removed != NULL)) {
        mailbox_message_dispose(removed, heap);
    }
}

/**
 * @brief Output mailbox to stderr for crashdump reporting.
 *
 * @param ctx the owner of the mailbox to dump
 */
void mailbox_crashdump(Context *ctx);

#ifdef __cplusplus
}
#endif

#endif
