/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 1998-2020
 *
 * Internal type definitions for use within the I/O manager implementations,
 * but not exposed to the rest of the RTS that calls into the I/O managers.
 *
 * In particular this defines the representation of CapIOManager, which is
 * known only to IOManager.c and each individual I/O manager implementation.
 *
 * -------------------------------------------------------------------------*/

#pragma once

#include "IOManager.h"

#if defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL)
#include "ClosureTable.h"
#include "TimeoutQueue.h"
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
#include <sys/select.h> /* for fd_set */
#endif

#if defined(IOMGR_ENABLED_POLL)
#include <poll.h> /* for struct pollfd */
#endif

/* Forward reference */
struct _CapIOManagerShared;
typedef struct _CapIOManagerShared CapIOManagerShared;


/* The per-capability data structures belonging to the I/O manager.
 *
 * It can be accessed as cap->iomgr. Or given just the iomgr, you can access
 * the owning cap as iomgr->cap.
 *
 * The content of the structure is defined conditionally so it is different for
 * each I/O manager implementation.
 *
 * Here is where we actually define the representation.
 */
struct _CapIOManager {

    /* Back reference to the containing capability */
    Capability *cap;

    /* Data shared between the I/O manager instances across all capabilities */
    CapIOManagerShared *shared;

#if defined(IOMGR_ENABLED_SELECT)
    /* Thread queue for threads blocked on I/O completion. */
    StgTSO *blocked_queue_hd;
    StgTSO *blocked_queue_tl;

    /* Thread queue for threads blocked on timeouts. */
    StgTSO *sleeping_queue;
#endif

#if defined(IOMGR_ENABLED_SELECT) \
 || defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_EPOLL)
#if defined(HAVE_PREEMPTION)
    /* FDs for waking up the I/O manager when it is blocked waiting */
    int interrupt_fd_r, interrupt_fd_w;
#endif
#endif

#if defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_SELECTBIS)
    /* AIOP and timeout collections shared by several I/O manager impls */
    ClosureTable     aiop_table;
    StgTimeoutQueue *timeout_queue;

    /* The number of special fds at the start of the aiop table. */
    int n_special_fds;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
    fd_set *rfds, *wfds;
#endif

#if defined(IOMGR_ENABLED_POLL)
    /* Auxiliary table with size and indexes matching the aiop_table. */
    struct pollfd *aiop_poll_table;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
    /* epoll file descriptor */
    int epoll_fd;

    /* Data structures to group all IOOpCodeWaitRead/Write AIOPs by their fd
     * and r/w direction. We use two auxiliary tables:
     * - aiop_fd_list_table, indexed by fd, for the list heads;
     * - aiop_fd_list_elem_table, index by AIOP ix, for the list elements.
     */
    struct aiop_fd_list {
        int read_head;      /* per-fd list head of IOOpCodeWaitRead aiops */
        int write_head;     /* per-fd list head of IOOpCodeWaitWrite aiops */
    } *aiop_fd_list_table;  /* indexed by fd */
    struct aiop_fd_list_elem {
        int next;           /* index of next aiop, or -1 for list end */
    } *aiop_fd_list_elem_table; /* size and indexes matches the aiop_table */

    /* Capacity of the tables indexed by fd, including aiop_fd_list_table
     * and epoll_cookie_table. */
    int fd_table_capacity;

    /* Auxiliary per-fd cookie table for detecting stale epoll notifications */
    uint16_t *epoll_cookie_table;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
    /* Thread queue for threads blocked on I/O completion. */
    StgTSO *blocked_queue_hd;
    StgTSO *blocked_queue_tl;
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
    /* Control FD for the (posix) MIO manager for this capability,
     */
    int control_fd;
#endif

};


/* Much like above, but for I/O manager data that is shared between the
 * I/O manager instances for all the capabilities.
 *
 * There is one instance, iomgr_shared, and every iomgr->shared points to it.
 * It should be initialised and released by the individual I/O manager's init
 * and free functions, but only for cap 0.
 *
 * It is a static variable, not heap allocated, because low-level signal
 * handlers use it. They can run at any time, also during and after RTS
 * shutdown, when the capabilities have been freed. For the same reason the
 * signal handlers use iomgr_shared directly, and an fd that a signal handler
 * uses must be set to -1 before it is closed.
 */
struct _CapIOManagerShared {

#if defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_SELECTBIS)
#if defined(RTS_USER_SIGNALS)
    /* Pipe FDs for delivering posix signals to the I/O manager.
     * The signal number and siginfo_t are written to the write end by the
     * low-level signal handler, and read by the I/O manager on capability 0.
     */
    int signal_fd_r, signal_fd_w;

    /* The number of messages in the signal pipe. It only tells the I/O
     * manager whether to poll, so relaxed loads are enough: a stale value
     * costs one more poll, or the signal waits for a later scheduler loop.
     * Between a write and the increment after it the count is too low, and
     * it can be negative.
     */
    StgInt signals_pending;
#endif
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
    /* The timer manager control pipe (write end). This is the pipe into which
     * we will send our signals.
     */
    int timer_manager_control_wr_fd;
#endif
};

extern CapIOManagerShared iomgr_shared;


/* Fill in the outcome and result/error on the TSO's stack frame.
 * The TSO must be blocked using one of the stg_block_io_* blocking actions.
 *
 * Once the thread is resumed (by the scheduler) the code for stg_block_*_info
 * will pick up the info from the stack frame and use it to see if there's been
 * a failure, and if so to raise a PrimIOException.
 *
 * See Note [Thread blocking for new I/O primops].
 */
INLINE_HEADER void setTsoIOOpOutcome (StgTSO *tso,
                                      enum IOOpOutcome outcome,
                                      uint32_t result)
{
    ASSERT((StgPtr *)tso->stackobj->sp[0] == (StgPtr *)&stg_block_io_unit_info
        || (StgPtr *)tso->stackobj->sp[0] == (StgPtr *)&stg_block_io_int_info);

    tso->stackobj->sp[1] = (W_)outcome;
    tso->stackobj->sp[2] = (W_)result;
}

#if defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_EPOLL)
/* Whether the poll and selectbis I/O managers must poll without waiting. The
 * special fds alone do not need it: the interrupt fd only matters when we
 * wait, and the signal pipe only when a signal is pending.
 */
INLINE_HEADER bool shouldPoll(CapIOManager *iomgr)
{
#if defined(RTS_USER_SIGNALS)
    bool signal_pending = iomgr->cap->no == 0
        && RELAXED_LOAD_ALWAYS(&iomgr->shared->signals_pending) > 0;
#else
    bool signal_pending = false;
#endif
    return sizeClosureTable(&iomgr->aiop_table) > iomgr->n_special_fds
        || signal_pending;
}
#endif
