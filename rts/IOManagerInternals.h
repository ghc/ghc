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

/* Forward references */
struct _CapIOManagerShared;
typedef struct _CapIOManagerShared        CapIOManagerShared;
typedef struct _CapIOManagerSharedSignals CapIOManagerSharedSignals;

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

#if defined(RTS_POSIX_SIGNALS)
    /* As above but for all data shared between the I/O manager(s)
     * and the low-level posix signal handler(s). This structure is
     * statically allocated. See Note [signal handler data access].
     */
    CapIOManagerSharedSignals *shared_signals;
#endif

#if defined(IOMGR_ENABLED_SELECT)
    /* Thread queue for threads blocked on I/O completion. */
    StgTSO *blocked_queue_hd;
    StgTSO *blocked_queue_tl;

    /* Thread queue for threads blocked on timeouts. */
    StgTSO *sleeping_queue;
#endif

#if defined(IOMGR_ENABLED_SELECT) \
 || defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL)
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
 * This gets allocated and linked by the shared IOManager.c code, and should be
 * initialised by the individual I/O manager's init function but only for cap 0.
 */
struct _CapIOManagerShared {

};

/* Note [signal handler data access]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 *
 * Posix signal handlers have lots of constraints due to their very low level
 * nature. One constraint is that, in principle, they cannot access any
 * dynamically allocated resource that must also be de-allocated at some point
 * (e.g. during shutdown). Why? Because one cannot (sanely) ensure that a
 * signal handler is no longer running (on some thread in the process), and
 * thus one cannot ensure that it is safe to deallocate a resource that can be
 * used by the signal handler.
 *
 * The scenario looks like this: thread A resets the signal handler to its
 * default behaviour. Concurrently, just prior to the reset, the same signal
 * is delivered and the OS chooses thread B to execute the handler. Now thread
 * A has successfully reset the handler but it has no (sane) way to know that
 * thread B might be running the handler or be about to be scheduled to run the
 * handler.
 *
 * One non-solution is to synchronise with every other thread in the process.
 * This would work but in practice it is impossible to achieve because we do
 * not have control over all other threads. Even threads started by the RTS may
 * be performing FFI off in C land. Even atomic variables do not really help:
 * they would let us determine if a handler is running concurrently (e.g. if
 * the handler increments and decrements an atomic counter at the start and
 * end) but that doesn't help with the situation of the signal being in the
 * process of delivery but the thread not yet being scheduled.
 *
 * The solution we use is to statically allocate the data that must be shared
 * between the I/O manager(s) and the low-level signal handler(s). The signal
 * handlers must take great care to make sure that they can cope with data
 * being invalid, e.g. fds being closed. Since this can happen concurrently
 * during shutdown (for the same reason: the inability to synchronise).
 */
struct _CapIOManagerSharedSignals {

#if defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_SELECTBIS)
#if defined(RTS_USER_SIGNALS)
    /* Pipe FDs for delivering posix signals to the I/O manager.
     * The signal number and siginfo_t are written to the write end by the
     * low-level signal handler, and read by the I/O manager on capability 0.
     */
    int signal_fd_r, signal_fd_w;

    /* The number of messages in the signal pipe. This is only used as an
     * optimisation, to tell the I/O manager whether there are any pending
     * signals, and thus whether the I/O manager must poll for I/O (including
     * the signal pipe fd), or if it can skip the system call.
     *
     * The count must be updated atomically, but we can use a relaxed read
     * to determine if there are signals pending. All we require is that
     * eventually an iteration of the scheduler loop will notice that the
     * count is above 0. This avoids starvation of pending signals.
     *
     * The count can be momentarily negative: between writing to the pipe and
     * the counter increment after, if there is a concurrent pipe read and
     * counter decrement. This is ok for the purpose.
     */
    int signals_pending;
#endif
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
    /* The timer manager control pipe (write end). This is the pipe into which
     * we will send our signals.
     */
    int timer_manager_control_wr_fd;
#endif
};

/* This is the (single) statically allocated instance of the structure.
 * This direct access should be used by low level signal handlers.
 * Other access from I/O managers can go via iomgr->shared_signals.
 */
#if defined(RTS_POSIX_SIGNALS)
extern CapIOManagerSharedSignals iomgr_shared_signals;
#endif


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
