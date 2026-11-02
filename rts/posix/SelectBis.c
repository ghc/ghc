/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 2020-2026
 *
 * A second I/O manager based on the classic Unix select() system call.
 *
 * See SelectBis.h for the sad story of why this exists.
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"
#include "RtsFlags.h" // needed by SET_HDR macro

#include "IOManager.h" // defines IOMGR_ENABLED_SELECTBIS

#if defined(IOMGR_ENABLED_SELECTBIS)

#include "Capability.h"
#include "Threads.h"
#include "Schedule.h"
#include "Prelude.h"
#include "RtsUtils.h"
#include "rts/Time.h"
#include "Trace.h"

#include "SelectBis.h"

#include <unistd.h>
#include <errno.h>
#include <sys/select.h>

#include "IOManagerInternals.h"
#include "UserSignals.h"
#include "Timeout.h"
#include "FdWakeup.h"

/******************************************************************************

This I/O manager is based on the classic Unix select() system call.

       int select(int nfds, fd_set *readfds, fd_set *writefds,
                  fd_set *exceptfds, struct timeval *timeout);

The select() call has various limits, quirks and slight differences between
historical Unix variants.

The basic idea is to collect a set of fds (represented as a bitset) that we are
interested in: one for reads, one for writes. The call then queries for I/O
readiness on all the fds in the read and write sets. The result is a set of fds
that are ready to read from, and a set that are ready to write to. The same
bitset representation is used for the output. Indeed a "fun" quirk of select()
is that it mutates the fd sets it is passed, which means they either need to be
built up each time, or copied. There is also an optional timeout if no fds are
ready immediately. There is also an fd bitset for "exceptional conditions"
which we do not use.

There is of course no incremental behaviour here; this is a bulk one-off call
with no persistent state. This has obvious scaling problems. The cost each time
is O(n) in the maximum of the integer value of the fds of interest. There is
also a maximum bitset size. On Linux this is 1024. This means select() cannot
be used if the process uses more than that many open files, even if we're only
interested in a few. On OSX the default limit is also 1024 but this can be
raised or even managed dynamically, at the cost of more memory (and some
non-standard code).

That particular problem is solved by the later Unix poll() system call, which
uses an array of the fds we are interested in, which means it is not limited by
the absolute value of the fds numbers (but it is still O(n) in how many fds we
are interested in).

We have some choice in how we process results. We want to find the intersection
between the requests for notification of I/O readiness (coming from the Haskell
threads) and the read and write bit sets. There's not much clever we can do to
compute this intersection efficiently: we can either iterate over the bit sets
or over the readiness requests. There is no obvious answer here. Typically
there will be few results compared to the number of requests and a bitset scan
could be fast. In practice we cannot portably scan the bitset efficiently (e.g.
word at a time). Portably, we can only probe each bit at a time using FD_ISSET.
Portability is the main reason to use select() rather than a more modern
interface, so we have to take it seriously here. Furthermore, if we iterated
over the bit sets we would have to maintain a mapping from fd to requests.

In principle we also have the choice to maintain the read and write fd bit sets
incrementally, or create them afresh each time we call select(). There is no
asymptotic bonus to maintaining them incrementally since the whole thing is
O(n) anyway. There could be a constant factor benefit.

In the end we take the simple approach to constructing the bitset inputs and to
results processing. We create the bit sets afresh each time from the collection
of requests. For processing results we iterate over the requests and look up
each one to see if it is in the appropriate result bitset. Each StgAsyncIOOp
operation stores the fd and whether we were interested in reading or writing.
We iterate over the operations and use the fd and r/w information to construct
the read and write bit sets.

A particularly frustrating feature of select() is that if any single fd in any
fd bitset is invalid (e.g. because the file was already closed) then select()
fails and tells us there is a bad fd somewhere, but it has no way to indicate
which fd was bad. This is really quite annoying as we then have to do a search
through the fds to find which one was bad.

The primary data structure for this I/O manager is a aiop_table which is a
ClosureTable of AsyncIOOps. This table tracks the active I/O operations, with
one entry per operation (corresponding to threads calling waitRead#/waitWrite#).

We also use a StgTimeoutQueue to track timeouts, and use the delay to the next
timeout (if any) as the poll() timeout parameter.

The CapIOManager structure for this I/O manager contains:

    ClosureTable     aiop_table;
    StgTimeoutQueue *timeout_queue;
    int interrupt_fd_r, interrupt_fd_w;
    int n_special_fds;

In addition to aiops, there are some special internal fds we have to monitor
and respond to. In particular there is the interrupt_fd_r used to implement
interruptIOManager. Whether this fd is used or not depends on configuration
(use of interrupt_fd_r depends on HAVE_PREEMPTION). To enable multiple such
fds and allow them to be optional we use the following scheme: we create
special internal AsyncIOOps and put them into the aiop_table. These are
treated much like other IOOpCodeWaitRead operations but with special handling
for notification. The variable n_special_fds tracks how many such entries we
have so that we can handle them specially but in a reasonably uniform manner.

******************************************************************************/

/* Forward declarations */
static bool enlargeTables(CapIOManager *iomgr);
static void notifyIOCompletion(CapIOManager *iomgr, StgAsyncIOOp *aiop);
static void removeFromTables(CapIOManager *iomgr, int i);
static bool fdInSelectRange(int fd);
static int  collectFdSets(CapIOManager *iomgr);
static void processBadFds(CapIOManager *iomgr);
static void reportSelectError(void) STG_NORETURN;

enum SpecialFd {
    InterruptFd,  /* iomgr->interrupt_fd_r for interruptIOManager */
    SignalFd      /* iomgr->shared_signals->signal_fd_r */
};
static void insertSpecialFd(CapIOManager  *iomgr,
                            enum SpecialFd special_fd_kind,
                            int            special_fd) USED_IF_PREEMPTION;
static void processSpecialFd(CapIOManager *iomgr,
                             StgAsyncIOOp *aiop, bool *interrupt);


/* Called early in RTS startup _before_ the storage manager is initialised,
 * so this is not allowed to allocate on the GC heap.
 */
void initCapabilityIOManagerSelectBis(CapIOManager *iomgr, bool after_fork)
{
    initClosureTable(&iomgr->aiop_table, ClosureTableCompact);
    iomgr->timeout_queue = emptyTimeoutQueue();

#if defined(HAVE_PREEMPTION)
    newFdWakeup(&iomgr->interrupt_fd_r, &iomgr->interrupt_fd_w);

    /* Would never happen in a standalone process, but could plausibly happen
     * if the RTS is used within another process that already has many open fds.
     */
    if (iomgr->interrupt_fd_r >= (int)FD_SETSIZE ||
        iomgr->interrupt_fd_w >= (int)FD_SETSIZE) {
        barf("initCapabilityIOManagerSelectBis: fds out of select range");
    }
#endif

    iomgr->n_special_fds = 0
#if defined(HAVE_PREEMPTION)
        + 1
#endif
#if defined(RTS_USER_SIGNALS)
        + (iomgr->cap->no == 0 ? 1 : 0)
#endif
        ;

    iomgr->rfds = stgMallocBytes(sizeof (fd_set), "IOManagerSelectBis");
    iomgr->wfds = stgMallocBytes(sizeof (fd_set), "IOManagerSelectBis");

#if defined(RTS_USER_SIGNALS)
    /* Signal handlers are shared across all caps. */
    if (iomgr->cap->no == 0) {
        /* Installed signal handlers should be preserved across a fork. */
        if (!after_fork) initUserSignals();

        /* See Note [Non-racy signal handling using the self-pipe trick] */
        newNonBlockingPipe(&iomgr->shared_signals->signal_fd_r,
                           &iomgr->shared_signals->signal_fd_w);
        iomgr->shared_signals->signals_pending = 0;
        if (iomgr->shared_signals->signal_fd_r >= (int)FD_SETSIZE ||
            iomgr->shared_signals->signal_fd_w >= (int)FD_SETSIZE) {
            barf("initCapabilityIOManagerSelectBis: fds out of select range");
        }
    }
#endif
}


/* Called late in RtsStartup, once heap allocation is ready. */
void startCapabilityIOManagerSelectBis(CapIOManager *iomgr)
{
    /* ClosureTable allocates on the heap, so we can do it here not in init */
    if (iomgr->n_special_fds > 0) {
        bool ok = enlargeClosureTable(iomgr->cap, &iomgr->aiop_table,
                                      iomgr->n_special_fds);
        CHECK(ok);
    }

#if defined(HAVE_PREEMPTION)
    insertSpecialFd(iomgr, InterruptFd, iomgr->interrupt_fd_r);
#endif
#if defined(RTS_USER_SIGNALS)
    if (iomgr->cap->no == 0) {
        /* See Note [Non-racy signal handling using the self-pipe trick] */
        insertSpecialFd(iomgr, SignalFd, iomgr->shared_signals->signal_fd_r);
    }
#endif
    ASSERT(iomgr->n_special_fds == sizeClosureTable(&iomgr->aiop_table));
}


/* For special fds, we add a dummy entry to the aiop_table and a
 * corresponding real entry to the aiop_poll_table.
 */
static void insertSpecialFd(CapIOManager  *iomgr,
                            enum SpecialFd special_fd_kind,
                            int            special_fd)
{
    StgAsyncIOOp *aiop  = (StgAsyncIOOp *)allocate(iomgr->cap,
                                                   sizeofW(StgAsyncIOOp));
    SET_HDR(aiop, &stg_ASYNCIOOP_info, CCS_SYSTEM);
    aiop->notify.unused = &stg_ASYNCIO_LIVE0_closure;
    aiop->live          = &stg_ASYNCIO_LIVE0_closure;
    aiop->capno         = iomgr->cap->no;
    aiop->notify_type   = NotifyInternal;
    aiop->outcome       = IOOpOutcomeInFlight;
    aiop->operation     = IOOpCodeWaitRead;
    aiop->fd            = special_fd;
    aiop->internal      = special_fd_kind;

    int ix = insertClosureTable(iomgr->cap, &iomgr->aiop_table, aiop);
    aiop->index = ix;
}


void freeCapabilityIOManagerSelectBis(CapIOManager *iomgr, bool after_fork)
{
#if defined(RTS_USER_SIGNALS)
    if (iomgr->cap->no == 0) {
        /* See Note [signal handler data access] */
        RELAXED_STORE_ALWAYS(&iomgr->shared_signals->signal_fd_w, -1);

        /* Installed signal handlers should be preserved across a fork. */
        if (!after_fork) finiUserSignals();

        close(iomgr->shared_signals->signal_fd_r);
        close(iomgr->shared_signals->signal_fd_w);
    }
#endif
    stgFree(iomgr->rfds);
    stgFree(iomgr->wfds);
#if defined(HAVE_PREEMPTION)
    closeFdWakeup(iomgr->interrupt_fd_r, iomgr->interrupt_fd_w);
#endif
}


/* Used to implement syncIOWaitReady. */
IOSubmitResult syncIOWaitReadySelectBis(CapIOManager *iomgr, StgTSO *tso,
                                        enum IOReadOrWrite rw, HsInt fd)
{
    StgAsyncIOOp *aiop;
    aiop = (StgAsyncIOOp *)allocateMightFail(iomgr->cap, sizeofW(StgAsyncIOOp));
    if (RTS_UNLIKELY(aiop == NULL)) return IOSubmitResultHeapOverflow;
    SET_HDR(aiop, &stg_ASYNCIOOP_info, iomgr->cap->r.rCCCS);
    aiop->notify.tso     = tso;
    aiop->notify_type    = NotifyTSO;
    aiop->live           = &stg_ASYNCIO_LIVE0_closure;
    tso->block_info.aiop = aiop;
    RELEASE_STORE(&tso->why_blocked, rw == IORead ? BlockedOnRead
                                                  : BlockedOnWrite);
    return asyncIOWaitReadySelectBis(iomgr, aiop, rw, fd);
}

IOSubmitResult asyncIOWaitReadySelectBis(CapIOManager *iomgr,
                                         StgAsyncIOOp *aiop,
                                         enum IOReadOrWrite rw, int fd)
{
    if (RTS_UNLIKELY(isFullClosureTable(&iomgr->aiop_table))) {
        bool ok = enlargeTables(iomgr);
        if (RTS_UNLIKELY(!ok)) return IOSubmitResultHeapOverflow;
    }

    if (RTS_UNLIKELY(!fdInSelectRange(fd))) {
        /* Synchronous error */
        aiop->outcome = IOOpOutcomeFailed;
        aiop->error   = EBADF;
        return -EBADF;
    };

    int ix = insertClosureTable(iomgr->cap, &iomgr->aiop_table, aiop);

    /* We use the aiop_table densely. */
    ASSERT(ix == sizeClosureTable(&iomgr->aiop_table) - 1);

    /* The syncIO wrapper or CMM primop filled in the notify and live fields,
     * we fill the rest.
     */
    aiop->capno     = iomgr->cap->no;
    aiop->index     = ix;
    aiop->outcome   = IOOpOutcomeInFlight;
    aiop->operation = convIOReadOrWriteToIOOpCode(rw);
    aiop->fd        = fd;

    return IOSubmitResultAsyncContinue;
}


void syncIOCancelSelectBis(CapIOManager *iomgr, StgTSO *tso)
{
    StgAsyncIOOp *aiop  = tso->block_info.aiop;
    ASSERT(aiop->notify_type == NotifyTSO);
    ASSERT(indexClosureTable(&iomgr->aiop_table, aiop->index) == aiop);
    asyncIOCancelSelectBis(iomgr, aiop);
}


void asyncIOCancelSelectBis(CapIOManager *iomgr, StgAsyncIOOp *aiop)
{
    /* We can reliably determine if the aiop is still in progress by checking
     * if the aiop_table still points to this aiop object. This is reliable
     * because each aiop is GC heap allocated, so cannot be recycled until it
     * is no longer retained by the application.
     */
    if (indexClosureTable(&iomgr->aiop_table, aiop->index) == aiop) {
        removeFromTables(iomgr, aiop->index);
        aiop->outcome = IOOpOutcomeCancelled;
        notifyIOCompletion(iomgr, aiop);
    }
}


static void notifyIOCompletion(CapIOManager *iomgr, StgAsyncIOOp *aiop)
{
    ASSERT(aiop->outcome != IOOpOutcomeInFlight);
    switch (aiop->notify_type) {
        case NotifyTSO:
        {
            /* We should be guaranteed that the tso is still on the same
             * cap because the tso was not on the run queue of any cap and
             * so is not subject to thread migration.
             */
            StgTSO *tso = aiop->notify.tso;
            ASSERT(tso->cap == iomgr->cap);

            /* Fill in the outcome and result/error on the TSO's stack frame */
            setTsoIOOpOutcome(tso, aiop->outcome, aiop->result);
            pushOnRunQueue(iomgr->cap, tso);
            RELEASE_STORE(&tso->why_blocked, NotBlocked);

            /* For the TSO case, the aiop was only reachable from the TSO
             * itself, and thus it is now no longer be reachable at all.
             */
            IF_NONMOVING_WRITE_BARRIER_ENABLED {
                updateRemembSetPushClosure(iomgr->cap, (StgClosure *)aiop);
            }
            break;
        }
        case NotifyMVar:
            barf("selectbis iomgr: MVar notification not yet supported");
            break;

        case NotifyTVar:
            barf("selectbis iomgr: TVar notification not yet supported");
            break;

        case NotifyInternal:
            barf("selectbis iomgr: notifyIOCompletion NotifyInternal");
            break;
    }
}


/* Called from poll/awaitCompletedTimeoutsOrIOSelectBis after a successful
 * select() call to process all the I/O completions.
 *
 * We match up the I/O completion notifications from the system call against
 * the pending I/O operations from the aiop_table, and use notifyIOCompletion
 * on each completed aiop.
 *
 * Returns true if the select() was interupted via iomgr->interrupt_fd_r.
 */
static bool processIOCompletions(CapIOManager *iomgr, int ncompletions)
{
    /* We want to find the intersection between the sets of ready fds returned
     * by select() and the aiop_table. Given how select() represents
     * things there's no particularly efficient way to do it.
     *
     * We just go through the whole aiop_table and look up each one in
     * the read or write fd_set to see if they completed. Note that here is
     * where we rely on the aiop_table being dense so we can iterate
     * over the entries. We can short-cut if we hit the ncompletions before
     * getting to the end of the table.
     */
    debugTrace(DEBUG_iomanager, "processIOCompletions(ncompletions = %d)",
                                ncompletions);
    ASSERT(ncompletions > 0);

    bool interrupt = false;

    int i = 0;
    while (ncompletions > 0 && i < sizeClosureTable(&iomgr->aiop_table)) {
        StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, i);
        int           fd   = aiop->fd;
        enum IOOpCode op   = aiop->operation;

        ASSERT(op == IOOpCodeWaitRead || op == IOOpCodeWaitWrite);
        ASSERT(aiop->outcome == IOOpOutcomeInFlight);

        if (op == IOOpCodeWaitRead ? FD_ISSET(fd, iomgr->rfds)
                                   : FD_ISSET(fd, iomgr->wfds)) {
            if (aiop->notify_type == NotifyInternal) {
                processSpecialFd(iomgr, aiop, &interrupt);
                ncompletions--;
                i++;
            } else {
                aiop->outcome = IOOpOutcomeSuccess;
                aiop->result  = 0;
                removeFromTables(iomgr, i);
                notifyIOCompletion(iomgr, aiop);
                ncompletions--;
            }
        } else {
            /* You'd expect incrementing the table index to be unconditional,
             * but we don't increment the index if we did process the entry,
             * because using removeFromTables means we'll move an entry from
             * the end of the table into the index i.
             */
            i++;
        }
    }
    ASSERT(ncompletions == 0);
    return interrupt;
}


static void processSpecialFd(CapIOManager *iomgr     USED_IF_PREEMPTION,
                             StgAsyncIOOp *aiop,
                             bool         *interrupt USED_IF_PREEMPTION)
{
    ASSERT(aiop->notify_type == NotifyInternal);
    enum SpecialFd special_fd_kind = aiop->internal;
    int fd USED_IF_PREEMPTION = aiop->fd;

    switch (special_fd_kind) {
#if defined(HAVE_PREEMPTION)
        case InterruptFd:
            ASSERT(fd == iomgr->interrupt_fd_r);
            collectFdWakeup(fd);
            *interrupt = true;
            debugTrace(DEBUG_iomanager,
                       "Received interrupt in selectbis I/O manager");
            break;
#endif
#if defined(RTS_USER_SIGNALS)
        /* See Note [Non-racy signal handling using the self-pipe trick] */
        case SignalFd:
            ASSERT(fd == iomgr->shared_signals->signal_fd_r);
            int sig; siginfo_t info;
            while (readSignalInfoFromPipe(&sig, &info, fd)) {
                RELAXED_ADD_ALWAYS(&iomgr->shared_signals->signals_pending, -1);
                startSignalHandler(iomgr->cap, sig, &info);
                debugTrace(DEBUG_iomanager,
                           "Dispatched signal %d in I/O manager", sig);
            }
            break;
#endif
        default:
            barf("processSpecialFd: unexpected fd kind");
    }
}


/* We would like to avoid polling if we can, but we must poll if there
 * are user aiops outstanding (not counting the internal special ones)
 * or if there are signals pending. This optimisation is only relevant
 * for polling, not for await.
 */
static inline bool mustPoll(CapIOManager *iomgr)
{
    return (sizeClosureTable(&iomgr->aiop_table) > iomgr->n_special_fds)
#if defined(RTS_USER_SIGNALS)
        || ((iomgr->cap->no == 0) &&
            RELAXED_LOAD_ALWAYS(&iomgr->shared_signals->signals_pending) > 0)
#endif
        ;
}


void pollCompletedTimeoutsOrIOSelectBis(CapIOManager *iomgr)
{
    if (!isEmptyTimeoutQueue(iomgr->timeout_queue)) {
        Time now = getMonotonicTime();
        processTimeoutCompletions(iomgr, now);
    }

    if (mustPoll(iomgr)) {
        /* Prepare to poll for I/O readiness: collect all of the fd's that
         * we're interested in.
         */
        int maxfd = collectFdSets(iomgr);

        /* Poll for I/O readiness, without waiting. */
        struct timeval tv = (struct timeval) { .tv_sec = 0, .tv_usec = 0 };
        int res = select(maxfd+1, iomgr->rfds, iomgr->wfds, NULL, &tv);
        debugTrace(DEBUG_iomanager,
                   "select(nfds = %lu, timeout = 0) = %d",
                   (unsigned long) maxfd+1, res);

        if (res == 0) {
            /* There is no I/O ready. We'll return to the scheduler. */

        } else if (res > 0) {
            int ncompletions = res;
            ASSERT(ncompletions <= sizeClosureTable(&iomgr->aiop_table));
            processIOCompletions(iomgr, ncompletions);

        } else if (errno == EBADF) {
            processBadFds(iomgr);

        } else if (errno == EINTR) {
          /* We got interrupted by a signal. This is unlikely since we asked
           * select() not to wait, but if so we'll return to the scheduler.
           */

        } else {
            reportSelectError();
        }
    }
}


bool awaitCompletedTimeoutsOrIOSelectBis(CapIOManager *iomgr)
{
    bool interrupt = false; /* got woken up via interruptIOManager */

    /* Loop until we've woken up some threads. This loop is needed because the
     * select() timing isn't accurate, we sometimes sleep for a while but not
     * long enough to wake up a thread in a threadDelay. Or we may need to
     * sleep multiple times if we need to sleep longer than the maximum timeout
     * that select() supports.
     */
    do {
        /* We do /not/ require that there be pending I/O or pending timers.
         * If there is neither, it's because the scheduler wants us to wait
         * on signals only.
         */

        Time now = getMonotonicTime();
        processTimeoutCompletions(iomgr, now);

        /* If we didn't wake any threads due to expiring timeouts, then we need
         * to wait on I/O. Or to put it another way, even if we did wake some
         * threads, we'll still poll (but not wait) for I/O. This is to ensure
         * we avoid starving threads blocked on I/O.
         */
        bool wait = emptyRunQueue(iomgr->cap);

        /* Prepare to poll for I/O readiness: collect all of the fd's that
         * we're interested in.
         */
        int maxfd = collectFdSets(iomgr);

        /* Decide if we are going to wait if no I/O is ready, either:
         * poll only, wait indefinitely, or wait until a timeout.
         */
        Time timeout = timeoutWaitTime(iomgr, wait, now);

        int nfds    = sizeClosureTable(&iomgr->aiop_table);
        int n_aiops = nfds - iomgr->n_special_fds;

        if (RTS_UNLIKELY(timeout == -1 && n_aiops == 0)) {
            /* See Note [Deadlock detection without idle GC] */
            interrupt = notifyIdleGcDeadlock();
            if (interrupt) break;
        }

#if !defined(THREADED_IDLEGC)
        /* Without threaded idle GC, select() does not get interrupted for an
         * idle GC. Instead we just limit our wait time to the idle gc delay
         * time, and if that timeout is reached then we schedule an idle GC
         * (see handleIdleGcTimeout below).
         */
        bool timeout_idlegc_delay;
        adjustTimeoutForIdleGc(&timeout, &timeout_idlegc_delay);
#endif

        /* Check for I/O readiness, possibly waiting. */
        struct timeval tv, *timeout_us = timeoutAsTimeval(timeout, &tv);
        int res = select(maxfd+1, iomgr->rfds, iomgr->wfds, NULL, timeout_us);

        debugTrace(DEBUG_iomanager,
                   "select(nfds = %d, timeout = %" FMT_Int64 " us) = %d",
                   maxfd+1, TimeToUS(timeout), res);

        if (res == 0) {
            /* Success but there is no I/O ready. This can happen either if we
             * were not blocking or were in a timed wait and the timeout
             * occurred before any I/O became ready. Either way, the do-while
             * loop condition will handle it.
             */
            ASSERT(timeout != -1);
#if !defined(THREADED_IDLEGC)
            handleIdleGcTimeout(timeout_idlegc_delay, &interrupt);
#endif

        } else if (res > 0) {
            int ncompletions = res;
            ASSERT(ncompletions <= nfds);
            interrupt = processIOCompletions(iomgr, ncompletions);
            /* We do _not_ need to check for timeouts again here. We know that
             * select() returned due to I/O being ready before the timeout. If
             * we were woken late by the OS then we may be past the first timer
             * wake time, but we do _not_ eagerly process the timer. This is
             * probably the desired behaviour for "timeout $ do someio".
             */

        } else if (errno == EINTR) {
            /* We got interrupted by a signal.
             *
             * Signals of note:
             *  + signals with a user handler: these will be delivered to us
             *    via the signal_fd_r pipe, which we handle by starting new
             *    threads, which will terminate the loop (non-empty run queue).
             *  + The backup ctl-c signal handler sets sched_state, and to avoid
             *    races, it also calls interruptIOManagerSelectBis (which causes
             *    interrupt_fd_r to become ready). We're in the EINTR case here
             *    so we know the signal arrived while we were waiting, so it is
             *    the getSchedState condition that will will terminate the loop.
             *    (If the signal arrives before the call to select then we will
             *    notice interrupt_fd_r is ready and set interrupt=true, which
             *    will terminate the loop).
             *
             * For any other interruption we will go round the do-while loop
             * again.
             */

        } else if (errno == EBADF) {
            processBadFds(iomgr);

        } else {
            reportSelectError();
        }

    } while (emptyRunQueue(iomgr->cap)
         && !interrupt
         && (getSchedState() == SCHED_RUNNING));
    return !interrupt;
}


static void reportSelectError(void)
{
    sysErrorBelch("select() failed");
    stg_exit(EXIT_FAILURE);
}


static void processBadFds(CapIOManager *iomgr)
{
    /* This is extremely tiresome. The select() call fails with EBADF if any
     * fd is invalid (usually closed), but it does not tell us which one.
     * So we have to loop through them to find the offending fd.
     *
     * This will only find the first bad fd, so the caller must cope with
     * there still being bad fds after this.
     */

    fd_set rfds, wfds;
    FD_ZERO(&rfds);
    FD_ZERO(&wfds);

    /* The special fds come first, and are never bad. */
    int  nentries = sizeClosureTable(&iomgr->aiop_table);
    for (int ix = iomgr->n_special_fds; ix < nentries; ix++) {
        StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);
        int           fd   = aiop->fd;
        enum IOOpCode op   = aiop->operation;

        ASSERT(op == IOOpCodeWaitRead || op == IOOpCodeWaitWrite);

        struct timeval tv = { .tv_sec = 0, .tv_usec = 0 };
        int res;
        if (op == IOOpCodeWaitRead) {
            FD_SET(fd, &rfds);
            res = select(fd+1, &rfds, NULL, NULL, &tv);
            FD_CLR(fd, &rfds);
        } else {
            FD_SET(fd, &wfds);
            res = select(fd+1, NULL, &wfds, NULL, &tv);
            FD_CLR(fd, &wfds);
        }
        if (res >= 0) {
            /* Not a bad fd, whether or not it is ready */
            continue;

        } else if (errno == EBADF) {
            aiop->outcome = IOOpOutcomeFailed;
            aiop->error   = EBADF;
            removeFromTables(iomgr, ix);
            notifyIOCompletion(iomgr, aiop);
            /* There is /probably/ only one bad fd at once, so we abort the
             * search here. If we are unlucky and there are several bad fds
             * then the caller will just loop round again.
             */

            return;

        } else if (errno == EINTR) {
            /* Unlikely, since we did a non-blocking select().
             * Try again with the same ix. */
            ix--;
            continue;

        } else {
            reportSelectError();
        }
    }
}


void interruptIOManagerSelectBis(CapIOManager *iomgr USED_IF_PREEMPTION)
{
#if defined(HAVE_PREEMPTION)
    sendFdWakeup(iomgr->interrupt_fd_w);
#endif
}


#if defined(RTS_USER_SIGNALS)
static void signal_handler(int sig, siginfo_t *info, void *p STG_UNUSED)
{
    int saved_errno = errno; /* We modify errno, so must save & restore */
    /* See Note [signal handler data access] */
    int signal_fd_w = RELAXED_LOAD_ALWAYS(&iomgr_shared_signals.signal_fd_w);
    if (signal_fd_w >= 0 && writeSignalInfoToPipe(sig, info, signal_fd_w)) {
        RELAXED_ADD_ALWAYS(&iomgr_shared_signals.signals_pending, 1);
        Capability *cap = getCapability(0);
        interruptCapability(cap);
    }
    errno = saved_errno;
}


int installUserSignalHandlerSelectBis(int sig, int spi, sigset_t *mask,
                                      bool nocldstop)
{
    return installSignalHandler(sig, spi, mask, nocldstop, signal_handler);
}
#endif


/* Helper function to double the size of the aiop_table.
 */
static bool enlargeTables(CapIOManager *iomgr)
{
    int oldcapacity = capacityClosureTable(&iomgr->aiop_table);
    int newcapacity = (oldcapacity == 0) ? 1 : (oldcapacity * 2);

    bool ok = enlargeClosureTable(iomgr->cap, &iomgr->aiop_table, newcapacity);
    if (RTS_UNLIKELY(!ok)) return false;

    return true;
}


/* Remove from the completion table, preserving compactness.
 */
static void removeFromTables(CapIOManager *iomgr, int ix)
{
    int ix_from; int ix_to;
    removeCompactClosureTable(iomgr->cap, &iomgr->aiop_table, ix,
                              &ix_from, &ix_to);
    if (ix_to != ix_from) {
        StgAsyncIOOp *aiop_to = indexClosureTable(&iomgr->aiop_table, ix_to);
        aiop_to->index = ix_to;
    }
}

/* In preparation for calling select(), set the iomgr->rfds and iomgr->wfds
 * sets based on the pending I/O ops iomgr->aiop_table.
 *
 * Returns the maximum fd in the two sets (since select() needs this).
 */
static int collectFdSets(CapIOManager *iomgr)
{
    int maxfd    = -1;
    int nentries = sizeClosureTable(&iomgr->aiop_table);

    /* In principle we could optimise this slightly by not resetting the
     * whole of each fdset, by assuming that select() does not modify
     * entries above maxfd. This is probably not worth doing however, since
     * this I/O manager is supposed to be portable and is expected to be slow.
     */
    FD_ZERO(iomgr->rfds);
    FD_ZERO(iomgr->wfds);

    for (int ix = 0; ix < nentries; ix++) {
        StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);
        int           fd   = aiop->fd;
        enum IOOpCode op   = aiop->operation;

        ASSERT(op == IOOpCodeWaitRead || op == IOOpCodeWaitWrite);
        ASSERT(fdInSelectRange(fd)); // Checked in asyncIOWaitReadySelectBis

        if (op == IOOpCodeWaitRead) {
            FD_SET(fd, iomgr->rfds);
        } else {
            FD_SET(fd, iomgr->wfds);
        }
        maxfd = (fd > maxfd) ? fd : maxfd;
    }
    return maxfd;
}


/* Helper function to check if the fd is within range for select().
 */
static bool fdInSelectRange(int fd)
{
    /* On older FreeBSDs, FD_SETSIZE is unsigned. Cast it to signed int
     * in order to switch off the 'comparison between signed and
     * unsigned error message
     * Newer versions of FreeBSD have switched to unsigned int:
     *   https://github.com/freebsd/freebsd/commit/12ae7f74a071f0439763986026525094a7032dfd
     *   http://fa.freebsd.cvs-all.narkive.com/bCWNHbaC/svn-commit-r265051-head-sys-sys
     * So the (int) cast should be removed across the code base once
     * GHC requires a version of FreeBSD that has that change in it.
     */
    return ((fd >= 0) && (fd < (int)FD_SETSIZE));
    /* TODO: on several platforms, it is possible to use a larger fd set size.
       For example on OSX:
       https://code.saghul.net/2016/05/libuv-internals-the-osx-select2-trick/
       And probably similar on other platforms. It basically amounts to looking
       through the representation abstraction of fd_set and to know that it is
       indeed a bit set, and then we can simply allocate it and manipulte it
       ourselves. We could do this, dynamically (re-)allocate the size.
     */
}

#endif /* IOMGR_ENABLED_SELECTBIS */
