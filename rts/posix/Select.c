/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 1995-2002
 *
 * Support for concurrent non-blocking I/O and thread waiting in the
 * non-threaded RTS.  In the threaded RTS, this file is not used at
 * all, instead we use the IO manager thread implemented in Haskell in
 * the base package.
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"

#include "Schedule.h"
#include "Prelude.h"
#include "RtsUtils.h"
#include "Capability.h"
#include "Select.h"
#include "IOManagerInternals.h"
#include "UserSignals.h"
#include "Stats.h"
#include "GetTime.h"
#include "FdWakeup.h"
#include "Timeout.h"

# if defined(HAVE_SYS_SELECT_H)
#  include <sys/select.h>
# endif

# if defined(HAVE_SYS_TYPES_H)
#  include <sys/types.h>
# endif

#include <errno.h>
#include <string.h>
#include <unistd.h>

#if defined(IOMGR_ENABLED_SELECT)

// The target time for a threadDelay is stored in a one-word quantity
// in the TSO (tso->block_info.target).  On a 32-bit machine we
// therefore can't afford to use nanosecond resolution because it
// would overflow too quickly, so instead we use millisecond
// resolution.

#if SIZEOF_VOID_P == 4
#define LowResTimeToTime(t)          (USToTime((t) * 1000))
#define TimeToLowResTimeRoundDown(t) ((LowResTime)(TimeToUS(t) / 1000))
#define TimeToLowResTimeRoundUp(t)   ((TimeToUS(t) + 1000-1) / 1000)
#else
#define LowResTimeToTime(t) (t)
#define TimeToLowResTimeRoundDown(t) (t)
#define TimeToLowResTimeRoundUp(t)   (t)
#endif

#if defined(RTS_USER_SIGNALS)
static void startPendingSignalHandlers(Capability *cap);
#endif

void initCapabilityIOManagerSelect(CapIOManager *iomgr, bool after_fork)
{
    iomgr->blocked_queue_hd = END_TSO_QUEUE;
    iomgr->blocked_queue_tl = END_TSO_QUEUE;
    iomgr->sleeping_queue   = END_TSO_QUEUE;

#if defined(HAVE_PREEMPTION)
    newFdWakeup(&iomgr->interrupt_fd_r, &iomgr->interrupt_fd_w);

    /* Would never happen in a standalone process, but could plausibly happen
     * if the RTS is used within another process that already has many open fds.
     */
    if (iomgr->interrupt_fd_r < 0 || iomgr->interrupt_fd_r >= (int)FD_SETSIZE ||
        iomgr->interrupt_fd_w < 0 || iomgr->interrupt_fd_w >= (int)FD_SETSIZE) {
        barf("initCapabilityIOManagerSelect: fds out of select range");
    }
#endif
#if defined(RTS_USER_SIGNALS)
    if (!after_fork) initUserSignals();
#endif
}

void freeCapabilityIOManagerSelect(CapIOManager *iomgr USED_IF_PREEMPTION,
                                   bool after_fork)
{
#if defined(RTS_USER_SIGNALS)
    if (!after_fork) finiUserSignals();
#endif
#if defined(HAVE_PREEMPTION)
    closeFdWakeup(iomgr->interrupt_fd_r, iomgr->interrupt_fd_w);
#endif
}

void interruptIOManagerSelect(CapIOManager *iomgr USED_IF_PREEMPTION)
{
#if defined(HAVE_PREEMPTION)
    sendFdWakeup(iomgr->interrupt_fd_w);
#endif
}

/*
 * Return the time since the program started, in LowResTime,
 * rounded down.
 */
static LowResTime getLowResTimeOfDay(void)
{
    return TimeToLowResTimeRoundDown(getMonotonicTime());
}

/*
 * For a given microsecond delay, return the target time in LowResTime.
 */
LowResTime getDelayTarget (HsInt us)
{
    Time elapsed;
    elapsed = getMonotonicTime();

    // If the desired target would be larger than the maximum Time,
    // default to the maximum Time. (#7087)
    if (us > TimeToUS(TIME_MAX - elapsed)) {
        return TimeToLowResTimeRoundDown(TIME_MAX);
    } else {
        // round up the target time, because we never want to sleep *less*
        // than the desired amount.
        return TimeToLowResTimeRoundUp(elapsed + USToTime(us));
    }
}

/* There's a clever trick here to avoid problems when the time wraps
 * around.  Since our maximum delay is smaller than 31 bits of ticks
 * (it's actually 31 bits of microseconds), we can safely check
 * whether a timer has expired even if our timer will wrap around
 * before the target is reached, using the following formula:
 *
 *        (int)((uint)current_time - (uint)target_time) < 0
 *
 * if this is true, then our time has expired.
 * (idea due to Andy Gill).
 */
static bool wakeUpSleepingThreads (CapIOManager *iomgr, LowResTime now)
{
    StgTSO *tso;
    bool flag = false;

    while (iomgr->sleeping_queue != END_TSO_QUEUE) {
        tso = iomgr->sleeping_queue;
        if (((long)now - (long)tso->block_info.target) < 0) {
            break;
        }
        iomgr->sleeping_queue = tso->_link;
        IF_DEBUG(scheduler, debugBelch("Waking up sleeping thread %"
                                       FMT_StgThreadID "\n", tso->id));
        pushOnRunQueue(iomgr->cap,tso);
        RELEASE_STORE(&tso->why_blocked, NotBlocked);
        flag = true;
    }
    return flag;
}

static void STG_NORETURN
fdOutOfRange (int fd)
{
    errorBelch("file descriptor %d out of range for select (0--%d).\n"
               "Recompile with -threaded to work around this.",
               fd, (int)FD_SETSIZE);
    stg_exit(EXIT_FAILURE);
}

/*
 * State of individual file descriptor after a 'select()' poll.
 */
enum FdState {
    RTS_FD_IS_READY = 0,
    RTS_FD_IS_BLOCKING,
    RTS_FD_IS_INVALID,
};

static enum FdState fdPollReadState (int fd)
{
    int r;
    fd_set rfd;
    struct timeval now;

    FD_ZERO(&rfd);
    FD_SET(fd, &rfd);

    /* only poll */
    now.tv_sec  = 0;
    now.tv_usec = 0;
    for (;;)
    {
        r = select(fd+1, &rfd, NULL, NULL, &now);
        /* the descriptor is sane */
        if (r != -1)
            break;

        switch (errno)
        {
            case EBADF: return RTS_FD_IS_INVALID;
            case EINTR: continue;
            default:
                sysErrorBelch("select");
                stg_exit(EXIT_FAILURE);
        }
    }

    if (r == 0)
        return RTS_FD_IS_BLOCKING;
    else
        return RTS_FD_IS_READY;
}

static enum FdState fdPollWriteState (int fd)
{
    int r;
    fd_set wfd;
    struct timeval now;

    FD_ZERO(&wfd);
    FD_SET(fd, &wfd);

    /* only poll */
    now.tv_sec  = 0;
    now.tv_usec = 0;
    for (;;)
    {
        r = select(fd+1, NULL, &wfd, NULL, &now);
        /* the descriptor is sane */
        if (r != -1)
            break;

        switch (errno)
        {
            case EBADF: return RTS_FD_IS_INVALID;
            case EINTR: continue;
            default:
                sysErrorBelch("select");
                stg_exit(EXIT_FAILURE);
        }
    }

    if (r == 0)
        return RTS_FD_IS_BLOCKING;
    else
        return RTS_FD_IS_READY;
}

/* Argument 'wait' says whether to wait for I/O to become available,
 * or whether to just check and return immediately.  If there are
 * other threads ready to run, we normally do the non-waiting variety,
 * otherwise we wait (see Schedule.c).
 *
 * SMP note: must be called with sched_mutex locked.
 *
 * Windows: select only works on sockets, so this doesn't really work,
 * though it makes things better than before. MsgWaitForMultipleObjects
 * should really be used, though it only seems to work for read handles,
 * not write handles.
 *
 */
bool
awaitCompletedTimeoutsOrIOSelect(CapIOManager *iomgr, bool wait)
{
    StgTSO *tso, *prev, *next;
    fd_set rfd,wfd;
    int numFound;
    int maxfd = -1;
    bool seen_bad_fd = false;
    struct timeval tv, *ptv;
    LowResTime now;
    bool interrupt = false; /* got interrupted up via interruptIOManager */

    IF_DEBUG(scheduler,
             debugBelch("scheduler: checking for threads blocked on I/O");
             if (wait) {
                 debugBelch(" (waiting)");
             }
             debugBelch("\n");
             );

    /* loop until we've woken up some threads.  This loop is needed
     * because the select timing isn't accurate, we sometimes sleep
     * for a while but not long enough to wake up a thread in
     * a threadDelay.
     */
    do {

      now = getLowResTimeOfDay();
      wakeUpSleepingThreads(iomgr, now);
#if defined(RTS_USER_SIGNALS)
      startPendingSignalHandlers(iomgr->cap);
#endif
      /* If either of the above (checking for timers or signal) caused threads
       * to be started (or if the run queue was non-empty in the first place),
       * then poll for I/O but don't block waiting.
       */
      if (!emptyRunQueue(iomgr->cap)) {
          wait = false;
      }

      /*
       * Collect all of the fd's that we're interested in
       */
      FD_ZERO(&rfd);
      FD_ZERO(&wfd);

#if defined(HAVE_PREEMPTION)
      /* We're always interested in our interrupt fd */
      {
          int fd = iomgr->interrupt_fd_r;
          maxfd = (fd > maxfd) ? fd : maxfd;
          ASSERT(fd >= 0 && fd < (int)FD_SETSIZE); // checked during init
          FD_SET(fd, &rfd);
      }
#endif

      for(tso = iomgr->blocked_queue_hd;
          tso != END_TSO_QUEUE;
          tso = next) {
        next = tso->_link;

      /* On older FreeBSDs, FD_SETSIZE is unsigned. Cast it to signed int
       * in order to switch off the 'comparison between signed and
       * unsigned error message
       * Newer versions of FreeBSD have switched to unsigned int:
       *   https://github.com/freebsd/freebsd/commit/12ae7f74a071f0439763986026525094a7032dfd
       *   http://fa.freebsd.cvs-all.narkive.com/bCWNHbaC/svn-commit-r265051-head-sys-sys
       * So the (int) cast should be removed across the code base once
       * GHC requires a version of FreeBSD that has that change in it.
       */
        switch (UntagWhyBlocked(ACQUIRE_LOAD(&tso->why_blocked))) {
        case BlockedOnRead:
          {
            int fd = tso->block_info.fd;
            if ((fd >= (int)FD_SETSIZE) || (fd < 0)) {
                fdOutOfRange(fd);
            }
            maxfd = (fd > maxfd) ? fd : maxfd;
            FD_SET(fd, &rfd);
            continue;
          }

        case BlockedOnWrite:
          {
            int fd = tso->block_info.fd;
            if ((fd >= (int)FD_SETSIZE) || (fd < 0)) {
                fdOutOfRange(fd);
            }
            maxfd = (fd > maxfd) ? fd : maxfd;
            FD_SET(fd, &wfd);
            continue;
          }

        default:
          barf("AwaitEvent");
        }
      }

      Time timeout;
      if (!wait) {
          // just poll
          timeout = 0;
      } else if (iomgr->sleeping_queue != END_TSO_QUEUE) {
          timeout =
              LowResTimeToTime(iomgr->sleeping_queue->block_info.target - now);
      } else {
          timeout = -1;
      }

      if (RTS_UNLIKELY(timeout == -1 &&
                       iomgr->blocked_queue_hd == END_TSO_QUEUE)) {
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

      /* Check for any interesting events */

      ptv = timeoutAsTimeval(timeout, &tv);
      while ((numFound = select(maxfd+1, &rfd, &wfd, NULL, ptv)) < 0) {
          if (errno != EINTR) {
            if ( errno == EBADF ) {
                seen_bad_fd = true;
                break;
            } else {
                sysErrorBelch("select");
                stg_exit(EXIT_FAILURE);
            }
          }

#if defined(RTS_USER_SIGNALS)
          /* Start any corresponding user signal handlers. If any, the run
           * queue will become non-empty and we will drop out of the loop.
           */
          startPendingSignalHandlers(iomgr->cap);
#endif

          /* we were interrupted, return to the scheduler immediately.
           */
          if (getSchedState() >= SCHED_INTERRUPTING) {
              return true; /* still hold the lock */
          }

          /* check for threads that need waking up
           */
          wakeUpSleepingThreads(iomgr, getLowResTimeOfDay());

          /* If new runnable threads have arrived, stop waiting for
           * I/O and run them.
           */
          if (!emptyRunQueue(iomgr->cap)) {
              return true; /* still hold the lock */
          }
      }

#if !defined(THREADED_IDLEGC)
      if (numFound == 0) handleIdleGcTimeout(timeout_idlegc_delay, &interrupt);
#endif

#if defined(HAVE_PREEMPTION)
      /* If the interrupt_fd_r is ready, collect it */
      if (FD_ISSET(iomgr->interrupt_fd_r, &rfd)) {
          collectFdWakeup(iomgr->interrupt_fd_r);
          interrupt = true;
          debugTrace(DEBUG_iomanager, "Received interrupt in select I/O manager");
      }
#endif

      /* Step through the waiting queue, unblocking every thread that now has
       * a file descriptor in a ready state.
       */

      prev = NULL;
      {
          /*
           * The queue is being rebuilt in this loop:
           * 'blocked_queue_hd' will contain already
           * traversed blocked TSOs. As a result you
           * can't use functions accessing 'blocked_queue_hd'.
           */
          for(tso = iomgr->blocked_queue_hd;
              tso != END_TSO_QUEUE;
              tso = next) {
              next = tso->_link;
              int fd;
              enum FdState fd_state = RTS_FD_IS_BLOCKING;

              switch (UntagWhyBlocked(ACQUIRE_LOAD(&tso->why_blocked))) {
              case BlockedOnRead:
                  fd = tso->block_info.fd;

                  if (seen_bad_fd) {
                      fd_state = fdPollReadState (fd);
                  } else if (FD_ISSET(fd, &rfd)) {
                      fd_state = RTS_FD_IS_READY;
                  }
                  break;
              case BlockedOnWrite:
                  fd = tso->block_info.fd;

                  if (seen_bad_fd) {
                      fd_state = fdPollWriteState (fd);
                  } else if (FD_ISSET(fd, &wfd)) {
                      fd_state = RTS_FD_IS_READY;
                  }
                  break;
              default:
                  barf("awaitCompletedTimeoutsOrIOSelect");
              }

              switch (fd_state) {
              case RTS_FD_IS_INVALID:
                  /*
                   * Don't let RTS loop on such descriptors,
                   * pass an IOError to blocked threads (#4934)
                   */
                  IF_DEBUG(scheduler,
                      debugBelch("Killing blocked thread %" FMT_StgThreadID
                                 " on bad fd=%i\n", tso->id, fd));

                  /* Fill in the outcome and error on the TSO's stack frame */
                  setTsoIOOpOutcome(tso, IOOpOutcomeFailed, EBADF);
                  pushOnRunQueue(iomgr->cap,tso);
                  RELEASE_STORE(&tso->why_blocked, NotBlocked);
                  break;
              case RTS_FD_IS_READY:
                  IF_DEBUG(scheduler,
                      debugBelch("Waking up blocked thread %" FMT_StgThreadID "\n",
                                 tso->id));
                 /* Fill in the outcome and result on the TSO's stack frame */
                  setTsoIOOpOutcome(tso, IOOpOutcomeSuccess, 0);
                  pushOnRunQueue(iomgr->cap,tso);
                  RELEASE_STORE(&tso->why_blocked, NotBlocked);
                  break;
              case RTS_FD_IS_BLOCKING:
                  if (prev == NULL)
                      iomgr->blocked_queue_hd = tso;
                  else
                      setTSOLink(iomgr->cap, prev, tso);
                  prev = tso;
                  break;
              }
          }

          if (prev == NULL)
              iomgr->blocked_queue_hd =
                iomgr->blocked_queue_tl = END_TSO_QUEUE;
          else {
              prev->_link = END_TSO_QUEUE;
              iomgr->blocked_queue_tl = prev;
          }
      }

    } while (wait && getSchedState() == SCHED_RUNNING
                  && emptyRunQueue(iomgr->cap)
                  && !interrupt);
    return !interrupt;
}


#if defined(RTS_USER_SIGNALS)
/* -----------------------------------------------------------------------------
 * Low-level signal handler
 *
 * Places the requested handler on a stack of pending handlers to be
 * started up at the next context switch.
 * -------------------------------------------------------------------------- */

#define N_PENDING_HANDLERS 16

static siginfo_t pending_handler_buf[N_PENDING_HANDLERS];
static siginfo_t *next_pending_handler = pending_handler_buf;

static void
signal_handler(int sig STG_UNUSED, siginfo_t *info, void *p STG_UNUSED)
{

    /* Can't call allocate from here.  Probably can't call malloc
       either.  However, we have to schedule a new thread somehow.

       It's probably ok to request a context switch and allow the
       scheduler to  start the handler thread, but how do we
       communicate this to the scheduler?

       We need some kind of locking, but with low overhead (i.e. no
       blocking signals every time around the scheduler).

       Signal Handlers are atomic (i.e. they can't be interrupted), and
       we can make use of this.  We just need to make sure the
       critical section of the scheduler can't be interrupted - the
       only way to do this is to block signals.  However, we can lower
       the overhead by only blocking signals when there are any
       handlers to run, i.e. the set of pending handlers is
       non-empty.
    */

    /* We use a stack to store the pending signals.  We can't
       dynamically grow this since we can't allocate any memory from
       within a signal handler.

       Hence unfortunately we have to bomb out if the buffer
       overflows.  It might be acceptable to carry on in certain
       circumstances, depending on the signal.
    */

    memcpy(next_pending_handler, info, sizeof(siginfo_t));

    next_pending_handler++;

    // stack full?
    if (next_pending_handler == &pending_handler_buf[N_PENDING_HANDLERS]) {
        /* Everything here must be signal safe. Hence low level style of
         * printing error message and use of _exit over stg_exit.
         */
        char * msg = "too many pending signals\n";
        int r STG_UNUSED = write(2, msg, strlen(msg));
        _exit(EXIT_FAILURE);
    }

    interruptCapability(&MainCapability);

}

int installUserSignalHandlerSelect(int sig, int spi, sigset_t *mask,
                                   bool nocldstop)
{
    return installSignalHandler(sig, spi, mask, nocldstop, signal_handler);
}

static void startPendingSignalHandlers(Capability *cap)
{
    if (next_pending_handler == pending_handler_buf) return;

    // Temporarily mask all signals to stop the signal_handler from mutating
    // next_pending_handler and pending_handler_buf while we are looking at
    // and modifying them.
    static sigset_t maskSignals, savedSignals;
    sigfillset(&maskSignals);
    pthread_sigmask(SIG_SETMASK, &maskSignals, &savedSignals);

    while (next_pending_handler != pending_handler_buf) {

        next_pending_handler--;

        siginfo_t *info = next_pending_handler;
        int        sig  = info->si_signo;
        startSignalHandler(cap, sig, info);

        // It's possible by the time the signal handler runs that the handler
        // has changed: runHandler will run whatever handler is set at the
        // time (or none).
    }

    // Restore the signal mask.
    pthread_sigmask(SIG_SETMASK, &savedSignals, NULL);
}
#endif

#endif /* IOMGR_ENABLED_SELECT */
