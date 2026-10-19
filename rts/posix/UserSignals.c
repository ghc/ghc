/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1998-2005
 *
 * Signal processing / handling.
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"

#if defined(RTS_USER_SIGNALS)

#include "UserSignals.h"
#include "RtsUtils.h"
#include "Schedule.h"
#include "Prelude.h"
#include "ThreadLabels.h"

#include <unistd.h>
#include <limits.h>
#include <string.h>

/* -----------------------------------------------------------------------------
 * The table of signal handlers
 * -------------------------------------------------------------------------- */

/* SUP: The type of handlers is a little bit, well, doubtful... */
static StgInt *signal_handlers = NULL; /* Dynamically grown array of
                                          signal handlers */
static StgInt nHandlers = 0;           /* Size of handlers array */

/* The userSignals set is used to keep track of the signals we have
 * installed handlers for, so we can reset them on shutdown. We use
 * userSignals_max to help us iterate over the userSignals set.
 */
static sigset_t userSignals;
static int      userSignals_max;

/* Per thread, since the process library calls blockUserSignals and
 * unblockUserSignals around fork, maybe from several threads at once.
 */
static __thread sigset_t savedSignals;

#if defined(THREADED_RTS)
static Mutex sig_mutex; // protects signal_handlers, nHandlers, userSignals
#endif

/* -----------------------------------------------------------------------------
 * Initialisation / deinitialisation
 * -------------------------------------------------------------------------- */

void
initUserSignals(void)
{
    sigemptyset(&userSignals);
    userSignals_max = 0;
#if defined(THREADED_RTS)
    initMutex(&sig_mutex);
#endif
}

static void resetUserSignalHandlers(void);

void finiUserSignals(void)
{
    resetUserSignalHandlers();
    if (signal_handlers != NULL) {
        stgFree(signal_handlers);
        signal_handlers = NULL;
        nHandlers = 0;
    }
#if defined(THREADED_RTS)
    closeMutex(&sig_mutex);
#endif
};

/* -----------------------------------------------------------------------------
 * Allocate/resize the table of signal handlers.
 * -------------------------------------------------------------------------- */

static void
more_handlers(int sig)
{
    StgInt i;

    if (sig < nHandlers)
        return;

    if (signal_handlers == NULL)
        signal_handlers = (StgInt *)stgMallocBytes((sig + 1) * sizeof(StgInt),
                                                   "more_handlers");
    else
        signal_handlers = (StgInt *)stgReallocBytes(signal_handlers,
                                                    (sig + 1) * sizeof(StgInt),
                                                    "more_handlers");

    for(i = nHandlers; i <= sig; i++)
        // Fill in the new slots with default actions
        signal_handlers[i] = STG_SIG_DFL;

    nHandlers = sig + 1;
}

/* -----------------------------------------------------------------------------
 * Blocking/Unblocking of the user signals
 * -------------------------------------------------------------------------- */

void
blockUserSignals(void)
{
    ACQUIRE_LOCK(&sig_mutex);
    sigset_t signals = userSignals;
    RELEASE_LOCK(&sig_mutex);
    pthread_sigmask(SIG_BLOCK, &signals, &savedSignals);
}

void
unblockUserSignals(void)
{
    pthread_sigmask(SIG_SETMASK, &savedSignals, NULL);
}

/* -----------------------------------------------------------------------------
 * Install a Haskell signal handler.
 *
 * We should really do this in Haskell in GHC.Conc, and share the
 * signal_handlers array with the one there.
 *
 * -------------------------------------------------------------------------- */

int
installSignalHandler(int sig, int spi, sigset_t *mask, bool nocldstop,
                     SignalHandler signal_handler)
{
    ACQUIRE_LOCK(&sig_mutex);

    // Use sigaddset as a way to validate the signal number.
    // We do not use the resulting signal set.
    {
        sigset_t signals;
        sigemptyset(&signals);
        if (sig < 0 || sigaddset(&signals, sig)) {
            RELEASE_LOCK(&sig_mutex);
            return STG_SIG_ERR;
        }
    }

    more_handlers(sig);

    StgInt previous_spi = signal_handlers[sig];

    struct sigaction action;
    memset(&action, 0, sizeof(struct sigaction));
    action.sa_flags = 0;

    switch(spi) {
    case STG_SIG_IGN:
        action.sa_handler = SIG_IGN;
        break;

    case STG_SIG_DFL:
        action.sa_handler = SIG_DFL;
        break;

    case STG_SIG_RST:
        action.sa_flags |= SA_RESETHAND;
        /* fall through */
    case STG_SIG_HAN:
        action.sa_sigaction = signal_handler;
        action.sa_flags |= SA_SIGINFO;
        break;

    default:
        barf("stg_sig_install: bad spi");
    }

    if (mask != NULL) {
        action.sa_mask = *mask;
    } else {
        sigemptyset(&action.sa_mask);
    }

    action.sa_flags |= sig == SIGCHLD && nocldstop ? SA_NOCLDSTOP : 0;

    if (sigaction(sig, &action, NULL)) {
        errorBelch("sigaction");
        RELEASE_LOCK(&sig_mutex);
        return STG_SIG_ERR;
    }

    signal_handlers[sig] = spi;

    switch(spi) {
    case STG_SIG_RST:
    case STG_SIG_HAN:
        sigaddset(&userSignals, sig);
        userSignals_max = stg_max(userSignals_max, sig);
        break;

    default:
        sigdelset(&userSignals, sig);
        break;
    }

    RELEASE_LOCK(&sig_mutex);
    return previous_spi;
}

/* -----------------------------------------------------------------------------
 * Reset all previously installed Haskell signal handlers
 * -------------------------------------------------------------------------- */

static void resetUserSignalHandlers(void)
{
    ACQUIRE_LOCK(&sig_mutex);

    struct sigaction action;

    action.sa_handler = SIG_DFL;
    sigemptyset(&action.sa_mask);
    action.sa_flags = 0;

    /* There is apparently no portable way to iterate over all signals
     * in a sigset_t. So we rely on userSignals_max being set above
     * whenever a signal is successfully installed. This gives us an
     * upper bound, and we use sigismember for precision.
     */
    for (int sig = 1; sig < userSignals_max+1; sig++) {
        if (sigismember(&userSignals, sig)) {
            sigaction(sig, &action, NULL);
        }
    }
    /* Technically, this doesn't restore the signals state to that prior to
     * starting the RTS (e.g. if the RTS is hosted within another program).
     * It simply restores all installed handlers to their default action.
     * To fully restore the state we would need to stash it somewhere, and
     * then restore it here.
     */

    RELEASE_LOCK(&sig_mutex);
}

/* -----------------------------------------------------------------------------
 * Creating new threads for signal handlers.
 * -------------------------------------------------------------------------- */

void startSignalHandler(Capability *cap, int sig, siginfo_t *info)
{
    /* Allocate a copy. This is freed by runHandler. */
    // TODO: this could be improved to use a GC'd pinned byte array, but this
    // would need coordination with the unix library.
    siginfo_t *info_copy = stgMallocBytes(sizeof(siginfo_t), "startSignalHandler");
    *info_copy = *info;

    /* The info structure can be zero on solaris. So at least set the signo. */
    info_copy->si_signo = sig;

    debugTrace(DEBUG_iomanager,
               "Handling pending signal, no %d", info_copy->si_signo);

    StgTSO *t =
        createIOThread(cap,
                       RtsFlags.GcFlags.initialStkSize,
                       rts_apply(cap,
                                 rts_apply(cap,
                                           runHandlersPtr_closure,
                                           rts_mkPtr(cap, info_copy)),
                                 rts_mkInt(cap, info_copy->si_signo)));
    scheduleThread(cap, t);
    setThreadLabel(cap, t, "signal handler thread");
}

/* Note [Non-racy signal handling using the self-pipe trick]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 *
 * Reliably picking up unix/posix signals promptly is surprisingly tricky!
 * The standard problem is that there is a race between signal delivery and
 * waiting/blocking in something like select/poll/epoll_wait. The problem is
 * that if one checks for a signal having been delivered (e.g. by looking at a
 * shared variable set by the signal handler) just before calling select/poll
 * then there's a time window between that point and calling select/poll when
 * a signal could be delivered and then not noticed until select/poll returns.
 * Once we've called select/poll then it can return EINTR upon signal arrival,
 * but the window before remains a problem.
 *
 * One solution is to use pselect/ppoll: mask signals, then do a final check
 * for signals having been delivered, then call pselect/ppoll to unmask
 * signals (atomically) for the duration of the wait. This is fine in a single
 * threaded process. In a multi-threaded process, masking signals doesn't work.
 * See Note [pthread_sigmask and the ineffectiveness of masking signals].
 *
 * The standard solution is the "self-pipe trick" where the low level signal
 * handler writes the signal info into a pipe, and poll/select monitors that
 * pipe. This neatly eliminates the window where signals could be missed. If
 * the signal arrives before calling poll/select then the pipe is readable and
 * poll/select will return. If the signal arrives during the poll/select call
 * then they will return with EINTR.
 *
 * In the RTS context, this is done by the I/O managers: the in-RTS ones use
 * newNonBlockingPipe on startup, have their low level signal handler use
 * writeSignalInfoToPipe, and when the I/O manager finds the other end of the
 * pipe is readable then it calls readSignalInfoFromPipe, and can then use
 * startSignalHandler.
 *
 * The in-Haskell MIO I/O manager does essentially the same.
 *
 * See issue #27540.
 *
 * Note that shutting down the signal handler and closing the pipe is also
 * frought with race conditions. See Note [signal handler data access].
 */

/* Write the signal number and siginfo into the given fd (which is
 * typically a pipe in non-blocking mode).
 *
 * Returns false if the write failed.
 *
 * This must be safe to call from posix signal handlers, which means only using
 * other signal safe functions.
 */
bool writeSignalInfoToPipe(int sig, siginfo_t *info, int fd)
{
    StgWord8 buf[sizeof(siginfo_t) + 1];

    buf[0] = sig;
    if (info) {
        memcpy(buf+1, info, sizeof(siginfo_t));
    } else {
        // info may be NULL on Solaris (see #3790)
        memset(buf+1, 0, sizeof(siginfo_t));
    }

    int r = write(fd, buf, sizeof(siginfo_t)+1);
    /* We rely on the POSIX.1 guarantee that writes less than PIPE_BUF are
     * atomic (even for non-blocking pipes): it will write all or none, but
     * never partial (e.g. whatever fits into the pipe buffer). A write failure
     * here should mean the pipe was full, and we'll loose this signal.There's
     * nothing we can do about dropping the signal, and in a signal handler
     * context we can't call any of our logging functions like errorBelch.
     */
    return r == sizeof(siginfo_t)+1;
}

bool readSignalInfoFromPipe(int *sig, siginfo_t *info, int fd)
{
    /* We rely on the POSIX guarantee that writes less than PIPE_BUF are
     * atomic. Our message sizes really should be a lot less than PIPE_BUF. */
    ASSERT(sizeof(siginfo_t)+1 <= PIPE_BUF);

    StgWord8 buf[sizeof(siginfo_t) + 1];

    int r = read(fd, buf, sizeof(siginfo_t)+1);
    if (r < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) return false;
    CHECK(r == sizeof(siginfo_t)+1);
    *sig = (int) buf[0];
    memcpy(info, buf+1, sizeof(siginfo_t));
    return true;
}

#endif
