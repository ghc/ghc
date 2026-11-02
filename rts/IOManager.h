/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 1998-2020
 *
 * Prototypes for functions in IOManager.c and elsewhere
 *
 * Hooks for the I/O subsystem(s) that are called from other parts of the RTS.
 *
 * There are several different I/O subsystem implementations (aka I/O managers),
 * for different platforms (notably Windows vs others), and for the threaded vs
 * non-threaded RTS. These implementations all need hooks into other parts of
 * the RTS, such as startup/shutdown, the scheduler and other special features.
 *
 * To keep things comprehensible, all the hooks used by all the different I/O
 * subsystem implementations are centralised here. Not all implementations use
 * all hooks.
 *
 * I/O manager are responsible for:
 * - threads waiting on I/O
 * - threads waiting on timeouts
 * - signals (unix, and win32 console) starting handlers
 *
 * -------------------------------------------------------------------------*/

#pragma once

#include "Capability.h"
#include "sm/GC.h" // for evac_fn

/* First we have symbols that are exported from the RTS. These are part of an
 * interface between the RTS and the ghc-internal library but are not part of
 * the RTS external API, and hence are not part of the installed public
 * rts/include headers.
 *
 * These have to be defined before the #include "BeginPrivate.h", which makes
 * all the subsequent symbols local to the shared lib.
 *
 * The exported symbols here must also have entries in RtsSymbols.c
 */


/* IOManagerFeatures is a bitset of features supported by an I/O manager, and
 * rts_IOManagerFeatures is a global variable of this type for the currently
 * selected I/O manager. This allows other code in the RTS and in libraries
 * (mostly ghc-internal and base) to do things conditionally on I/O manager
 * features.
 *
 * Historically such code was conditional on hard-coded assumptions about
 * which I/O manager is available for particular platforms or RTS ways.
 * For example, historically a lot of code has been conditional on whether
 * the RTS way was threaded or non-threaded, as a proxy for whether the I/O
 * manager is in Haskell or in the RTS, respectively, because historically each implied the
 * other. This can instead now be done conditionally on the I/O manager
 * feature IOMgrInRTS.
 */
enum IOManagerFeatures {
    /* This means that the I/O manager is implemented within the RTS. The
     * inverse is that it is implemented in Haskell. Interaction with an in-RTS
     * I/O manager should be via the appropriate primops, while interaction
     * with in-Haskell I/O managers can be done by normal library calls.
     *
     * In principle this is independent of the RTS threaded/non-threaded way:
     * neither implies the other. This is intended to allow for using in-RTS
     * I/O managers in the threaded or non-threaded RTS.
     */
    IOMgrInRTS = 1u << 0,

    /* This means that the I/O manager uses the Win32 API's HANDLE type to
     * refer to open files. The inverse is that it uses Posix style fds.
     * This is always false on Posix platforms, while on Windows it is true
     * for some but not all of the Windows I/O manager implementations.
     */
    IOMgrUsesHANDLEs = 1u << 1,

    /* As we go along, we will add more feature bits here.
     Examples include:
       - supports non-blocking + readiness notification
       - supports async file reads/writes
       - prefer socket async read/write or non-blocking + readiness
       - supports async socket ops (connect, accept etc)
       - supports async file/dir ops (file open, stat)
       - supports direct/unbuffered I/O ?
       - supports file io at arbitrary offsets
     */

     /* Used internally during startup to assert that the features are
      * intentionally set. It should otherwise never be observed. */
     IOMgrNotInitialised = 1u << 31

     /* If we need more feature bits, switch to StgWord64 */
};

/* Exported global var that is shared with the I/O code in the ghc-internal
 * library to tell us the set of features supported by the currently selected
 * I/O manager. This is set during RTS startup (when the I/O manager is
 * selected), and is immutable thereafter so can be read freely.
 */
extern RTS_PUBLIC StgWord rts_IOManagerFeatures;


/* Everything after this is internal to the RTS.
 */

/* The ./configure gives us a set of CPP flags, one for each named I/O manager:
 * IOMGR_BUILD_<name>                : which ones should be built (some)
 * IOMGR_DEFAULT_NON_THREADED_<name> : which one is default (exactly one)
 * IOMGR_DEFAULT_THREADED_<name>     : which one is default (exactly one)
 *
 * The IOMGR_BUILD_<name> flags just says that an I/O manager should be built
 * for _some_ RTS way (i.e. threaded or non-threaded). What we need however are
 * flags to use for conditional compilation of I/O manager code. These flags
 * must take into account whether the particular I/O manager is enabled for the
 * RTS way we're currently building, in particular taking into account if we're
 * building for a threaded or non-threaded RTS.
 *
 * So here we define a set of derived flags IOMGR_ENABLED_<name> which says if
 * each I/O manager is enabled in the RTS way we're building now. We'll then
 * use these flags everywhere else for conditional compilation.
 */

#if defined(IOMGR_BUILD_SELECT) && !defined(THREADED_RTS)
    #define IOMGR_ENABLED_SELECT
#endif
#if defined(IOMGR_BUILD_SELECTBIS) && !defined(THREADED_RTS)
    #define IOMGR_ENABLED_SELECTBIS
#endif
#if defined(IOMGR_BUILD_POLL) && !defined(THREADED_RTS)
    #define IOMGR_ENABLED_POLL
#endif
#if defined(IOMGR_BUILD_MIO) && defined(THREADED_RTS)
/* For MIO, it is really two separate I/O manager implementations: one for
 * Windows and one for non-Windows. This is clear from both the C code on the
 * RTS side and the Haskell code in the base library. By treating them as
 * such leads to simpler I/O manager dispatch code.
 *
 * These two implementations do share a common architecture, and so we still
 * use a single name in public interfaces like ./configure and the RTS flags.
 */
#if defined(mingw32_HOST_OS)
    #define IOMGR_ENABLED_MIO_WIN32
#else
    #define IOMGR_ENABLED_MIO_POSIX
#endif
#endif
#if defined(IOMGR_BUILD_WINIO)
    #define IOMGR_ENABLED_WINIO
#endif
#if defined(IOMGR_BUILD_WIN32_LEGACY) && !defined(THREADED_RTS)
    #define IOMGR_ENABLED_WIN32_LEGACY
#endif

/* To provide a string to use for output of +RTS -? we use the
 * IOMGR_DEFAULT_{NON_}THREADED_<name> flags to derived a CPP variable
 * IOMGR_DEFAULT_STR with the string name of the default I/O manager for the
 * _current_ RTS way. At the same time we can do a sanity check that there is
 * actually a default.
 */
#if defined(THREADED_RTS)
#if   defined(IOMGR_DEFAULT_THREADED_MIO)
    #define IOMGR_DEFAULT_STR "mio"
#elif defined(IOMGR_DEFAULT_THREADED_WINIO)
    #define IOMGR_DEFAULT_STR "winio"
#else
#error No I/O default manager. See IOMGR_DEFAULT_THREADED_ flags
#endif
#else // !defined(THREADED_RTS)
#if   defined(IOMGR_DEFAULT_NON_THREADED_SELECT)
    #define IOMGR_DEFAULT_STR "select"
#elif defined(IOMGR_DEFAULT_NON_THREADED_SELECTBIS)
    #define IOMGR_DEFAULT_STR "selectbis"
#elif defined(IOMGR_DEFAULT_NON_THREADED_POLL)
    #define IOMGR_DEFAULT_STR "poll"
#elif defined(IOMGR_DEFAULT_NON_THREADED_WINIO)
    #define IOMGR_DEFAULT_STR "winio"
#elif defined(IOMGR_DEFAULT_NON_THREADED_WIN32_LEGACY)
    #define IOMGR_DEFAULT_STR "win32-legacy"
#else
#error No I/O default manager. See IOMGR_DEFAULT_NON_THREADED_ flags
#endif
#endif

/* To help with error messages we provide a macro IOMGRS_ENABLED_STR that is
 * the stringy list of all enabled I/O managers (with leading and separating
 * spaces)
 */
#if defined(IOMGR_ENABLED_SELECT)
    #define IOMGR_ENABLED_STR_SELECT " select"
#else
    #define IOMGR_ENABLED_STR_SELECT ""
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
    #define IOMGR_ENABLED_STR_SELECTBIS " selectbis"
#else
    #define IOMGR_ENABLED_STR_SELECTBIS ""
#endif
#if defined(IOMGR_ENABLED_POLL)
    #define IOMGR_ENABLED_STR_POLL " poll"
#else
    #define IOMGR_ENABLED_STR_POLL ""
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX) || defined(IOMGR_ENABLED_MIO_WIN32)
    #define IOMGR_ENABLED_STR_MIO " mio"
#else
    #define IOMGR_ENABLED_STR_MIO ""
#endif
#if defined(IOMGR_ENABLED_WINIO)
    #define IOMGR_ENABLED_STR_WINIO " winio"
#else
    #define IOMGR_ENABLED_STR_WINIO ""
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
    #define IOMGR_ENABLED_STR_WIN32_LEGACY " win32-legacy"
#else
    #define IOMGR_ENABLED_STR_WIN32_LEGACY ""
#endif
#define IOMGRS_ENABLED_STR \
          IOMGR_ENABLED_STR_SELECT \
          IOMGR_ENABLED_STR_SELECTBIS \
          IOMGR_ENABLED_STR_POLL \
          IOMGR_ENABLED_STR_MIO \
          IOMGR_ENABLED_STR_WINIO \
          IOMGR_ENABLED_STR_WIN32_LEGACY

/* An enumeration of all the available I/O managers. We use conditional
 * compilation to help us optimise out unavailable choices. To help us
 * do that correctly, we only define choices that are available.
 */
typedef enum {
#if defined(IOMGR_ENABLED_SELECT)
    IO_MANAGER_SELECT,
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
    IO_MANAGER_SELECTBIS,
#endif
#if defined(IOMGR_ENABLED_POLL)
    IO_MANAGER_POLL,
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX)
    IO_MANAGER_MIO_POSIX,
#endif
#if defined(IOMGR_ENABLED_MIO_WIN32)
    IO_MANAGER_MIO_WIN32,
#endif
#if defined(IOMGR_ENABLED_WINIO)
    IO_MANAGER_WINIO,
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
    IO_MANAGER_WIN32_LEGACY,
#endif
} IOManagerType;

/* Global var to tell us which I/O manager impl we are using */
extern IOManagerType iomgr_type;


/* The CapIOManager is the per-capability data structure belonging to the I/O
 * manager. It is defined in full in IOManagerInternals.h. The opaque forward
 * declaration for it lives in Capability.h, and looks like:
 *
 * struct _CapIOManager;
 * typedef struct _CapIOManager CapIOManager;
 *
 * It can be accessed as cap->iomgr.
 *
 * The content of the structure is defined conditionally so it is different for
 * each I/O manager implementation.
 */


/* Parse the I/O manager flag value, returning if is available, unavailable or
 * unrecognised.
 *
 * If it is available, the passed-in IO_MANAGER_FLAG value will be filled in
 * to record what was requested.
 *
 * Called in the RTS flag processing by procRtsOpts.
 */
enum IOManagerAvailability {
    IOManagerAvailable,
    IOManagerUnavailable,
    IOManagerUnrecognised
};
enum IOManagerAvailability
parseIOManagerFlag(const char *iomgrstr, IO_MANAGER_FLAG *flag);


/* The string name of the current I/O manager. Initialised by selectIOManager().
 */
char * showIOManager(void);


/* Temporary compat helper function used in the Win32 I/O managers.
 * TODO: replace by consulting the iomgr_type global instead.
 */
bool is_io_mng_native_p (void);

/* Values for StgAsyncIOOp.operation.
 *
 * Note: this is encoded in 6 bits in StgAsyncIOOp.
 */
enum IOOpCode {
    IOOpCodeWaitRead  = 0,
    IOOpCodeWaitWrite = 1
    /* This will be extended, e.g. for Read/Write */
};

/* Values for StgAsyncIOOp.outcome.
 *
 * Note: this is encoded in 2 bits in StgAsyncIOOp.
 */
enum IOOpOutcome {
    IOOpOutcomeInFlight  = 0,
    IOOpOutcomeSuccess   = 1,
    IOOpOutcomeFailed    = 2,
    IOOpOutcomeCancelled = 3
};

/* Init hook: called from hs_init_ghc, early in the startup after the RTS flags
 * have been processed.
 *
 * Based on the I/O manager RTS flag, select an I/O manager to use.
 */
void selectIOManager(void);


/* Allocate a CapIOManager for a given Capability. Having this helps us keep
 * struct CapIOManager opaque from most of the rest of the RTS.
 */
CapIOManager *allocCapabilityIOManager(Capability *cap);

/* Initialise the per-capability CapIOManager that lives in each Capability.
 * Called from initCapability(), which is done in the RTS startup in
 * initCapabilities(), and later at runtime via setNumCapabilities().
 */
void initCapabilityIOManager(CapIOManager *iomgr);

/* When shutting down a capability, free the resources held by a CapIOManager.
 *
 * Note that this does not free the CapIOManager structure itself, just the
 * contents.
 *
 * This is used during capability shutdown, during RTS shutdown. It is not used
 * when reducing the number of capabilities. Capabilities are disabled rather
 * than freed entirely: the I/O manager keeps running but threads that become
 * runnable are migrated away.
 */
void freeCapabilityIOManager(CapIOManager *iomgr);

/* Re-initialise a CapIOManager in the child process after a fork(). Called
 * from forkProcess() before running Haskell code. This is called for each
 * capability. See also restartIOManager.
 *
 * This is guaranteed to be called with all unix signals masked: it can rely on
 * this when doing and necessary adjustments to signal handling.
 *
 * This will typically do similar things to the combination of free+init, but
 * in the knowledge of the context being a fork.
 */
void reinitCapabilityIOManager(CapIOManager *iomgr);

/* CapIOManager life cycle:
 *
 * alloc -> init -> { normal use } -> free -> free struct
 *                  |            ^
 *              forkProcess      |
 *                  |            |
 *                  +-> reinit --+
 */

/* Init hook: called from hs_init_ghc, very late in the startup after almost
 * everything else is done.
 */
void startIOManager(void);


/* Restart the I/O manager in the child process after a fork(). Called from
 * forkProcess once it is safe to run Haskell code. This is only called once,
 * for the whole I/O manager, on the single surviving capability.
 * See also reinitCapabilityIOManager.
 *
 * This is synchronous and can run Haskell code, so can change the given cap.
 * TODO: it would make for a cleaner API here if this were made asynchronous.
 */
void restartIOManager(CapIOManager *iomgr,
          /* inout */ Capability  **pcap);


/* Called from setNumCapabilities.
 *
 * This is synchronous and can run Haskell code, so can change the given cap.
 * TODO: it would make for a cleaner API here if this were made asynchronous.
 */
void notifyIOManagerCapabilitiesChanged(CapIOManager *iomgr,
                            /* inout */ Capability  **pcap);


/* Shutdown hooks: called from hs_exit_ before and after the scheduler exits.
 *
 * The stopIOManager is also called many times (once per-capability) within the
 * scheduler shutdown (but only in threaded mode). This is despite the fact that
 * stopIOManager shuts down the I/O manager for all capabilities.
 * FIXME: this is accidentally quadratic and confusing.
 */
void stopIOManager(void);
void exitIOManager(bool wait_threads);


/* GC hook: mark any per-capability GC roots the I/O manager uses.
 */
void markCapabilityIOManager(evac_fn evac, void *user, CapIOManager *iomgr);


/* Several code paths are almost identical between read and write paths. In
 * such cases we use a shared code path with an enum to say which we're doing.
 */
enum IOReadOrWrite { IORead = 0, IOWrite = 1 };

INLINE_HEADER enum IOOpCode convIOReadOrWriteToIOOpCode (enum IOReadOrWrite rw)
{
    // The codes are compatible:
    ASSERT((int) IOOpCodeWaitRead  == (int) IORead &&
           (int) IOOpCodeWaitWrite == (int) IOWrite);

    return (enum IOOpCode) rw;
}


/* Synchronous operations: I/O and delays. As synchronous operations they
 * necessarily operate on threads. The thread is suspended until the operation
 * completes.
 *
 * Some of these are called from CMM primops. The primops returing bool can
 * perform heap allocation, which might fail. They return true on success, or
 * false on heap allocation failure.
 */

/* Note [Encoding of result of I/O manager operations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We have quite a bit of information that to return from the I/O manager calls
back to the I/O primops. It (somewhat uncomfortably) fits into a C int.

We use the following encoding of the result:

 * negative: synchronous failure, with -errno as the result.
 * 0: ok, result successful, proceed to async: suspend the TSO.
 * 1: synchronous success, return without suspending the TSO. This can occur
      for example when waiting on readiness of a regular file (which is always
      ready).
 * 2: heap overflow
 * >2: unallocated status codes
*/
typedef int IOSubmitResult;

/* Provide constants for IOSubmitResult */
enum IOSubmitResultCodes {
  /* negative numbers are -errno error codes */
  IOSubmitResultAsyncContinue = 0,
  IOSubmitResultSyncSuccess   = 1,
  IOSubmitResultHeapOverflow  = 2
};

/* Called from CMM primop */
IOSubmitResult syncIOWaitReady(CapIOManager *iomgr, StgTSO *tso,
                               enum IOReadOrWrite rw, HsInt fd);

/* Cancel the I/O the TSO is blocked on and add the TSO to the run queue */
void syncIOCancel(CapIOManager *iomgr, StgTSO *tso);

/* Called from CMM primop */
bool syncDelay(CapIOManager *iomgr, StgTSO *tso, HsInt us_delay);

/* Cancel the timeout the TSO is blocked on and add the TSO to the run queue */
void syncDelayCancel(CapIOManager *iomgr, StgTSO *tso);

#if defined(IOMGR_ENABLED_SELECT) || defined(IOMGR_ENABLED_WIN32_LEGACY)
/* Add a thread to the end of the queue of threads blocked on I/O.
 *
 * This is used by the select() and the Windows MIO non-threaded I/O manager
 * implementation. Called from CMM code.
 */
void appendToIOBlockedQueue(CapIOManager *iomgr, StgTSO *tso);
#endif

/* Poll for any completed I/O operations, expired timers or pending signals.
 * If there are any, process the completions as appropriate (which will
 * typically unblock some waiting threads).
 *
 * This polls, but does not block.
 *
 * No post-condition. It does not guarantee anything such as there being
 * runnable threads, since this does not wait.
 *
 * Called from schedule() before scheduleDetectDeadlock().
 */
void pollCompletedTimeoutsOrIO(CapIOManager *iomgr);

/* Wait for completed I/O operations, expired timers or signals and process
 * the completions as appropriate.
 *
 * This should _only_ be called when there are no runnable threads and it is
 * thus accepable to block and wait for I/O or timeouts. Notably this means it
 * must _not_ be used in the threaded RTS (where it is unacceptable to block
 * a capability).
 *
 * Upon returning true this guarantees that the scheduler run queue is
 * non-empty or that the scheduler is no longer in the running state.
 * Succinctly, the post-condition in the return true case is
 * (!emptyRunQueue(cap) || getSchedState() != SCHED_RUNNING).
 * A false result means the wait was interrupted by interruptIOManager, and
 * there is no post-condition in this case.
 *
 * Called from schedule() after scheduleDetectDeadlock().
 */
bool awaitCompletedTimeoutsOrIO(CapIOManager *iomgr);

/* Interrupt the I/O manager if it is blocked in awaitCompletedTimeoutsOrIO,
 * causing it to return early.
 *
 * Its use is inherently concurrent and racy: the interrupt races against any
 * I/O or timer completion. This does not matter for the intended use case of
 * returning control to the scheduler.
 */
void interruptIOManager(CapIOManager *iomgr);


#if defined(RTS_USER_SIGNALS) && !defined(mingw32_HOST_OS)
/* This is much like interruptIOManager in that it reliably arranges to return
 * control to the scheduler, but it is called from a posix signal handler. The
 * signal handler context does not inherently have access to any particular
 * capability, so any required access needs to be obtained (safely).
 *
 * The implementation is required to be signal safe, i.e. only do things and
 * call functions that are themselves safe to use in a signal handler.
 *
 * TODO: Perhaps we do not need this at all. See issue #28066.
 */
void interruptIOManagerFromSignal(void);
#endif

