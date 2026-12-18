/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 1998-2020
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
 * -------------------------------------------------------------------------*/

#include "Rts.h"
#include "rts/IOInterface.h" // exported
#include "IOManager.h"       // RTS internal
#include "Capability.h"
#include "Schedule.h"
#include "Prelude.h"
#include "RtsFlags.h"
#include "RtsUtils.h"
#include "sm/Evac.h"

#include "IOManagerInternals.h"

#if defined(IOMGR_ENABLED_SELECT)
#include "Threads.h"
#include "posix/Select.h"
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
#include "posix/SelectBis.h"
#include "posix/Timeout.h"
#endif

#if defined(IOMGR_ENABLED_POLL)
#include "posix/Poll.h"
#include "posix/Timeout.h"
#endif

#if defined(IOMGR_ENABLED_EPOLL)
#include "posix/EPoll.h"
#include "posix/Timeout.h"
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
#include "posix/MIO.h"
#include "Prelude.h"
#endif

#if !defined(mingw32_HOST_OS)
#include "posix/UserSignals.h"
#endif

#if defined(IOMGR_ENABLED_MIO_WIN32)
#include "win32/ThrIOManager.h"
#include "win32/AsyncMIO.h"
#include "win32/ConsoleHandler.h"
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
#include "Threads.h"
#include "win32/AsyncMIO.h"
#include "win32/AwaitEvent.h"
#include "win32/MIOManager.h"
#include "win32/ConsoleHandler.h"
#endif

#if defined(IOMGR_ENABLED_WINIO)
#include "win32/ThrIOManager.h"
#include "win32/AsyncWinIO.h"
#if !defined(THREADED_RTS)
#include "win32/AwaitEvent.h"
#endif
#include "win32/ConsoleHandler.h"
#endif

#include <string.h>


/* We have lots of functions below with conditional implementations for
 * different I/O managers. Some functions, for some I/O managers, naturally
 * have implementations that do nothing or barf. When only one such I/O
 * manager is enabled then the whole function implementation will have an
 * implementation that does nothing or barfs. This then results in warnings
 * from gcc that parameters are unused, or that the function should be marked
 * with attribute noreturn (since barf does not return). The USED_IF_THREADS
 * trick for fine-grained warning supression is fine for just two cases, but an
 * equivalent here would need USED_IF_THE_ONLY_ENABLED_IOMGR_IS_X_OR_Y which
 * would have combinitorial blowup. So we take a coarse grained approach and
 * simply disable these two warnings for the whole file.
 */
#pragma GCC diagnostic push
#if __GNUC__ >= 5
#pragma GCC diagnostic ignored "-Wsuggest-attribute=noreturn"
#endif
#pragma GCC diagnostic ignored "-Wmissing-noreturn"
#pragma GCC diagnostic ignored "-Wunused-parameter"

/* Sanity check that the size of the C struct StgAsyncIOOp matches the
 * corresponding info table declaration in StgMiscClosures.cmm:
 * INFO_TABLE_CONSTR(stg_ASYNCIOOP, ...)
 * We put this check here since it has to live somewhere, and the main users
 * of StgAsyncIOOp are I/O managers.
 */
GHC_STATIC_ASSERT(sizeof(StgAsyncIOOp)
               == sizeof(StgHeader)
                + sizeof(StgPtr)  * stg_ASYNCIOOP_NUM_PTRS
                + sizeof(StgWord) * stg_ASYNCIOOP_NUM_NONPTRS,
                "sizeof(StgAsyncIOOp) does not match expected size");

/* Global var to tell us which I/O manager impl we are using */
IOManagerType iomgr_type;

/* Global var exported to library code to declare a bit-set of features
 * supported by the currently selected I/O manager. */
StgWord rts_IOManagerFeatures = IOMgrNotInitialised;

/* See struct _CapIOManagerShared */
CapIOManagerShared iomgr_shared;

enum IOManagerAvailability
parseIOManagerFlag(const char *iomgrstr, IO_MANAGER_FLAG *flag)
{
    if (strcmp("select", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_SELECT)
        *flag = IO_MNGR_FLAG_SELECT;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("selectbis", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_SELECTBIS)
        *flag = IO_MNGR_FLAG_SELECTBIS;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("poll", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_POLL)
        *flag = IO_MNGR_FLAG_POLL;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("epoll", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_EPOLL)
        *flag = IO_MNGR_FLAG_EPOLL;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("mio", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_MIO_POSIX) || defined(IOMGR_ENABLED_MIO_WIN32)
        *flag = IO_MNGR_FLAG_MIO;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("winio", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_WINIO)
        *flag = IO_MNGR_FLAG_WINIO;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("win32-legacy", iomgrstr) == 0) {
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        *flag = IO_MNGR_FLAG_WIN32_LEGACY;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
    }
    else if (strcmp("auto", iomgrstr) == 0) {
        *flag = IO_MNGR_FLAG_AUTO;
        return IOManagerAvailable;
    }
    /* Two deprecated aliases. These aliases only had any effect on Windows,
     * but were available as RTS flags on all platforms. The "native" flag
     * refers to the newer Windows WinIO IO manager (threaded or non-threaded),
     * while (somewhat confusingly) the "posix" flag refers to the older
     * Windows I/O managers (win32-legacy and mio). On non-Windows, we now make
     * these flags equivalent to IO_MNGR_FLAG_AUTO.
     */
    else if (strcmp("native", iomgrstr) == 0) {
#if defined(mingw32_HOST_OS)
    /* On windows "native" is now an alias for IO_MNGR_FLAG_WINIO */
#if defined(IOMGR_ENABLED_WINIO)
        *flag = IO_MNGR_FLAG_WINIO;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
#else // !defined(mingw32_HOST_OS)
        *flag = IO_MNGR_FLAG_AUTO;
        return IOManagerAvailable;
#endif
    }
    else if (strcmp("posix", iomgrstr) == 0) {
#if defined(mingw32_HOST_OS)
        /* On Windows "posix" is now an alias for either IO_MNGR_FLAG_MIO or
         * IO_MNGR_FLAG_WIN32_LEGACY */
#if defined(IOMGR_ENABLED_MIO_WIN32)
        *flag = IO_MNGR_FLAG_MIO;
        return IOManagerAvailable;
#elif defined(IOMGR_ENABLED_WIN32_LEGACY)
        *flag = IO_MNGR_FLAG_WIN32_LEGACY;
        return IOManagerAvailable;
#else
        return IOManagerUnavailable;
#endif
#else // !defined(mingw32_HOST_OS)
        *flag = IO_MNGR_FLAG_AUTO;
        return IOManagerAvailable;
#endif
    }
    else {
        return IOManagerUnrecognised;
    }
}

/* Based on the I/O manager RTS flag, select an I/O manager to use.
 *
 * This fills in the iomgr_type and rts_IOManagerFeatures globals.
 * Must be called before the I/O manager is started.
 *
 * Called early in the RTS initialisation, after the RTS flags have been
 * processed, but before tracing is initialised. So no tracing allowed here!
 */
void selectIOManager(void)
{
    switch (RtsFlags.MiscFlags.ioManager) {
        case IO_MNGR_FLAG_AUTO:
#if defined(THREADED_RTS)
#if   defined(IOMGR_DEFAULT_THREADED_MIO)
#if defined(mingw32_HOST_OS)
            iomgr_type = IO_MANAGER_MIO_WIN32;
#else
            iomgr_type = IO_MANAGER_MIO_POSIX;
#endif
#elif defined(IOMGR_DEFAULT_THREADED_WINIO)
            iomgr_type = IO_MANAGER_WINIO;
#else
#error No I/O default manager. See IOMGR_DEFAULT_THREADED_ flags
#endif
#else // !defined(THREADED_RTS)
#if   defined(IOMGR_DEFAULT_NON_THREADED_SELECT)
            iomgr_type = IO_MANAGER_SELECT;
#elif defined(IOMGR_DEFAULT_NON_THREADED_SELECTBIS)
            iomgr_type = IO_MANAGER_SELECTBIS;
#elif defined(IOMGR_DEFAULT_NON_THREADED_POLL)
            iomgr_type = IO_MANAGER_POLL;
#elif defined(IOMGR_DEFAULT_NON_THREADED_EPOLL)
            iomgr_type = IO_MANAGER_EPOLL;
#elif defined(IOMGR_DEFAULT_NON_THREADED_WINIO)
            iomgr_type = IO_MANAGER_WINIO;
#elif defined(IOMGR_DEFAULT_NON_THREADED_WIN32_LEGACY)
            iomgr_type = IO_MANAGER_WIN32_LEGACY;
#else
#error No I/O default manager. See IOMGR_DEFAULT_NON_THREADED_ flags
#endif
#endif
            break;

#if defined(IOMGR_ENABLED_SELECT)
        case IO_MNGR_FLAG_SELECT:
            iomgr_type = IO_MANAGER_SELECT;
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MNGR_FLAG_SELECTBIS:
            iomgr_type = IO_MANAGER_SELECTBIS;
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MNGR_FLAG_POLL:
            iomgr_type = IO_MANAGER_POLL;
            break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MNGR_FLAG_EPOLL:
            iomgr_type = IO_MANAGER_EPOLL;
            break;
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MNGR_FLAG_MIO:
            iomgr_type = IO_MANAGER_MIO_POSIX;
            break;
#endif

#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MNGR_FLAG_MIO:
            iomgr_type = IO_MANAGER_MIO_WIN32;
            break;
#endif

#if defined(IOMGR_ENABLED_WINIO)
        case IO_MNGR_FLAG_WINIO:
            iomgr_type = IO_MANAGER_WINIO;
            break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MNGR_FLAG_WIN32_LEGACY:
            iomgr_type = IO_MANAGER_WIN32_LEGACY;
            break;
#endif

        default:
          barf("selectIOManager: none selected: %d",
               RtsFlags.MiscFlags.ioManager);
    }

    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            rts_IOManagerFeatures = IOMgrInRTS;
            break;
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            rts_IOManagerFeatures = IOMgrInRTS;
            break;
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            rts_IOManagerFeatures = IOMgrInRTS;
            break;
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            rts_IOManagerFeatures = IOMgrInRTS;
            break;
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            rts_IOManagerFeatures = 0;
            break;
#endif
#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MANAGER_MIO_WIN32:
            rts_IOManagerFeatures = 0;
            break;
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            rts_IOManagerFeatures = IOMgrUsesHANDLEs;
            break;
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            rts_IOManagerFeatures = IOMgrInRTS;
            break;
#endif
    }
    ASSERT(!(rts_IOManagerFeatures & IOMgrNotInitialised));
}


char * showIOManager(void)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            return "select";
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            return "selectbis";
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            return "poll";
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            return "epoll";
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            return "mio";
#endif
#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MANAGER_MIO_WIN32:
            return "mio";
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            return "winio";
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            return "win32-legacy";
#endif
        default:
          barf("showIOManager: %d", iomgr_type);
    }
}

/* Allocate a CapIOManager for a given Capability. Having this helps us keep
 * struct CapIOManager opaque from most of the rest of the RTS.
 */
CapIOManager *allocCapabilityIOManager(Capability *cap)
{
    CapIOManager *iomgr = stgMallocBytes(sizeof(CapIOManager),
                                         "allocCapabilityIOManager");
    iomgr->cap = cap; /* link back */
    iomgr->shared = &iomgr_shared;
    return iomgr;
}


/* Initialise the per-capability CapIOManager that lives in each Capability.
 * Called from initCapability(), which is done in the RTS startup in
 * initCapabilities(), and later at runtime via setNumCapabilities().
 *
 * Note that during RTS startup this is called _before_ the storage manager
 * is initialised, so this is not allowed to allocate on the GC heap.
 */
void initCapabilityIOManager(CapIOManager *iomgr)
{
    debugTrace(DEBUG_iomanager, "initialising I/O manager %s for cap %d",
               showIOManager(), iomgr->cap->no);

    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            initCapabilityIOManagerSelect(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            initCapabilityIOManagerSelectBis(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            initCapabilityIOManagerPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            initCapabilityIOManagerEPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            iomgr->blocked_queue_hd = END_TSO_QUEUE;
            iomgr->blocked_queue_tl = END_TSO_QUEUE;
            break;
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            initCapabilityIOManagerMIO(iomgr);
            break;
#endif
        default:
            break;
    }
}


void freeCapabilityIOManager(CapIOManager *iomgr)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            freeCapabilityIOManagerSelect(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            freeCapabilityIOManagerSelectBis(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            freeCapabilityIOManagerPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            freeCapabilityIOManagerEPoll(iomgr);
            break;
#endif
        default:
            break;
    }
}


/* Called late in the RTS initialisation
 */
void startIOManager(void)
{
    debugTrace(DEBUG_iomanager,
               "starting %s I/O manager; features bitset 0x%" FMT_HexWord,
               showIOManager(), rts_IOManagerFeatures);

#if defined(RTS_USER_SIGNALS) && !defined(mingw32_HOST_OS)
    /* Once per process, not per capability: forkProcess re-initialises the
     * capabilities, but the child keeps the signal handlers of the parent.
     */
    initUserSignals();
#endif

    switch (iomgr_type) {

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            for (unsigned int i = 0; i < n_capabilities; i++) {
                startCapabilityIOManagerSelectBis(getCapability(i)->iomgr);
            }
            break;
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            for (unsigned int i = 0; i < n_capabilities; i++) {
                startCapabilityIOManagerPoll(getCapability(i)->iomgr);
            }
            break;
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            for (unsigned int i = 0; i < n_capabilities; i++) {
                startCapabilityIOManagerEPoll(getCapability(i)->iomgr);
            }
            break;
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            /* Posix implementation in posix/Signals.c
             * TODO: rename ioManagerStart to be less generic, impl specific
             */
            ioManagerStart();
            break;
#endif
#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MANAGER_MIO_WIN32:
            /* Win32 implementation in win32/ThrIOManager.c
             * TODO: rename ioManagerStart to be less generic, impl specific
             */
            ioManagerStart();
            initConsoleEvents(); //TODO: fully integrate
            break;
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            /* The WinIO I/O manager sadly has two implementations of this
             * startup, depending on the threading mode.
             * TODO: rationalise this into one entry point, that internally
             * can do different things in the two cases.
             */
#if defined(THREADED_RTS)
            /* Win32 implementation in win32/ThrIOManager.c
             */
            ioManagerStart();
#else
            startupAsyncWinIO();
#endif
            initConsoleEvents(); //TODO: fully integrate
            break;
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            startupAsyncIO();
            initConsoleEvents(); //TODO: fully integrate
            break;
#endif
        default:
            break;
    }
}

/* Called from forkProcess in the child process on the surviving capability.
 */
void
restartIOManager(CapIOManager *iomgr, Capability **pcap)
{

    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            startCapabilityIOManagerSelectBis(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            startCapabilityIOManagerPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            startCapabilityIOManagerEPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            /* Posix implementation in posix/Signals.c
             *
             * TODO: figure out if it is necessary for the threaded MIO case
             * for the starting of the IO manager threads to be synchronous.
             * It would be simpler if it could start them asynchronously and
             * thus not have to have the pcap as an inout param, that could be
             * modified. In practice it cannot be modified anyway since in the
             * contexts where it is called (forkProcess), there is only a
             * single cap available.
             */
            ioManagerStartCap(pcap);
            break;
#endif
        /* The IO_MANAGER_SELECT needs no initialisation */

        /* No impl for any of the Windows I/O managers, since no forking. */
        default:
            break;
    }
}


/* Called from setNumCapabilities.
 */
void notifyIOManagerCapabilitiesChanged(CapIOManager *iomgr, Capability **pcap)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            rts_evalIO(pcap, ioManagerCapabilitiesChanged_closure, NULL);
            break;
#endif
        default:
            break;
    }
}


/* Called in the RTS shutdown before the scheduler exits
 */
void
stopIOManager(void)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            /* Posix implementation in posix/Signals.c
             * TODO: rename ioManagerDie to be less generic, impl specific
             */
            ioManagerDie();
            break;
#endif
#if defined(IOMGR_ENABLED_MIO_WIN32) || defined(IOMGR_ENABLED_WINIO)
#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MANAGER_MIO_WIN32:
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
#endif
            /* Win32 implementation in win32/ThrIOManager.c
             * This impl is currently shared by both MIO and WinIO I/O managers
             * TODO: rename ioManagerDie to be less generic, impl specific
             */
            ioManagerDie();
            break;
#endif
        default:
            break;
    }
}


/* Called in the RTS shutdown after the scheduler exits
 */
void
exitIOManager(bool wait_threads)
{
#if defined(RTS_USER_SIGNALS) && !defined(mingw32_HOST_OS)
    finiUserSignals();
#endif

    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_MIO_WIN32)
        case IO_MANAGER_MIO_WIN32:
            finiConsoleEvents(); //TODO: fully integrate
            break;
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            shutdownAsyncWinIO(wait_threads);
            finiConsoleEvents(); //TODO: fully integrate
            break;
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            shutdownAsyncIO(wait_threads);
            finiConsoleEvents(); //TODO: fully integrate
            break;
#endif
        default:
            break;
    }
}

void markCapabilityIOManager(evac_fn evac, void *user, CapIOManager *iomgr)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            evac(user, (StgClosure **)(void *)&iomgr->blocked_queue_hd);
            evac(user, (StgClosure **)(void *)&iomgr->blocked_queue_tl);
            evac(user, (StgClosure **)(void *)&iomgr->sleeping_queue);
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_EPOLL)
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
#endif
            markClosureTable(evac, user, &iomgr->aiop_table);
            evac(user, (StgClosure **)(void *)&iomgr->timeout_queue);
            break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            evac(user, (StgClosure **)(void *)&iomgr->blocked_queue_hd);
            evac(user, (StgClosure **)(void *)&iomgr->blocked_queue_tl);
            break;
#endif
        default:
            break;
    }
}


/* Declared in rts/IOInterface.h. Used only by the MIO threaded I/O manager on
 * Unix platforms.
 */
#if !defined(mingw32_HOST_OS)
void
setIOManagerControlFd(uint32_t cap_no, int fd) {
#if defined(THREADED_RTS)
    if (cap_no < getNumCapabilities()) {
        RELAXED_STORE(&getCapability(cap_no)->iomgr->control_fd, fd);
    } else {
        errorBelch("warning: setIOManagerControlFd called with illegal capability number.");
    }
#endif
}
#endif


#if defined(RTS_USER_SIGNALS) && !defined(mingw32_HOST_OS)
/* This is a plausible candidate for a newer public API, but it isn't yet.
 * It is currently the worker for stg_sig_install below.
 */
static int installUserSignalHandler(int sig, int spi, sigset_t *mask,
                                    bool nocldstop)
{
    debugTrace(DEBUG_iomanager, "Installing a signal handler for sig %d", sig);

    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
          return installUserSignalHandlerSelect(sig, spi, mask, nocldstop);
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
          return installUserSignalHandlerSelectBis(sig, spi, mask, nocldstop);
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
          return installUserSignalHandlerPoll(sig, spi, mask, nocldstop);
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
          return installUserSignalHandlerEPoll(sig, spi, mask, nocldstop);
#endif
#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
          return installUserSignalHandlerMIO(sig, spi, mask, nocldstop);
#endif
        default:
            barf("installUserSignalHandler not implemented");
    }
}
#endif


#if !defined(mingw32_HOST_OS)
/* This flag is a public API, used by the unix package. It is an _implicit_
 * argument to stg_sig_install to control whether or not to include
 * SA_NOCLDSTOP when installing a SIGCHLD handler.
 *
 * Yes this is completely mad, and it should really be a normal explicit
 * parameter. Note also the total lack of protection against data races.
 */
RTS_PUBLIC HsInt nocldstop = 0;


/* Declared in rts/IOInterface.h.  This is a public API, used by the unix
 * package for installHandler.
 */
int stg_sig_install(int sig, int spi, void *mask)
{
#if defined(RTS_USER_SIGNALS)
    /* Grab the current value of the nocldstop argument. Yes this is madness. */
    bool nocldstop_arg = nocldstop;

    return installUserSignalHandler(sig, spi, mask, nocldstop_arg);
#else
    return STG_SIG_DFL;
#endif
}
#endif


void pollCompletedTimeoutsOrIO(CapIOManager *iomgr)
{
    debugTrace(DEBUG_iomanager, "polling for completed IO or timeouts");
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
          awaitCompletedTimeoutsOrIOSelect(iomgr, false);
          break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
          pollCompletedTimeoutsOrIOSelectBis(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
          pollCompletedTimeoutsOrIOPoll(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
          pollCompletedTimeoutsOrIOEPoll(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY) || \
   (defined(IOMGR_ENABLED_WINIO) && !defined(THREADED_RTS))
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
#endif
          awaitCompletedTimeoutsOrIOWin32(iomgr->cap, false);
          break;
#endif
        default:
            barf("pollCompletedTimeoutsOrIO not implemented");
    }
}


bool awaitCompletedTimeoutsOrIO(CapIOManager *iomgr)
{
    debugTrace(DEBUG_iomanager, "waiting for completed IO or timeouts");
    ASSERT(emptyRunQueue(iomgr->cap));
    bool completed = true; // wait completed or interrupted?
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
          completed = awaitCompletedTimeoutsOrIOSelect(iomgr, true);
          break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
          completed = awaitCompletedTimeoutsOrIOSelectBis(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
          completed = awaitCompletedTimeoutsOrIOPoll(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
          completed = awaitCompletedTimeoutsOrIOEPoll(iomgr);
          break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY) || \
   (defined(IOMGR_ENABLED_WINIO) && !defined(THREADED_RTS))
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
#endif
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
#endif
          completed = awaitCompletedTimeoutsOrIOWin32(iomgr->cap, true);
          break;
#endif
        default:
            barf("awaitCompletedTimeoutsOrIO not implemented");
    }
    ASSERT(!emptyRunQueue(iomgr->cap) ||
           getSchedState() != SCHED_RUNNING ||
           !completed);

    if (!completed) {
        debugTrace(DEBUG_iomanager, "I/O manager was interrupted");
    }

    return completed;
}


/* Interrupt the I/O manager if it is blocked in awaitCompletedTimeoutsOrIO,
 * causing it to return early and return false.
 */
void interruptIOManager(CapIOManager *iomgr)
{
    debugTrace(DEBUG_iomanager, "Interrupting the I/O manager...");
    switch (iomgr_type) {

#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            interruptIOManagerSelect(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            interruptIOManagerSelectBis(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            interruptIOManagerPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            interruptIOManagerEPoll(iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            abandonRequestWait();
            break;
#endif

#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            abandonAsyncRequestWait();
            break;
#endif

        default:
            break;
    }
}


#if defined(RTS_USER_SIGNALS) && !defined(mingw32_HOST_OS)
void interruptIOManagerFromSignal(void)
{
    /* Must not trace from signal context */
    switch (iomgr_type) {

        /* The in-RTS posix I/O managers all reuse their interrupt operation
         * on capability 0.
         */
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            interruptIOManagerSelect(MainCapability.iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            interruptIOManagerSelectBis(getCapability(0)->iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            interruptIOManagerPoll(getCapability(0)->iomgr);
            break;
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)
        case IO_MANAGER_MIO_POSIX:
            interruptIOManagerFromSignalMIO();
            break;
#endif

        default:
            break;
    }
}
#endif


/* CMM primop. Result is true on success, or false on allocation failure. */
IOSubmitResult syncIOWaitReady(CapIOManager      *iomgr,
                               StgTSO            *tso,
                               enum IOReadOrWrite rw,
                               HsInt              fd)
{
    debugTrace(DEBUG_iomanager,
               "thread %ld waiting for %s I/O readiness on fd %d",
               (long) tso->id, rw == IORead ? "read" : "write", (int) fd);
    ASSERT(tso->why_blocked == NotBlocked);
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
        {
            StgThreadWhyBlocked why_blocked = (rw == IORead ? BlockedOnRead
                                                            : BlockedOnWrite)
                                            | BlockInfoForceNonClosure;
            tso->block_info.fd = fd;
            appendToIOBlockedQueue(iomgr, tso);
            RELEASE_STORE(&tso->why_blocked, why_blocked);
            return IOSubmitResultAsyncContinue;
        }
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            return syncIOWaitReadySelectBis(iomgr, tso, rw, fd);
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            return syncIOWaitReadyPoll(iomgr, tso, rw, fd);
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            return syncIOWaitReadyEPoll(iomgr, tso, rw, fd);
#endif
        default:
            barf("waitRead# / waitWrite# not available for current I/O manager");
    }
}


void syncIOCancel(CapIOManager *iomgr, StgTSO *tso)
{
    debugTrace(DEBUG_iomanager, "cancelling I/O for thread %ld", (long) tso->id);
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            removeThreadFromDeQueue(iomgr->cap,
                                    &iomgr->blocked_queue_hd,
                                    &iomgr->blocked_queue_tl,
                                    tso);
            appendToRunQueue(iomgr->cap, tso);
            RELEASE_STORE(&tso->why_blocked, NotBlocked);
            break;
#endif
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
            syncIOCancelSelectBis(iomgr, tso);
            break;
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
            syncIOCancelPoll(iomgr, tso);
            break;
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
            syncIOCancelEPoll(iomgr, tso);
            break;
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            removeThreadFromDeQueue(iomgr->cap,
                                    &iomgr->blocked_queue_hd,
                                    &iomgr->blocked_queue_tl,
                                    tso);
            abandonWorkRequest(tso->block_info.async_reqID);
            appendToRunQueue(iomgr->cap, tso);
            RELEASE_STORE(&tso->why_blocked, NotBlocked);
            break;
#endif
        default:
            barf("syncIOCancel not supported for I/O manager %d", iomgr_type);
    }
    ASSERT(tso->why_blocked == NotBlocked);
}


#if defined(IOMGR_ENABLED_SELECT)
static void insertIntoSleepingQueue(CapIOManager *iomgr, StgTSO *tso, LowResTime target);
#endif


/* CMM primop. Result is true on success, or false on allocation failure. */
bool syncDelay(CapIOManager *iomgr, StgTSO *tso, HsInt us_delay)
{
    debugTrace(DEBUG_iomanager, "thread %" FMT_StgThreadID
                                " waiting for %" FMT_Word " us",
                                tso->id, us_delay);
    ASSERT(tso->why_blocked == NotBlocked);
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
        {
            LowResTime target = getDelayTarget(us_delay);
            tso->block_info.target = target;
            insertIntoSleepingQueue(iomgr, tso, target);
            RELEASE_STORE(&tso->why_blocked, BlockedOnDelay | BlockInfoForceNonClosure);
            return true;
        }
#endif
#if defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_EPOLL)
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
#endif
            return syncDelayTimeout(iomgr, tso, us_delay);
#endif
#if defined(IOMGR_ENABLED_WIN32_LEGACY)
        case IO_MANAGER_WIN32_LEGACY:
            /* It would be nice to allocate this on the heap instead as it
             * would make the primops more consistent.
             */
        {
            tso->block_info.async_reqID = addDelayRequest(us_delay);

            /* Having all async-blocked threads reside on the blocked_queue
             * simplifies matters, so set the status to OnDoProc and put the
             * delayed thread on the blocked_queue.
             */
            appendToIOBlockedQueue(iomgr, tso);
            RELEASE_STORE(&tso->why_blocked, BlockedOnDoProc);
            return true;
        }
#endif
        default:
            barf("syncDelay not supported for I/O manager %d", iomgr_type);
    }
}


void syncDelayCancel(CapIOManager *iomgr, StgTSO *tso)
{
    debugTrace(DEBUG_iomanager, "cancelling delay for thread %ld", (long) tso->id);
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_SELECT)
        case IO_MANAGER_SELECT:
            ASSERT(tso->why_blocked == (BlockedOnDelay | BlockInfoForceNonClosure));
            removeThreadFromQueue(iomgr->cap, &iomgr->sleeping_queue, tso);
            appendToRunQueue(iomgr->cap, tso);
            RELEASE_STORE(&tso->why_blocked, NotBlocked);
            break;
#endif
#if defined(IOMGR_ENABLED_SELECTBIS) \
 || defined(IOMGR_ENABLED_POLL) \
 || defined(IOMGR_ENABLED_EPOLL)
#if defined(IOMGR_ENABLED_SELECTBIS)
        case IO_MANAGER_SELECTBIS:
#endif
#if defined(IOMGR_ENABLED_POLL)
        case IO_MANAGER_POLL:
#endif
#if defined(IOMGR_ENABLED_EPOLL)
        case IO_MANAGER_EPOLL:
#endif
            syncDelayCancelTimeout(iomgr, tso);
            break;
#endif
        /* Note: no case for IO_MANAGER_WIN32_LEGACY despite it having a case
         * for syncDelay above. This is because the win32 legacy I/O manager
         * treats delay as an I/O operation, using the BlockedOnDoProc blocking
         * reason, rather than the BlockedOnDelay reason. As a consequence,
         * cancellation goes via syncIOCancel instead. Yes, it's a bit weird.
         */

        default:
            barf("syncDelayCancel not supported for I/O manager %d", iomgr_type);
    }
    ASSERT(tso->why_blocked == NotBlocked);
}


#if defined(IOMGR_ENABLED_SELECT) || defined(IOMGR_ENABLED_WIN32_LEGACY)
void appendToIOBlockedQueue(CapIOManager *iomgr, StgTSO *tso)
{
    ASSERT(tso->_link == END_TSO_QUEUE);
    if (iomgr->blocked_queue_hd == END_TSO_QUEUE) {
        iomgr->blocked_queue_hd = tso;
    } else {
        setTSOLink(iomgr->cap, iomgr->blocked_queue_tl, tso);
    }
    iomgr->blocked_queue_tl = tso;
}
#endif

#if defined(IOMGR_ENABLED_SELECT)
/* Insert a thread into the queue of threads blocked on timers.
 *
 * This is used by the select() I/O manager implementation only.
 *
 * The sleeping queue is defined for other non-threaded I/O managers but not
 * used. This is a wart that should be excised.
 */
// TODO: move to Select.c and rename
static void insertIntoSleepingQueue(CapIOManager *iomgr, StgTSO *tso, LowResTime target)
{
    StgTSO *prev = NULL;
    StgTSO *t = iomgr->sleeping_queue;
    while (t != END_TSO_QUEUE && t->block_info.target < target) {
        prev = t;
        t = t->_link;
    }

    tso->_link = t;
    if (prev == NULL) {
        iomgr->sleeping_queue = tso;
    } else {
        setTSOLink(iomgr->cap, prev, tso);
    }
}
#endif

/* Temporary compat helper function used in the Win32 I/O managers.
 * TODO: replace by consulting the iomgr_type global instead.
 */
bool is_io_mng_native_p (void)
{
    switch (iomgr_type) {
#if defined(IOMGR_ENABLED_WINIO)
        case IO_MANAGER_WINIO:
            return true;
#endif
        default:
            return false;
    }
}


/* See comment above with the #pragma GCC diagnostic push */
#pragma GCC diagnostic pop
