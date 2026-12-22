/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1998-2005, 2026
 *
 * Shared utilities for I/O managers: signal handling functionality.
 *
 * ---------------------------------------------------------------------------*/

#pragma once

#if defined(RTS_USER_SIGNALS)

#include <signal.h>

/*
 * Function: initUserSignals()
 *
 * Initialize the user signal handling state.
 */
void initUserSignals(void);

/* Finalise the user signal handling state.
 *
 * This must be called before freeing resources used by any installed
 * signal handler. It guarantees that subsequently signal handlers
 * installed via installSignalHandler will not run.
 */
void finiUserSignals(void);

#if !defined(THREADED_RTS)
/*
 * Function: startPendingSignalHandlers()
 *
 * If there are any queued up posix signals, run the handlers
 * associated with them.
 */
void startPendingSignalHandlers(Capability *cap);
#endif

typedef void (*SignalHandler)(int sig, siginfo_t *info, void *p);

int installSignalHandler(int sig, int spi, sigset_t *mask, bool nocldstop,
                         SignalHandler handler);

/* Temporary */
void generic_handler(int sig USED_IF_THREADS,
                     siginfo_t *info,
                     void *p STG_UNUSED);

#endif
