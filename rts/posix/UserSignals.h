/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1998-2005, 2026
 *
 * Shared utilities for I/O managers: signal handling functionality.
 *
 * ---------------------------------------------------------------------------*/

#pragma once

/*
 * Function: initUserSignals()
 *
 * Initialize the user signal handling state.
 */
void initUserSignals(void);

/* Finalise the user signal handling state.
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

int installUserSignalHandler(int sig, int spi, void *mask, bool nocldstop);

