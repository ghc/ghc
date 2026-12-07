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
 * Initialize the console handling substrate.
 */
void initUserSignals(void);

/* Finalise signal and console events handling.
 */
void finiUserSignals(void);

void startSignalHandler(Capability *cap, int sig, siginfo_t *info);

typedef void (*SignalHandler)(int sig, siginfo_t *info, void *p);

int installSignalHandler(int sig, int spi, sigset_t *mask, bool nocldstop,
                         SignalHandler handler);

/* Utilities to help with the self-pipe trick for signal handling.
 * See also newNonBlockingPipe in FdWakeup.h. */
void writeSignalInfoToPipe (int  sig, siginfo_t *info, int fd);

/* For the poll and selectbis I/O managers */
void selfPipeSignalHandler(int sig, siginfo_t *info, void *p);
void setSignalPending(void);
bool takeSignalPending(void);
void processSignalPipe(Capability *cap, int fd);

#endif
