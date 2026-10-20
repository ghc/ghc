/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1998-2005
 *
 * Signal processing / handling.
 *
 * ---------------------------------------------------------------------------*/

#pragma once

#include "IOManager.h"

#if defined(RTS_USER_SIGNALS)
#include <signal.h>
#endif

#if defined(IOMGR_ENABLED_MIO_POSIX)

void initCapabilityIOManagerMIO(CapIOManager *iomgr, bool after_fork);
void freeCapabilityIOManagerMIO(CapIOManager *iomgr, bool after_fork);

void startIOManagerMIO(void);
void stopIOManagerMIO(void);
void restartIOManagerMIO(Capability **cap);
void notifyIOManagerCapabilitiesChangedMIO(Capability **cap);

/* Signals */
void timerManagerNotifySignal(int sig, siginfo_t *info);
int installUserSignalHandlerMIO(int sig, int spi, sigset_t *mask,
                                bool nocldstop);

#endif /* IOMGR_ENABLED_MIO_POSIX */
