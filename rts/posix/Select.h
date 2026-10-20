/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 1998-2005
 *
 * Prototypes for functions in Select.c
 *
 * -------------------------------------------------------------------------*/

#pragma once

#if defined(RTS_USER_SIGNALS)
#include <signal.h>
#endif

// An absolute time value in units of 10ms.
typedef StgWord LowResTime;

LowResTime getDelayTarget (HsInt us);

void initCapabilityIOManagerSelect(CapIOManager *iomgr, bool after_fork);
void freeCapabilityIOManagerSelect(CapIOManager *iomgr, bool after_fork);

void wakeupIOManagerSelect(CapIOManager *iomgr);

bool awaitCompletedTimeoutsOrIOSelect(CapIOManager *iomgr, bool wait);
void interruptIOManagerSelect(CapIOManager *iomgr);

#if defined(RTS_USER_SIGNALS)
int  installUserSignalHandlerSelect(int sig, int spi, sigset_t *mask,
                                    bool nocldstop);
#endif

