/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 2021-2023
 *
 * An I/O manager based on the Linux epoll API
 *
 * Prototypes for functions in EPoll.c
 *
 * -------------------------------------------------------------------------*/

#pragma once

#include "IOManager.h"

#if defined(RTS_USER_SIGNALS)
#include <signal.h>
#endif

#if defined(IOMGR_ENABLED_EPOLL)

void initCapabilityIOManagerEPoll(CapIOManager *iomgr);
void freeCapabilityIOManagerEPoll(CapIOManager *iomgr);
void startCapabilityIOManagerEPoll(CapIOManager *iomgr);

/* Synchronous I/O and timer operations */
IOSubmitResult syncIOWaitReadyEPoll(CapIOManager *iomgr, StgTSO *tso,
                                    enum IOReadOrWrite rw, HsInt fd);
void syncIOCancelEPoll(CapIOManager *iomgr, StgTSO *tso);

/* Asynchronous operations */
IOSubmitResult asyncIOWaitReadyEPoll(CapIOManager *iomgr, StgAsyncIOOp *aiop,
                                     enum IOReadOrWrite rw, int fd);
void asyncIOCancelEPoll(CapIOManager *iomgr, StgAsyncIOOp *aiop);

/* Scheduler operations */
void pollCompletedTimeoutsOrIOEPoll(CapIOManager *iomgr);
bool awaitCompletedTimeoutsOrIOEPoll(CapIOManager *iomgr);
void interruptIOManagerEPoll(CapIOManager *iomgr);

/* Signals */
#if defined(RTS_USER_SIGNALS)
int installUserSignalHandlerEPoll(int sig, int spi, sigset_t *mask,
                                  bool nocldstop);
#endif

#endif /* IOMGR_ENABLED_EPOLL */
