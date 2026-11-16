#include "Rts.h"

#include <stdio.h>
#include <unistd.h>

// From rts/posix/OSThreads.h
bool waitConditionTimedAbsolute (Condition* cond, Mutex* mutex, Time expiry);

int main (void)
{
    Condition cond;
    Mutex mutex;
    initCondition(&cond);
    initMutex(&mutex);

    // Fail rather than hang if the expiry is read against the wrong clock.
    alarm(10);

    ACQUIRE_LOCK_ALWAYS(&mutex);
    bool woken = waitConditionTimedAbsolute(&cond, &mutex,
                     getProcessElapsedTime() - SecondsToTime(0.5));
    RELEASE_LOCK_ALWAYS(&mutex);

    if (woken) {
        printf("waitConditionTimedAbsolute did not time out\n");
        return 1;
    }
    return 0;
}
