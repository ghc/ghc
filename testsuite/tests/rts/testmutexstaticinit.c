#include "Rts.h"

static Mutex m = MUTEX_STATIC_INIT;

int main (void)
{
    ACQUIRE_LOCK_ALWAYS(&m);
    // On musl the mutex is a normal one, and ASSERT_LOCK_HELD hangs on those.
#if !defined(linux_HOST_OS) || defined(__GLIBC__)
    ASSERT_LOCK_HELD_ALWAYS(&m);
#endif
    RELEASE_LOCK_ALWAYS(&m);
    return 0;
}
