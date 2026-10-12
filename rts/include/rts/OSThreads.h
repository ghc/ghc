/* ---------------------------------------------------------------------------
 *
 * (c) The GHC Team, 2001-2009
 *
 * Accessing OS threads functionality in a (mostly) OS-independent
 * manner.
 *
 * Do not #include this file directly: #include "Rts.h" instead.
 *
 * To understand the structure of the RTS headers, see the wiki:
 *   https://gitlab.haskell.org/ghc/ghc/wikis/commentary/source-tree/includes
 *
 * --------------------------------------------------------------------------*/

#pragma once

/* Note [Threads and preemption]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   All full-fat OSs that GHC works on have OS threads, and we use them even in
   the non-threaded RTS for a few features:
    * Haskell thread preemption;
    * sample-based profiling;
    * idle GC;
    * periodic eventlog flushing.

   We use defined(HAVE_PREEMPTION) to decide if these features are implemented
   via OS threads.

   On platforms like WASM/js we do not have OS threads in any conventional
   sense, and the features above are either not available or are implemented
   differently. See Note [No timer on wasm32].

   In future if GHC is ported to platforms like bare-metal micro-controllers,
   RTOSs or to run directly under hypervisors then such platforms may also not
   have threads available and they should not define HAVE_PREEMPTION here. Or
   for some micro-controller RTOSs like Zeypher one may have a choice about
   whether to use threads or not (at a size cost). Here would be the right
   place to control whether the feature list above is supported.
 */
#if defined(wasm32_HOST_ARCH)
  // See Note [No timer on wasm32]
  // To confuse matters, WASM _does_ have pthread.h but it doesnt work.
#elif defined(HAVE_PTHREAD_H) || defined(HAVE_WINDOWS_H)
#define HAVE_PREEMPTION
#else
#error Decide if this platform has threads and pre-emption or not.
#endif
// And JS does all of this differently, without using this bit of the RTS.

// Configuration sanity check
#if defined(THREADED_RTS) && !defined(HAVE_PREEMPTION)
//TODO we would like to be able to assert this:
// #error Configuration error: THREADED_RTS should imply HAVE_PREEMPTION
// however at the moment we cannot due to issue #27346.
#endif

#if defined(HAVE_PREEMPTION)
#define USED_IF_PREEMPTION
#else
#define USED_IF_PREEMPTION STG_UNUSED
#endif

#if defined(HAVE_PTHREAD_H) && !defined(mingw32_HOST_OS)

#if defined(CMINUSMINUS)

#define OS_ACQUIRE_LOCK(mutex) foreign "C" pthread_mutex_lock(mutex)
#define OS_RELEASE_LOCK(mutex) foreign "C" pthread_mutex_unlock(mutex)
#define OS_ASSERT_LOCK_HELD(mutex) /* nothing */

#else

#include <pthread.h>
#include <errno.h>

typedef pthread_cond_t  Condition;
typedef pthread_mutex_t Mutex;
typedef pthread_t       OSThreadId;

#define OSThreadProcAttr /* nothing */

/* Static initialiser for Mutex, i.e. we can use:
 * Mutex mutex = MUTEX_STATIC_INIT;
 * This can sometimes avoid boring init functions.
 */
#if defined(ASSERTS_ENABLED) && defined(PTHREAD_ERRORCHECK_MUTEX_INITIALIZER_NP)
#define MUTEX_STATIC_INIT PTHREAD_ERRORCHECK_MUTEX_INITIALIZER_NP
#elif defined(ASSERTS_ENABLED) && defined(PTHREAD_ERRORCHECK_MUTEX_INITIALIZER)
#define MUTEX_STATIC_INIT PTHREAD_ERRORCHECK_MUTEX_INITIALIZER
#else
/* With ASSERTS_ENABLED on musl this is not an error-checking mutex, so
 * OS_ASSERT_LOCK_HELD would hang on it. */
#define MUTEX_STATIC_INIT PTHREAD_MUTEX_INITIALIZER
#endif

/* Note that we do not have a corresponding CONDITION_STATIC_INIT because
 * on posix we sometimes need to set an attribute during cond init.
 */

#if defined(LOCK_DEBUG)
#define LOCK_DEBUG_BELCH(what, mutex) \
  debugBelch("%s(0x%p) %s %d\n", what, mutex, __FILE__, __LINE__)
#else
#define LOCK_DEBUG_BELCH(what, mutex) /* nothing */
#endif

/* Always check the result of lock and unlock. */
#define OS_ACQUIRE_LOCK(mutex) { \
  LOCK_DEBUG_BELCH("ACQUIRE_LOCK", mutex); \
  int __r = pthread_mutex_lock(mutex); \
  if (__r != 0) { \
    barf("ACQUIRE_LOCK failed (%s:%d): %d", __FILE__, __LINE__, __r); \
  } }

// Returns zero if the lock was acquired.
RTS_PUBLIC_EXTERN_INLINE int OS_TRY_ACQUIRE_LOCK(pthread_mutex_t *mutex);
EXTERN_INLINE int OS_TRY_ACQUIRE_LOCK(pthread_mutex_t *mutex)
{
    LOCK_DEBUG_BELCH("TRY_ACQUIRE_LOCK", mutex);
    return pthread_mutex_trylock(mutex);
}

#define OS_RELEASE_LOCK(mutex) \
  LOCK_DEBUG_BELCH("RELEASE_LOCK", mutex); \
  if (pthread_mutex_unlock(mutex) != 0) { \
    barf("RELEASE_LOCK: I do not own this lock: %s %d", __FILE__,__LINE__); \
  }

// Note: this assertion calls pthread_mutex_lock() on a mutex that
// is already held by the calling thread.  The mutex should therefore
// have been created with PTHREAD_MUTEX_ERRORCHECK, otherwise this
// assertion will hang.  We always initialise mutexes with
// PTHREAD_MUTEX_ERRORCHECK when DEBUG is on (see rts/posix/OSThreads.h).
#define OS_ASSERT_LOCK_HELD(mutex) ASSERT(pthread_mutex_lock(mutex) == EDEADLK)

#endif // CMINUSMINUS

# elif defined(HAVE_WINDOWS_H)

#if defined(CMINUSMINUS)

/* We jump through a hoop here to get a CCall AcquireSRWLockExclusive
   and ReleaseSRWLockExclusive, as that's what C-- wants. */

#define OS_ACQUIRE_LOCK(mutex) ccall AcquireSRWLockExclusive((mutex) "ptr")
#define OS_RELEASE_LOCK(mutex) ccall ReleaseSRWLockExclusive((mutex) "ptr")
#define OS_ASSERT_LOCK_HELD(mutex) /* nothing */

#else // CMINUSMINUS

#include <windows.h>
#include <synchapi.h>

/* Use native conditional variables coupled with SRW locks, these are more
   efficient and occur a smaller overhead then emulating them with events.
   See Note [SRW locks].  */
typedef CONDITION_VARIABLE Condition;
typedef DWORD OSThreadId;
// don't be tempted to use HANDLE as the OSThreadId: there can be
// many HANDLES to a given thread, so comparison would not work.

#define OSThreadProcAttr

#define MUTEX_STATIC_INIT SRWLOCK_INIT

/* Note [SRW locks]
   ~~~~~~~~~~~~~~~~
   We have a choice for implementing Mutexes on Windows.  Standard
   Mutexes are kernel objects that require kernel calls to
   acquire/release, whereas CriticalSections are spin-locks that block
   in the kernel after spinning for a configurable number of times.
   CriticalSections are *much* faster than Mutexes, however not as fast as
   slim reader/writer locks.  CriticalSections also require a 48 byte structure
   to provide lock re-entrancy.  We don't need that because the other primitives
   used for other platforms don't have this, as such locks are used defensively
   in the RTS in a way that we don't need re-entrancy.  This means that SRW's
   8 byte size is much more appropriate.  With an 8 byte payload there's a
   higher chance of it being in your cache line.  They're also a lot faster than
   CriticalSections when multiple threads are involved.  CS requires setup and
   teardown via kernel calls while SRWL is zero-initialized via
   SRWLOCK_INIT assignment. */

typedef SRWLOCK Mutex;

#if defined(LOCK_DEBUG)

#define OS_ACQUIRE_LOCK(mutex) \
  debugBelch("ACQUIRE_LOCK(0x%p) %s %d\n", mutex,__FILE__,__LINE__); \
  AcquireSRWLockExclusive(mutex)
#define OS_RELEASE_LOCK(mutex) \
  debugBelch("RELEASE_LOCK(0x%p) %s %d\n", mutex,__FILE__,__LINE__); \
  ReleaseSRWLockExclusive(mutex)
#define OS_ASSERT_LOCK_HELD(mutex) /* nothing */

#else

#define OS_ACQUIRE_LOCK(mutex)      AcquireSRWLockExclusive(mutex)
#define OS_TRY_ACQUIRE_LOCK(mutex)  (TryAcquireSRWLockExclusive(mutex) == 0)
#define OS_RELEASE_LOCK(mutex)      ReleaseSRWLockExclusive(mutex)
#define OS_INIT_LOCK(mutex)         InitializeSRWLock(mutex)
#define OS_CLOSE_LOCK(mutex)

// I don't know how to do this.  TryEnterCriticalSection() doesn't do
// the right thing.
#define OS_ASSERT_LOCK_HELD(mutex) /* nothing */

#endif // LOCK_DEBUG

#endif // CMINUSMINUS

# elif defined(wasm32_HOST_ARCH)

#if defined(CMINUSMINUS)
#else // CMINUSMINUS

#include <errno.h>

typedef void* Condition;
typedef void* Mutex;
typedef void* OSThreadId;

#define OSThreadProcAttr

#endif // CMINUSMINUS

# elif defined(THREADED_RTS)
#  error "Threads not supported"
# endif


#if !defined(CMINUSMINUS)
//
// General thread operations
//
extern RTS_PUBLIC OSThreadId osThreadId      ( void );
extern RTS_PUBLIC void shutdownThread        ( void )   STG_NORETURN;
extern RTS_PUBLIC void yieldThread           ( void );

typedef void* OSThreadProcAttr OSThreadProc(void *);

extern RTS_PUBLIC int  createOSThread        ( OSThreadId* tid, const char *name,
                                    OSThreadProc *startProc, void *param);
#if !defined(mingw32_HOST_OS)
extern RTS_PUBLIC int  createAttachedOSThread( OSThreadId *tid, const char *name,
                                    OSThreadProc *startProc, void *param);
#endif
extern RTS_PUBLIC bool osThreadIsAlive       ( OSThreadId id );
extern RTS_PUBLIC void interruptOSThread     ( OSThreadId id );
extern RTS_PUBLIC void joinOSThread          ( OSThreadId id );

//
// Condition Variables
//
extern RTS_PUBLIC void initCondition         ( Condition* pCond );
extern RTS_PUBLIC void closeCondition        ( Condition* pCond );
extern RTS_PUBLIC void broadcastCondition    ( Condition* pCond );
extern RTS_PUBLIC void signalCondition       ( Condition* pCond );
extern RTS_PUBLIC void waitCondition         ( Condition* pCond, Mutex* pMut );

// Like waitCondition but with a maximum timeout duration. As the name
// suggests, this is a relative time duration, not an absolute expiry time.
// Returns false on timeout, true otherwise.
extern RTS_PUBLIC bool waitConditionTimedRelative ( Condition* pCond, Mutex* pMut,
                                                    Time timeout );

//
// Mutexes
//
// Even in the non-threaded RTS we use threads and mutexes! In particular the
// timer/ticker is implemented using a thread. And using threads needs locks.
// In particular we need locks for the data shared between the timer/ticker
// thread and the thread running the main capability.
#if defined(HAVE_PREEMPTION)
extern RTS_PUBLIC void initMutex             ( Mutex* pMut );
extern RTS_PUBLIC void closeMutex            ( Mutex* pMut );

// The "always" variants do locking in the threaded and non-threaded RTS.
// The normal variants below are no-ops in the non-threaded RTS.
#define ACQUIRE_LOCK_ALWAYS(l) OS_ACQUIRE_LOCK(l)
#define TRY_ACQUIRE_LOCK_ALWAYS(l) OS_TRY_ACQUIRE_LOCK(l)
#define RELEASE_LOCK_ALWAYS(l) OS_RELEASE_LOCK(l)
#define ASSERT_LOCK_HELD_ALWAYS(l) OS_ASSERT_LOCK_HELD(l)
#else
// And just to be a bit confusing, the always variants are still no-ops when we
// do not HAVE_PREEMPTION, since then we don't have threads or mutexes at all.
#define ACQUIRE_LOCK_ALWAYS(l)
#define TRY_ACQUIRE_LOCK_ALWAYS(l) 0
#define RELEASE_LOCK_ALWAYS(l)
#define ASSERT_LOCK_HELD_ALWAYS(l)
#endif

// Processors and affinity
RTS_PUBLIC void setThreadAffinity (uint32_t n, uint32_t m);
RTS_PUBLIC void setThreadNode (uint32_t node);
RTS_PUBLIC void releaseThreadNode (void);
#endif // !CMINUSMINUS

#if defined(THREADED_RTS)

#define ACQUIRE_LOCK(l) OS_ACQUIRE_LOCK(l)
#define TRY_ACQUIRE_LOCK(l) OS_TRY_ACQUIRE_LOCK(l)
#define RELEASE_LOCK(l) OS_RELEASE_LOCK(l)
#define ASSERT_LOCK_HELD(l) OS_ASSERT_LOCK_HELD(l)

#else

// No-ops in the non-threaded RTS. See also the _ALWAYS variants above.
#define ACQUIRE_LOCK(l)
#define TRY_ACQUIRE_LOCK(l) 0
#define RELEASE_LOCK(l)
#define ASSERT_LOCK_HELD(l)

#endif /* defined(THREADED_RTS) */

#if !defined(CMINUSMINUS)
//
// Support for forkOS (defined regardless of THREADED_RTS, but does
// nothing when !THREADED_RTS).
//
RTS_PUBLIC int forkOS_createThread ( HsStablePtr entry );

//
// Free any global resources created in OSThreads.
//
RTS_PUBLIC void freeThreadingResources(void);

//
// Returns the number of processor cores in the machine
//
RTS_PUBLIC uint32_t getNumberOfProcessors (void);

//
// Support for getting at the kernel thread Id for tracing/profiling.
//
// This stuff is optional and only used for tracing/profiling purposes, to
// match up thread ids recorded by other tools. For example, on Linux and OSX
// the pthread_t type is not the same as the kernel thread id, and system
// profiling tools like Linux perf, and OSX's DTrace use the kernel thread Id.
// So if we want to match up RTS tasks with kernel threads recorded by these
// tools then we need to know the kernel thread Id, and this must be a separate
// type from the OSThreadId.
//
// If the feature cannot be supported on an OS, it is OK to always return 0.
// In particular it would almost certainly be meaningless on systems not using
// a 1:1 threading model.

// We use a common serialisable representation on all OSs
// This is ok for Windows, OSX and Linux.
typedef StgWord64 KernelThreadId;

// Get the current kernel thread id
RTS_PUBLIC KernelThreadId kernelThreadId (void);

#endif /* CMINUSMINUS */
