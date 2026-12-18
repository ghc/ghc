/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team 2020-2026
 *
 * An I/O manager based on the Linux epoll API.
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"
#include "RtsFlags.h" // needed by SET_HDR macro

#include "IOManager.h" // defines IOMGR_ENABLED_EPOLL

#if defined(IOMGR_ENABLED_EPOLL)

#include "Capability.h"
#include "Threads.h"
#include "Schedule.h"
#include "Prelude.h"
#include "RtsUtils.h"
#include "rts/Time.h"
#include "Trace.h"

#include "EPoll.h"

#include <unistd.h>
#include <limits.h>
#include <errno.h>
#include <fcntl.h>
#include <sys/epoll.h>

#include "IOManagerInternals.h"
#include "UserSignals.h"
#include "Timeout.h"
#include "FdWakeup.h"

/******************************************************************************

This I/O manager is based on the Linux epoll API.

    int epoll_create1(int flags);
    int epoll_ctl(int epfd, int op, int fd, struct epoll_event *event);
    int epoll_wait(int epfd, struct epoll_event events[.maxevents],
                   int maxevents, int timeout);
    or preferably (for higher time resolution):
    int epoll_pwait2(int epfd, struct epoll_event events[.maxevents],
                     int maxevents, const struct timespec *timeout,
                     const sigset_t *sigmask);

The epoll API improves on the classic Unix select() and poll() schemes by
maintaining the set of fds and events we are intereted in -- in an incremental
way. By contrast, with select() and poll() the entire set of fds and events has
to be passed to the kernel each time they're called, which make them inherently
O(n) in the number of events. With epoll we tell the kernel about each fd and
event of interest (using epoll_ctl) and then separatly we can ask to wait on
events on any of the fds (using epoll_wait). The events of interest are
persistent across many calls to wait on events.

This is clearly a much more efficient scheme, that can scale to many thousands
of file descriptors. It is however quite an awkward API for us to use.
Furthermore, it has some truely impressive and fundamental design flaws, but
more on that later.

The I/O manager gets requests for I/O notification from Haskell threads, and
these requests can sometimes be about the same fd. It is somewhat inconvenient
that epoll is a per-fd based API. It is per-fd in the sense that it wants us to
tell it everything to do with a single fd in one go. It is inconvenient because
we must group all our requests by the combination of fd and read/write.

So in particular if we get asked for readiness notification for reading on an
fd where we were not waiting on this fd at all, for read or write, we have to
use EPOLL_CTL_ADD, but if we were already waiting for writes and we have
a read request we have to use EPOLL_CTL_MOD. (One might also think that if we
are already waiting for reads and we get another request for reads then we
would have nothing to do, but due to epoll design flaws we will still use an
EPOLL_CTL_MOD in this situation.)

The CapIOManager structure for this I/O manager contains:

  int epoll_fd;
  ClosureTable              aiop_table;
  int                       fd_table_capacity;
  struct aiop_fd_list      *aiop_fd_list_table;
  struct aiop_fd_list_elem *aiop_fd_list_elem_table;
  uint16_t                 *epoll_cookie_table;
  StgTimeoutQueue          *timeout_queue;

The aiop_table contains the StgAsyncIOOp for each I/O operation. We use this
table in its non-compact mode (because this mode is simpler, and for epoll we do
not need the table to be compact).

The epoll API requires us to group requests by fd, so we maintain per-fd lists
of completions. The lists are maintained in auxiliary tables.
The aiop_fd_list_table is indexed by fd and contains the per-fd lists for
both read and writes. These list head pointers point into the
aiop_fd_list_elem_table. The aiop_fd_list_elem_table entries are chained
together into linked lists via the next field. There is one list per fd,rw pair,
i.e. all readers of a fd are on one chain, and all writers are on another. The
pointers are via array index, with -1 as the "null pointer".


Note [EPoll design flaws]
~~~~~~~~~~~~~~~~~~~~~~~~~

Now, we must understand and accept the flaws in the design of epoll, since
this has a significant impact on how we implement this I/O manager, and it
explains the somewhat odd-looking things we have to do as work arounds.

Other well informed rants:
http://cvs.schmorp.de/libev/ev_epoll.c
https://github.com/python-trio/trio/blob/cb48b33a42b09dde955617f93923ed8f5fa02426/trio/_core/_io_epoll.py#L22-L177

The main flaw in the design of epoll, is a mismatch between the primary key
used the epoll API and the primary key used in the epoll internals for the
entity that is registered.

Specifically:
 * the API for registering interest or receiving notification is in terms of
   an /fd/,
 * the actual entity that gets added to an epoll set is not an fd, but an
   underlying /file/ object. The original fd is kept too.

What is the difference? An fd is a reference to a file object. There can be
many fd references to the same shared file object. This mismatch causes no end
of weird behaviour. For example, if a file is inherited by a child process, and
the fd in the parent process is closed then we can still receive notifications
for an fd that was closed! This is because the underlying file object is still
alive, since the child process has a reference to it. Even more confusingly,
the local fd can have been recycled and used for a new unrelated file, but
epoll may still notify us about the old file using an fd number that now refers
to a different file. In both of these examples it is impossible to remove the
the stale registration because we do not have an open fd to the file to use
with epoll_ctl. So there is no way to silence this notification and we cannot
read/write from a closed fd, so every call to epoll_wait would find the same
event and it would never be able to sleep, resulting in a busy loop.

It is quite clear that this buggy behaviour will not be fixed. The scheme we
use is the one suggested by the trio project documentation, linked above. This
scheme is:

 * to always use EPOLLONESHOT;
 * after a one-shot notification do /not/ de-register the fd;
 * for correctness do /not/ rely on unregistering our interest in an fd before
   closing the fd;
 * on (re-)gistering an fd, always use EPOLL_CTL_MOD but fall back to
   EPOLL_CTL_ADD in case the kernel thinks the fd is not registered.

The EPOLLONESHOT modifier when registering a fd means that after an event
is reported on the fd, the file remains registered but the events of interest
for the file are empty. This avoids repeated spurious/stale notifications.

A trick that libev uses is to keep track of a cookie value for each fd, and to
include that cookie value into the struct epoll_event's user data field. Then
if the event we get back from the kernel via epoll_wait has the wrong cookie
value then we know it is stale and not a notification we are interested in.
Specifically, libev uses a simple 32bit counter as the cookie value, which it
increments on every _successful_ call to epoll_ctl.

Another interesting quirk of epoll is that its interest registrations are weak
references to the file: the interest registration does not keep the file open
and indeed the registration is silently removed when the file is closed. Note
that this is not when the fd is closed, but when the last fd referencing the
file is closed (as per the discussion above). This means we do not /have/ to
unregister interest in an fd before closing, but we do have to cope with
spurious notifications for the fd after we close it.

A consequence of not being informed before fds are closed is that we cannot
rely on our tracking structures to know that an fd is still registered: the
fd could have been closed without all the requests for I/O notification from
Haskell threads being completed or cancelled (although this would be a
programmer error). In particular this means that when registering interest we
must always use epoll_ctl, we cannot optimise the case of e.g. registering
interest in reading when we already have a reader waiting. The file could have
been closed in between, but using EPOLL_CTL_MOD will detect this.


Note [EPoll I/O manager design concepts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

[EC1] The epoll interest set entries are removed by the kernel when the file is
      closed, and without the I/O manager being informed. We do not receive any
      epoll notification when files are closed.
[EC2] Epoll interest set entries *cannot* be added without our control. We can
      (and do) rely on this asymmetry.
[EC3] We can receive notifications for fds even after we close the fd.
      - We use a cookie to detect notifications for old interest registrations
        for different files that have been given the same recycled fd.
      - We cannot detect if a stale notification occurs for a file that was
        waited on and closed during the wait (assuming the program does not
        unregister, and assuming the notification occurs before the fd gets
        recycled and used in a new registration).
[EC4] Single shot mode (EPOLLONESHOT) means we get at most one notification per
      registration, including at most one stale notification. It also means
      that after notification, the interest registration still exists but with
      an empty mask of event types. So further subsequent registration must be
      done with EPOLL_CTL_MOD (unless the file is closed, as in point [EC1]).
[EC5] EPOLL_CTL_ADD can fail due to bad fd or due to the file type not being
      supported by epoll, like regular files.
[EC6] EPOLL_CTL_MOD failing when we know we have an existing registration
      must be due to [EC1], but a corollary is that the fd we are trying to
      register _must_ refer to a different file than the previous fd. Thus
      all existing waiters must be stale and should be removed/cancelled, and
      waiting threads need to be interrupted by an exception.

Note [EPoll I/O manager design choices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

We /always/ use EPOLLONESHOT, and we rely on its behaviour. This is fundamental
to solving the stale notification problem. It ensures that stale notifications
happen at most once. It's also a helpful optimisation for us: the Haskell
threadWaitRead/Write is only a request for a single shot notification, but in
many applications (especially with sockets) there will be repeated requests for
the same fd. So avoiding having to EPOLL_CTL_DEL after each notification is an
optimisation. We only need a single epoll_ctl call per threadWaitRead/Write.

We do implement stale notification detection, much like libev. We modify the
libev scheme slightly and increment it only on every successful call to
epoll_ctl where we use EPOLL_CTL_ADD, since this is the only time the file
object can change. We also only use a 16 bit counter, which seems like it ought
to be enough.

We do /not/ rely on the I/O manager being notified of an fd being closed
(neither before nor after, neither by the application nor the kernel). We rely
on the epoll weak reference semantics to clean up the epoll interest set when
the file is closed, and do not unregister interest ourselves. A consequence of
this is that we never use epoll_ctl with EPOLL_CTL_DEL. We also avoid any
dynamic resource allocation per fd, since we would not be able to deallocate
this promptly (since we are not informed of the last use of an fd).

We /always/ use epoll_ctl with EPOLL_CTL_MOD whenever a Haskell thread wants to
wait on an fd. If the kernel tells us the fd is not registered yet then we
make a second epoll_ctl call with EPOLL_CTL_ADD. In this situation we can also
clear out any stale waiters on this fd.

We use epoll_ctl with EPOLL_CTL_MOD even if we have existing threads waiting on
the fd. Since fds are closed without notifying the I/O manager, then in an
application that does not cancel its threadWaitRead/Write calls before closing
an fd, we could have existing stale waiters. We can only find out that they are
stale by calling epoll_ctl with EPOLL_CTL_MOD. If this fails because the fd is
not registered then we know the existing waiters are stale. If we did not do
this then the new thread would be blocked forever, since we will never receive
a notification for the closed file (that the fd previously referred to).
Although one could argue that this only happens for badly written applications,
the problem is it is not modular: any stale waiter, e.g. from one library,
could affect correctly written code in the same application that is unlucky
enough to get allocated the same fd number. By always using epoll_ctl, the
problem of stale waiters becomes self-limiting rather than accumulating.

We do /not/ track which fds we have outstanding registrations for. It might
seem like an appealing optimisation, to be able to use epoll_ctl EPOLL_CTL_ADD
the first time when we know there is no previous registration. However, once an
application reaches a steady number of fds the opportunity for an optimisation
goes away. So it adds complexity and is not a very useful optimisation. It
would only help on the first use of each fd number (not instance, fd number).
Suppose we used a bit per fd to track if we had registered interest in this fd.
Since we do not know when fds are unregistered, then this would tend towards
the bit always being set for each fd. In any case, the number of epoll_ctl
calls would be the same: either we use EPOLL_CTL_DEL on last use and then
EPOLL_CTL_ADD when the fd number is next used, or we do not use EPOLL_CTL_DEL
and so must use EPOLL_CTL_MOD first, followed by EPOLL_CTL_ADD if the kernel
tells us the fd is not currently registered.


Note [epoll: adding interest when adding an AsyncIOOp]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Cases:
1. no existing threads waiting;
2. existing threads waiting.

We use EPOLL_CTL_MOD first and on ENOENT error use EPOLL_CTL_ADD.

If EPOLL_CTL_MOD fails then in case 2 we clear and notify any waiting
AsyncIOOps since it means the fd got recycled. It is a programming mistake to
have any such threads waiting, but for robustness we throw a ResourceVanished
exception in this situation because the next operation a thread is likely to
take after waiting on the fd is to read/write the fd, but the fd now refers to
a different file!

We expect typical behaviour is that a single file (via an fd) will be used
multiple times with threadWaitRead/Write. Consider for example a socket: we
would typically expect more than one read/write cycle before the socket is
closed. Thus, in case 1, it's likely (but not certain) that we have an existing
registration for this file from previous uses of threadWaitRead/Write on this
file, due to using EPOLLONESHOT. In case 2, it's even more likely that there is
an existing registration for this file, since it is only in an incorrectly
written application that there will be stale readers/writers. So either way it
is better to try first with MOD and then use ADD, rather than the other way
around.


Note [epoll: removing interest when cancelling an AsyncIOOp]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

This is when we remove only a single waiter, leaving any other waiters.

Cases:
1. Removing the last reader or writer, leaving no readers or writers.
2. Removing the last reader or writer, leaving remaining readers or writers.
3. Otherwise, not removing a last reader or writer.

Actions:
1. Use EPOLL_CTL_MOD to set the empty mask in the interest set entry. This is
   consistent with the EPOLLONESHOT behaviour.
2. Use EPOLL_CTL_MOD for the remaining events.
3. Do nothing.

In actions 1. & 2. it is possible for EPOLL_CTL_MOD to fail with ENOENT. Like
with adding interest, in this situation if there are waiting AsyncIOOps we
know they are stale and should cancel them.

The mask in action 1. is not quite empty: epoll always waits for EPOLLERR and
EPOLLHUP (see man epoll_ctl), also after EPOLL_CTL_MOD with no events. So after
a cancel we can still get one ERR or HUP event for the fd, with the current
cookie but with no waiters, e.g. when the other end of a pipe is closed.
processIOCompletions must accept such an event.


Note [epoll: removing interest after being notified of I/O readiness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Cases:
1. Only waiting reader, or only waiting writers, but not both.
2. Both waiting readers and writers.

Actions:
1. Do nothing. We rely on EPOLLONESHOT to set the events to empty.
2. Use EPOLL_CTL_MOD for the remaining events.

We use EPOLLONESHOT when registering interest in events. This means that when
an event of interest occurs then the fd is disabled in the epoll set, but not
deleted. We expect that there will probably be more I/O on the same fd, so we
do not delete it from the epoll set.


Note [epoll errors]
~~~~~~~~~~~~~~~~~~~

From the epoll_ctl man page:

> EBADF  epfd or fd is not a valid file descriptor.

This can occur with CTL_ADD or MOD. In the ADD case it means the fd was invalid
in the first place. With MOD it means the file was closed and the fd has not
yet been recycled. Note that if the file was closed and the fd number _has_
been recycled then we expect to get ENOENT.

> EEXIST op was EPOLL_CTL_ADD, and the supplied file descriptor fd is already
> registered with this epoll instance.

We therefore assume this cannot occur with MOD. We must handle it for ADD.

> ENOENT op was EPOLL_CTL_MOD or EPOLL_CTL_DEL, and fd is not registered with
> this epoll instance.

We therefore assume this cannot occur with ADD. We must handle it for MOD.

> EINVAL epfd is not an epoll file descriptor, or fd is the same as epfd, or
> the requested operation op is not supported by this interface.

The first two cases should not be possible by correct use of the interface. The
third is underspecified in the docs but probably refers to using operation
codes or flags that are not supported. We treat this as an internal/impossible
error that should never occur.

> EINVAL An invalid event type was specified along with EPOLLEXCLUSIVE in
> events.
> EINVAL op was EPOLL_CTL_MOD and events included EPOLLEXCLUSIVE.
> EINVAL op was EPOLL_CTL_MOD and the EPOLLEXCLUSIVE flag has previously been
> applied to this epfd, fd pair.
> EINVAL EPOLLEXCLUSIVE was specified in event and fd refers to an epoll instance.

We do not use EPOLLEXCLUSIVE (since it is incompatible with EPOLLONESHOT) so
these error cases should never occur.

> ELOOP  fd refers to an epoll instance and this EPOLL_CTL_ADD operation would
> result in a circular loop of epoll instances monitoring one another or a
> nesting depth of epoll instances greater than 5.

We do not add our epoll fd to any other epoll set, nor expose it for the
application to do similarly. Thus this error should never occur.

> ENOMEM There was insufficient memory to handle the requested op control
> operation.
> ENOSPC The limit imposed by /proc/sys/fs/epoll/max_user_watches was
> encountered while trying to register (EPOLL_CTL_ADD) a new file descriptor on
> an epoll instance.  See epoll(7) for further details.

We can try throwing resource exceptions. Although the docs only mention ENOSPC
for EPOLL_CTL_ADD, we conservatively allow it for EPOLL_CTL_MOD too. This is
hard to test and it's easy to handle it like ENOMEM.

> EPERM  The target file fd does not support epoll.  This error can occur if fd
> refers to, for example, a regular file or a directory.

Empirical evidence tells us that this happens both for EPOLL_CTL_ADD and for
EPOLL_CTL_MOD. The latter is a bit odd. We might expect ENOENT since the fd
will not be registered yet.

So now summarising the possible errors for EPOLL_CTL_ADD and EPOLL_CTL_MOD:

EPOLL_CTL_ADD   EPOLL_CTL_MOD
 - EEXIST         - ENOENT    -- This is the only difference
 - EBADF          - EBADF
 - EPERM          - EPERM
 - ENOSPC         - ENOSPC
 - ENOMEM         - ENOMEM

We can see that the only difference is that ADD reports if a file is already
registered (EEXIST), whereas MOD reports if the file is not registered (ENOENT).

******************************************************************************/

#if !defined(HAVE_PREEMPTION)
#error The epoll I/O manager expects defined(HAVE_PREEMPTION). For \
       !defined(HAVE_PREEMPTION), use the portable poll or select I/O managers.
#endif

#if !defined(RTS_USER_SIGNALS)
#error The epoll I/O manager expects defined(RTS_USER_SIGNALS). For \
       !defined(RTS_USER_SIGNALS), use the portable poll or select I/O managers.
#endif

#if !defined(THREADED_IDLEGC)
#error The epoll I/O manager expects defined(THREADED_IDLEGC). For \
       !defined(THREADED_IDLEGC), use the portable poll or select I/O managers.
#endif

/* Forward declarations */
static bool enlargeTables(CapIOManager *iomgr, int min_capacity);
static void enlargeFdTables(CapIOManager *iomgr, int fd);
static void notifyIOCompletion(CapIOManager *iomgr, StgAsyncIOOp *aiop);
static void removeFromTables(CapIOManager *iomgr, StgAsyncIOOp *aiop);
static void reportEPollCtlError(void) STG_NORETURN;
static void reportEPollWaitError(void) STG_NORETURN;

enum SpecialFd {
    InterruptFd,  /* iomgr->interrupt_fd_r for interruptIOManager */
    SignalFd      /* iomgr->shared->signal_fd_r */
};
static void insertSpecialFd(CapIOManager  *iomgr,
                            enum SpecialFd special_fd_kind,
                            int            special_fd);
static void processSpecialFd(CapIOManager *iomgr,
                             StgAsyncIOOp *aiop, bool *interrupt);

enum EPollCtl {
    EPollCtlOk,
    EPollCtlFileReady, /* The file is always ready. Don't wait. */
    EPollCtlBadFdNo,   /* Not a valid fd, e.g. was closed. */
    EPollCtlExhausted, /* Kernel resource exhaustion, see epoll_errno. */
    EPollCtlNoEntry    /* The file is not registered. */
};

static enum EPollCtl epollAdjustInterestAdd(CapIOManager *iomgr,
                                            int fd, enum IOReadOrWrite rw,
                                            int *epoll_errno);
static void epollAdjustInterestRemoveOne(CapIOManager *iomgr, int fd);
static void epollAdjustInterestRemoveAll(CapIOManager *iomgr, int fd);

static enum EPollCtl epollCtlAdd(CapIOManager *iomgr, int fd,
                                 enum IOReadOrWrite rw, bool persistent,
                                 int *epoll_errno);
static enum EPollCtl epollCtlMod(CapIOManager *iomgr, int fd,
                                 bool read, bool write, int *epoll_errno);
static void notifyAllStaleWaiters(CapIOManager *iomgr, int fd, int error);

/* The error for stale waiters. errnoToIOError turns EPIPE into
 * ResourceVanished. See Note [epoll: adding interest when adding an AsyncIOOp].
 */
#define STALE_WAITER_ERRNO EPIPE

static void addAiopToFdList(CapIOManager *iomgr,
                            int fd, enum IOReadOrWrite rw, int ix);
static void removeAiopFromFdList(CapIOManager *iomgr,
                                 int fd, enum IOReadOrWrite rw, int ix);
static void sanityCheckFdLists(CapIOManager *iomgr) USED_IF_DEBUG;

/* aiop_fd_list_elem marker to indicate end of list */
#define FDLIST_IX_NULL (-1)

/* aiop_fd_list_elem marker to indicate the entry is unused.
 * This is only used in DEBUG mode.
 */
#define FDLIST_IX_UNUSED (-2)

/* aiop_fd_list_elem marker to indicate the entry is for special fds.
 * This is only used in otherwise unused write head.
 */
#define FDLIST_IX_SPECIALFD (-3)

/* some platforms (e.g. mingw) have a max macro that clashes here */
#ifdef max
#undef max
#endif
static inline int max (int x, int y)
{
    return (x > y ? x : y);
}


/* Called early in RTS startup _before_ the storage manager is initialised,
 * so this is not allowed to allocate on the GC heap.
 */
void initCapabilityIOManagerEPoll(CapIOManager *iomgr)
{
    initClosureTable(&iomgr->aiop_table, ClosureTableNonCompact);
    iomgr->timeout_queue = emptyTimeoutQueue();

    int epoll_fd = epoll_create1(EPOLL_CLOEXEC);
    if (epoll_fd < 0) {
        barf("epoll iomgr: epoll_create failed, errno=%d", errno);
        //TODO: we should add support to fail and use a fallback I/O manager
    }

    iomgr->epoll_fd                = epoll_fd;
    iomgr->fd_table_capacity       = 0;
    iomgr->aiop_fd_list_table      = NULL;
    iomgr->aiop_fd_list_elem_table = NULL;
    iomgr->epoll_cookie_table      = NULL;

    iomgr->n_special_fds = 1                              // interrupt_fd_r
                         + (iomgr->cap->no == 0 ? 1 : 0); // signal_fd_r

    newFdWakeup(&iomgr->interrupt_fd_r, &iomgr->interrupt_fd_w);

    /* The signal pipe is shared across all caps. Only init once. */
    if (iomgr->cap->no == 0) {
        /* forkProcess calls this in the child, which inherits the count */
        iomgr->shared->signals_pending = 0;
        /* See Note [Non-racy signal handling using the self-pipe trick] */
        newNonBlockingPipe(&iomgr->shared->signal_fd_r,
                           &iomgr->shared->signal_fd_w);
    }
}


/* Called late in RtsStartup, once heap allocation is ready. */
void startCapabilityIOManagerEPoll(CapIOManager *iomgr)
{
    /* ClosureTable allocates on the heap, so we can do it here not in init */
    bool ok = enlargeTables(iomgr, iomgr->n_special_fds);
    CHECK(ok);

    int max_special_fd = max(iomgr->interrupt_fd_r,
                             iomgr->cap->no == 0 ?
                             iomgr->shared->signal_fd_r : 0);
    enlargeFdTables(iomgr, max_special_fd);

    insertSpecialFd(iomgr, InterruptFd, iomgr->interrupt_fd_r);

    if (iomgr->cap->no == 0) {
        /* See Note [Non-racy signal handling using the self-pipe trick] */
        insertSpecialFd(iomgr, SignalFd, iomgr->shared->signal_fd_r);
    }
    ASSERT(iomgr->n_special_fds == sizeClosureTable(&iomgr->aiop_table));
    IF_DEBUG(sanity, sanityCheckFdLists(iomgr));
}


/* For special fds, we add a dummy entry to the aiop_table and a
 * corresponding real entry to the aiop_poll_table.
 */
static void insertSpecialFd(CapIOManager  *iomgr,
                            enum SpecialFd special_fd_kind,
                            int            special_fd)
{
    StgAsyncIOOp *aiop  = (StgAsyncIOOp *)allocate(iomgr->cap,
                                                   sizeofW(StgAsyncIOOp));
    SET_HDR(aiop, &stg_ASYNCIOOP_info, CCS_SYSTEM);
    aiop->notify.unused = &stg_ASYNCIO_LIVE0_closure;
    aiop->live          = &stg_ASYNCIO_LIVE0_closure;
    aiop->capno         = iomgr->cap->no;
    aiop->notify_type   = NotifyInternal;
    aiop->outcome       = IOOpOutcomeInFlight;
    aiop->operation     = IOOpCodeWaitRead;
    aiop->fd            = special_fd;
    aiop->internal      = special_fd_kind;

    int ix = insertClosureTable(iomgr->cap, &iomgr->aiop_table, aiop);
    aiop->index = ix;

    addAiopToFdList(iomgr, special_fd, IORead, ix);
    iomgr->aiop_fd_list_table[special_fd].write_head = FDLIST_IX_SPECIALFD;
    IF_DEBUG(sanity, sanityCheckFdLists(iomgr));

    /* We want a persistent registeration here so we do not use
     * EPOLLONESHOT (whereas all user registerations are one shot).
     */
    int epoll_errno;
    enum EPollCtl res;
    res = epollCtlAdd(iomgr, special_fd, IORead, true, &epoll_errno);
    CHECK(res == EPollCtlOk); //TODO: better than check?
}


void freeCapabilityIOManagerEPoll(CapIOManager *iomgr)
{
    if (iomgr->aiop_fd_list_table)      stgFree(iomgr->aiop_fd_list_table);
    if (iomgr->aiop_fd_list_elem_table) stgFree(iomgr->aiop_fd_list_elem_table);
    if (iomgr->epoll_cookie_table)      stgFree(iomgr->epoll_cookie_table);

    if (iomgr->cap->no == 0) {
        int signal_fd_w = iomgr->shared->signal_fd_w;
        RELAXED_STORE_ALWAYS(&iomgr->shared->signal_fd_w, -1);
        close(iomgr->shared->signal_fd_r);
        close(signal_fd_w);
    }
    closeFdWakeup(iomgr->interrupt_fd_r, iomgr->interrupt_fd_w);
    close(iomgr->epoll_fd);
    /* No need to remove any remaining interest set entries,
     * closing the epoll_fd does that anyway.
     */
}


/* Used to implement syncIOWaitReady. */
IOSubmitResult syncIOWaitReadyEPoll(CapIOManager *iomgr, StgTSO *tso,
                                    enum IOReadOrWrite rw, HsInt fd)
{
    StgAsyncIOOp *aiop;
    aiop = (StgAsyncIOOp *)allocateMightFail(iomgr->cap, sizeofW(StgAsyncIOOp));
    if (RTS_UNLIKELY(aiop == NULL)) return IOSubmitResultHeapOverflow;
    SET_HDR(aiop, &stg_ASYNCIOOP_info, iomgr->cap->r.rCCCS);
    aiop->notify.tso     = tso;
    aiop->notify_type    = NotifyTSO;
    aiop->live           = &stg_ASYNCIO_LIVE0_closure;
    tso->block_info.aiop = aiop;
    RELEASE_STORE(&tso->why_blocked, rw == IORead ? BlockedOnRead
                                                  : BlockedOnWrite);
    return asyncIOWaitReadyEPoll(iomgr, aiop, rw, fd);
}


IOSubmitResult asyncIOWaitReadyEPoll(CapIOManager *iomgr, StgAsyncIOOp *aiop,
                                     enum IOReadOrWrite rw, int fd)
{
    /* The fd is an index into the fd tables, which grow to the largest fd.
     * So we reject a negative fd, and an fd past the tables that is not open.
     * For both, epoll_ctl would give EBADF anyway.
     */
    if (RTS_UNLIKELY(fd < 0 || (fd >= iomgr->fd_table_capacity
                                && fcntl(fd, F_GETFD) == -1))) {
        aiop->outcome = IOOpOutcomeFailed;
        aiop->error   = EBADF;
        return -EBADF;
    }
    if (RTS_UNLIKELY(isFullClosureTable(&iomgr->aiop_table))) {
        bool ok = enlargeTables(iomgr, 1);
        if (RTS_UNLIKELY(!ok)) return IOSubmitResultHeapOverflow;
    }
    if (RTS_UNLIKELY(fd >= iomgr->fd_table_capacity)) {
        enlargeFdTables(iomgr, fd);
    }

    /* Adjust the epoll interest set to add a single reader or writer */
    int epoll_errno;
    switch (epollAdjustInterestAdd(iomgr, fd, rw, &epoll_errno)) {

        case EPollCtlOk:
        {
            ASSERT(epoll_errno == 0);

            /* The syncIO wrapper or CMM primop filled in the notify and live
             * fields, we fill the rest.
             */
            aiop->capno     = iomgr->cap->no;
            aiop->outcome   = IOOpOutcomeInFlight;
            aiop->operation = convIOReadOrWriteToIOOpCode(rw);
            aiop->fd        = fd;

            int ix = insertClosureTable(iomgr->cap, &iomgr->aiop_table, aiop);
            aiop->index = ix;

            addAiopToFdList(iomgr, fd, rw, ix);
            IF_DEBUG(sanity, sanityCheckFdLists(iomgr));

            return IOSubmitResultAsyncContinue;
        }

        /* Synchronous success */
        case EPollCtlFileReady:
            ASSERT(epoll_errno > 0);
            aiop->outcome = IOOpOutcomeSuccess;
            aiop->result  = 0;
            return IOSubmitResultSyncSuccess;

        /* Synchronous error or kernel resource exhaustion */
        case EPollCtlBadFdNo:
        case EPollCtlExhausted:
            ASSERT(epoll_errno > 0);
            aiop->outcome = IOOpOutcomeFailed;
            aiop->error   = epoll_errno;
            return -epoll_errno;

        default:
            barf("EPollCtl encoding error");
    }
}


void syncIOCancelEPoll(CapIOManager *iomgr, StgTSO *tso)
{
    StgAsyncIOOp *aiop  = tso->block_info.aiop;
    ASSERT(aiop->notify_type == NotifyTSO);
    ASSERT(indexClosureTable(&iomgr->aiop_table, aiop->index) == aiop);
    asyncIOCancelEPoll(iomgr, aiop);
}


void asyncIOCancelEPoll(CapIOManager *iomgr, StgAsyncIOOp *aiop)
{
    /* We can reliably determine if the aiop is still in progress by checking
     * if the aiop_table still points to this aiop object. This is reliable
     * because each aiop is GC heap allocated, so cannot be recycled until it
     * is no longer retained by the application.
     */
    if (indexClosureTable(&iomgr->aiop_table, aiop->index) == aiop) {

        removeAiopFromFdList(iomgr, aiop->fd, aiop->operation, aiop->index);
        removeFromTables(iomgr, aiop);

        /* Adjust the epoll interest having removed a reader or writer */
        epollAdjustInterestRemoveOne(iomgr, aiop->fd);

        aiop->outcome = IOOpOutcomeCancelled;
        notifyIOCompletion(iomgr, aiop);
    }
    IF_DEBUG(sanity, sanityCheckFdLists(iomgr));
}


static void notifyIOCompletion(CapIOManager *iomgr, StgAsyncIOOp *aiop)
{
    ASSERT(aiop->outcome != IOOpOutcomeInFlight);
    switch (aiop->notify_type) {
        case NotifyTSO:
        {
            /* We should be guaranteed that the tso is still on the same
             * cap because the tso was not on the run queue of any cap and
             * so is not subject to thread migration.
             */
            StgTSO *tso = aiop->notify.tso;
            ASSERT(tso->cap == iomgr->cap);

            //TODO: improve this trace output so we see success/failure/cancel
            debugTrace(DEBUG_iomanager,
                       "notifying thread %" FMT_StgThreadID " of I/O %s "
                       "available on fd %d",
                       tso->id,
                       aiop->outcome == IOOpCodeWaitRead ? "read" : "write",
                       aiop->fd);

            /* Fill in the outcome and result/error on the TSO's stack frame */
            setTsoIOOpOutcome(tso, aiop->outcome, aiop->result);
            pushOnRunQueue(iomgr->cap, tso);
            RELEASE_STORE(&tso->why_blocked, NotBlocked);

            /* For the TSO case, the aiop was only reachable from the TSO
             * itself, and thus it is now no longer be reachable at all.
             */
            IF_NONMOVING_WRITE_BARRIER_ENABLED {
                updateRemembSetPushClosure(iomgr->cap, (StgClosure *)aiop);
            }
            break;
        }
        case NotifyMVar:
            barf("epoll iomgr: MVar notification not yet supported");
            break;

        case NotifyTVar:
            barf("epoll iomgr: TVar notification not yet supported");
            break;

        case NotifyInternal:
            barf("epoll iomgr: notifyIOCompletion NotifyInternal");
            break;
    }
}


/* Called from poll/awaitCompletedTimeoutsOrIOEPoll after a successful
 * epoll_wait() call to process all the I/O completions.
 *
 * Returns true if the poll() was interupted via iomgr->interrupt_fd_r.
 */
static bool processIOCompletions(CapIOManager *iomgr,
                                 int ncompletions,
                                 struct epoll_event events[ncompletions])
{
    /* The scheme we use with epoll is that we are given an array of I/O
     * events, one array entry per fd. We have to map fds to individual
     * notification requests, for read or write or both as appropriate.
     * We use the aiop_fd_list_table which maps the fd to the linked list of
     * aiops waiting on read and the list of aiop waiting on write. We notify
     * for each of those aiops, and clear the appropriate linked list(s).
     */
    debugTrace(DEBUG_iomanager, "processIOCompletions(ncompletions = %d)",
                                ncompletions);
    ASSERT(ncompletions > 0);
    IF_DEBUG(sanity, sanityCheckFdLists(iomgr));

    bool interrupt = false;

    for (int n = 0; n < ncompletions; n++) {

        /* Extract the fd and cookie from the epoll event user data */
        int fd = (uint32_t)events[n].data.u64;      // low  32bits
        uint16_t cookie = events[n].data.u64 >> 32; // high 16bits

        struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];

        /* If the event has the wrong cookie then it is stale and we ignore it.
         * The event will not happen again since we use EPOLLONESHOT.
         */
        if(RTS_UNLIKELY(iomgr->epoll_cookie_table[fd] != cookie)) {
            debugTrace(DEBUG_iomanager,
                       "ignoring spurious epoll notification on fd %d", fd);
            continue;
        }

        bool wake_readers = events[n].events & (EPOLLIN  | EPOLLERR | EPOLLHUP);
        bool wake_writers = events[n].events & (EPOLLOUT | EPOLLERR | EPOLLHUP);

        /* We expect these events to cover everything. While epoll also has
         * EPOLLRDHUP and EPOLLPRI, we never request these, so we should never
         * see them. We don't actually request EPOLLERR | EPOLLHUP either, but
         * these are always reported, whether we ask or not. The other epoll
         * event types are input only.
         *
         * We do not need to do anything special for POLLERR or POLLHUP.
         * (See man epoll_ctl for details). The calling thread will typically
         * try to do I/O after waiting for I/O readiness. Thus for POLLERR
         * they'll discover the error when doing the I/O. And for POLLHUP,
         * there is typically no action required anyway: it's a notification
         * and not an error.
         */
        ASSERT(wake_readers || wake_writers);
        /* See Note [epoll: removing interest when cancelling an AsyncIOOp] */
        ASSERT(fd_list_heads->read_head  >= 0 ||
               fd_list_heads->write_head >= 0 ||
               events[n].events & (EPOLLERR | EPOLLHUP));

        //TODO: add some trace output something like this, see also notifyIOCompletion
        // we want to see that I/O completes, which fds are readable/writeable and
        // which threads get woken up.
        if (wake_readers)
            debugTrace(DEBUG_iomanager,
                       "I/O read available on fd %d, notifying readers", fd);
        if (wake_writers)
            debugTrace(DEBUG_iomanager,
                       "I/O write available on fd %d, notifying readers", fd);

        /* If we have read or write events, process all the waiting aiops.
         *
         * While we could wake just one waiting reader rather than all
         * (avoiding the so-called thundering herd effect) this would be
         * different behaviour from other I/O managers. Also, in practice
         * it is quite unusual to have multiple Haskell threads waiting on the
         * same fd for reading (though common to have one thread reading and
         * one writing).
         *
         * We treat the read and write cases uniformly, using a 2-iteration
         * loop and sized-2 arrays.
         */
        bool wake[2]       = { wake_readers, wake_writers };
        int *list_heads[2] = { &fd_list_heads->read_head,
                               &fd_list_heads->write_head };

        /* Handle special fds: write_head marked as FDLIST_IX_SPECIALFD, and
         * only one reader on the read_head. We do not clear the fd list.
         */
        if (fd_list_heads->write_head == FDLIST_IX_SPECIALFD) {
            int ix = fd_list_heads->read_head;
            int ix_next = iomgr->aiop_fd_list_elem_table[ix].next;
            StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);

            ASSERT(ix_next == FDLIST_IX_NULL); /* only expect one */
            ASSERT(aiop->notify_type == NotifyInternal);
            ASSERT(wake_readers && !wake_writers);
            ASSERT(!(events[n].events & (EPOLLERR | EPOLLHUP)));

            processSpecialFd(iomgr, aiop, &interrupt);
            continue; /* Skip normal processing and fd list reset */
        }

        for (int rw = 0; rw < 2; rw++) {

            if (!wake[rw]) continue;

            int *list_head = list_heads[rw];

            /* Should only get a read event if we have readers, and likewise
             * for write events and writers. The exception is if we get an
             * ERR or HUP event, which is independent of read/write direction.
             */
            ASSERT(*list_head >= 0 ||
                   events[n].events & (EPOLLERR | EPOLLHUP));

            /* iterate over all aiops waiting for this fd */
            int ix = *list_head;
            while (ix != FDLIST_IX_NULL) {
                int ix_next = iomgr->aiop_fd_list_elem_table[ix].next;
                StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);

                ASSERT(aiop->operation == IOOpCodeWaitRead ||
                       aiop->operation == IOOpCodeWaitWrite);
                ASSERT(aiop->outcome == IOOpOutcomeInFlight);
                ASSERT(aiop->notify_type != NotifyInternal);

                aiop->outcome = IOOpOutcomeSuccess;
                aiop->result  = 0;
                removeFromTables(iomgr, aiop);
                notifyIOCompletion(iomgr, aiop);
                ix = ix_next;
            }
            /* reset the list to empty */
            *list_head = FDLIST_IX_NULL;
        }

        /* Adjust the epoll interest having removed all readers or all writers.
         */
        epollAdjustInterestRemoveAll(iomgr, fd);
    }
    IF_DEBUG(sanity, sanityCheckFdLists(iomgr));
    return interrupt;
}


static void processSpecialFd(CapIOManager *iomgr,
                             StgAsyncIOOp *aiop,
                             bool         *interrupt)
{
    ASSERT(aiop->notify_type == NotifyInternal);
    enum SpecialFd special_fd_kind = aiop->internal;
    int fd = aiop->fd;

    switch (special_fd_kind) {
        case InterruptFd:
            ASSERT(fd == iomgr->interrupt_fd_r);
            collectFdWakeup(fd);
            *interrupt = true;
            debugTrace(DEBUG_iomanager, "Received interrupt in epoll I/O manager");
            break;

        /* See Note [Non-racy signal handling using the self-pipe trick] */
        case SignalFd:
            ASSERT(fd == iomgr->shared->signal_fd_r);
            processSignalPipe(iomgr->cap, fd);
            break;

        default:
            barf("processSpecialFd: unexpected fd kind");
    }
}


void pollCompletedTimeoutsOrIOEPoll(CapIOManager *iomgr)
{
    if (!isEmptyTimeoutQueue(iomgr->timeout_queue)) {
        Time now = getMonotonicTime();
        processTimeoutCompletions(iomgr, now);
    }

    if (shouldPoll(iomgr)) {

        const int maxevents = 8;
        struct epoll_event events[maxevents];
        int res;

        do {
            /* Poll for I/O readiness, without waiting. */
#if defined(HAVE_DECL_EPOLL_PWAIT2) && HAVE_DECL_EPOLL_PWAIT2 == 1
            /* We could use epoll_wait here, since we use no timeout, but for
               consistency we use the same syscall as at the other call site. */
            struct timespec tv = (struct timespec) { .tv_sec = 0, .tv_nsec = 0 };
            res = epoll_pwait2(iomgr->epoll_fd, events, maxevents, &tv, NULL);
#else
            res = epoll_wait(iomgr->epoll_fd, events, maxevents, 0);
#endif
            if (res == 0) {
                /* There is no I/O ready. We'll return to the scheduler. */
                break;

            } else if (res > 0) {
                int ncompletions = res;
                ASSERT(ncompletions <= maxevents);
                processIOCompletions(iomgr, ncompletions, events);

            } else if (errno == EINTR) {
              /* We got interrupted by a signal. This is unlikely since we
               * asked epoll_wait() not to wait, but if so we'll return to the
               * scheduler.
               */
                break;

            } else {
                reportEPollWaitError();
            }

        /* Go round again if we got a full batch. We want to collect all
         * available events in one go for efficiency and fairness.
         */
        } while (res == maxevents);
    }
}


bool awaitCompletedTimeoutsOrIOEPoll(CapIOManager *iomgr)
{
    bool interrupt = false; /* got woken up via interruptIOManager */

    /* Loop until we've woken up some threads. This loop is needed because the
     * epoll_wait() timing isn't accurate, we sometimes sleep for a while but
     * not long enough to wake up a thread in a threadDelay. Or we may need to
     * sleep multiple times if we need to sleep longer than the maximum timeout
     * that epoll_wait() supports.
     */
    do {
        /* We do /not/ require that there be pending I/O or pending timers.
         * If there is neither, it's because the scheduler wants us to wait
         * on signals only.
         */

        Time now = getMonotonicTime();
        processTimeoutCompletions(iomgr, now);

        /* If we didn't wake any threads due to expiring timeouts, then we need
         * to wait on I/O. Or to put it another way, even if we did wake some
         * threads, we'll still poll (but not wait) for I/O. This is to ensure
         * we avoid starving threads blocked on I/O.
         */
        bool wait = emptyRunQueue(iomgr->cap);

        int res;
        const int maxevents = 8;
        struct epoll_event events[maxevents];

        do {

            /* Decide if we are going to wait if no I/O is ready, either:
             * poll only, wait indefinitely, or wait until a timeout.
             */
            Time timeout = timeoutWaitTime(iomgr, wait, now);

            nfds_t nfds = sizeClosureTable(&iomgr->aiop_table);
            int n_aiops = nfds - iomgr->n_special_fds;

            if (RTS_UNLIKELY(timeout == -1 && n_aiops == 0)) {
                /* See Note [Deadlock detection without idle GC] */
                interrupt = notifyIdleGcDeadlock();
                if (interrupt) break;
            }

            /* Check for I/O readiness, possibly waiting. */
#if defined(HAVE_DECL_EPOLL_PWAIT2) && HAVE_DECL_EPOLL_PWAIT2 == 1
            struct timespec ts, *timeout_ns = timeoutAsTimespec(timeout, &ts);
            res = epoll_pwait2(iomgr->epoll_fd, events, maxevents,
                               timeout_ns, NULL);

            debugTrace(DEBUG_iomanager,
                "epoll_pwait2(timeout.sec = %lld, timeout.nsec = %lld) = %d",
                (long long) (timeout_ns == NULL ? -1 : timeout_ns->tv_sec),
                (long long) (timeout_ns == NULL ?  0 : timeout_ns->tv_nsec),
                res);
#else
            int timeout_ms = timeoutAsPollTimeout(timeout);
            res = epoll_wait(iomgr->epoll_fd, events, maxevents, timeout_ms);

            debugTrace(DEBUG_iomanager,
                       "epoll_wait(timeout_ms = %d) = %d",
                       timeout_ms, res);
#endif

            if (res == 0) {
                /* Success but there is no I/O ready. This can happen either if
                 * we were not blocking or were in a timed wait and the timeout
                 * occurred before any I/O became ready. Either way, the
                 * do-while loop condition will handle it.
                 */
    #if defined(HAVE_DECL_EPOLL_PWAIT2) && HAVE_DECL_EPOLL_PWAIT2 == 1
                ASSERT(timeout_ns != NULL);
    #else
                ASSERT(timeout_ms != -1);
    #endif

            } else if (res > 0) {
                int ncompletions = res;
                ASSERT(ncompletions <= maxevents);
                interrupt |= processIOCompletions(iomgr, ncompletions, events);
                /* We do _not_ need to check for timeouts again here. We know
                 * that epoll_wait() returned due to I/O being ready before
                 * the timeout. If we were woken late by the OS then we may be
                 * past the first timer wake time, but we do _not_ eagerly
                 * process the timer. This is probably the desired behaviour
                 * for "timeout $ do someio".
                 */

            } else if (errno == EINTR) {
                /* We got interrupted by a signal.
                 *
                 * Signals of note:
                 *  + signals with a user handler: these will be delivered to
                 *    us via the signal_fd_r pipe, which we handle by starting
                 *    new threads, which will terminate the loop (non-empty run
                 *    queue).
                 *  + The backup ctl-c signal handler sets sched_state, and to
                 *    avoid races, it also calls interruptIOManagerPoll (which
                 *    causes interrupt_fd_r to become ready). We're in the
                 *    EINTR case here so we know the signal arrived while we
                 *    were waiting, so it is the getSchedState condition that
                 *    will will terminate the loop. (If the signal arrives
                 *    before the call to poll then we will notice interrupt_fd_r
                 *    is ready and set interrupt=true, which will terminate the
                 *    loop).
                 *
                 * For any other interruption we will go round the do-while
                 * loop again.
                 */

            } else {
                reportEPollWaitError();
            }

            /* Go round again if we got a full batch. We want to collect all
             * available events in one go for efficiency and fairness.
             * But don't wait next time!
             */
            wait = false;
        } while (res == maxevents);

    } while (emptyRunQueue(iomgr->cap)
         && !interrupt
         && (getSchedState() == SCHED_RUNNING));
    return !interrupt;
}

static void reportEPollCtlError(void)
{
    sysErrorBelch("epoll iomgr: epoll_ctl failed");
    stg_exit(EXIT_FAILURE);
}


static void reportEPollWaitError(void)
{
    sysErrorBelch("epoll iomgr: epoll_wait failed");
    stg_exit(EXIT_FAILURE);
}


void interruptIOManagerEPoll(CapIOManager *iomgr)
{
    sendFdWakeup(iomgr->interrupt_fd_w);
}


int installUserSignalHandlerEPoll(int sig, int spi, sigset_t *mask,
                                  bool nocldstop)
{
    return installSignalHandler(sig, spi, mask, nocldstop,
                                selfPipeSignalHandler);
}


/* Helper function to double the size of the aiop_table and
 * aiop_fd_list_elem_table.
 */
static bool enlargeTables(CapIOManager *iomgr, int min_capacity)
{
    int oldcapacity = capacityClosureTable(&iomgr->aiop_table);
    int newcapacity = max(min_capacity, oldcapacity * 2);

    bool ok = enlargeClosureTable(iomgr->cap, &iomgr->aiop_table, newcapacity);
    if (RTS_UNLIKELY(!ok)) return false;

    /* Update the auxiliary aiop_fd_list_elem_table to match */
    iomgr->aiop_fd_list_elem_table =
        stgReallocBytes(iomgr->aiop_fd_list_elem_table,
                        sizeof(struct aiop_fd_list_elem) * newcapacity,
                        "Epoll.c: enlargeTables");

    /* Initialise the new part of the aiop_fd_list_elem_table */
    DEBUG_ONLY(
        for (int i = oldcapacity; i < newcapacity; i++) {
            iomgr->aiop_fd_list_elem_table[i] = (struct aiop_fd_list_elem) {
                                                  .next = FDLIST_IX_UNUSED
                                                };
        }
    );
    return true;
}


/* Helper function to increase the size of the tables indexed by fd:
 * aiop_fd_list_table and epoll_cookie_table. The new size has to be big
 * enough to cover the fd number that triggered the request.
 */
static void enlargeFdTables(CapIOManager *iomgr, int fd)
{
    int oldcapacity = iomgr->fd_table_capacity;
    int newcapacity = max(fd+1, oldcapacity * 2);
    iomgr->fd_table_capacity = newcapacity;

    iomgr->aiop_fd_list_table =
        stgReallocBytes(iomgr->aiop_fd_list_table,
                        sizeof(struct aiop_fd_list) * newcapacity,
                        "Epoll.c: enlargeFdTables");
    iomgr->epoll_cookie_table =
        stgReallocBytes(iomgr->epoll_cookie_table,
                        sizeof(uint16_t) * newcapacity,
                        "Epoll.c: enlargeFdTables");


    /* Initialise the new part of the tables */
    for (int i = oldcapacity; i < newcapacity; i++) {
        iomgr->aiop_fd_list_table[i]  = (struct aiop_fd_list) {
                                          .read_head  = FDLIST_IX_NULL,
                                          .write_head = FDLIST_IX_NULL,
                                        };
        iomgr->epoll_cookie_table[i] = 0;
    }
}


/* Remove from the completion table and per-fd lists.
 */
static void removeFromTables(CapIOManager *iomgr, StgAsyncIOOp *aiop)
{
    int ix = aiop->index;
    ASSERT(iomgr->aiop_fd_list_elem_table[ix].next != FDLIST_IX_UNUSED);

    removeClosureTable(iomgr->cap, &iomgr->aiop_table, ix);
    aiop->index = -1; //TODO: assert not -1 elsewhere

    //TODO: this next like actually broke the iterating over the fd list
    // we should provide a proper abstraction for the fd lists that is
    // not sensitive to this.
    DEBUG_ONLY(iomgr->aiop_fd_list_elem_table[ix].next = FDLIST_IX_UNUSED);
}


/* Adjust the epoll interest set for an AsyncIOOp that needs to wait on read or
 * write on a given fd. This is used when adding a new AsyncIOOp.
 *
 * This requires that the new AsyncIOOp *has not yet been* added into the
 * aiop_fd_list_table, because we need to know the state beforehand.
 *
 * See Note [epoll: adding interest when adding an AsyncIOOp] for further
 * details.
 */
static enum EPollCtl epollAdjustInterestAdd(CapIOManager *iomgr,
                                            int fd, enum IOReadOrWrite rw,
                                            int *epoll_errno)
{
    bool have_readers = iomgr->aiop_fd_list_table[fd].read_head  >= 0;
    bool have_writers = iomgr->aiop_fd_list_table[fd].write_head >= 0;

    /* Did we have any waiting readers or writers already? */
    bool had_waiters = have_readers || have_writers;

    /* Modify for the new waiter */
    if (rw == IORead) {
        have_readers = true;
    } else {
        have_writers = true;
    }

    /* Adjust the epoll interest set for adding one more waiter. */
    enum EPollCtl modresult =
        epollCtlMod(iomgr, fd, have_readers, have_writers, epoll_errno);
    switch (modresult) {
        case EPollCtlOk:
            break;

        case EPollCtlNoEntry:
            if (RTS_UNLIKELY(had_waiters)) {
                notifyAllStaleWaiters(iomgr, fd, STALE_WAITER_ERRNO);
            }
            /* fd not yet registered, register it now */
            modresult = epollCtlAdd(iomgr, fd, rw, false, epoll_errno);
            break;

        case EPollCtlBadFdNo:
        case EPollCtlFileReady:
            if (RTS_UNLIKELY(had_waiters)) {
                notifyAllStaleWaiters(iomgr, fd, STALE_WAITER_ERRNO);
            }
            /* But do not use epollCtlAdd, we know the result already */
            break;

        case EPollCtlExhausted:
            if (had_waiters) {
                /* Not a user error, report the exhaustion */
                notifyAllStaleWaiters(iomgr, fd, *epoll_errno);
            }
            break;
    }
    return modresult;
}

/* Forward decl of helper */
static void epollAdjustInterestRemove(CapIOManager *iomgr, int fd,
                                      bool have_readers,
                                      bool have_writers);

/* Adjust the epoll interest set after removing /all/ AsyncIOOps that had been
 * waiting on read or waiting on write on a given fd, after epoll_wait notified
 * us of an event.
 *
 * We rely here on the context that epoll_wait notified us of an event and that
 * we are using EPOLLONESHOT: this leaves the fd registered but with no events
 * of interest. This allows an optimisation for the common case that there's
 * now now waiters: do nothing. Otherwise we have to re-arm for the remaining
 * waiters.
 *
 * This requires that the old AsyncIOOps *have already been* removed from the
 * aiop_fd_list_table, because we need to know the state afterwards.
 *
 * See Note [epoll: removing interest after being notified of I/O readiness]
 * for further details.
 */
static void epollAdjustInterestRemoveAll(CapIOManager *iomgr, int fd)
{
    struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];
    bool have_readers = (fd_list_heads->read_head  >= 0);
    bool have_writers = (fd_list_heads->write_head >= 0);
    ASSERT(!have_readers || !have_writers);

    if (have_readers || have_writers) {
        epollAdjustInterestRemove(iomgr, fd, have_readers, have_writers);
    }
}

/* Adjust the epoll interest set after to removing a single existing AsyncIOOp
 * that had been waiting on read or write on a given fd. This is used when
 * cancelling a single AsyncIOOp.
 *
 * There may now be no waiting aiops, in which case we will update the interest
 * set entry to be for an empty set of events.
 *
 * This requires that the old AsyncIOOp *has already been* removed from the
 * aiop_fd_list_table, because we need to know the state afterwards.
 *
 * See Note [epoll: removing interest when cancelling an AsyncIOOp] for further
 * details.
 */
static void epollAdjustInterestRemoveOne(CapIOManager *iomgr, int fd)
{
    struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];
    bool have_readers = (fd_list_heads->read_head  >= 0);
    bool have_writers = (fd_list_heads->write_head >= 0);

    epollAdjustInterestRemove(iomgr, fd, have_readers, have_writers);
}


/* Helper to synchronise the epoll interest set for an fd for the given events.
 * Used by epollAdjustInterestRemoveAll and epollAdjustInterestRemoveOne above.
 */
static void epollAdjustInterestRemove(CapIOManager *iomgr, int fd,
                                      bool have_readers,
                                      bool have_writers)
{
    int epoll_errno;
    enum EPollCtl modresult =
        epollCtlMod(iomgr, fd, have_readers, have_writers, &epoll_errno);
    switch (modresult) {
        case EPollCtlOk:
            ASSERT(epoll_errno == 0);
            break;

        case EPollCtlFileReady:
        case EPollCtlBadFdNo:
        case EPollCtlNoEntry:
        case EPollCtlExhausted:
            /* Our records show that we _did_ register interest in this file
             * but the kernel now tells us the fd is not registered.
             *
             * The exact reason differs, but the action to do is the same. We
             * must clear and notify any existing waiters.
             *
             * EPollCtlFileReady: fd got recycled to point to a regular file
             * EPollCtlBadFdNo: fd was closed and has not been recycled
             * EPollCtlNoEntry: fd got recycled to point to a non-file.
             * EPollCtlExhausted: some resource exhaustion. We cannot
             *   re-register interest on behalf of the remaining readers or
             *   writers due to resource exhaustion. Cancel them with an error.
             */
            ASSERT(epoll_errno > 0);
            if (have_readers || have_writers) {
                notifyAllStaleWaiters(iomgr, fd,
                                      modresult == EPollCtlExhausted
                                        ? epoll_errno : STALE_WAITER_ERRNO);
            }
            break;
    }
}


static void notifyAllStaleWaiters(CapIOManager *iomgr, int fd, int error)
{
    debugTrace(DEBUG_iomanager,
               "Waiters remaining on fd %d after it has been closed. "
               "This is a program error.", fd);

    int *list_heads[2] = { &iomgr->aiop_fd_list_table[fd].read_head,
                           &iomgr->aiop_fd_list_table[fd].write_head };

    /* for read_head and write_head */
    for (int rw = 0; rw < 2; rw++) {
        int *list_head = list_heads[rw];

        /* iterate over all aiops waiting for this fd:
         * cancel and remove them
         */
        int ix = *list_head;
        while (ix != FDLIST_IX_NULL) {
            int ix_next = iomgr->aiop_fd_list_elem_table[ix].next;
            StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);
            removeFromTables(iomgr, aiop);
            aiop->outcome = IOOpOutcomeFailed;
            aiop->error   = error;
            notifyIOCompletion(iomgr, aiop);
            ix = ix_next;
        }
        /* reset the list to empty */
        *list_head = FDLIST_IX_NULL;
    }
}


static enum EPollCtl epollCtlAdd(CapIOManager *iomgr, int fd,
                                 enum IOReadOrWrite rw, bool persistent,
                                 int *epoll_errno)
{
    uint16_t cookie      = iomgr->epoll_cookie_table[fd];
    uint16_t next_cookie = cookie+1; // Wrap to 16 bits
    struct epoll_event event = {
        .events   = (rw == IORead ? EPOLLIN : EPOLLOUT)
                  | (persistent ? 0 : EPOLLONESHOT),
        .data.u64 = ((uint64_t) (uint32_t) fd)        // low  32bits
                  | (((uint64_t) next_cookie) << 32)  // high 16bits
    };
    int res = epoll_ctl(iomgr->epoll_fd, EPOLL_CTL_ADD, fd, &event);

    if (RTS_LIKELY(res == 0)) {
        iomgr->epoll_cookie_table[fd] = next_cookie;
        *epoll_errno = 0;
        return EPollCtlOk;
    } else {
        /* See Note [epoll errors].
         *
         * The plausible errors here are:
         * - EEXIST  should not happen if I/O manager is correct
         * - EBADF   bad file descriptor, report the error
         * - EPERM   file is always ready
         * - ENOSPC  resource exhaustion
         * - ENOMEM  resource exhaustion
         */
        *epoll_errno = errno;
        switch (errno) {
            case EPERM:
                /* The file is always ready for I/O. Not an error as such. */
                return EPollCtlFileReady;
            case EBADF:
                return EPollCtlBadFdNo;
            case ENOSPC:
            case ENOMEM:
                return EPollCtlExhausted;

            case EEXIST:
            default:
                reportEPollCtlError();
        }
    }
}


static enum EPollCtl epollCtlMod(CapIOManager *iomgr, int fd,
                                 bool read, bool write, int *epoll_errno)
{
    uint16_t cookie = iomgr->epoll_cookie_table[fd];
    struct epoll_event event = {
        .events   = (read  ? EPOLLIN  : 0)
                  | (write ? EPOLLOUT : 0)
                  | EPOLLONESHOT,
        .data.u64 = ((uint64_t) (uint32_t) fd)   // low  32bits
                  | (((uint64_t) cookie) << 32)  // high 16bits
    };
    int res = epoll_ctl(iomgr->epoll_fd, EPOLL_CTL_MOD, fd, &event);

    if (RTS_LIKELY(res == 0)) {
        *epoll_errno = 0;
        return EPollCtlOk;
    } else {
        /* See Note [epoll errors].
         *
         * The plausible errors here are:
         * - ENOENT  file registeration went away (fd now recycled)
         * - EBADF   file registeration went away (fd now invalid)
         * - EPERM   file is always ready
         * - ENOSPC  resource exhaustion
         * - ENOMEM  resource exhaustion
         */
        *epoll_errno = errno;
        switch (errno) {
            case ENOENT:
                return EPollCtlNoEntry;
            case EBADF:
                return EPollCtlBadFdNo;
            case EPERM:
                return EPollCtlFileReady;
            case ENOSPC:
            case ENOMEM:
                return EPollCtlExhausted;
            default:
                reportEPollCtlError();
        }
    }
}


static void addAiopToFdList(CapIOManager *iomgr,
                            int fd, enum IOReadOrWrite rw, int ix)
{
    ASSERT(fd < iomgr->fd_table_capacity);

    /* Insert the aiop at the head of the reader or writer list. */
    struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];
    int *fd_list_head = (rw == IORead)
                      ? &fd_list_heads->read_head
                      : &fd_list_heads->write_head;
    int next = *fd_list_head; /* save old one for next pointer */
    *fd_list_head = ix;

    /* Fill in the entry in the aiop_fd_list_elem_table */
    ASSERT(iomgr->aiop_fd_list_elem_table[ix].next == FDLIST_IX_UNUSED);
    iomgr->aiop_fd_list_elem_table[ix] = (struct aiop_fd_list_elem) {
                                           .next = next
                                         };
}


static void removeAiopFromFdList(CapIOManager *iomgr,
                                 int fd, enum IOReadOrWrite rw, int ix)
{
    ASSERT(iomgr->aiop_fd_list_elem_table[ix].next != FDLIST_IX_UNUSED);

    /* The fd lists are singly-linked lists, so in general to remove an entry
     * we need to walk the list from the head. In particular we need to find
     * and modify the thing that points to the entry to be removed. This thing
     * will either be the 'next' field in the previous entry, or it will be the
     * list head if we are removing the first entry in the list.
     *
     * Our trick is to use an int pointer which can point to either of these
     * things (next field or list head field). This is the int *iprev below.
     * We start from the appropriate list head.
     */
    struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];
    int *iprev = (rw == IORead) ? &fd_list_heads->read_head
                                : &fd_list_heads->write_head;

    /* Now iterate through the list until we find ix, updating iprev */
    for (int i = *iprev; i != ix; i = *iprev) {
        iprev = &iomgr->aiop_fd_list_elem_table[i].next;
    }
    /* leaving iprev as the location of the pointer to ix, so to delete the
     * aiop at ix from the list we update the previous pointer to be the
     * next one (which might itself be -1 for the end of list).
     */
    *iprev = iomgr->aiop_fd_list_elem_table[ix].next;
}


static void sanityCheckFdLists(CapIOManager *iomgr)
{
    /* We would like to check that:
       1. every active aiop is on the right per-fd list.
       2. every fd list has valid entries

       However doing 1 requires iterating over the closure table, and we can't
       do that easily. So we only do 2, and also count the number of entries.
       It should equal the number of aiops.
     */
    int entries = 0;
    for (int fd = 0; fd < iomgr->fd_table_capacity; fd++) {
        struct aiop_fd_list *fd_list_heads = &iomgr->aiop_fd_list_table[fd];

        int *list_heads[2] = { &fd_list_heads->read_head,
                               &fd_list_heads->write_head };
        for (int rw = 0; rw < 2; rw++) {
            int *list_head = list_heads[rw];
            int ix = *list_head;
            if (ix == FDLIST_IX_SPECIALFD) continue;
            while (ix != FDLIST_IX_NULL) {
                ASSERT(ix != FDLIST_IX_UNUSED);
                ASSERT(ix >=0 && ix < capacityClosureTable(&iomgr->aiop_table));
                StgAsyncIOOp *aiop = indexClosureTable(&iomgr->aiop_table, ix);
                ASSERT(((int) aiop->index) == ix);
                ASSERT(((int) aiop->fd) == fd);
                ASSERT(aiop->operation == rw);
                entries++;
                ASSERT(entries <= sizeClosureTable(&iomgr->aiop_table));
                debugTrace(DEBUG_iomanager,"aiop ix %d waiting for %d on fd %d",
                           ix, rw, fd);
                ix = iomgr->aiop_fd_list_elem_table[ix].next;
            }
        }
    }
    ASSERT(entries == sizeClosureTable(&iomgr->aiop_table));
}

#endif /* IOMGR_ENABLED_EPOLL */
