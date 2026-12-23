/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1995-2005
 *
 * Idle GC: tracking of when to perform a GC during idle time.
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"

#include "IdleGC.h"
#include "Timer.h"
#include "Schedule.h"

/*
 Note [GC During Idle Time]
 ~~~~~~~~~~~~~~~~~~~~~~~~~~
 A major GC can be performed during idle time (i.e. when no Haskell threads
 are ready to run).  This can be beneficial for two reasons.  First, running
 the GC during idle time makes it less likely that a GC will be triggered when
 the process is active, increasing apparent responsiveness. Second, these idle
 time GCs allow finalizers to run, preventing resources from being held
 indefinitely when the process is otherwise idle for extended periods.

 There are two runtime RTS options to control idle time GC timing.  The primary
 control is set by `-I<n>`, which specifies the minimum period of time the
 process must be idle before a GC is automatically triggered.  It defaults to
 0.3 seconds.  For certain workflows, the 0.3 second delay may be too small.
 If an application must process an extended burst of short-lived requests
 occurring a couple of times a second, it may go idle for >0.3 seconds
 frequently, resulting in potentially dozens of major GCs triggered every
 minute (and resulting heavy CPU load) while the burst lasts.  Setting the
 `-I<n>` value higher will prevent this flurry of major GCs, though there is a
 danger that setting the value too high will prevent automatic GCs entirely,
 if the process never gets a chance to go idle for long enough to meet the
 larger threshold.

 In this case, the second control, set by `-Iw<n>` may be helpful.  For example,
 setting `-I0.3 -Iw30` triggers automatic GCs after only 0.3 seconds of idle
 time, but subject to a minimum delay *between* automatic GCs of at least 30
 seconds.  This is likely to work well for applications that must process a
 nearly constant stream of frequent, short-lived requests, ensuring that
 automatic GCs are triggered promptly when the process goes idle while limiting
 the overall frequency of such GCs.  The default is `-Iw0`, meaning no limit on
 frequency of GCs.  See issue #11134 for additional detail.

 Historically, the non-threaded runtime did not perform idle GC at all, and
 thus implemented deadlock detection differently. See Note [Deadlock detection]
 for the current and historical designs.

 The design for idle GC is (now) the same for the threaded and non-threaded
 RTS ways, with the only difference being in how wakeUpRts works. However, in
 the non-threaded RTS mode without preemption there is a design difference in
 how to schedule idle GC. See Note [Idle GC without preemption].


Note [Idle GC without preemption]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

On non-threaded platforms without pre-emption, e.g. wasm, we have to use a
different design for scheduling idle GC (and thus deadlock detection, see
Note [Deadlock detection]).

Instead of a ticker thread that interrupts the idle capability after some delay,
we arrange for the I/O manager to only sleep for a maximum of the idle GC delay
time. The function getNextIdleGcDelayTime() returns this time, accounting for
the interIdleGCWait.

Then if that timeout is reached the I/O manager calls notifyIdleGcIdle(),
which schedules an idle GC (by moving to the pending state). The I/O
manager must then behave as if it had been interrupted (as happens with the
threaded idle GC design).

See adjustTimeoutForIdleGc() and handleIdleGcTimeout(), which are the helper
functions used by the in-RTS I/O managers on posix platforms to implement this.

See Note [GC During Idle Time] for the general design.


Note [Deadlock detection]
~~~~~~~~~~~~~~~~~~~~~~~~~

For the purpose of this explanation we define:
 * a /partial deadlock/ to be a set of threads that are deadlocked; and
 * a /system deadlock/ is when all threads are deadlocked.

Obviously, we can have a partial deadlock without having a system
deadlock. The design goal of deadlock detection is to guarantee to
detect (and resolve) system deadlock, but to also try to detect (and
resolve) partial deadlocks.

There are two designs that the RTS has used for deadlock detection: a
simple historical design originally used in the non-threaded RTS and a
modern design for the threaded RTS. These days we use the modern design
in both the threaded and non-threaded RTS.

A high level way to think about the two designs is as follows:
 1. the historical design looks for situations in which there *must* be
    a system deadlock; whereas
 2. the modern design looks for partial deadlocks opportunistically,
    with the guarantee that if the overall system is deadlocked that we
    will *eventually* detect this.

An advantage of the historical design is that it will detect system
deadlock promptly. A disadvantage is that it will never detect a
partial deadlock (that isn't also a system deadlock).

The modern design can detect partial deadlock, but it is not guaranteed
to detect system deadlock promptly, just eventually.

The mechanism for deadlock detection is garbage collection. GC can be
instructed to look for deadlocked threads and if it finds them to throw
exceptions to one or more threads involved in the deadlock. This
mechanism can find partial deadlocks. It is however expensive -- more
expensive than a normal major GC. So the difference in the historical
and modern designs is in when we do this expensive GC check.

The historical design
---------------------

When there was just one capability, as in the single threaded RTS, it
is possible to follow a very simple design. When there are no runnable
threads, and no threads blocked on pending I/O or on timers then there
*must* be a deadlock. And thus running deadlock detection promptly in
this situation is guaranteed to find the deadlock and wake up one or
more threads. Thus we can guarantee afterwards that there are runnable
threads.

There are a couple problems with this design, but the biggest problem
is that it cannot be extended to multiple capabilities. When there are
multiple capabilities then the fact that there are no runnable threads
on the current capability says nothing about runnable threads on other
capabilities. Runnable threads elsewhere might wake up threads on this
capability, and so there is no implication that there is a deadlock.

The other problems with this design are:
 1. it cannot find genuine deadlocks when there are any unrelated
    threads blocked on I/O or timers (see issue #26408); and
 2. it requires treating signals specially.

The problem with signals is that they're a weird kind of I/O. Threads
do not block waiting on signals. Rather signals can have handlers such
that when a signal arrives, a new thread is started to execute the
handler. This means it doesn't neatly fit into the condition "no
threads blocked on pending I/O or on timers". And if we did shoehorn it
into that definition then we would not look for deadlocks if there were
any signal handlers registered, and we would still end up with no
runnable threads after skipping deadlock detection, which violates the
post-condition that there be runnable threads. So the solution was that
after deadlock detection, if there are still no runnable threads and
there are registered signal handlers then we conclude we must wait for
a signal to be received -- which will start a thread and thus we will
end up with runnable threads. But of course this is horrible: we have
entangled two features far too tightly: deadlock detection with a weird
-- and platform specific -- kind of I/O.

The modern design
-----------------

A change of perspective is required. Instead of thinking of conditions
in which there must be a deadlock, we simply look for deadlocks in such
a way in which we will eventually find deadlocks if they exist. A
benefit of this approach is that we can find deadlocks that the simple
approach cannot. For example we can find deadlocks when there are
unrelated threads blocked on I/O or timers (see issue #26408).

The question is when to run GC in its more expensive deadlock detection
mode. We obviously do not want to do it too frequently. The design
choice is to do it during idle GC, at least sometimes. Idle GC is only
run some time after all capabilities go idle. This is a good
opportunity. We know there are no runnable threads on the capability,
so there *might* be a deadlock, and when there's nothing else to do is
also a good moment to do a more expensive GC.

The idle GC is controlled by the state machine described in
Note [Design of idle GC tracking]. We only invoke a deadlock-detecting
major GC in the pending state. We get into the pending state when:
 * the timer tick goes off
 * all capabilities have been idle for at least the idle GC delay
 * idle GC is enabled
 * it's been long enough since the most recent idle GC.
This timer tick also wakes up the I/O manager to ensue we get back to
the scheduler, and thus to scheduleDetectDeadlock.

Note that this means that deadlock detection is disabled if users
disable idle GC (by setting +RTS -I0). Historically, idle GC was not
used by default in the non-threaded RTS, but the modern design relies
on it, so it is enabled by default in all cases.

But if idle GC is enabled, then if there is a full system deadlock then
eventually we will run a major GC with deadlock detection and detect
and resolve the deadlock. It is not prompt. It must wait at least for
an idle GC, which by default is 0.3s after all capabilities go idle.

Furthermore, there is no post-condition for scheduleDetectDeadlock,
because of the non-prompt "eventually" nature of the deadlock detection
design. In particular there can still be no runnable threads. In the
threaded RTS if there's no runnable threads after this we will yield the
capability, while in the non-threaded we will ask the I/O manager to
block and wait for I/O, timers or signals.

See also Note [Deadlock detection under the nonmoving collector].


Note [Deadlock detection without idle GC]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In Note [Deadlock detection] above we noted that:

> the historical design looks for situations in which there *must* be
  a system deadlock.

We can still take advantage of these situations, but instead of basing the
whole design around it, we use it opportunistically, and in a way that involves
minimal changes to the general design.

Specifically, in the case of a single capability (so we have a global view), if
the I/O manager would be about to block indefinitely, with no I/O pending, then
we have a strong suspicion that there is a system deadlock.

In this case, I/O manager informs the idle GC system via notifyIdleGcDeadlock.
Typically it will then behave as if the I/O manager had been interrupted and
return to the scheduler. We can do this promptly, and we can do so even if idle
GC in general is disabled (e.g. via -I0). This fits into the existing design
because it can behave just as if there had been an idle GC timeout.

One subulty with idle GC being disabled is that we progress through different
states: from the active state we proceed to the paused state instead of the
pending state. Then if notifyIdleGcDeadlock is called in this state we move
to the pending state which schedules the GC. See test T26408e and T26408f.

There is another very subtle case to note: we can have situations where there's
no deadlock detected but yet there are no runnable threads, no timers and no
pending I/O. There can also be signals with signal handlers that could wake up
and unblock things (e.g. if a handler closure has access to a TVar/MVar that
other threads are blocked on). To make this case work, the I/O manager has to
ask notifyIdleGcDeadlock if it should should return to the scheduler, or
continue and block. And notifyIdleGcDeadlock will tell it to continue if an
idle GC has already been completed (with no intervening activity) since this is
the situation where there is no deadlock. See test T26408c.
*/

/*
 Note [Design of idle GC tracking]
 ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 The tracking of when to perform idle GC relies on the timer tick and a small
 number of hooks into the scheduler.  The idle GC is actually invoked by the
 scheduler.  The design of idle GC tracking is slightly different between the
 threaded and non-threaded RTS ways.

 The idle GC tracking makes use of a small state machine:
 * Active: threads are running, or have recently been running, on one or more
   capabilities. The timer thread is running.
 * Pending: all capabilities have been idle for long enough that idle GC should
   be performed and has not yet completed. The timer thread is paused.
 * Paused: all capabilities have been idle for long enough, but idle GC is
   disabled. The timer thread is paused.
 * Done: an idle GC has completed and all capabilities remain idle. The timer
   thread is paused.

 When idle GC is disabled, the timer tick uses only the Active and Paused
 states, and its only responsibility is to pause/unpause the timer thread.
 But the I/O manager can still move to the Pending state, see
 Note [Deadlock detection without idle GC].

 We use a few shared state variables:
 * shared_idlegc_state: an enum indicating the current state machine state;
 * shared_current_tick: a tick counter, updated by the timer tick;
 * shared_last_idlegc_tick: a tick timestamp to keep track of when the most
   recent idle GC was completed;
 * cap->idle_since_tick: a per-cabability timestamp, to track if the capability
   is idle and if so, the timestamp (as a tick) when it became idle.

 All the shared state variables above are accessed from multiple threads. The
 use of the shared variables is intended to be resonable performant: to avoid
 frequent mutation from multiple threads, or expensive memory operations (like
 cas or atomic exchange). All the accesses use atomic operations with relaxed
 memory order. This should be kept in mind when reviewing or modifying the
 implementation: all reads can be somewhat stale, and the variables need not
 be consistent with each other (no ordering is currently used).

 We use a couple constants initialised at RTS startup:
 * idlegc_delay_ticks: the value of the `-I<n>` RTS flag, but viewed as a
   number of ticks;
 * inter_idlegc_delay_ticks: the value of the `-Iw<n>` RTS flag, but viewed as
   a number of ticks.

 In the threaded and non-threaded RTS
 ------------------------------------
 * The ticker thread increments the shared_current_tick every tick.
   See handleIdleGcTick().
 * Whenever the scheduler on a capability has a thread to run it resets the
   cap->idle_since_tick to CAP_NOT_IDLE. See notifyIdleGcCapabilityIsActive().
 * Whenever the scheduler on a capability is about to go idle, it sets the
   cap->idle_since_tick to the shared_current_tick.
   See notifyIdleGcCapabilityIsIdle().
 * Whenever the scheduler on a capability completes an idle GC, it sets the
   shared_last_idlegc_tick to the shared_current_tick.

 In the threaded RTS
 -------------------
 We start in the Active state.

 In the active state:
   In the timer tick, we check if all capabilities have been idle for at least
   idlegc_delay_ticks, and the time since the last idle GC is at least
   inter_idlegc_delay_ticks. If so, we transition to the pending state. We also
   wake up at least one capability, to run the scheduler, using wakeUpRts().
   If idle GC is disabled, we transition to the paused state instead. In both
   cases we pause the timer thread.

 In the pending state:
   In the scheduler on some capability, before blocking, initiates an idle GC.
   Upon completion, transition to the done state.
   Alternatively, if a thread becomes runnable then transition back to the
   active state.

 In the paused state:
   Idle GC is disabled. The timer thread is paused. If any capability wakes up
   and runs a Haskell thread then transition to the active state and unpause
   the timer.

 In the done state:
   An idle GC has completed. The timer thread is paused. If any capability
   wakes up and runs a Haskell thread then transition to the active state and
   unpause the timer.


 In the non-threaded RTS
 -----------------------

 With a timer tick, the design is the same as in the threaded RTS. The
 capability goes idle just before the scheduler waits in
 awaitCompletedTimeoutsOrIO(), and wakeUpRts() interrupts that wait.

 In addition, the I/O manager moves to the pending state when it is about to
 wait with no I/O and no timers, unless it is in the done state.
 See Note [Deadlock detection without idle GC].

 Without a timer tick, see Note [Idle GC without preemption].

The following RTS flags affect the behaviour. See Note [GC During Idle Time].
 - `-I<n>` as RtsFlags.GcFlags.idleGCDelayTime
   and the derived flag RtsFlags.GcFlags.doIdleGC = (idleGCDelayTime != 0)
 - `-Iw<n>` as RtsFlags.GcFlags.interIdleGCWait
 - `-V<n>` as RtsFlags.MiscFlags.tickInterval

 */

/* TODO: consider wrap around at ~500 day mark */
typedef int32_t TickCount;
#define CAP_NOT_IDLE (-1)

#if defined(THREADED_IDLEGC)
/* Constant initialised at startup to RtsFlags.GcFlags.idleGCDelayTime viewed
 * as a number of ticks.
 */
static TickCount idlegc_delay_ticks;

/* Constant initialised at startup to RtsFlags.GcFlags.interIdleGCWait viewed
 * as a number of ticks.
 */
static TickCount inter_idlegc_delay_ticks;
#else
/* The Time that the last idle GC completed. See getNextIdleGcDelayTime().
 */
static Time last_idle_gc_time = 0;
#endif

/* Shared variable to count the number of timer ticks that have occurred since
 * the start of the process. This gets used as a very coarse timestamp, and as
 * a reference to decide if enough ticks have elapsed to do an idle GC.
 *
 * This can and will wrap, at 2^32. This takes around 500 days at the default
 * tick interval, but could be much lower when using a high ticker frequency.
 */
static TickCount shared_current_tick = 0;

/* The current_tick at the time that the last idle GC _completed_.
 */
static TickCount shared_last_idlegc_tick = 0;

/* The Time that the ticker was paused. Used to adjust shared_current_tick
 * when the ticker is resumed.
 */
static Time shared_ticker_paused_time = 0;


enum IdleGCState {
  IDLEGC_STATE_ACTIVE,
  IDLEGC_STATE_PENDING,
  IDLEGC_STATE_PAUSED,
  IDLEGC_STATE_DONE
};

static enum IdleGCState shared_idlegc_state;

//TODO: group these shared vars into cache lines to avoid false sharing.
// review access patterns, which threads read/write and frequency.

// * shared_idlegc_state: read by every cap during releaseCapability_

// * cap->idle_since_tick: written by thread animating the cap during
//   notifyIdleGcCapabilityIsActive and read by timer thread in handleIdleGcTick

/* forward decls */
static void pauseTimerUnlessProfiling(void);
static void unpauseTimerUnlessProfiling(void);


void initIdleGc(void)
{
#if defined(THREADED_IDLEGC)
    if (RtsFlags.GcFlags.doIdleGC) {
        /* Use division rounding up (a+b-1)/b, to avoid getting 0 ticks, as this
         * would give unexpected results.
         */
        idlegc_delay_ticks =
            (RtsFlags.GcFlags.idleGCDelayTime + RtsFlags.MiscFlags.tickInterval - 1)
          / RtsFlags.MiscFlags.tickInterval;

        inter_idlegc_delay_ticks =
            (RtsFlags.GcFlags.interIdleGCWait + RtsFlags.MiscFlags.tickInterval - 1)
          / RtsFlags.MiscFlags.tickInterval;

        /* The -Iw<n> parameter is supposed to control times *between* idle GCs,
         * not time since program start. So by initialising to the negative of the
         * interval then we can do an idle GC almost immediately if needed.
         */
        shared_last_idlegc_tick = -inter_idlegc_delay_ticks;
    } else {
        /* When idle GC is disabled, we turn off the timer tick after one tick
         * of all caps being idle.
         */
        idlegc_delay_ticks = 1;
        inter_idlegc_delay_ticks = 0;
    }

    debugTrace(DEBUG_idlegc,
               "Idle GC (tick %d): initialising, delay ticks = %d,"
               " inter-gc ticks = %d, tick interval = %ldus",
               RELAXED_LOAD_ALWAYS(&shared_current_tick),
               idlegc_delay_ticks, inter_idlegc_delay_ticks,
               RtsFlags.MiscFlags.tickInterval / 1000);
#endif
}

bool isIdleGcPending(void)
{
    return RELAXED_LOAD_ALWAYS(&shared_idlegc_state) == IDLEGC_STATE_PENDING;
}

/* Used by the scheduler on a capability to notify the idle GC tracking that
 * the capability is active.  It also tells us if this is the first thread run
 * after the capability wakes up from idle (false positives are ok).
 */
void notifyIdleGcCapabilityIsActive(Capability *cap, bool cap_just_awoke)
{
    /* The idle_since_tick variable is per-cap and is only written here, and
     * only read by the timer thread. It shares a cache line with many other
     * per-cap mutable variables, so there is no point in a read-before-write
     * to avoid updates here.
     */
    RELAXED_STORE_ALWAYS(&cap->idle_since_tick, CAP_NOT_IDLE);

    /* This scheduler hook is called in the hot path, for _every_ thread that
     * gets run, so we want to avoid writing to the shared variable
     * shared_idlegc_state too often. We optimise this case by:
     *  1. having the scheduler tell us if this is the first thread it is
     *     running after wakeing up (cap_just_awoke); and
     *  2. reading the variable before changing it to avoid unnecessary cache
     *     line invalidations.
     */
    if (cap_just_awoke) {
        debugTrace(DEBUG_idlegc, "Idle GC (tick %d): cap %d became active",
                                 RELAXED_LOAD_ALWAYS(&shared_current_tick),
                                 cap->no);
        enum IdleGCState state = RELAXED_LOAD_ALWAYS(&shared_idlegc_state);
        if (state != IDLEGC_STATE_ACTIVE) {
            debugTrace(DEBUG_idlegc, "Idle GC (tick %d): transition to ACTIVE",
                                     RELAXED_LOAD_ALWAYS(&shared_current_tick));
            RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_ACTIVE);
            unpauseTimerUnlessProfiling();
        }
    }
}

/* Used by the scheduler on a capability to notify the idle GC tracking that
 * the capability is about to go idle (and wait on I/O, timers etc), because
 * the capability has no threads to run.
 */
void notifyIdleGcCapabilityIsIdle(Capability *cap)
{
    TickCount current_tick = RELAXED_LOAD_ALWAYS(&shared_current_tick);
    RELAXED_STORE_ALWAYS(&cap->idle_since_tick, current_tick);

    debugTrace(DEBUG_idlegc, "Idle GC (tick %d): cap %d became idle",
                             current_tick, cap->no);
}

/* Called by the scheduler after a major GC with deadlock detection. This
 * happens for an idle GC, but the program can also ask for one, with
 * performDeadlockDetection.
 *
 * If we had requested an idle GC then we can assume we're now really idle and
 * move to the done state. Otherwise we keep the state: in the done state
 * notifyIdleGcDeadlock would not schedule a GC for a later system deadlock.
 */
void notifyIdleGcCompleted(void)
{
    if (RELAXED_LOAD_ALWAYS(&shared_idlegc_state) != IDLEGC_STATE_PENDING) {
        return;
    }

    TickCount current_tick = RELAXED_LOAD_ALWAYS(&shared_current_tick);
    RELAXED_STORE_ALWAYS(&shared_last_idlegc_tick, current_tick);
#if !defined(THREADED_IDLEGC)
    last_idle_gc_time = getProcessElapsedTime();
#endif

    debugTrace(DEBUG_idlegc, "Idle GC (tick %d): completed GC",
                             current_tick);

    debugTrace(DEBUG_idlegc, "Idle GC (tick %d): transition to DONE",
                             current_tick);
    RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_DONE);
}

#if defined(THREADED_IDLEGC)
/*
 * Called from handle_tick().
 */
void handleIdleGcTick(void)
{
    /* Increment the tick counter. This is _not_ an atomic increment, but this
     * thread is the only writer so that's ok and is much cheaper.
     *
     * It is ok for other threads to read a value that is somewhat out of date.
     * It just means we'll do idle GC slightly sooner than otherwise. The
     * orders of magnitude work in our favour here: memory/cache updates are
     * relatively quick (1e-7 sec) compared to the typical tick time (1e-2 sec).
     */
    TickCount current_tick = RELAXED_LOAD_ALWAYS(&shared_current_tick);
    RELAXED_STORE_ALWAYS(&shared_current_tick, current_tick+1);

    /* Now we want to check if _all_ the capabilities have been idle for long
     * enough that it is time to request an idle GC.
     *
     * First, we can short-cut if the time duration since the last idle GC is
     * less than the delay duration required between idle GCs.
     *
     * Note however that if we short-cut here then we do *not* pause the ticker,
     * otherwise handleIdleGcTick will not get called at all and we would not
     * have an opportunity to invoke idle GC later. This means the ticker
     * remains active even if all caps are idle up until the inter-idle-gc
     * delay time. See issue #TODO for further details.
     */
    if (inter_idlegc_delay_ticks) {
        TickCount last_idlegc_tick =
            RELAXED_LOAD_ALWAYS(&shared_last_idlegc_tick);
        //FIXME: consider current_tick wraparound
        if (current_tick - last_idlegc_tick < inter_idlegc_delay_ticks) return;
    }

    /* Next, we will look at each capability. Each capability has an
     * idle_since_tick. If the capability is not idle we can short-cut. We
     * compare the time when the cap went idle, plus the idle gc delay duration
     * with the current tick. If it's at or after the current tick then we
     * continue to the remaining capabilities, otherwise we can short-cut.
     */
    int N = getNumCapabilities();
    for (int i = 0; i < N; i++) {
        Capability *cap_i = getCapability(i);
        TickCount idle_since_tick = RELAXED_LOAD_ALWAYS(&cap_i->idle_since_tick);
        if ((idle_since_tick == CAP_NOT_IDLE) ||
            (current_tick - idle_since_tick < idlegc_delay_ticks)) {
            return;
        }
    }
    /* At this point we know that all caps have been idle for
     * idlegc_delay_ticks or more. */
    debugTrace(DEBUG_idlegc, "Idle GC (tick %d): all caps have been idle for "
                             "at least %d ticks",
                             current_tick, idlegc_delay_ticks);

    /* Note that because pauseTimer is async, it is possible that we get extra
     * ticks, and thus can get to this point even once we are in the pending,
     * paused or done states. Though actually the actions below are idempotent,
     * it is a simpler design to avoid relying on this and to test for being in
     * a non-active state.
     *
     * In the non-threaded RTS, notifyIdleGcDeadlock can also move out of the
     * active state. If it does so between our test and our store below, we
     * overwrite its state. This costs at most one extra GC with deadlock
     * detection.
     */
    if (RELAXED_LOAD_ALWAYS(&shared_idlegc_state) != IDLEGC_STATE_ACTIVE) {
        return;
    }

    /* Transition to pending or paused, depending on whether we're doing idle
     * GC. If we are doing idle GC, wake up at least one capability to return to
     * the scheduler to initiate the idle GC.
     */
    if (RtsFlags.GcFlags.doIdleGC) {
        debugTrace(DEBUG_idlegc, "Idle GC (tick %d): transition to PENDING",
                   RELAXED_LOAD_ALWAYS(&shared_current_tick));
        RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_PENDING);
    } else {
        debugTrace(DEBUG_idlegc, "Idle GC (tick %d): transition to PAUSED",
                   RELAXED_LOAD_ALWAYS(&shared_current_tick));
        RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_PAUSED);
    }

    /* Transitioning out of the active state so pause the timer. We pause it
     * before wakeUpRts(), so that the capability we wake cannot run a thread
     * and unpause the timer before we pause it.
     */
    pauseTimerUnlessProfiling();

    if (RtsFlags.GcFlags.doIdleGC) {
        wakeUpRts();
    }
}
#endif // defined(THREADED_IDLEGC)

/* Pause the timer thread (see #1623, #5991, #9105) but only if we're not
 * profiling (e.g. passed -h or -p RTS flags). If we are profiling we need
 * to keep the timer active so that samples continue to be collected.
 */
static void pauseTimerUnlessProfiling(void)
{
#if defined(PROFILING)
    if (!(RtsFlags.ProfFlags.doHeapProfile || RtsFlags.CcFlags.doCostCentres))
#endif
    {
        debugTrace(DEBUG_idlegc, "Idle GC (tick %d): pausing the ticker",
                                 RELAXED_LOAD_ALWAYS(&shared_current_tick));
        pauseTimer();

        /* Save the time at which we pause, so we can account for ticks missed
         * while the ticker was paused.
         */
        Time paused_time = getProcessElapsedTime();
        RELAXED_STORE_ALWAYS(&shared_ticker_paused_time, paused_time);
    }
}

static void unpauseTimerUnlessProfiling(void)
{
    /* There is no timer tick to unpause or count, e.g. with +RTS -V0. */
    if (RtsFlags.MiscFlags.tickInterval == 0) return;

#if defined(PROFILING)
    if (!(RtsFlags.ProfFlags.doHeapProfile || RtsFlags.CcFlags.doCostCentres))
#endif
    {
        /* Adjust the shared_current_tick by (an approximation of) the number
         * of ticks that were missed while the ticker was paused.
         */
        Time paused_time = RELAXED_LOAD_ALWAYS(&shared_ticker_paused_time);
        Time unpaused_time = getProcessElapsedTime();
        TickCount paused_ticks = (unpaused_time - paused_time)
                               / RtsFlags.MiscFlags.tickInterval;
        TickCount current_tick = RELAXED_LOAD_ALWAYS(&shared_current_tick)
                               + paused_ticks;
        RELAXED_STORE_ALWAYS(&shared_current_tick, current_tick);

        unpauseTimer();

        debugTrace(DEBUG_idlegc, "Idle GC (tick %d): unpausing the ticker "
                                 "after %d ticks paused",
                                 current_tick, paused_ticks);
    }
}

#if !defined(THREADED_IDLEGC)

Time getNextIdleGcDelayTime(void)
{
    if (RELAXED_LOAD_ALWAYS(&shared_idlegc_state) == IDLEGC_STATE_DONE) {
        return -1; // indefinite
    }

    Time now   = getProcessElapsedTime();
    Time delay =
        last_idle_gc_time == 0 // There has not been a idle GC yet
      ? RtsFlags.GcFlags.idleGCDelayTime
      : stg_max (last_idle_gc_time + RtsFlags.GcFlags.interIdleGCWait - now,
                 RtsFlags.GcFlags.idleGCDelayTime);
    ASSERT(delay >= 0);
    return delay;
}

void notifyIdleGcIdle(void)
{
    if (RtsFlags.GcFlags.doIdleGC &&
        RELAXED_LOAD_ALWAYS(&shared_idlegc_state) == IDLEGC_STATE_ACTIVE) {
        RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_PENDING);
    }
}

#endif // !defined(THREADED_IDLEGC)

/* If the I/O manager can see that there is very likely a deadlock (no I/O and
 * no timers) then it lets us know. If we have not already done an idle GC then
 * we schedule one idle GC. If we did already do an idle GC and thus did not
 * find a deadlock then we'll arrange to continue and block (waiting for signals
 * only).
 */
bool notifyIdleGcDeadlock(void)
{
    /* We do this even if RtsFlags.GcFlags.doIdleGC is turned off.
     *
     * But if we've already done a GC and didn't detect anything,
     * i.e. IDLEGC_STATE_DONE, then continue and block. This will
     * wait for signals that could unwedge things.
     *
     * Caution: if we get this wrong we can loop doing deadlock detecting GCs
     * that find nothing! See test T26408c that checks we get this right.
     */
    enum IdleGCState state = RELAXED_LOAD_ALWAYS(&shared_idlegc_state);
    if (state == IDLEGC_STATE_DONE) {
        /* Instruct not to interrupt, to continue and block on signals. */
        return false;
    }

    debugTrace(DEBUG_idlegc, "Idle GC (tick %d): probable deadlock, "
                             "transition to PENDING",
                             RELAXED_LOAD_ALWAYS(&shared_current_tick));
    RELAXED_STORE_ALWAYS(&shared_idlegc_state, IDLEGC_STATE_PENDING);

    /* The timer is paused in all states other than active. */
    if (state == IDLEGC_STATE_ACTIVE) {
        pauseTimerUnlessProfiling();
    }

    /* Instruct to interrupt, return to scheduler and do idle GC. */
    return true;
}

