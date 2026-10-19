/* -----------------------------------------------------------------------------
 *
 * (c) The GHC Team, 1998-2009
 *
 * TTY-related functionality
 *
 * ---------------------------------------------------------------------------*/

#include "rts/PosixSource.h"
#include "Rts.h"

#include "RtsUtils.h" // __hscore_get/set prototypes
#include "TTY.h"

#if defined(HAVE_TERMIOS_H)
#include <termios.h>
#endif
#if defined(HAVE_SIGNAL_H)
#include <signal.h>
#endif

// Here we save the terminal settings on the standard file
// descriptors, if we need to change them (eg. to support NoBuffering
// input).
static void *saved_termios[3] = {NULL,NULL,NULL};

void*
__hscore_get_saved_termios(int fd)
{
  return (0 <= fd &&
            fd < (int)(sizeof(saved_termios) / sizeof(*saved_termios))) ?
  saved_termios[fd] : NULL;
}

void
__hscore_set_saved_termios(int fd, void* ts)
{
  if (0 <= fd && fd < (int)(sizeof(saved_termios) / sizeof(*saved_termios))) {
    saved_termios[fd] = ts;
  }
}

void
resetTerminalSettings (void)
{
#if HAVE_TERMIOS_H
    /* Reset the terminal settings on the standard file descriptors,
     * if we changed them.
     *
     * Posix specifies:
     *
     * > If tcsetattr() is called from a process which is a member of
     * > a background process group on a fildes associated with its
     * > controlling terminal:
     * >  * If the calling thread is blocking SIGTTOU signals or the
     * >    process is ignoring SIGTTOU signals, the operation completes
     * >    normally and no signal is sent.
     * >  * Otherwise, a SIGTTOU signal shall be sent to the process
     * >    group.
     *
     * We don't want it killing us with a signal so we mask SIGTTOU
     * around the call to tcsetattr. The fact that setting the signal
     * mask is effective is not an exception to the general advice in
     * Note [pthread_sigmask and the ineffectiveness of masking signals].
     * There is nothing special about SIGTTOU, it is simply that,
     * depending on the masking state, tcsetattr chooses whether or not
     * to _send a signal_.
     *
     * See also ghc-internal:System.Posix.Internals.tcSetAttr
     */
    sigset_t sigset, old_sigset;
    sigemptyset(&sigset);
    sigaddset(&sigset, SIGTTOU);
    pthread_sigmask(SIG_BLOCK, &sigset, &old_sigset);
    for (int fd = 0; fd <= 2; fd++) {
        struct termios* ts = __hscore_get_saved_termios(fd);
        if (ts != NULL) {
            tcsetattr(fd,TCSANOW,ts);
        }
    }
    pthread_sigmask(SIG_SETMASK, &old_sigset, NULL);
#endif
}
