#include <stdio.h>
#include <signal.h>
#include "Rts.h"

extern void installHandlerForSigUSR1(void);

/* hs_exit resets the handler that installHandler installed, so that the
 * low-level handler of the RTS cannot run after hs_exit.
 */
int main(int argc, char *argv[])
{
    hs_init_with_rtsopts(&argc, &argv);
    installHandlerForSigUSR1();
    hs_exit();
    struct sigaction sa;
    sigaction(SIGUSR1, NULL, &sa);
    printf("%s\n", sa.sa_handler == SIG_DFL ? "reset" : "not reset");
    return 0;
}
