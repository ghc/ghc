#include <stdio.h>
#include <signal.h>
#include "Rts.h"

extern void installHandlerForSigUSR1(void);

void my_handler(int) {};

/* hs_exit should remove the handler that installHandler installed.
 * So a signal that arrives after hs_exit run should follow the default
 * behaviour for the signal, which is to terminate.
 */
int main(int argc, char *argv[])
{
    struct sigaction sa;
    int exit = 0;

    /* Install our own handler for SIGUSR2 */
    sa.sa_handler = &my_handler;
    sigaction(SIGUSR2, &sa, NULL);

    /* Run Haskell code that sets SIGUSR1 */
    hs_init_with_rtsopts(&argc, &argv);
    installHandlerForSigUSR1();
    hs_exit();

    /* Check the signal handler installed by Haskell code is now back
     * to the default
     */
    sigaction(SIGUSR1, NULL, &sa);
    if (sa.sa_handler != SIG_DFL) {
        printf("SIGUSR1 handler not restored to default");
        exit = 1;
    }

    /* Check the handler we installed prior is untouched. */
    sigaction(SIGUSR2, NULL, &sa);
    if (sa.sa_handler != &my_handler) {
        printf("SIGUSR2 handler got stomped on");
        exit = 1;
    }

    /* It might be nice if hs_init/hs_exit would restore the prior
     * signal handlers (e.g. for SIGUSR1 above) rather than resetting
     * to the default, but that's not what happens at the moment.
     */
    return exit;
}
