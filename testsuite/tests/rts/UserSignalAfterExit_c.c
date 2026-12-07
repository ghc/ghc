#include <stdio.h>
#include <signal.h>
#include "Rts.h"

extern void installHandlerForSigUSR1(void);

/* hs_exit does not remove the handler that installHandler installed. So a
 * signal that arrives after hs_exit runs the low-level handler of the RTS,
 * which must not use the memory that hs_exit freed.
 */
int main(int argc, char *argv[])
{
    hs_init_with_rtsopts(&argc, &argv);
    installHandlerForSigUSR1();
    hs_exit();
    for (int i = 0; i < 3; i++) {
        raise(SIGUSR1);
    }
    printf("survived\n");
    return 0;
}
