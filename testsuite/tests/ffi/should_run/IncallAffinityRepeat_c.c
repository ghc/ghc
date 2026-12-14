#include "HsFFI.h"
#include "Rts.h"
#include <stdio.h>

HsInt capTest(void);

// Each in-call from the same OS thread must run on the capability that
// rts_setInCallCapability asks for.
int main(int argc, char *argv[])
{
    hs_init(&argc, &argv);
    rts_setInCallCapability(1, 0);
    HsInt a = capTest();
    rts_setInCallCapability(0, 0);
    HsInt b = capTest();
    rts_setInCallCapability(1, 0);
    HsInt c = capTest();
    printf("%d %d %d\n", (int)a, (int)b, (int)c);
    hs_exit();
    return 0;
}
