#include "HsFFI.h"
#include <sys/resource.h>

HsInt voluntary_switches(void)
{
    struct rusage u;
    getrusage(RUSAGE_SELF, &u);
    return u.ru_nvcsw;
}
