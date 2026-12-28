/* Detection of the features of the CPU that the program runs on. */

#include "Rts.h"
#include "CpuFeatures.h"

#include <string.h>

int vectorSupportGlobalVar;

static char cpuFeatures[256];

const char *rts_cpuFeatures(void)
{
    return cpuFeatures;
}

#if defined(i386_HOST_ARCH) || defined(x86_64_HOST_ARCH)

#include <cpuid.h>

static void feature(const char *name, bool supported)
{
    if (supported) {
        if (cpuFeatures[0] != '\0') {
            strcat(cpuFeatures, " ");
        }
        strcat(cpuFeatures, name);
    }
}

static bool hasBit(uint32_t reg, int bit)
{
    return (reg >> bit) & 1;
}

// The register state that the OS saves on a context switch (XCR0).
static uint32_t osSavedState(void)
{
    uint32_t eax, edx;
    // XGETBV, spelled in bytes because assemblers may want -mxsave for it.
    __asm__ __volatile__ (".byte 0x0f, 0x01, 0xd0"
                          : "=a" (eax), "=d" (edx) : "c" (0));
    return eax;
}

void initCpuFeatures(void)
{
    uint32_t eax, ebx, edx;
    uint32_t ecx1 = 0, ebx7 = 0, ecx7 = 0;

    uint32_t maxLeaf = __get_cpuid_max(0, NULL);
    if (maxLeaf >= 1) {
        __cpuid(1, eax, ebx, ecx1, edx);
    }
    if (maxLeaf >= 7) {
        __cpuid_count(7, 0, eax, ebx7, ecx7, edx);
    }

    // The CPUID bits of AVX and AVX-512 describe only the CPU. The instructions
    // fault unless the OS has also enabled the registers they use.
    uint32_t saved = hasBit(ecx1, 27) /* OSXSAVE */ ? osSavedState() : 0;
    bool ymm = (saved & 0x06) == 0x06;
#if defined(darwin_HOST_OS)
    // Darwin enables the AVX-512 state when a thread first uses it.
    bool zmm = ymm;
#else
    bool zmm = ymm && (saved & 0xe0) == 0xe0;
#endif

    bool avx2    = ymm && hasBit(ebx7, 5);
    bool avx512f = zmm && hasBit(ebx7, 16);

    feature("sse3",     hasBit(ecx1, 0));
    feature("ssse3",    hasBit(ecx1, 9));
    feature("sse4",     hasBit(ecx1, 19));
    feature("sse4.2",   hasBit(ecx1, 20));
    feature("avx",      ymm && hasBit(ecx1, 28));
    feature("avx2",     avx2);
    feature("fma",      ymm && hasBit(ecx1, 12));
    feature("avx512f",  avx512f);
    feature("avx512bw", zmm && hasBit(ebx7, 30));
    feature("avx512cd", zmm && hasBit(ebx7, 28));
    feature("avx512dq", zmm && hasBit(ebx7, 17));
    feature("avx512vl", zmm && hasBit(ebx7, 31));
    feature("bmi",      hasBit(ebx7, 3));
    feature("bmi2",     hasBit(ebx7, 8));
    feature("gfni",     hasBit(ecx7, 8));

    // 128-bit vectors need only SSE2, which GHC requires on x86.
    vectorSupportGlobalVar = avx512f ? 3 : avx2 ? 2 : 1;
}

#else

void initCpuFeatures(void)
{
#if defined(aarch64_HOST_ARCH)
    // NEON is always available. We don't support wider vectors for now.
    vectorSupportGlobalVar = 1;
#else
    vectorSupportGlobalVar = 0;
#endif
}

#endif
