/* x86 CPU feature detection, which GHC uses for -march=native. */

#include "Rts.h"
#include "rts/X86CpuFeatures.h"

#if defined(i386_HOST_ARCH) || defined(x86_64_HOST_ARCH)

#define SUPPORTS(name) __builtin_cpu_supports(name)

/* FMA is usable only when the OS saves the AVX register state, but
   compiler-rt's cpu_model/x86.c reports "fma" from the raw CPUID bit. */
#define SUPPORTS_FMA (SUPPORTS("fma") && SUPPORTS("avx"))

/* __builtin_cpu_supports accepts "gfni" from GCC 8 and LLVM 8 on, and reads
   it from __cpu_features2, which libgcc provides only from GCC 8 on. */
#if !defined(__clang__) && defined(__GNUC__) && __GNUC__ >= 8
/* Weak, so that programs built by a binary distribution of GHC can link
   against a libgcc older than GCC 8. The declaration also makes the
   builtin's own reference weak. */
extern unsigned int __cpu_features2[] __attribute__((weak));
#define SUPPORTS_GFNI (__cpu_features2 != 0 && SUPPORTS("gfni"))
#elif defined(__clang__) \
   && __clang_major__ >= (defined(__apple_build_version__) ? 11 : 8)
/* Apple clang numbers its releases separately: 11 is its first based on
   LLVM 8. Clang marks its reference dso_local, so a weak declaration would
   not help: an older libgcc fails the link. */
#define SUPPORTS_GFNI SUPPORTS("gfni")
#else
#define SUPPORTS_GFNI 0
#endif

StgWord64 rts_x86CpuFeatures(void)
{
  /* No __builtin_cpu_init(): libgcc and compiler-rt run the detection in a
     constructor. Alpine's and Gentoo's GCCs also make that builtin call an
     alias of the constructor that other musl toolchains lack. */
  StgWord64 mask = 0;
  int bit = 0;

#define PROBE(feat, cond) \
  if (cond) { mask |= (StgWord64)1 << bit; } \
  bit++;

  RTS_X86_CPU_FEATURES(PROBE)

#undef PROBE

  return mask;
}

#else

StgWord64 rts_x86CpuFeatures(void)
{
  return 0;
}

#endif
