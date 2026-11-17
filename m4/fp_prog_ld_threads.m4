# FP_PROG_LD_THREADS
# ----------------------------
# Sets the output variable LdSupportsThreads to YES if ld supports
# --threads=N, or NO otherwise.
AC_DEFUN([FP_PROG_LD_THREADS],
[
AC_CACHE_CHECK([whether ld supports --threads], [fp_cv_ld_threads],
[
  echo 'int foo() { return 0; }' > conftest.c
  "${CC-cc}" -c conftest.c
  if "$LD" --threads=1 -o conftest2.o conftest.o > /dev/null 2>&1; then
    fp_cv_ld_threads=yes
  else
    fp_cv_ld_threads=no
  fi
  rm -rf conftest*
])
FP_CAPITALIZE_YES_NO(["$fp_cv_ld_threads"], [LdSupportsThreads])
AC_SUBST([LdSupportsThreads])
])# FP_PROG_LD_THREADS
