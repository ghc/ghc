TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

clean:
	rm -f *.o *.hi *.p_o *.p_hi

# Each of the late cost-centre flags changes the cost centres of the
# profiled code, so changing any of them must recompile the module. The
# last compile repeats the flags of the one before it, so it must not
# recompile.
recompLateCcs: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths -fprof-late
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths -fprof-late-inline
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths -fprof-late-overloaded
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths -fprof-late-overloaded-calls
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof --make A.hs -fhide-source-paths -fprof-late-overloaded-calls
