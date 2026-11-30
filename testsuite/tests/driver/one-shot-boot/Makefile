TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# One-shot compilation of a SOURCE-import cycle where type family instances
# mention the type from the boot file. Every module is compiled by its own
# invocation of GHC.
OneShotBootFamInst:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Fam.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -c A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Main.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) Fam.o A.o B.o M.o Main.o -o main
	./main

# Like OneShotBootFamInst, but M and Main are compiled by the same invocation.
# Compiling M loads M.hi-boot (see Note [Loading your own hi-boot file]); that
# must not make Main see the boot interface of M instead of the real one.
OneShotBootSameInvocation:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Fam.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -c A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs Main.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) Fam.o A.o B.o M.o Main.o -o main
	./main
