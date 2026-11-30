TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

OneShotBootFamInst:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Fam.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -c A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Main.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) Fam.o A.o B.o M.o Main.o -o main
	./main

OneShotBootSameInvocation:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c Fam.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -c A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c M.hs Main.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) Fam.o A.o B.o M.o Main.o -o main
	./main
