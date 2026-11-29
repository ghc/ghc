TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

T1792_imports:
	$(RM) T1792_imports.hi T1792_imports.o T1792_imports.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -ddump-minimal-imports -c T1792_imports.hs
	cat T1792_imports.imports

T3823:
	$(RM) T3823A.hi-boot T3823A.hi T3823B.hi
	$(RM) T3823A.o-boot  T3823A.o  T3823B.o
	-'$(TEST_HC)' $(TEST_HC_OPTS) -v0 --make T3823A.hs

T4003:
	$(RM) T4003A.hi-boot T4003A.hi T4003B.hi
	$(RM) T4003A.o-boot  T4003A.o  T4003B.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -c T4003A.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -c T4003B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -c T4003A.hs

T3449:
	$(RM) T3449.hi-boot T3449.hi T3449A.hi
	$(RM) T3449.o-boot  T3449.o  T3449A.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -Wall -c T3449.hs-boot
	'$(TEST_HC)' $(TEST_HC_OPTS) -Wall -c T3449A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -Wall -c T3449.hs

T4239:
	$(RM) TT4239A.hi T4239A.o
	$(RM) T4239.hi  T4239.o T4239.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T4239A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T4239.hs -ddump-minimal-imports
	cat T4239.imports

T15994:
	$(RM) T15994.hi T15994.o T15994.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T15994.hs -ddump-minimal-imports
	cat T15994.imports

T4240:
	$(RM) T4240A.hi T4240A.o
	$(RM) T4240B.hi T4240B.o
	$(RM) T4240.hi  T4240.o T4240.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T4240A.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T4240B.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T4240.hs -ddump-minimal-imports
	cat T4240.imports

T7963:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T7963a.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T7963.hs -ddump-minimal-imports
	cat T7963.imports

T7969:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T7969a.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T7969.hs -ddump-minimal-imports
	cat T7969.imports

T18497:
	'$(TEST_HC)' $(TEST_HC_OPTS) -fno-code T18497_Foo.hs T18497_Bar.hs -ddump-minimal-imports
	cat T18497_Bar.imports-boot

T18264:
	$(RM) T18264.hi T18264.o T18264.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -ddump-minimal-imports -c T18264.hs
	cat T18264.imports

T27267:
	$(RM) T27267_helper.hi T27267_helper.o T27267.hi T27267.o T27267.imports
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T27267_helper.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -c T27267.hs -ddump-minimal-imports
	cat T27267.imports
