TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

clean:
	rm -f *.o *.hi

.PHONY: clean

# FixedBCA is a fixed node and a corrupt object file.
FixedNodesByteCode_setup:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c -fbyte-code-and-object-code FixedBCA.hs
	echo 'corrupt' > FixedBCA.o
