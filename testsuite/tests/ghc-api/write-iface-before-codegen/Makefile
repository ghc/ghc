TOP=../../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

clean:
	rm -rf *.o *.hi *.dyn_o *.dyn_hi driver driver-out main keep

DRIVER = '$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -package ghc -outputdir driver-out driver.hs
LIBDIR = "`'$(TEST_HC)' $(TEST_HC_OPTS) --print-libdir | tr -d '\r'`"
MAIN = '$(TEST_HC)' $(TEST_HC_OPTS) -O -v0 -c Main.hs && '$(TEST_HC)' $(TEST_HC_OPTS) -v0 Main.o A.o -o main && ./main

# The driver compiles A with -O, writing A.hi before code generation; then
# Main is compiled against that interface, linked and run.
write-iface-before-codegen: clean
	$(DRIVER)
	./driver $(LIBDIR) before -O
	$(MAIN)

# The driver writes A.hi after CAF analysis: the interface and, under
# -fobject-determinism, the object are those of ghc -c (with $(DYN) the
# dynamic ones too).
AFTER = $(TEST_HC_OPTS) -O -g -fobject-determinism $(DYN)
write-iface-after-caf-analysis: clean
	'$(TEST_HC)' $(AFTER) -v0 -c A.hs
	mkdir keep
	cp A.*hi A.*o keep/
	rm A.*hi A.*o
	$(DRIVER)
	./driver $(LIBDIR) after $(AFTER)
	for f in keep/*; do cmp $$f `basename $$f` || exit 1; done
	$(MAIN)
