TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# Tests of -fearly-interface (Note [Early interfaces in --make]).

EARLY = -fearly-interface -j4
MODS = 1 2 3 4 5 6 7 8

# The number of modules a --make run compiled, from its -v1 output.
compiled = grep -c '^\[.*Compiling' $(1) || true

# Flag on and off give the same program and byte-identical interfaces (so
# every hash and usage agrees), and neither recompiles anything after the
# other. The output directory is part of the flag fingerprint, so both
# builds use the same one.
early-chain:
	'$(MAKE)' -s --no-print-directory chain-check OPT=-O

early-chain-O0:
	'$(MAKE)' -s --no-print-directory chain-check OPT=-O0

# The same at -O with -fomit-interface-caf-info (the interface is written at
# the final STG); then its interfaces against those of a plain -O build:
# equal up to hashes and the dropped HasNoCafRefs, so the LambdaFormInfos and
# tag signatures from the final STG are the code generator's.
early-caf-chain:
	'$(MAKE)' -s --no-print-directory chain-check OPT='-O -fomit-interface-caf-info'
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -O -j4 -outputdir plain Chain8 -o chain-plain > plain.log
	for m in $(addprefix A,$(MODS)) Main; do \
	  '$(TEST_HC)' --show-iface plain/$$m.hi | $(IFNORM) > p.txt; \
	  '$(TEST_HC)' --show-iface out/$$m.hi | $(IFNORM) > o.txt; \
	  cmp p.txt o.txt || exit 1; \
	done
	echo "HasNoCafRefs in A1:" `'$(TEST_HC)' --show-iface plain/A1.hi | grep -c HasNoCafRefs || true` \
	  `'$(TEST_HC)' --show-iface out/A1.hi | grep -c HasNoCafRefs || true`

# --show-iface output without hashes, HasNoCafRefs and line breaks.
IFNORM = tr '\n' ' ' | tr -s ' ' | sed -e 's/HasNoCafRefs,* *//g' -e 's/[0-9a-f]\{32\}/H/g'

chain-check:
	./genChain 8 40
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) -j4 -outputdir out Chain8 -o chain-off > off.log
	mkdir keep
	cp out/*.hi keep/
	rm -rf out
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) $(EARLY) -outputdir out Chain8 -o chain-on > on.log
	./chain-off
	./chain-on
	for k in $(MODS); do cmp keep/A$$k.hi out/A$$k.hi; done
	cmp keep/Main.hi out/Main.hi
	echo "first builds:" `$(call compiled,off.log)` `$(call compiled,on.log)`
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) $(EARLY) -outputdir out Chain8 -o chain-on > on2.log
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) -j4 -outputdir out Chain8 -o chain-on > on3.log
	echo "rebuilds after on:" `$(call compiled,on2.log)` `$(call compiled,on3.log)`
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) -j4 -outputdir out2 Chain8 -o chain-off > off2.log
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(OPT) $(EARLY) -outputdir out2 Chain8 -o chain-off > off3.log
	echo "rebuild after off:" `$(call compiled,off3.log)`

# Recompilation with the flag on and off, at -O0 (no unfoldings, so a body
# change keeps the interface): the same modules recompile.
#   a. nothing changed
#   b. a body change in A2
#   c. a new export of A2
early-recomp:
	'$(MAKE)' -s --no-print-directory recomp-check FLAGS='$(EARLY)'
	'$(MAKE)' -s --no-print-directory recomp-check FLAGS=-j4

# The same at -O with -fomit-interface-caf-info (unfoldings: a body change
# reaches A3).
early-caf-recomp:
	'$(MAKE)' -s --no-print-directory recomp-check FLAGS='$(EARLY)' ROPT='-O -fomit-interface-caf-info'
	'$(MAKE)' -s --no-print-directory recomp-check FLAGS=-j4 ROPT='-O -fomit-interface-caf-info'

ROPT = -O0
RECOMP = '$(TEST_HC)' $(TEST_HC_OPTS) --make $(ROPT) -fhide-source-paths $(FLAGS) -outputdir out$(words $(FLAGS)) Chain4 -o chain

recomp-check:
	./genChain 4 10
	echo "== $(FLAGS): first build"
	$(RECOMP) | grep Compiling
	echo "== a"
	$(RECOMP) | grep Compiling || true
	echo "== b"
	sed -i 's/  0 -> x \* 1 + 2$$/  0 -> x * 1 + 3/' A2.hs
	$(RECOMP) | grep Compiling
	echo "== c"
	sed -i 's/^module A2 (val2, step2)/module A2 (val2, step2, f2_1)/' A2.hs
	$(RECOMP) | grep Compiling
	./chain

# Toggling -fomit-interface-caf-info, at -O:
#   a. in A1 only: A1's interface gains its CAF information, so A2, built
#      against the interface without it, recompiles; so do A3, A4 and Main,
#      as their unfoldings mention the changed Ids (a declaration's hash
#      includes the hashes of the external names it mentions);
#   b. back: A1 loses it again, and the same modules recompile;
#   c. -fearly-interface off: nothing (it changes no interface);
#   d. everywhere off: everything (the flag is in the flag fingerprint).
CAFT = '$(TEST_HC)' $(TEST_HC_OPTS) --make -O -fhide-source-paths -outputdir out Chain4 -o chain

early-caf-toggle:
	./genChain 4 10
	echo "== first build"
	$(CAFT) -fomit-interface-caf-info $(EARLY) | grep Compiling
	echo "== a"
	sed -i '1i {-# OPTIONS_GHC -fno-omit-interface-caf-info #-}' A1.hs
	$(CAFT) -fomit-interface-caf-info $(EARLY) | grep Compiling
	./chain
	echo "== b"
	sed -i '1d' A1.hs
	$(CAFT) -fomit-interface-caf-info $(EARLY) | grep Compiling
	./chain
	echo "== c"
	$(CAFT) -fomit-interface-caf-info -j4 | grep Compiling || true
	echo "== d"
	$(CAFT) -j4 | grep Compiling
	./chain

# Missing CAF information across modules is safe: CafA and CafB each with
# and without -fomit-interface-caf-info (one-shot), and all with it under
# --make -fearly-interface, run with frequent major collections, also on
# the debug RTS with sanity checks. Every run prints the same.
early-caf-gc:
	'$(MAKE)' -s --no-print-directory caf-gc-check FA=-fomit-interface-caf-info FB=
	'$(MAKE)' -s --no-print-directory caf-gc-check FA= FB=-fomit-interface-caf-info
	'$(MAKE)' -s --no-print-directory caf-gc-check FA=-fomit-interface-caf-info FB=-fomit-interface-caf-info
	'$(MAKE)' -s --no-print-directory caf-gc-check FA=-fomit-interface-caf-info FB= LINK=-debug RUN=-DS
	rm -f Caf*.o Caf*.hi caf
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -O -fomit-interface-caf-info $(EARLY) CafMain -o caf
	./caf +RTS -A32k -G1 -RTS > run.txt
	./caf +RTS -A32k -RTS >> run.txt
	cmp run.txt first.txt
	cat first.txt

CAFC = '$(TEST_HC)' $(TEST_HC_OPTS) -c -O

caf-gc-check:
	rm -f Caf*.o Caf*.hi caf
	$(CAFC) $(FA) CafA.hs
	$(CAFC) $(FB) CafB.hs
	$(CAFC) CafMain.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) $(LINK) CafA.o CafB.o CafMain.o -o caf
	./caf +RTS -A32k -G1 $(RUN) -RTS > run.txt
	./caf +RTS -A32k $(RUN) -RTS >> run.txt
	if [ -e first.txt ]; then cmp run.txt first.txt; else cp run.txt first.txt; fi

# -fomit-interface-codegen-info at -O: the chain-check, then the backend's
# information in A1's interface (LambdaFormInfo, TagSig, HasNoCafRefs
# lines) and its unfoldings, with the flag and in the plain -O build of
# early-caf-chain's comparison.
early-cg-chain:
	'$(MAKE)' -s --no-print-directory chain-check OPT='-O -fomit-interface-codegen-info'
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -O -j4 -outputdir plain Chain8 -o chain-plain
	for d in out plain; do \
	  echo "$$d: backend" `'$(TEST_HC)' --show-iface $$d/A1.hi | grep -c 'LambdaFormInfo:\|TagSig:\|HasNoCafRefs' || true` \
	    "unfoldings" `'$(TEST_HC)' --show-iface $$d/A1.hi | grep -c 'Unfolding' || true`; \
	done

# Importing such an interface at -O: CgLib exports an unlifted nullary
# constructor wrapper, a strict-field constructor, CAFs and a function that
# CgMain calls at unknown arity. CgLib with the flag and CgMain without
# (one-shot), and both with it under --make -fearly-interface, also on the
# debug RTS with sanity checks: the program prints what the plain -O build
# prints.
CGC = '$(TEST_HC)' $(TEST_HC_OPTS) -c -O

early-cg-import:
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -O -outputdir plain CgMain -o cg-plain
	./cg-plain > plain.txt
	$(CGC) -fomit-interface-codegen-info CgLib.hs
	'$(TEST_HC)' --show-iface CgLib.hi | grep -c 'LambdaFormInfo:\|TagSig:\|HasNoCafRefs' || true
	$(CGC) CgMain.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) CgLib.o CgMain.o -o cg-mixed
	./cg-mixed +RTS -A32k -RTS | cmp - plain.txt
	'$(TEST_HC)' $(TEST_HC_OPTS) -debug CgLib.o CgMain.o -o cg-mixed-debug
	./cg-mixed-debug +RTS -A32k -DS -RTS | cmp - plain.txt
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -O -fomit-interface-codegen-info $(EARLY) -outputdir early CgMain -o cg-early
	./cg-early +RTS -A32k -RTS | cmp - plain.txt
	cat plain.txt

# A late failure, then a rerun, then a fix that keeps the interface.
# BadDep and Main are compiled against Bad's published interface in the
# failed run while Bad has no object: the rerun must rebuild Bad (and fail
# again), the fixed build must rebuild Bad only and link a correct program.
# The failure is in Bad's C stub (Bad.hs), or in its code generation
# (BadCg.hs), which at -O0 comes after the interface is published.
LATE = '$(TEST_HC)' $(TEST_HC_OPTS) --make $(LOPT) -fhide-source-paths $(EARLY) BadMain -o bad
LOPT = -O0

early-recomp-late-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=Bad.hs

early-recomp-cg-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=BadCg.hs

# Both at -O with -fomit-interface-caf-info, where the code generation
# failure comes after the interface is published at the final STG. At -O,
# BadDep and Main inline the failing code of BadCg.hs: they are compiled
# against Bad's published interface and fail in their own code generation
# too, so the rerun rebuilds all three.
early-caf-late-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=Bad.hs LOPT='-O -fomit-interface-caf-info'

early-caf-cg-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=BadCg.hs LOPT='-O -fomit-interface-caf-info'

# The cut after CAF analysis, at plain -O (the interface is written at the
# end of the Cmm pipeline, before the native code generator): Bad's C stub,
# and Bad's native code generation (BadNcg.hs: x86 only), fail after
# publication. BadDep and Main do not inline 'bad' (NOINLINE in BadNcg.hs)
# or need nothing from the stub, so only Bad is rebuilt on the rerun.
early-cmm-late-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=Bad.hs LOPT=-O

early-cmm-ncg-fail:
	'$(MAKE)' -s --no-print-directory late-fail-check BROKEN=BadNcg.hs LOPT=-O

late-fail-check:
	./genChain 2 5
	# Bad.hs is a link to the source: replace the link, not its target.
	cp $(BROKEN) BadBroken.hs
	rm Bad.hs
	cp BadOk1.hs Bad.hs
	echo "== good"
	$(LATE) | grep Compiling
	./bad
	echo "== broken"
	cp BadBroken.hs Bad.hs
	! $(LATE) > broken.log 2>&1
	grep Compiling broken.log
	echo "== rerun"
	! $(LATE) > rerun.log 2>&1
	grep Compiling rerun.log
	echo "== fixed"
	cp BadOk2.hs Bad.hs
	$(LATE) | grep Compiling
	./bad
	echo "== fresh broken"
	rm -f *.o *.hi bad
	cp BadBroken.hs Bad.hs
	! $(LATE) > fresh.log 2>&1
	grep Compiling fresh.log
	echo "== fixed after fresh"
	cp BadOk1.hs Bad.hs
	$(LATE) | grep Compiling
	./bad

# The cut after CAF analysis: the objects and interfaces of the chain at
# plain -O, at -j1, -j2 and -j4, are those of a build without
# -fearly-interface (the assembly differs in local labels, which do not
# reach the object), and a build without the flag then recompiles nothing.
OB = '$(TEST_HC)' $(TEST_HC_OPTS) --make -O -outputdir out Chain8 -o prog

# The same for a module with data types after code, under
# -fobject-determinism: their constructors' descriptions are local symbols
# made after the backend has run on earlier groups (Note [The unique domains
# of code output] in GHC.Driver.CodeOutput). Without the flag the objects
# may differ in those names; the interfaces may not.
DB = '$(TEST_HC)' $(TEST_HC_OPTS) --make -O -v0 -outputdir out DataMain -o prog
early-cmm-objects-data:
	$(DB) -fobject-determinism
	mkdir keep
	cp out/*.o out/*.hi keep/
	rm -rf out prog
	$(DB) -fobject-determinism -fearly-interface
	for f in keep/*; do cmp $$f out/`basename $$f` || exit 1; done
	rm -rf out keep prog
	$(DB)
	mkdir keep
	cp out/*.hi keep/
	rm -rf out prog
	$(DB) -fearly-interface
	for f in keep/*; do cmp $$f out/`basename $$f` || exit 1; done
	./prog

early-cmm-objects:
	./genChain 8 40
	$(OB) -v0 -j4
	./prog > off.txt
	mkdir keep
	cp out/*.hi out/*.o keep/
	for j in 1 2 4; do \
	  rm -rf out prog; \
	  $(OB) -v0 $(EARLY) -j$$j || exit 1; \
	  ./prog | cmp - off.txt || exit 1; \
	  for f in keep/*; do cmp $$f out/`basename $$f` || exit 1; done; \
	done
	$(OB) -j4 > re.log
	echo "`ls keep | wc -l` files, rebuild: `$(call compiled,re.log)`"
	cat off.txt

# The .gbc of -fbyte-code-and-object-code (its key holds the interface
# hash): the same with the flag on and off, reused by a second build.
GBC = '$(TEST_HC)' $(TEST_HC_OPTS) --make -O0 -fbyte-code-and-object-code -outputdir out Chain4 -o chain

early-gbc:
	./genChain 4 10
	$(GBC) -j4 > off.log
	mkdir keep
	cp out/*.hi *.gbc keep/
	rm -rf out *.gbc
	$(GBC) $(EARLY) > on.log
	for f in keep/*.hi; do cmp $$f out/`basename $$f`; done
	for f in keep/*.gbc; do cmp $$f `basename $$f`; done
	ls keep | wc -l
	$(GBC) $(EARLY) > on2.log
	$(GBC) -j4 > on3.log
	echo "rebuilds:" `$(call compiled,on2.log)` `$(call compiled,on3.log)`

# GHCi after a late failure: the failed module and its dependents are not
# loaded, and :reload compiles the failed module again.
early-ghci-fail:
	./genChain 2 5
	printf ':show modules\n:reload\n:show modules\n' | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -fobject-code -fhide-source-paths $(EARLY) BadMain.hs 2> ghci.err
	grep -c 't910_no_such_header.h' ghci.err

# A splice runs code of a dependency: it waits for the final result.
early-th:
	./genChain 6 20
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) THMain -o th
	./th

# An annotation runs code of a dependency it took early: it blocks on the
# dependency's linkable.
early-ann:
	./genChain 6 20
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) AnnMain -o ann
	./ann

# Bad's stub fails to compile after its interface is published: BadDep may
# already compile against it, but the build fails and nothing links.
early-late-fail:
	./genChain 2 5
	! '$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) BadMain -o bad > on.log 2>&1
	! '$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -j4 -outputdir off BadMain -o bad > off.log 2>&1
	test ! -e bad
	grep -c 't910_no_such_header.h' on.log
	grep -c 't910_no_such_header.h' off.log

# The .hi and .dyn_hi are the same as without the flag (the -dynamic-too run
# publishes nothing and does not rewrite the .hi).
early-dynamic-too:
	./genChain 6 20
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 -j4 -dynamic-too THMain -o th
	mkdir keep
	cp *.hi *.dyn_hi keep/
	rm -f *.hi *.dyn_hi *.o *.dyn_o th
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) -dynamic-too THMain -o th
	./th
	for f in keep/*; do cmp $$f `basename $$f`; done
	for k in 1 2 3 4 5 6; do test -e A$$k.dyn_hi && test -e A$$k.dyn_o; done
	'$(TEST_HC)' $(TEST_HC_OPTS) --make $(EARLY) -dynamic-too THMain -o th > re.log
	echo "rebuilds:" `$(call compiled,re.log)`

early-bc-and-obj:
	./genChain 6 20
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) -fbyte-code-and-object-code -fprefer-byte-code THMain -o th
	./th

early-no-code:
	./genChain 6 20
	'$(TEST_HC)' $(TEST_HC_OPTS) --make -v0 $(EARLY) -fno-code THMain

early-ghci:
	./genChain 6 20
	echo main | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -v0 $(EARLY) THMain.hs
	echo main | '$(TEST_HC)' $(TEST_HC_OPTS_INTERACTIVE) -v0 $(EARLY) AnnMain.hs
