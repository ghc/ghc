TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

T2578:
	'$(TEST_HC)' $(TEST_HC_OPTS) --make T2578 -fforce-recomp -v0

debug:
	# Without optimisations, we should get annotations for basically
	# all expressions in the example program.
	echo == Dbg ==
	'$(TEST_HC)' $(TEST_HC_OPTS) debug -fforce-recomp -g -ddump-cmm-verbose-by-proc \
		| grep -o src\<debug.hs:.*\> | sort -u
	./debug

	# With optimisations we will get fewer annotations.
	echo == Dbg -O2 ==
	'$(TEST_HC)' $(TEST_HC_OPTS) debug -fforce-recomp -g -ddump-cmm-verbose-by-proc -O2 \
		> debug.cmm
	cat debug.cmm | grep -o src\<debug.hs:.*\> | sort -u

	# Common block elimination should merge the blocks
	# corresponding to alternatives 1 and 2, therefore there
	# must be a block containing exactly these two annotations
	# directly next to each other.
	echo == CBE ==
	cat debug.cmm | grep -A1 -B1 src\<debug.hs:3:.*\> \
                  | grep src\<debug.hs:4:.*\> \
                  | grep -o src\<.*\> | sort -u

	./debug
	rm debug

T13233_orig:
	'$(TEST_HC)' $(TEST_HC_OPTS) T13233_orig -fforce-recomp -prof -fprof-auto-exported -v0

T14999:
	'$(TEST_HC)' $(TEST_HC_OPTS) -O2 -g -c T14999.cmm -o T14999.o
	gdb --batch -ex 'set disassembly-flavor intel' -ex 'file T14999.o' -ex 'disassemble stg_catch_frame_info' --nx | tr -s '[[:blank:]\n]'
	LANG=C readelf --debug-dump=frames-interp T14999.o | tr -s '[[:blank:]\n]'

# .debug_frame is aligned to the word size (#28264). `.align 8`, meant as
# 8 bytes, aligned it to 256 bytes on targets where .align takes a power of
# two (RISC-V, LoongArch, 64-bit PowerPC).
T28264:
	'$(TEST_HC)' $(TEST_HC_OPTS) -g -c -v0 T28264.hs
	LANG=C readelf -hSW T28264.o | awk ' \
	  $$1 == "Class:" { w = ($$2 == "ELF64") ? 8 : 4 } \
	  { sub(/^ *\[ *[0-9]+\] */, "") } \
	  $$1 == ".debug_frame" { a = $$NF } \
	  END { if (a == "") print "no .debug_frame"; \
	        else if (a == w) print ".debug_frame is aligned to the word size"; \
	        else print ".debug_frame is aligned to " a " bytes, not " w }'

T15196:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c -O -ddump-asm T15196.hs | grep "jp " ; echo $$?

T15723:
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof -fPIC -fexternal-dynamic-refs -fforce-recomp -O2 -c T15723A.hs -o T15723A.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -prof -fPIC -fexternal-dynamic-refs -fforce-recomp -O2 -c T15723B.hs -o T15723B.o
	'$(TEST_HC)' $(TEST_HC_OPTS) -dynamic -shared T15723B.o -o T15723B.so

# Check that the static indirection b is compiled to an equiv directive
# This will be .equiv T15155_b_closure,T15155_a_closure
#           or .equiv _T15155_b_closure,_T15155_a_closure on Darwin
T15155:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c -O0 -ddump-asm T15155l.hs | \
		grep -F ".equiv"

# Same as above, but in LLVM. Check that the static indirection b is compiled to
# an alias.
T15155l:
	'$(TEST_HC)' $(TEST_HC_OPTS) -c -O0 -fllvm -ddump-llvm T15155l.hs 2>/dev/null | \
		grep -F "@T15155_b_closure = alias i8, i8* @T15155_a_closure"

# Without -fcatch-nonexhaustive-cases `f` is non-CAFFY. With
# -fcatch-nonexhaustive-cases it becomes CAFFY. Before CafInfo rework
# (c846618a) this used to cause incorrect CafInfo attached to `f` in the
# interface file.
T17648:
	# -dno-typeable-binds is to make the iface simpler
	#  -O is necessary as otherwise we don't write interface pragmas (e.g.
	#  NoCafRefs) to the interface files.
	'$(TEST_HC)' $(TEST_HC_OPTS) -dno-typeable-binds -O T17648.hs -v0
	'$(TEST_HC)' --show-iface T17648.hi | tr -d '\n\r' | \
		grep -F 'f :: T GHC.Internal.Types.Int -> ()  [HasNoCafRefs' >/dev/null

	# Second compilation with -fcatch-nonexhaustive-cases, f should be CAFFY
	'$(TEST_HC)' $(TEST_HC_OPTS) -dno-typeable-binds -O \
		-fcatch-nonexhaustive-cases T17648.hs -v0 -fforce-recomp
	'$(TEST_HC)' --show-iface T17648.hi | tr -d '\n\r' | \
		grep -F 'f :: T GHC.Internal.Types.Int -> ()  [TagSig' >/dev/null

T25166:
	'$(TEST_HC)' $(TEST_HC_OPTS) -O2 -dno-typeable-binds -ddump-cmm T25166.hs | awk '/foo_closure/{flag=1}/}]/{flag=0}flag'

T25650:
	'$(TEST_HC)' $(TEST_HC_OPTS) -O2 -dno-typeable-binds -ddump-cmm T25650.hs | awk '/baz_foo_closure|baz_bar_closure/{flag=1}/}]/{flag=0}flag'

# Some assemblers compress debug sections by default when that makes them
# smaller (GNU as 2.34 on Alpine 3.12, for example). readelf then shows the
# flags of a compressed .debug_str as MSC, and -p needs -z to print its
# strings rather than the compressed bytes.
DwarfStrSection:
	@'$(TEST_HC)' $(TEST_HC_OPTS) -g -fforce-recomp -c DwarfStrSection.hs -o DwarfStrSection.o
	@LANG=C readelf -S DwarfStrSection.o | grep -q '\.debug_str' && echo '.debug_str section found'
	@LANG=C readelf -S -W DwarfStrSection.o | grep -Eq '\.debug_str +PROGBITS .* MSC? ' && echo '.debug_str is mergeable'
	@LANG=C readelf -z -p .debug_str DwarfStrSection.o | grep -q 'DwarfStrSection\.hs' && echo 'source filename in .debug_str'
	@LANG=C readelf -z -p .debug_str DwarfStrSection.o | grep -q 'Glasgow Haskell' && echo 'producer string in .debug_str'
	@LANG=C readelf --debug-dump=info DwarfStrSection.o | grep -q 'indirect string' && echo 'strings referenced via DW_FORM_strp'
	@LANG=C readelf --debug-dump=info DwarfStrSection.o | grep -q 'DW_TAG_lexical_block' && echo 'blocks present'
	@LANG=C readelf --debug-dump=info DwarfStrSection.o | grep 'DW_AT_linkage_name' > DwarfStrSection.linkage
	@test -s DwarfStrSection.linkage && ! grep -q 'indirect string' DwarfStrSection.linkage && echo 'linkage names inline'
	@LANG=C readelf -z -p .debug_str DwarfStrSection.o | sed -n 's/^ *\[ *[0-9a-f]*\]  //p' | grep -Eq '_blk_|_info$$|^L[0-9]+$$' || echo 'no labels in .debug_str'

# DwarfStrDeterminismB.o must be the same whether B is compiled on its own or
# after A in one --make session: the order of .debug_str must not depend on
# the order in which the session interned the strings. So must the assembly,
# which also catches a unique in the name of a local label: on x86-64 the
# assembler drops those labels, but on RISC-V and LoongArch they reach the
# object's symbol table.
# See Note [DWARF string deduplication] in GHC.CmmToAsm.Dwarf.Types.
# Both modules are named on the --make command line so that A's source path,
# which B's source notes record, is the same in both modes.
# -keep-s-file writes DwarfStrDeterminismB.s beside the source, not in -odir.
DWARF_STR_DETERMINISM_OPTS = -O -g3 -fobject-determinism -fforce-recomp -v0 -keep-s-file
DwarfStrDeterminism:
	@rm -rf oneshot make DwarfStrDeterminism*.s
	@'$(TEST_HC)' $(TEST_HC_OPTS) $(DWARF_STR_DETERMINISM_OPTS) -c DwarfStrDeterminismA.hs -odir oneshot -hidir oneshot
	@'$(TEST_HC)' $(TEST_HC_OPTS) $(DWARF_STR_DETERMINISM_OPTS) -c DwarfStrDeterminismB.hs -odir oneshot -hidir oneshot -ioneshot
	@mv DwarfStrDeterminismB.s oneshot/
	@'$(TEST_HC)' $(TEST_HC_OPTS) $(DWARF_STR_DETERMINISM_OPTS) --make -no-link DwarfStrDeterminismA.hs DwarfStrDeterminismB.hs -odir make -hidir make
	@mv DwarfStrDeterminismB.s make/
	@cmp oneshot/DwarfStrDeterminismB.o make/DwarfStrDeterminismB.o && echo 'DwarfStrDeterminismB.o identical'
	@diff oneshot/DwarfStrDeterminismB.s make/DwarfStrDeterminismB.s && echo 'DwarfStrDeterminismB.s identical'
