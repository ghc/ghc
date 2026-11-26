TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# The definition symbols foo$def of the LLVM backend must be local: only the
# alias foo is global. The first grep checks that the alias is global, thus
# that the second grep looks at the correct lines.
.PHONY: T28165b
T28165b:
	'$(TEST_HC)' $(TEST_HC_OPTS) -O -fllvm -c -keep-s-files T28165.hs
	grep -q '\.globl[[:space:]]*_\{0,1\}T28165_f_info[[:space:]]*$$' T28165.s
	! grep '\.globl.*\$$def' T28165.s
