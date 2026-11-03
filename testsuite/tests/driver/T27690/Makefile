TOP=../../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# With -j, GHC must remove all its temporary files: link files, and the CPP
# files of the parallel module scan (#27690).
T27690:
	$(RM) -rf tmp out1 out2 out3 T27690.deps
	mkdir tmp
	"$(TEST_HC)" $(TEST_HC_OPTS) -tmpdir "$(PWD)/tmp" -outputdir out1 -j4 -v0 --make Main.hs -o main
	echo "== build"
	find tmp -type f
	! "$(TEST_HC)" $(TEST_HC_OPTS) -tmpdir "$(PWD)/tmp" -outputdir out2 -j4 -v0 --make ErrMain.hs -o errmain >/dev/null 2>&1
	echo "== type error"
	find tmp -type f
	"$(TEST_HC)" $(TEST_HC_OPTS) -tmpdir "$(PWD)/tmp" -outputdir out3 -j4 -v0 -M Main.hs -dep-makefile T27690.deps
	echo "== -M"
	find tmp -type f
