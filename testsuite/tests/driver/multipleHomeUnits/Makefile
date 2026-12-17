TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

EXECUTABLE_C = c/C$(exeext)
EXECUTABLE_D = d/D$(exeext)
CLEAN_FILES = a/A.o a/A.hi a/A.hie b/B.o b/B.hi b/B.hie c/C.o c/C.hi c/C.hie d/C.o d/C.hi d/C.hie $(EXECUTABLE_C) $(EXECUTABLE_D) essentials-home/GHC/Essentials.o essentials-home/GHC/Essentials.hi essentials-user/M.o essentials-user/M.hi essentials-order-base/B.o essentials-order-base/B.hi essentials-order-user/U.o essentials-order-user/U.hi

clean:
	$(RM) $(CLEAN_FILES)

multipleHomeUnits_callstack: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -unit @unitCallstack -v0
	! ./callstack/Main

multipleHomeUnits002: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitC -unit @unitD
	./$(EXECUTABLE_C)
	./$(EXECUTABLE_D)

multipleHomeUnits003: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitA -unit @unitB -unit @unitC -unit @unitD
	./$(EXECUTABLE_C)
	./$(EXECUTABLE_D)

multipleHomeUnits004_recomp: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitB -unit @unitE
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitB -unit @unitE

multipleHomeUnitsModuleVisibility: clean
	! '$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitMV -unit @unitMV-import

multipleHomeUnits_recomp: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitRecomp -unit @unitDep
	# Doesn't cause recomp when TH is not involved
	echo "recomp=()" >> Dep.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitRecomp -unit @unitDep

multipleHomeUnits_essentials: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitEssentialsHome -unit @unitEssentialsUser
	# Nothing has changed, so the second run must not recompile anything.
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitEssentialsHome -unit @unitEssentialsUser

multipleHomeUnits_essentials_recomp: clean
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitEssentialsHome -unit @unitEssentialsUser
	# Check recompilation is triggered when the export list of GHC.Essentials changes.
	echo "newExport :: forall a. a -> a" >> essentials-home/GHC/Essentials.hs
	echo "newExport x = x" >> essentials-home/GHC/Essentials.hs
	'$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths -unit @unitEssentialsHome -unit @unitEssentialsUser

# A unit which is up to date can be turned from a home unit into an external one
# without recompiling the modules which import it, and vice versa.
# (GHC can't link an executable against another home unit, hence -no-link.)
EXTERNAL_USER = external-user/Main$(exeext)
EXTERNAL_HC = '$(TEST_HC)' $(TEST_HC_OPTS) -fhide-source-paths
multipleHomeUnits_external: clean
	echo "depends: `'$(GHC_PKG)' --simple-output field base id`" >> external-b.conf
	echo "== both are home units"
	$(EXTERNAL_HC) -no-link -unit @unitB -unit @unitExternalUser
	'$(AR)' q b/libHSb.a b/B.o 2> /dev/null
	'$(GHC_PKG)' init b.db
	'$(GHC_PKG)' --no-user-package-db --package-db=b.db register -v0 external-b.conf
	echo "== b is external: compile nothing, link against the package"
	$(EXTERNAL_HC) -package-db b.db -unit @unitExternalUser
	./$(EXTERNAL_USER)
	echo "== b is a home unit again: compile nothing"
	$(EXTERNAL_HC) -no-link -unit @unitB -unit @unitExternalUser
	echo "== change b on its own, then use it as an external unit"
	echo "c = ()" >> b/B.hs
	$(EXTERNAL_HC) -unit @unitB
	$(EXTERNAL_HC) -no-link -package-db b.db -unit @unitExternalUser
	echo "== b is a home unit again: compile nothing"
	$(EXTERNAL_HC) -no-link -unit @unitB -unit @unitExternalUser
