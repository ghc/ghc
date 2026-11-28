# Tests of -fearly-interface (Note [Early interfaces in --make]).
srcs = ['genChain', 'THUse.hs', 'THMain.hs', 'AnnUse.hs', 'AnnMain.hs',
        'Bad.hs', 'BadCg.hs', 'BadNcg.hs', 'CgLib.hs', 'CgMain.hs', 'BadDep.hs', 'CafA.hs', 'CafB.hs', 'CafMain.hs', 'DataLib.hs', 'DataMain.hs', 'BadMain.hs', 'BadOk1.hs', 'BadOk2.hs']

def early(name, extra=[]):
    test(name, [extra_files(srcs), req_ghc_smp, js_broken(22573)] + extra,
         makefile_test, [name])

early('early-chain')
early('early-chain-O0')
early('early-recomp')
early('early-recomp-late-fail')
# 256-bit SIMD without -mavx fails in StgToCmm on x86 only.
early('early-recomp-cg-fail', [unless(arch('x86_64'), skip)])
early('early-th', [req_th])
early('early-ann', [req_interp])
early('early-late-fail')
early('early-dynamic-too', [req_th, unless(have_dynamic(), skip)])
early('early-bc-and-obj', [req_th, req_interp])
early('early-gbc', [req_interp])
early('early-no-code', [req_th])
early('early-ghci', [req_interp, req_th])
early('early-ghci-fail', [req_interp])

# -fomit-interface-caf-info (Note [Interfaces from the final STG]).
early('early-caf-chain')
early('early-caf-recomp')
early('early-caf-toggle')
early('early-caf-gc')
early('early-caf-late-fail')
early('early-caf-cg-fail', [unless(arch('x86_64'), skip)])

# -fomit-interface-codegen-info (Note [Interfaces from the final STG]).
early('early-cg-chain')
early('early-cg-import')

# The cut after CAF analysis (Note [The cut after CAF analysis] in
# GHC.Driver.Main.Compile): plain -O.
early('early-cmm-objects')
early('early-cmm-objects-data')
early('early-cmm-late-fail')
# 256-bit integer vector multiplication is a 'sorry' of the x86 NCG.
early('early-cmm-ncg-fail', [unless(arch('x86_64'), skip)])
