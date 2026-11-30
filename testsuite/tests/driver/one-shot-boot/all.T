def test_one_shot_boot(name):
    return test(name,
                [extra_files(['Fam.hs', 'M.hs-boot', 'A.hs', 'B.hs', 'M.hs', 'Main.hs']),
                 js_skip,
                 when(compiler_debugged(), ignore_stderr),
                 use_specs(dict(stdout = 'one-shot-boot.stdout')),
                ],
                makefile_test,
                [])

test_one_shot_boot('OneShotBootFamInst')
test_one_shot_boot('OneShotBootSameInvocation')
