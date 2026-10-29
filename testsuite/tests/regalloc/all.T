test('regalloc_unit_tests',
     [ when(unregisterised(), skip), extra_files(['no_spills.cmm']),
       when(not have_ncg(), skip),
       # no regalloc business on wasm32
       when(arch('wasm32'), expect_fail),
       [ignore_stderr, only_ways(['normal'])], extra_run_opts('"' + config.libdir + '"') ],
     compile_and_run,
     ['-package ghc'])
x86_64_grep('cmm_chains', r'(\(%rsp\))', '-ddump-asm', cmm_src)
x86_64_grep('T27619', r'(%vV128_\S+ :: FF64)', '-fno-cse -ddump-asm-liveness')
x86_64_grep('broadcast_loop', r'(%xmm\d+,\s*\d+\(%rsp\))')
x86_64_grep('T26631', r'(movsd %xmm\d+),\d+\(%rsp\)', '-ddump-asm', cmm_src,
            when(opsys('mingw32'), skip))
x86_64_grep('T27981_r1', r'^\((?!0, 0, 0,)(\d+, \d+, \d+),',
            '-ddump-asm-stats', cmm_src, way='normal')
x86_64_grep('JoinSwap', r'(xchgq|\(%rsp\))', '-ddump-asm', cmm_src, way='normal')
