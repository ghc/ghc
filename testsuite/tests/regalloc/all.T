test('regalloc_unit_tests',
     [ when(unregisterised(), skip), extra_files(['no_spills.cmm']),
       when(not have_ncg(), skip),
       # no regalloc business on wasm32
       when(arch('wasm32'), expect_fail),
       [ignore_stderr, only_ways(['normal'])], extra_run_opts('"' + config.libdir + '"') ],
     compile_and_run,
     ['-package ghc'])
# joinRR of loops whose next index moves into another variable for the jump back
x86_64_grep('LoopIndexMove', r'^\(\d+, \d+, \d+, (?!0,)(\d+),', '-ddump-asm-stats',
            cmm_src, way='normal')

x86_64_grep('cmm_chains', r'(\(%rsp\))', '-ddump-asm', cmm_src)
x86_64_grep('T27619', r'(%vV128_\S+ :: FF64)', '-fno-cse -ddump-asm-liveness')
x86_64_grep('broadcast_loop', r'(%xmm\d+,\s*\d+\(%rsp\))')
x86_64_grep('T26631', r'(movsd %xmm\d+),\d+\(%rsp\)', '-ddump-asm', cmm_src,
            when(opsys('mingw32'), skip))
# The numbers that start a line of -ddump-asm-stats are of the instructions that
# the linear allocator added: allocs, clobbers, loads, joinRR and joinRM, the
# last two for moves at joins, between registers and from or to a stack slot.
# The sixth is of the moves between registers in the code that came out.
x86_64_grep('loop_vars', r'^(\(\d+, \d+, \d+, \d+, \d+, \d+\))$',
            '-ddump-asm-stats', cmm_src, when(opsys('mingw32'), skip))
x86_64_grep('T27981_r1', r'^\((?!0, 0, 0,)(\d+, \d+, \d+),',
            '-ddump-asm-stats', cmm_src, way='normal')
x86_64_grep('JoinSwap', r'(xchgq|\(%rsp\))', '-ddump-asm', cmm_src, way='normal')
x86_64_grep('T27800_dead', r'(xchgq|\(%rsp\)|^\(0, 0, 0, \d+, \d+,)',
            '-finfo-table-map -ddump-asm -ddump-asm-stats', cmm_src)
x86_64_grep('saved_across_call', r'(movq %(?:rbx,%\w+|(?!r14)\w+,%rbx))', '-ddump-asm',
            cmm_src)
x86_64_grep('loop_var_call_args', r'^\(\d+, \d+, \d+, (?![01],)(\d+),',
            '-ddump-asm-stats', cmm_src)
x86_64_grep('loop_var_next', r'^\(\d+, \d+, \d+, (?!0,)(\d+),',
            '-ddump-asm-stats', cmm_src)
# At most one clobber, load and joinRR, and four moves between registers in all
x86_64_grep('loop_value_in_R1',
            r'^\((?!0, [01], [01], [01], 0, [0-4]\))(\d.*)\)',
            '-ddump-asm-stats', cmm_src)
test('T27800_calls',
     [ unless(have_ncg(), skip),
       # its registers give it other counts
       when(arch('i386'), skip),
       only_ways(['optasm']),
       grep_errmsg(r'^\(\d+, \d+, \d+, (?![0-5],)(\d+),', [1]) ],
     compile,
     ['-ddump-asm-stats'])

# A value reloaded from its stack slot only to be moved into a variable whose
# register holds another value goes straight into that register (genRaInsn),
# once the other value is in its slot: without that store, or with it after the
# reload, the second line comes out wrong
test('lost_store',
     [ req_cmm, only_ways(['optasm']) ],
     multi_compile_and_run,
     ['lost_store', [('lost_store_cmm.cmm', '')], ''])
