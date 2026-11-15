setTestOpts(extra_files(['TestMachOp.hs']))

def cmm_test(name, ws, *setups):
    test(name,
         [unless(wordsize(ws), skip), req_cmm, *setups],
         multi_compile_and_run,
         ['TestMachOp', [(name+'.cmm', '')], ''])

cmm_test('T20626a', ws=64)
cmm_test('T20626b', ws=64)
cmm_test('T20638',  ws=64)
cmm_test('T20634',  ws=64)
cmm_test('cmm_regoff', 64, extra_ways(['optasm']))
cmm_test('cmm_addnf', 64, extra_ways(['optasm']),
         # where a 16-bit sum of two registers stops the compiler (!15949)
         when(arch('loongarch64'), skip))
cmm_test('cmm_switch', 64, extra_ways(['optasm']))
cmm_test('cmm_rotate', 64, extra_ways(['optasm']),
         unless(arch('x86_64'), skip))  # for its xchg and its %xmm registers
cmm_test('QuotientIndex', 64, extra_ways(['optasm']),
         unless(arch('x86_64'), skip))  # which writes %rax and %rdx
cmm_test('cmm_refetch', 64, extra_ways(['optasm']))
# LLVM gets a procedure for each proc point, so that there a branch can lead to
# one that no call returns to, for which layout has a rule of its own
cmm_test('cmm_frames', 64, extra_ways(['optasm']),
         when(have_llvm(), extra_ways(['optasm', 'optllvm'])))
cmm_test('cmm_unreached_call', 64, extra_ways(['optasm']))
cmm_test('cmm_slots', 64, extra_ways(['optasm']))
cmm_test('cmm_rules', 64, extra_ways(['optasm']),
         extra_hc_opts('-fasm-shortcutting'))
