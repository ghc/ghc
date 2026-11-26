is_amd64_codegen = [
    unless(platform('x86_64-unknown-linux'),skip),
    when(unregisterised(), skip),
]
is_amd64_ncg = is_amd64_codegen + [omit_ways(llvm_ways)] # the patterns match the NCG assembly

is_x86 = [unless(arch('x86_64') or arch('i386'), skip), when(unregisterised(), skip)]
is_x86_64 = [unless(arch('x86_64'), skip), when(unregisterised(), skip)]
is_x86_64_ncg = is_x86_64 + [omit_ways(llvm_ways)] # the patterns match the NCG assembly

test('memcpy', is_amd64_ncg, compile_cmp_asm, ['cmm', ''])
test('memcpy-unroll', is_amd64_ncg, compile_cmp_asm, ['cmm', ''])
test('memcpy-unroll-conprop', is_amd64_ncg, compile_cmp_asm, ['cmm', ''])
test('memset-unroll', is_amd64_ncg, compile_cmp_asm, ['cmm', ''])
test('bytearray-memset-unroll', is_amd64_ncg, compile_grep_asm, ['hs', True, ''])
test('bytearray-memcpy-unroll', is_amd64_ncg, compile_grep_asm, ['hs', True, ''])
test('T18137',
     [ when(opsys('darwin') or opsys('mingw32'), skip) # the patterns are ELF section directives
     , only_ways(llvm_ways) # the test checks the LLVM backend
     ],
     compile_grep_asm, ['hs', False, '-fllvm -split-sections'])

# -fsplit-sections used to be silently unset by -dynamic, but only when it
# appeared before -dynamic on the command line. Check that both orders split.
# Mach-O has no split sections at all, and COFF names subsections with '$'.
split_sections_dynamic = [
    unless(have_dynamic(), skip),
    when(opsys('darwin'), skip),
    when(opsys('mingw32'), skip),
    when(unregisterised(), skip),
    only_ways(['normal']),
]

test('split-sections-dynamic1', split_sections_dynamic, compile_grep_asm,
     ['hs', False, '-fsplit-sections -dynamic'])
test('split-sections-dynamic2', split_sections_dynamic, compile_grep_asm,
     ['hs', False, '-dynamic -fsplit-sections'])

test('T24941', [only_ways(['optasm'])], compile, ['-fregs-graph'])

test('msse-option-order', is_x86, compile_grep_asm, ['hs', False, '-msse4.2 -msse2'])
test('mavx-should-enable-popcnt', is_x86, compile_grep_asm, ['hs', False, '-mavx'])
test('avx512-int64-mul', is_x86_64, compile_grep_asm, ['hs', True, '-mavx512dq -mavx512vl'])
test('avx512-int64-minmax', is_x86_64, compile_grep_asm, ['hs', True, '-mavx512vl'])
test('avx512-word64-minmax', is_x86_64, compile_grep_asm, ['hs', True, '-mavx512vl'])
test('T25233', is_x86_64_ncg, compile_grep_asm, ['hs', True, '-O'])
test('T25233b', is_x86_64_ncg, compile_grep_asm, ['cmm', True, ''])
test('T24813', is_amd64_ncg, compile_cmp_asm, ['cmm', '-msse4.2'])
test('T27688', is_x86_64_ncg, compile_grep_asm, ['hs', True, '-O'])
test('T27688b', is_x86_64_ncg, compile_grep_asm, ['cmm', True, ''])
is_aarch64_codegen = [
    unless(arch('aarch64'), skip),
    when(unregisterised(), skip),
]
is_aarch64_ncg = is_aarch64_codegen + [omit_ways(llvm_ways)] # the patterns match the NCG assembly

# AArch64-specific tests
test('aarch64-ushr-subword', is_aarch64_ncg, compile_grep_asm, ['hs', True, '-O'])
test('aarch64-shl-subword', is_aarch64_ncg, compile_grep_asm, ['hs', True, '-O'])
test('aarch64-sxtw', is_aarch64_ncg, compile_grep_asm, ['cmm', True, ''])
test('aarch64-sxth-mul2', is_aarch64_ncg, compile_grep_asm, ['cmm', True, ''])

# Logical-immediate recognition and subword zero extension (#27576).
test('T27576', is_aarch64_codegen + [only_ways(['normal', 'optasm'])],
     compile_grep_asm, ['cmm', False, ''])
test('T27576Run', is_aarch64_codegen + [req_cmm, extra_files(['T27576.cmm'])],
     multi_compile_and_run, ['T27576Run', [('T27576.cmm', '')], '-O'])
test('T28165',
     [ only_ways(['normal', 'optllvm']) # the NCG and the LLVM backend
     , when(have_llvm(), extra_ways(['optllvm'])) # also run the LLVM way in fast test runs
     , when(opsys('darwin') or opsys('mingw32'), skip) # no ELF .type directives
     , unless(tables_next_to_code(), skip) # without tables-next-to-code, f_info is @object
     , js_skip # the JS backend gives no assembly
     ],
     compile_grep_asm, ['hs', False, ''])
test('T28165b',
     [ only_ways(['optllvm']) # the Makefile uses -fllvm: run once, and only with LLVM
     , extra_files(['T28165.hs']) # the same module as T28165
     ],
     makefile_test, [])
