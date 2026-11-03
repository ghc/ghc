setTestOpts(
  [ req_cmm
  ])

test('selfloop', [cmm_src], compile, ['-no-hs-main'])
test('cmm_sink_sp', [ only_ways(['optasm']),
                      grep_errmsg(r'(\[Sp.*\]).*(=).*(\[.*R1.*\]).*;',[1,2,3]),
                      cmm_src], compile, ['-no-hs-main -ddump-cmm -dsuppress-uniques -O'])

test('T16930', normal, makefile_test, ['T16930'])
test('T17442', normal, compile, [''])
test('T20725', normal, compile, ['-package ghc'])
test('T23610', normal, makefile_test, ['T23610'])
# The weight of the self edge
for t in ['T28083', 'T28093']:
    x86_64_grep(t, r'(c\w+) -> \1\[.*weight="([^"]*)"', '-ddump-cfg-weights',
                cmm_src, group=2)
test('T24224', [cmm_src, grep_errmsg(r'(F64.*);', [1]), only_ways(['normal'])], compile, ['-no-hs-main -ddump-cmm -dsuppress-all -dsuppress-uniques'])
test('T24474', cmm_src, compile, ['-optc-g3'])
# Grep for a `... = + .. 42 ..;` occurence from within the dead code block in the cmm dump output.
test('T27368-ppr-debug', [cmm_src, only_ways(['normal']), grep_errmsg(r'\=.*\+.*(42;)', [1])],
     compile, ['-no-hs-main -ddump-cmm-verbose-by-proc -dppr-debug'])
test('T24474-cmm-gets-c-opts', cmm_src, compile, ['-optc-DFOO'])
test('T24474-cmm-opt-order', cmm_src, compile, ['-optc-DFOO '
                                                '-optCmmP-UFOO '
                                                '-optCmmP-UBAR '
                                                '-optc-DBAR'])
x86_64_grep('JumpTableFixup', r'(imulq \$3,)', '-ddump-asm', cmm_src)
x86_64_grep('StaticPredShortcut', r'leaq (1111|2222)\(',
            '-fasm-shortcutting -fno-asm-copy-small-blocks -ddump-asm', cmm_src)
test('cmm_div_load', [cmm_src, unless(arch('i386'), skip)], compile,
     ['-no-hs-main -O'])
x86_64_grep('StaticPredSwitch', r'(addq \$1111,|andl \$7,)',
            '-fno-asm-copy-small-blocks -ddump-asm', cmm_src)
# On riscv64 and loongarch64 no comparison is narrowed, see cmmMachOpFoldM in
# GHC.Cmm.Opt
test('cmm_fold_lit', [cmm_src, only_ways(['optasm']), when(wordsize(32), skip),
                      when(arch('riscv64') or arch('loongarch64'), skip),
                      grep_errmsg(r'(\(1 - |\(-1\) - |\+ [01];|MO_[US][US]_Conv_W8_W64|shortened)', [1])],
     compile, ['-no-hs-main -ddump-cmm -dsuppress-all'])
x86_64_grep('T27800', r'(xchg|\(%rsp\))', '-ddump-asm', cmm_src)
x86_64_grep('DeadReturnPoint', r'(imulq \$5555,)', '-ddump-asm', cmm_src,
            way='normal')
test('T8327', [cmm_src, only_ways(['optasm']), grep_errmsg(r'(1234567)', [1])],
     compile, ['-no-hs-main -ddump-cmm'])
