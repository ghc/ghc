test('cg001', normal, compile, [''])
test('cg002', normal, compile, [''])
test('cg003', only_ways(['optasm']), compile, [''])
test('cg004', normal, compile, [''])
test('cg005', only_ways(['optasm']), compile, [''])
test('cg006', normal, compile, [''])
test('cg007', normal, compile, [''])
test('cg008', normal, compile, [''])
# 009/010 have their own all.T file
test('cg011', normal, compile, [''])

test('T1916', normal, compile, [''])
test('T2388', normal, compile, [''])
test('T3132', normal, compile, ['-dcmm-lint'])
test('T3286', [], multimod_compile, ['T3286', '-v0'])
test('T3579', normal, compile, [''])
test('T2578', normal, makefile_test, [])
# skip llvm on i386 as we don't support fPIC
test('jmp_tbl', when(arch('i386'), omit_ways(llvm_ways)), compile, ['-fPIC -O'])
test('massive_array',
     [ when(arch('i386'), omit_ways(llvm_ways)) ],
     compile, ['-fPIC'])
test('T7237', normal, compile, [''])
test('T7574', [cmm_src, omit_ways(llvm_ways)], compile, ['-no-hs-main'])
test('T8205', normal, compile, ['-O0'])
test('T9155', normal, compile, ['-O2'])
test('T9303', normal, compile, ['-O2'])
test('T9329', [when(unregisterised(), expect_broken(15467)), cmm_src], compile, ['-no-hs-main'])

test('debug',
  [ normal,
    req_cmm
  ],
  makefile_test, [])

test('T9964', normal, compile, ['-O'])
test('T10518', [cmm_src], compile, ['-no-hs-main'])
test('T10667', normal, compile, ['-g'])
test('T12115', normal, compile, [''])
test('T12355', normal, compile, [''])
test('T13233_orig', [unless(have_profiling(), skip)], makefile_test, [])
test('T14999',
     [when(unregisterised(), skip),
      unless(opsys('linux') and arch('x86_64') and have_gdb() and
        have_readelf(), skip)],
     makefile_test, [])

# Verify that we optimize away redundant jumps for unordered comparisons.
test('T15196',
  [ unless(arch('x86_64'), skip),
    only_ways(['normal']),
  ], makefile_test, [])

test('T15723',
  [ unless(have_profiling(), skip),
    unless(have_dynamic(), skip),
  ], makefile_test, [])

test('T15155',
  [ unless(have_ncg(), skip)
  ], makefile_test, [])

test('T15155l',
     [when(unregisterised(), skip), unless(have_llvm(), skip), only_ways(llvm_ways)],
     makefile_test, [])

test('T16449_1', normal, compile, [''])

# Two atomic operations in one block, each of which splits it (#17334)
test('T17334', [ unless(have_ncg() and (arch('x86_64') or arch('i386')), skip)
               , only_ways(['normal'])
               ], compile, ['-O'])

test('T14373',
      [ req_cmm
      ],
     multimod_compile_filter, ['T14373', '-fasm -O2 -c -ddump-cmm-from-stg',
     r'grep -e "const T14373\.._closure+.;"'])

switch_skeleton_only = r'grep -e "switch \[" -e "case " -e "default: " | sed -e "s|\] .*|\]|g" -e "s|goto .*|goto |g"'

test('T14373a',
      [ req_cmm
      ],
     multimod_compile_filter, ['T14373a', '-fasm -O2 -c -ddump-cmm-from-stg',
     switch_skeleton_only])
test('T14373b',
      [ req_cmm
      ],
     multimod_compile_filter, ['T14373b', '-fasm -O2 -c -ddump-cmm-from-stg',
     switch_skeleton_only])
test('T14373c',
      [ req_cmm
      ],
     multimod_compile_filter, ['T14373c', '-fasm -O2 -c -ddump-cmm-from-stg',
     switch_skeleton_only])

switch_skeleton_and_entries_only = (r'grep -e "switch \[" -e "case " -e "default: " -e "Default_entry(" -e "R1 = .*_closure+2;"'
                                    r'| sed -e "s|\] .*|\]|g" -e "s|goto .*|goto |g" -e "s|R1 = .*_closure+2;.*|R1 = XYZ_closure+2;|g" -e "s|//.*|//|g"')

test('T14373d',
      [ req_cmm
      ],
     multimod_compile_filter, ['T14373d', '-fasm -O2 -c -ddump-cmm-from-stg',
     switch_skeleton_and_entries_only])

# For tests of the optimised x86-64 code
optasm_x86_64 = [only_ways(['optasm']), unless(arch('x86_64'), skip)]

x86_64_grep('ClosureTblAmode', r'(,8\)|leaq -7\(|\$-7,)')

test('T17648', js_broken(22370), makefile_test, [])
test('T17904', normal, compile, ['-O'])
test('T18227A', normal, compile, [''])
test('T18227B', normal, compile, [''])

# runRW#-related
test('T18291', normal, compile, ['-O0'])
test('T18397', normal, compile, ['-O0'])

test('T15570',
   when(unregisterised(), skip),
   compile, ['-Wno-overflowed-literals'])
   # skipped with CmmToC because it generates a warning:
   #   warning: integer constant is so large that it is unsigned

test('T18614', normal, compile, [''])
test('mk-big-obj',
     [unless(opsys('mingw32'), skip), pre_cmd('$PYTHON mk-big-obj.py > mk-big-obj.c')],
     multimod_compile, ['mk-big-obj.c', '-c -v0 -no-hs-main'])
test('T21710a', [ unless(tables_next_to_code(), skip) , when(wordsize(32), skip)
                , only_ways(['optasm'])
                , grep_errmsg('(call)',[1]) ]
                , compile, ['-ddump-cmm -dno-typeable-binds'])
test('T23002', normal, compile, ['-fregs-graph'])
test('T24264', [req_cmm, grep_errmsg(r'(.*\().*(\) returns to)', [1,2])],
     compile, ['-O -ddump-cmm-from-stg -dno-typeable-binds'])

test('callee-no-local', [
    req_cmm, unless(arch('wasm32') or unregisterised(), skip),
    grep_errmsg('ccall')
  ],
  compile,
  ['-ddump-cmm-raw']
)

test('T25166', [req_cmm], makefile_test, [])
test('T25650', [req_cmm], makefile_test, [])

# dump Core to ensure that d is defined as: d = D 10## RUBBISH(IntRep)
test('T25177', normal, compile, ['-O2 -dno-typeable-binds -ddump-simpl -dsuppress-all -dsuppress-uniques -v0'])

test('T16351', normal, compile, ['-O2 -ddump-simpl -dno-typeable-binds -dsuppress-all -dsuppress-uniques'])

test('T20298a', normal, compile, ['-O2 -ddump-simpl -dno-typeable-binds -dsuppress-all -dsuppress-uniques'])
test('T20298b', normal, compile, ['-O2 -dno-bignum-rules -ddump-simpl -dno-typeable-binds -dsuppress-all -dsuppress-uniques'])
test('T20298c', normal, compile, ['-O2 -dno-builtin-rules -ddump-simpl -dno-typeable-binds -dsuppress-all -dsuppress-uniques'])

test('T27368', normal, compile, ['-O'])
test('T27979', [req_cmm, check_errmsg('stg_ap_0_fast')], compile, ['-O -ddump-cmm -dno-typeable-binds -dsuppress-uniques'])
# The jump after the load and the store of the innermost loop: back into it (jl)
# and not out of it (jge), after which another jump would go back (#27799)
def latch(s):
  return ' '.join(re.findall(
    r'(?s)movsd \(\S+,8\),%xmm0\s+movsd %xmm0.*?\n\s+(j\w+)', s))

test('T27799', [optasm_x86_64, normalise_errmsg_fun(latch)],
     compile, ['-O2 -fobject-determinism -ddump-asm'])
# The same without static prediction, where the latch's two edges weigh alike
test('T27799_nopred',
     [optasm_x86_64, extra_files(['T27799.hs']), normalise_errmsg_fun(latch)],
     multimod_compile,
     ['T27799', '-O2 -fobject-determinism -fno-cmm-static-pred -ddump-asm'])
# The same for a loop of one block, without optimisation
x86_64_grep('T27799_oneblock', r'\b(jn?e)\b', '-ddump-asm', cmm_src, way='normal')

x86_64_grep('StackLayoutTagLoop',
            r'((?:addq|subq) \$-?\d+,%rbp|leaq -?\d+\(%rbp\),%rbp)')
test('StackLayoutTwoArrays',
     [optasm_x86_64,
      multiline_grep_errmsg(r':\n\s*ucomisd 7\(%rbx\)')],
     compile, ['-ddump-asm'])
# The one store of a variable that a call needs after a tag test, whichever way
# the test goes
x86_64_grep('StackLayoutStoreOnce', r'(I64\[Sp [+-] \d+\]) = \w+::I64', '-ddump-cmm-sp')
# A compiler built with assertions ends the lines of the dump with comments
test('StackLayoutUnwindFirst',
     [only_ways(['normal']), unless(arch('x86_64'), skip),
      multiline_grep_errmsg(r'unwind Sp = Just Sp \+ 72;(?=( *// \w+)?\n\s*\w+::P64 = P64\[Sp \+ \d+\];)')],
     compile, ['-O0 -g -ddump-cmm-sp -dsuppress-all -dsuppress-uniques'])
# Skipped on Windows and where code is position-independent by default, a label
# being no immediate operand there
x86_64_grep('StackLayoutCallLoop', r'(movq \$\.L\w+_info,-\d+\(%rbp\))', '-ddump-asm',
            when(opsys('mingw32') or opsys('darwin') or opsys('openbsd'), skip))
x86_64_grep('T27991', r'(movq %\w+,-?\d*\(%rbp\))')
x86_64_grep('T20334', r'(movsd %xmm\d+,-?\d+\(%rbp\))')
x86_64_grep('T20333', r'(movsd %xmm\d+,-?\d+\(%rbp\))')
x86_64_grep('T20333d', r'([FI]64\[Sp - (?:8|16)\] = \w+::[FI]64;)',
            '-ddump-cmm-sp -dsuppress-all -dsuppress-uniques')
x86_64_grep('StackLayoutInnerLoop', r'(Sp = Sp [+-] \d+)', '-ddump-cmm-sp')
test('StackLayoutEmptyRow',
     [optasm_x86_64,
      multiline_grep_errmsg(r'P64 = (P64\[Sp \+ \d+\];)(?=(?:\n\s+\w+::\w+ = \w+\[Sp \+ \d+\];)*\n\s+goto)')],
     compile, ['-ddump-cmm-sp'])
test('StackLayoutLoopStore',
     [optasm_x86_64,
      multiline_grep_errmsg(r'I64\[Sp \+ \d+\](?= = \w+::I64;\n\s+goto)')],
     compile, ['-ddump-cmm-sp'])
x86_64_grep('SinkHeapCheck',
            r'(I64\[\w+::P64 \+ \d+\] \+ I64\[\w+::P64 \+ \d+\])',
            '-ddump-cmm-sink -dsuppress-all -dsuppress-uniques')

x86_64_grep('CopyLoopHeads', r'(cmpq \$1000003,|imulq \$5555,)', '-ddump-asm -g')
test('CopyLoopHeadsOff',
     [extra_files(['CopyLoopHeads.hs']),
      optasm_x86_64, grep_errmsg(r'(cmpq \$1000003,|imulq \$5555,)', [1])],
     multimod_compile, ['CopyLoopHeads', '-ddump-asm -fno-asm-copy-small-blocks'])

# x86-64 ELF
test('T28138',
     [cmm_src, only_ways(['normal']), unless(arch('x86_64'), skip),
      when(opsys('darwin') or opsys('mingw32'), skip)],
     compile, ['-O2 -fPIC'])

# The source span of an alternative in the loop, on x86-64 ELF
test('DebugShortcutBlock',
     [only_ways(['normal']), unless(arch('x86_64'), skip),
      when(opsys('darwin') or opsys('mingw32'), skip),
      multiline_grep_errmsg(r'src<DebugShortcutBlock.hs:21:21-70>')],
     compile, ['-O2 -g -ddump-debug'])
test('DebugUnwindNewBlock',
     [only_ways(['normal']), unless(arch('x86_64'), skip),
      when(opsys('darwin') or opsys('mingw32'), skip),
      multiline_grep_errmsg(r'Sp=Just Sp\+16\}\],\s*pp-blk')],
     compile, ['-O -g -ddump-debug'])
test('T27915', normal, compile, ['-O'])
