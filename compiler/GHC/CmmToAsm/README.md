The native code generator
=========================

`compiler/GHC/CmmToAsm.hs` and this directory hold GHC's native code generator
(NCG), which turns a module's Cmm into assembly. This file is a way
in for anyone working with the NCG, whether reading its output and dumps,
tracking a fault to its pass, reviewing or making a change, or maintaining it.
What the code does is stated in its Notes and comments, which this file cites
by name.

Where to start reading
----------------------

Start with three Notes in `GHC.CmmToAsm`, the first in its module header
and the other two after its imports:

* Note [Native code generator], the overview: the NCG's scope, its interfaces
  to a target, the passes in the order `cmmNativeGen` runs them, and what
  the NCG takes from the Cmm pipeline, StgToCmm and the RTS. This file refers
  to the passes by the overview's step numbers.
* Note [Labels in NCG comments]: what BUG, WIP, TODO and BUG TODO at the head
  of a statement mean, and what a comment without a label does and does
  not claim.
* Note [Norms of the NCG]: the norms GHC holds the NCG to.

Then, pass by pass, in the overview's order:

* step 3, the CFG: Note [CFG Edge Weights] in `GHC.CmmToAsm.CFG`;
* step 4, instruction selection: Note [Updating the CFG during CodeGen]
  in `GHC.CmmToAsm.Monad`;
* step 5, liveness: Note [Register formats in liveness analysis]
  in `GHC.CmmToAsm.Reg.Liveness`;
* step 6, the linear allocator: the outline at the top
  of `GHC.CmmToAsm.Reg.Linear`, Note [Unique order in the linear allocator]
  there, and Note [The first jump into a block fixes its entry assignment]
  in `GHC.CmmToAsm.Reg.Linear.JoinToTargets`;
* step 9, shortcutting: Note [supporting shortcutting] in `GHC.CmmToAsm.Monad`
  and Note [Updating the CFG during shortcutting] in `GHC.CmmToAsm.CFG`;
* step 10, static prediction: Note [Static Branch Prediction],
  Note [Back edges in loopInfo] and Note [Where a branch's likely side is known]
  in `GHC.CmmToAsm.CFG`;
* step 11, block layout: Note [CFG based code layout],
  Note [Chain based CFG serialization] and Note [Layout relevant edge weights]
  in `GHC.CmmToAsm.BlockLayout`;
* step 13, under `-g`: Note [Unwinding information in the NCG]
  in `GHC.CmmToAsm`.

Vocabulary
----------

Terms the NCG's comments use, each with the Note or the code that defines
or uses it:

* proc point: a block that starts a procedure of its own where proc points
  are split (Note [Proc-point analysis] in `GHC.Cmm.ProcPoint`). For the NCG
  they are not split where tables are next to code.
* continuation: the block a call returns to. It carries an info table,
  and the labels of continuations are the only block labels a Cmm expression can
  name (Note [Continuation BlockIds] in `GHC.Cmm.Node`).
* info table: the data the RTS and the garbage collector read about a closure's
  code or a stack frame, laid out by `GHC.Cmm.Info`.
* tables next to code: the layout in which an info table sits just before
  the code it describes (`platformTablesNextToCode` in `GHC.Platform`,
  `TABLES_NEXT_TO_CODE` in `rts/include/rts/storage/InfoTables.h`).
* virtual register: a register from an unbounded supply (`VirtualReg`
  in `GHC.Platform.Reg`), which the register allocator maps to real registers
  and spill slots.
* real register: a machine register, identified by its number (`RealReg`
  in `GHC.Platform.Reg`).
* register class: a set of registers the allocators treat as interchangeable
  (`RegClass` in `GHC.Platform.Reg.Class`). `RegArch` there records whether
  floating-point and vector registers form one class (`Unified`, as on x86
  and AArch64) or two (`Separate`, which `registerArch` gives no architecture
  yet), or whether there are no vector registers (`NoVectors`, as on RISC-V).
* format: the width and kind of the value a register holds (`Format`
  in `GHC.CmmToAsm.Format`). Liveness records the format of each register
  (Note [Register formats in liveness analysis] in `GHC.CmmToAsm.Reg.Liveness`).
* born, dying: what liveness records of a register at an instruction (`Liveness`
  in `GHC.CmmToAsm.Reg.Liveness`). A register is born where it is written
  and was not live just before. It dies by a read where it is read, not written,
  and not live afterwards, and, at a branch, also where it is live
  into the branch's targets and not past the branch; it dies by a write where
  it is written and not live afterwards.
* spill slot: a stack slot that holds a virtual register's value, alone
  or beside a register (`InBoth`). The C stack area the RTS reserves holds slots
  0 to `maxSpillSlots`, and `ncgAllocMoreStack` reserves more
  (Note [extra spill slots] in `GHC.CmmToAsm.X86.Instr`).
* InReg, InMem, InBoth: where the linear allocator keeps a virtual register:
  in a register, in a spill slot, or in both (`VLoc`
  in `GHC.CmmToAsm.Reg.Linear.Base`).
* entry assignment: where each virtual register live into a block is, and which
  registers are free, as the linear allocator fixes them at the first
  of the block's incoming jumps that it processes
  (Note [The first jump into a block fixes its entry assignment]
  in `GHC.CmmToAsm.Reg.Linear.JoinToTargets`).
* fixup block: a block the linear allocator inserts between a jump
  and its target, to move each value to where the target's entry assignment has
  it (`joinToTargets_again` in `GHC.CmmToAsm.Reg.Linear.JoinToTargets`).
* clobber: to destroy a register's value as a side effect. A call instruction
  clobbers the target's `callClobberedRegs` (`callerSavedRegisters` on AArch64,
  RISC-V and LoongArch) and, on x86-64 Windows, the bits above 127 of vector
  registers 6 to 15 (BUG #28219 at `callClobberedRegs`
  in `GHC.CmmToAsm.X86.Regs`), and an unsafe foreign call clobbers the STG
  registers that `callerSaves` names
  (Note [Unsafe foreign calls clobber caller-save registers] in `GHC.Cmm.Node`)
  and some vector ones that `callerSaves` leaves out (the BUG at `callerSaves`
  in `compiler/CodeGen.Platform.h`).
* shortcut: to retarget a jump to a block that is only a jump, so that it goes
  straight to that jump's target. For Cmm, see Note [What is shortcutting]
  in `GHC.Cmm.ContFlowOpt`; for the NCG, step 9 of Note [Native code generator].
* far branch: a branch whose target may lie beyond the reach of its offset.
  `ncgMakeFarBranches` (step 11) replaces one that its estimate of the code's
  size puts out of range with instructions of longer reach, and on PowerPC,
  AArch64, RISC-V and LoongArch can leave one out of range (the BUG at each
  one's `makeFarBranches`); for AArch64, see Note [AArch64 far jumps]
  in `GHC.CmmToAsm.AArch64.CodeGen`.
* edge weight: a number on a CFG edge, ranking how strongly the layout should
  place its two blocks next to each other (Note [CFG Edge Weights]
  in `GHC.CmmToAsm.CFG`). `getCfg` sets it from `-fblock-layout-weights`, and,
  where the CFG is kept, under `-fcmm-static-pred` it is replaced
  by the frequency that `calcFreqs` computes.
* back edge: an edge that closes a loop, by one of two notions that disagree
  on some edges (Note [Back edges in loopInfo] in `GHC.CmmToAsm.CFG`).
  For `loopInfo`, an edge of the CFG whose target dominates its source,
  as `mkDomMap` computes dominance: no edge into the entry block (BUG #28083
  there), and a self loop only at a leaf of the dominator tree (BUG #28093
  there). For `findBackEdges`, which `optHsPatterns` uses, an edge into a block
  still on the stack of a depth-first search from the entry, and no self loop.
* irreducible: said of a cycle that can be entered at more than one
  of its blocks, and of control flow that has one
  (Note [Back edges in loopInfo], `loopInfo`, `mkGlobalWeights`).
  In `calcFreqs`, each pass starts at a loop's head, or at the entry block
  in the last pass, and a block other than that head is irreducible where
  the pass reaches it before a predecessor whose edge into it is not one
  of `loopInfo`'s back edges.
* chain: a sequence of blocks, built along heavy edges, that the layout places
  one after another but for a cut before the entry block, which it places first
  (Note [Chain based CFG serialization] in `GHC.CmmToAsm.BlockLayout`).

Finding the pass at fault
-------------------------

First confirm the wrong result against an oracle:

* the LLVM back end (`-fllvm`, where LLVM is installed), which runs none
  of the NCG's passes but step 1's `fixStgRegisters`. Its Cmm pipeline differs
  from the NCG's in two settings only: it always splits proc points,
  and it leaves switches to LLVM rather than to switch plans. For a Haskell
  module, StgToCmm's output differs too, as some of its settings depend
  on the back end (`initStgToCmmConfig` in `GHC.Driver.Config.StgToCmm`).
* GHCi, for a Haskell program: its bytecode starts from STG.
* `-O0`, which turns off at once every pass below that has a `-fno-` flag
  and turns on step 2's constant folding. For a Haskell module it changes
  the Cmm as well.

Then switch off or swap the passes that have a flag, one at a time
and the latest first, as each changes only what follows it:

* step 11, where the CFG is kept (x86 and x86-64, not under `-finfo-table-map`):
  `-fno-block-layout-cfg`, which lays the blocks out by `sequenceBlocks`,
  with the CFG's weights, or without them if `-fblock-layout-weightless`
  is given too;
* step 10's prediction, there too: `-fno-cmm-static-pred` (the rest of step 10
  still runs);
* step 9, on x86 and x86-64: `-fno-asm-shortcutting`;
* step 6: `-fregs-graph` or `-fregs-iterative` in place of the linear allocator;
* in the Cmm pipeline: `-fno-cmm-control-flow`, which skips only the second
  of its two control-flow rounds (the first, in `cpsTop` in `GHC.Cmm.Pipeline`,
  always runs), `-fno-cmm-sink` and `-fno-cmm-elim-common-blocks`.

The other steps have no flag of their own. `-dcmm-lint` and `-dasm-lint` catch
some faults where they arise, and `-ddump-asm-native` and `-ddump-asm-regalloc`
show the code before and after register allocation.

To cut a case down, write the procedure that `-ddump-cmm` shows as a `.cmm`
file, in the syntax `GHC.Cmm.Parser` accepts, and check it with `-dcmm-lint`.
A test in `testsuite/tests/cmm/should_run` or `codeGen/should_run` can call
its procedures from a Haskell driver and compare their output; a test
in `codeGen/should_gen_asm` can check the generated assembly.

One function through the dumps
------------------------------

The module

```haskell
module Loop (sumTo) where

-- The sum of 1 to n.
sumTo :: Int -> Int
sumTo n = n `seq` go 0 1
  where
    go acc i | i > n     = acc
             | otherwise = go (acc + i) (i + 1)
```

compiled on x86-64 by GHC 10.1.20261103, the compiler of commit 37ad471050, with

```
ghc -O -c Loop.hs -ddump-to-file -ddump-opt-cmm -ddump-asm-native \
    -ddump-asm-liveness -ddump-asm-regalloc -ddump-asm-stats \
    -ddump-cfg-weights -ddump-asm
```

gives the excerpts below; another compiler or target gives other code.

Labels such as `cIj` and `n4`, and virtual registers such as `%vI_tHU`,
are named by uniques. Labels and register names vary by compiler, and a change
to the module can rename them, so compare names only within the dumps of one
compilation.

`-ddump-opt-cmm` shows the Cmm after step 2. Here `cIj`, `cIm` and `cIv` form
a cycle of jumps. `cIj` is a heap check: when it fails, `cIn` calls the garbage
collector, which returns to the continuation `cIi`, which jumps back to `cIj`.
`HpLim` has no machine register on x86-64, so step 1 has already turned
it into a load from `BaseReg`:

```
      cIj: // global
          Hp = Hp + 16;
          if (Hp > I64[BaseReg + 856]) (likely: False) goto cIn; else goto cIm;
      cIn: // global
          ...
          call stg_gc_ii(R2, R1) returns to cIi, args: 8, res: 8, upd: 8;
      cIi: // global
          ...
          goto cIj;
      cIm: // global
          if (%MO_S_Le_W64(_tHV::I64, _tHS::I64)) goto cIv; else goto cIu;
      cIv: // global
          ...
          goto cIj;
```

`-ddump-asm-native` shows the code after instruction selection (step 4),
over virtual registers. Each Cmm local keeps its unique: `_tHS` becomes
`%vI_tHS`. Every block ends in jumps that name all its successors but a call's
continuation:

```
.LcIm:
    cmpq %vI_tHS,%vI_tHV
    jle .LcIv
    jmp .LcIu
```

`-ddump-asm-liveness` shows the result of step 5. The blocks are grouped
into strongly connected components, `REC` for the cycle of jumps and `NONREC`
for a block in no cycle of jumps. Each instruction is annotated
with the registers born and dying there, and their formats. In the annotations
a real register appears as its number: `%r1` is `%rbx`. At a jump, the registers
live into its targets and not past the jump are listed as dying too (the comment
on `Liveness` in `GHC.CmmToAsm.Reg.Liveness`):

```
     NONREC
        cIi:
                ...
                movq %rbx,%vI_tHU
                    # born:    %vI_tHU :: II64
                    # r_dying: %r1 :: II64
                jmp .LcIj
                    # r_dying: %vI_tHS :: II64 %vI_tHU :: II64 %vI_tHV :: II64
                     ,
     REC
        cIj:
```

`-ddump-asm-regalloc` shows the code after register allocation (step 6). Here
another jump into `cIj` was allocated before `cIi`'s, and it fixed `cIj`'s entry
assignment (Note [The first jump into a block fixes its entry assignment]).
`cIi`, where the garbage collector returns, conforms to that assignment through
the fixup block `n4`, whose label comes from the NCG's own uniques:

```
.LcIi:
    ...
    jmp .Ln4
.Ln4:
    movq %rbx,%rcx
    movq %r14,%rbx
    jmp .LcIj
```

`-ddump-asm-regalloc-stages` shows the graph allocator's stages (step 6),
and `-ddump-asm-conflicts`, given with `-ddump-asm-stats`, its conflict graph;
both print nothing unless `-fregs-graph` or `-fregs-iterative` is given.

`-ddump-asm-stats` counts what the linear allocator added (step 6) and,
in its last column, the register-to-register moves left in the module's final
code. Here it added no spill and no reload, and two register-to-register moves
at a join (`joinRR`), which are the two moves in `n4`:

```
-- spills-added-total
--    (allocs, clobbers, loads, joinRR, joinRM, reg_reg_moves_remaining)
(0, 0, 0, 2, 0, 5)
```

`-ddump-cfg-weights` prints three sections here. "CFG Weights - Native"
is the CFG after step 4, with the weights of Note [CFG Edge Weights]. "CFG
Update information" lists the blocks that register allocation added (step 7),
here `n4` between `cIi` and `cIj`. "CFG Weights - Final" is the CFG after step
10, with estimated frequencies (Note [Static Branch Prediction]). Here the heap
check's two edges keep the ratio of their native weights, 300 to 900, in their
final frequencies (Note [Where a branch's likely side is known]):

```
==================== CFG Weights - Native ====================
    ...
    cIj -> cIn[label="300.00000",weight="300.00000"];
    ...
    cIj -> cIm[label="900.00000",weight="900.00000"];
    ...
==================== CFG Update information ====================
    ...
linearAlloc: [(cIi, n4, cIj)]
==================== CFG Weights - Final ====================
    ...
    cIj -> cIn[label="1.00000",weight="1.00000"];
    ...
    cIj -> cIm[label="3.00000",weight="3.00000"];
```

`-ddump-asm` shows the assembly printed at step 13, after block layout (step
11), with labels spelt as in the other dumps rather than as in the `.s` file.
The info tables sit just before their blocks. Here the layout has placed `cIv`
before `cIj`, so the back edge from `cIv` falls through, has dropped the jumps
to the block placed next, `cIi`'s jump to `n4` among them, and has put
the unlikely blocks `cIn` and `cIb` last:

```
.align 8
    .quad 65
    .long 30
    .long 0
.Lblock_cIi_info:
.LcIi:
    movq 8(%rbp),%rax
    addq $8,%rbp
.Ln4:
    movq %rbx,%rcx
    movq %r14,%rbx
    jmp .LcIj
.LcIv:
    addq $-16,%r12
    addq %rbx,%rcx
    incq %rbx
.LcIj:
    addq $16,%r12
    cmpq 856(%r13),%r12
    ja .LcIn
.LcIm:
    cmpq %rax,%rbx
    jle .LcIv
.LcIu:
    ...
.LcIn:
    ...
.LcIb:
    leaq Loop.sumTo_closure(%rip),%rbx
    jmp *-8(%r13)
```

Reviewing a change
------------------

Questions to ask of a change, by its kind:

* An instruction selector that splits a block. On x86 and x86-64, does it add
  each new block to the CFG and update the current block through the combinators
  of Note [Updating the CFG during CodeGen] in `GHC.CmmToAsm.Monad`, and emit
  its code in the order it generates it (BUG #28179 at `vector_op_sse_reg`
  in `GHC.CmmToAsm.X86.CodeGen`)? Does each block it makes end in jumps
  that name all its successors but a call's continuation (step 4 of
  Note [Native code generator])? Can its update of the CFG meet a block that
  the CFG lacks (BUG #28088 at `getCfg` in `GHC.CmmToAsm.CFG`)?
* A new instruction. Does `regUsageOfInstr` return the registers it reads
  and writes as the allocators are to use them (the comment on `regUsageOfInstr`
  in `GHC.CmmToAsm.Instr`, and Note [Register usage DSL]
  in `GHC.CmmToAsm.RegUsage`)? Does `jumpDestsOfInstr` name every block it jumps
  to (step 4 of Note [Native code generator])?
* A change that updates the CFG during or after instruction selection. Does
  it keep the CFG's edges in step with the code? `-dasm-lint` checks the edges
  against the jumps to blocks after step 10 of Note [Native code generator]
  (`sanityCheckCfg` in `GHC.CmmToAsm.CFG`), where the CFG is kept; a jump
  to a label, as after the shortcutting
  of Note [Updating the CFG during shortcutting], has no edge on either side.
* An order taken from uniques. Is the output still the same
  under `-fobject-determinism` (Note [Norms of the NCG],
  and Note [Unique order in the linear allocator] in `GHC.CmmToAsm.Reg.Linear`)?
* A change to the linear allocator at a jump. Does every jump into a block still
  conform to the entry assignment that the first one recorded
  (Note [The first jump into a block fixes its entry assignment]
  in `GHC.CmmToAsm.Reg.Linear.JoinToTargets`)?
* A change to static prediction or block layout. Does it keep the trade-offs
  that Note [Where a branch's likely side is known] in `GHC.CmmToAsm.CFG` lists,
  or, where it revisits one, does it answer the reason the Note gives for it?
* A change to code that a labelled statement describes. Does it remove
  or rewrite the statement, and each statement that cites it? Does a new
  statement carry the label its kind calls for (Note [Labels in NCG comments])?
* A `.cmm` file that a test compiles with the `ghc` program. Does `-dcmm-lint`
  accept it, or does the test turn the lints off (Note [Norms of the NCG])?

Benchmarking a change
---------------------

### TL;DR

On !16891's series, each commit was measured against its parent
with the benchmarks and tests below, and with the stage-1 compiler measuring
the change's work alone and the stage-2 compiler adding its effect on GHC's own
code.

* Generated code:
  * nofib's programs
  * the benchmarks of containers, megaparsec and vector
  * the cells of A2T, a benchmark of the orthotope library
  * GHC's tests, a selection from `testsuite/tests/perf/compiler` and one
    from !16269, by the stage-2 compiler's instruction count less the stage-1
    compiler's
  * the testsuite's `perf/should_run` and `perf/size`
* Compilation:
  * the build of GHC's own modules by the stage-1 compiler
  * the selected tests from `testsuite/tests/perf/compiler` and !16269's,
    by each compiler
  * the testsuite's compiler performance tests
  * nofib's compiles and the builds of the packages above and of A2T
* Asymptotics of compilation:
  * the scaling probes, sources generated at growing sizes N, whose rows
    are flagged *order* or *factor* where the change's cost grows faster
    than the base's, in order or by a share per unit of N

### Preliminaries

A change to the NCG can be measured in three parts: the code it generates,
the compiler's own cost, and how that cost grows with the size of the compiler's
input. The approaches below were tried on the 62 commits of !16891's series,
each built and measured against its parent; commits are numbered as
in its description. Their figures, from that one series, are evidence
for the advice, not a recipe; other practices may serve as well, and further
studies may revise it. A developer following the advice can also compare their
own measurements with these figures, such as a component's noise and the counts
a setting moves, to check their configuration. A benchmark suite's total
is the geometric mean of its components' ratios. A figure over the whole series
compares the series' tip with its base, and one of generated code is at `-O2`,
unless said otherwise.

Known limitations:

* The advice is drawn from one series of changes, nearly all to the NCG.
* The series was measured on one x86-64 Linux machine.
* The advice is a guide alone, whereas measuring needs software too: the scaling
  probes (sources generated at growing sizes, described in [Asymptotics
  of compilation](#asymptotics-of-compilation)), A2T (a benchmark that calls
  every operation of the orthotope library's array modules) and harnesses
  that run the other benchmarks under fixed settings are not provided
  at this time.
* Some effects of the series' own changes escaped every benchmark and test
  discussed here: the generated code of five commits and the compile cost
  of eight.
* The larger limitation is that other merge requests' changes, which the advice
  was not drawn from, surely have effects that escape every benchmark and test
  discussed here too. Detecting more effects needs more benchmarks, whether
  built for the NCG or enough existing ones to saturate the effect space.

A build of the change makes two compilers. The stage-1 compiler, hadrian's
`_build/stage0/bin/ghc`, runs the changed passes but was compiled by the boot
compiler, so its cost is the change's work alone. The stage-2 compiler,
`_build/stage1/bin/ghc`, which the testsuite runs, was compiled by the changed
NCG and adds the effect on GHC's own code. Both are used below: in [Generated
code](#generated-code), a compile's instruction count by the stage-2 compiler
less that by the stage-1 compiler is read for GHC's own code;
in [Compilation](#compilation), the stage-1 compiler builds GHC's own modules
and both compile four tests; and the stage-2 compilers of the change and
of its base compile the scaling probes of [Asymptotics
of compilation](#asymptotics-of-compilation).

### Generated code

#### What to count

Measuring a change by time or cycles is very hard: noise and bias, from code
layout in particular, are often larger than the effect to be measured.
Allocation is measured very exactly, but does not correlate with the scale
of the effect. Instructions do not convert to run time at 1:1 and the rate
differs greatly, with a program's memory access patterns for instance,
but locally the two correlate. This part's figures for benchmark suites come
from instruction counts; the series' comparisons of those suites read allocation
beside them.

#### Which benchmark suites to use

Some of the good benchmarks come from widely used packages, such as containers,
megaparsec and vector ("the packages" below). For them tasty-papi is a good
harness: it counts instructions, and its output gives each benchmark's
allocation too.

The most popular benchmark among GHC developers is nofib, which can be run
under `perf stat` to count each program's instructions. Counting
under cachegrind or callgrind gives similar totals but takes much longer:
on the series, the tip against master moved nofib's `-O2` geometric mean
by -6.04% under cachegrind and by -6.11% under `perf stat`, and the programs ran
about eight times as long under cachegrind and longer still under callgrind.

The series also ran A2T, whose components, its cells, each measure one call
of one operation. Its strength is the number of its cells and their mix of tight
C-like loops of various forms with the manipulation of array metadata, such
as shapes and strides, held in lists.

No single suite detected every kind of change. A suite detects a commit where
its total moves past its noise (its moves with no change of code) and past
its bar: 0.2% for nofib and A2T, 0.1% for containers and megaparsec, 0.05%
for vector. The kinds of the series' changes, with the suites that detected
them:

* stack layout, the allocator's register choice and its block order: everywhere;
* loop-head copying: everywhere but nofib's `-O0` total;
* Cmm folding: nofib at `-O2` and `-O1`, containers, megaparsec and vector,
  not A2T;
* fixup code at joins: only megaparsec and vector;
* block layout and branch inversion: only vector;
* spill choice: only vector and A2T;
* sinking: only vector at `-O1`;
* static branch prediction: only megaparsec at `-O1`, at its bar.

Most of a suite's detections come from a few components. Three nofib programs,
k-nucleotide, puzzle and mandel2, detected 18 of the 21 commits that nofib's
programs detected; five containers benchmarks, two or three of megaparsec's,
four or five of vector's and five A2T cells detected 80% of their suite's
detected commits. But the few change with the optimisation level.

A few components can screen a suite for broad effects: five, chosen on half
the commits, detected at the median every commit of the other half that moved
the total of nofib at any level, of containers at either, of megaparsec at `-O2`
or of A2T, and most of vector's.

Extra sizes add little: nofib and vector have one size a component, megaparsec's
size families moved in proportion (177 of 204) and containers' mostly,
and no kind of change showed only through scale.

#### How far to rely on nofib

Relying much on nofib is not advised. Over the series it gained less
than the packages: 6.11%, against containers' 10.00%, vector's 10.93%
and megaparsec's 14.99%.

The way of counting holds nofib's gain back by at most about 0.6 point,
and the runtime code nofib runs (the RTS's Cmm and C libraries, gmp's above all)
by about 1.9 points: about 2.6 points together. But the packages' runtime code
holds theirs back by 1.8 to 2.3 points, so the two explain only 0.8 point
of the gap for containers, 0.3 for megaparsec and 0.4 for vector.

The rest is in the Haskell code, whose instructions alone gain 8.68% in nofib,
11.78% in containers, 13.14% in vector and 17.30% in megaparsec, the packages'
code under test being 72% to 82% of their instructions. A package benchmark
mostly runs one hot loop of its library, which the largest changes speed up.
nofib's programs run fewer such loops, so nofib's mean understates an effect's
size: at commit 51, a change of stack layout, its gen_regexps gains 33.6%
and queens 24.1%, but its median program, hpg, 2.18%.

Some effects escape nofib. Each of the six kinds of change that nofib's total
missed moved at most 14 of its programs (spill choice), and sinking none.
The packages and A2T detected all 21 commits that any nofib program detected,
and 13 more.

#### GHC's tests as benchmarks

GHC's tests can measure generated code too, GHC being a program the change
compiles. The measure is a compile's instruction count by the stage-2 compiler
minus its count by the stage-1 compiler. Both compilers run the changed passes,
but only the stage-2 compiler was compiled by the change, so the difference
measures GHC's own code as the change compiles it. There is an additional
confound: two different compilers compile the commit's own change to GHC's
source into the two stages, the boot compiler (on the series GHC 9.12.4)
into the stage-1 compiler and the change's own compiler into the stage-2
compiler. So the difference also moves by how differently those two compile it.

On the series, 15 compiles were measured so: four tests
of `testsuite/tests/perf/compiler`, T3294, T9961, T12707 and T783, and a test
of !16269 not in master's testsuite, each at `-O0`, `-O` and `-O2`. T9961
at `-O` and `-O2` (noise 0.02% and 0.025%) detected 8 commits at a 0.2% bar,
and the 15 compiles together 11, against the 21 that nofib's programs detected.
Two of the 11 are that confound, not the code the commit generates: T3294's rise
at commit 63 and T783's at commit 60 are each commit's own change to GHC's
source (`GHC.Cmm.Sink`, the CFG modules).

The testsuite's perf/should_run, whose rows are programs' allocation, hardly
moved: one row at one commit. In perf/size 10 of 38 rows moved, at nine commits:
the executables by whole 4 KiB pages, the package directories continuously.

#### Configuration

On the series, tasty-papi counted the instructions of one call of each benchmark
of containers (1224) and megaparsec (127), after a warm-up call and a major
collection, taking the median of five and of ten runs, and for vector's 31
the lowest of five. Each of nofib's 113 programs ran once, at its Norm size,
under `perf stat -e instructions:u`, counted over the whole process.

Some settings matter for instruction counts:

* Run tasty-papi's benchmarks without the RTS option `-V0`, under which
  it counts other threads' work. The cause is in the users' guide's [entry
  for `-V`](../../../docs/users_guide/profiling.rst): with a value of zero,
  context switches happen "at a rate much faster than normal". The effect
  was measured on the series: one benchmark of containers, of one binary,
  counted 142124 instructions under the default RTS options and 994596
  under `-V0`, its allocation the same in every run.
* Run with address-space randomisation off (`setarch -R`): with it on, one
  program's runs differ by tens of instructions.
* Measure the change's and the base's compilers in one environment: 33 more
  environment variables and another `TMPDIR` moved a short program by about 20
  thousand instructions.
* The change's compiler and the base's can both be built with !16891's commit 1,
  its fix of #28060 ("rts: run finalizers soon after the GC that finds them"),
  which, e.g., removes most of nofib's worst noise.

#### Noise

On the series, commits that change no generated code are used to estimate
the noise. Below commit 1 and its fix of #28060, over ten pairs of commits
that change comments only, nofib's maillist moved by up to 2.6% in instructions
at `-O2` and 4.1% at `-O0`, and cacheprof by 0.67%. A single comparison can
mislead, some components being unstable: nofib's treejoin by 0.45% at `-O0`,
containers' benchmarks by up to 17.5% with no change of code, and some of A2T's
cells by up to 14% between two runs of one binary, more than the ten pairs alone
show.

On the series, a component's noise was defined as its largest move between
builds whose generated code is the same: the ten pairs, 24 commits above commit
1 whose messages state the same generated code and, for A2T, two runs of one
binary. A move within its component's noise was marked as such and not counted.
For a move past it, some hints from that practice:

* Repeated runs are best separate processes, as the five and ten runs of each
  containers and megaparsec benchmark were: repeats inside one process share
  its state, so a count can depend on what ran before it there. containers'
  intset `All.eq` counted 5342 instructions as its process's first benchmark
  and 4659 otherwise, at every run.
* Repeats alone are not enough to be sure. A component's processes can disagree:
  containers' intmap `compareSize:2`, of one binary, counted 409, 409, 409, 348
  and 409 instructions in its five processes, so its median switched between two
  values from build to build. On the series a package benchmark was taken
  as stable in a build only where its processes' counts lay within 0.05% of each
  other; the others were tagged and left out.
* Nor are a few repeats enough where a component's values fall in two modes,
  since a few runs can all land in one mode: A2T's cell
  `summed:Dynamic/update2000/large/bcast/boxed` jumped by about +12.7% and -11%
  between builds, with a change of code and without one alike. On the series,
  components marked noisy, unstable or bimodal were left out of an analysis,
  or its figures were given both with and without them.
* A deterministic move can be shown to be the binaries' code, as for A2T's cell
  `summed:Shaped/liftA2/large/flip/boxed`, the series' tip against its base:
  each binary's counts agreed within 0.01% over separate processes, the cell
  counted alone in a process and after 561 other cells; the difference held
  at nursery sizes from `-A8m` to `-A1g` and under `-ki1m` and `-kc1m`, though
  the count itself changed several-fold with the nursery size; and callgrind
  attributed the whole difference to the program's own code and none
  to the collector.
* A deterministic move may still not be the generated code: at commit 1, the RTS
  fix above, nofib's cacheprof ran 1.29% more instructions at `-O2` at every
  run, its allocation the same to the byte, the fix having changed
  the collector's schedule (more major collections) and not the code the NCG
  generates.

#### Interpreting the results

Expect a figure at `-O0` to measure mostly optimised library code and the RTS.
nofib's programs at `-O0` link the boot libraries optimised: over all 112
of them, library code is 34.4% of the instructions and carries 55% of the gain,
the RTS's Cmm is 32.5% and the programs' own code 17.7%. Over the 38 heaviest
programs their own code is likewise 17.9%, and under half of each one's
instructions.

A change can leave every component of every suite unmoved, as five commits did:

* three change code only under SIMD, `-g` or rare jump-table cases, by their
  messages;
* two change code that no counted run executes: commit 6 shortens `Enum`
  instances' derived or default `succ` and `pred` by one or two instructions
  in the boot libraries, Cabal and two nofib modules; commit 12 moves one block
  of `makeG` in containers' graph benchmarks, run only before any counted call,
  while the benchmark builds its graphs.

A result is not always the change's own. A loss may come from a bug elsewhere
in the NCG that skews the measurement: a change that makes an estimate
or an analysis more correct can expose a bug that the old error hid,
and a beneficial change then measures as a loss. An example is BUG TODO #28222
section 2.7 at `staticBranchPrediction` in `GHC.CmmToAsm.CFG`, which can predict
unlikely the side of a constructor-tag test that stays in a loop
over `Data.Map`'s or `Data.Set`'s trees. Before commit 11, the frequency
estimate could overestimate an inner loop's head, counting it up to 512 times
as often as the loop was entered, so that a loop's back edge won the block
layout by accident and the misprediction did not show. In an earlier form
of the series, commit 11's correction of the estimate, with no other change,
made containers' map benchmarks `lookup absent` and `alterF lookup absent` each
take 2.75% more instructions: block layout followed the now consistent estimate,
and every iteration took a jump back. In the final series commit 10 comes first
and lets a loop's back edge outrank its entry in block layout; there commit 11,
against its parent, raised no benchmark of containers or megaparsec beyond
its noise at `-O2`.

And some gains are not to be taken: Note [Proposed principles of the NCG]
in `GHC.CmmToAsm` proposes not trading semantic correctness for a gain
an incorrect form gives by accident until a form with both has been looked
for and the trade agreed in review. The case is not hypothetical: many such
gains were refused in !16891.

### Compilation

#### Which instruments to use

Relying on CI to show an effect is a bad idea: it checks each compiler
performance test's `bytes allocated` against a window the test sets, 2%
for most, and only 8 of the series' 62 commits moved a quiet test by 2% or more
on their own.

A build of the change measures its cost for free, the stage-1 compiler compiling
GHC's own modules and, with the setting under Configuration below, writing each
module's allocation. The build measures allocation only, and never how
the change compiles GHC's own code, better or worse; that is enough for some
kinds of change (below).

On the series, the build alone detected 31 of the 62 commits, and 32
with the whole build's instruction count under `perf stat`. Here an instrument
(a build, a set of tests or of compiles) detects a commit, in short, where
its geometric mean moves past its noise and its bar, 0.1%, or 0.2% for nofib's
compiles.

Four tests of `testsuite/tests/perf/compiler` add more: T3294, T9961, T12707
and T783, each compiled at `-O0`, `-O` and `-O2` by the stage-1 and the stage-2
compiler, and counted in instructions and in allocation. These 24 compiles
detected 44 commits, alone and with the build alike.

The rest of GHC's tests and nofib's compiles added little:

* The testsuite's compiler performance tests, 129 rows of `bytes allocated`
  from all its directories, detected 26 commits and added none to the build
  and the four tests.
* nofib's compiles, by allocation and instructions, detected 34 and added one.
  The build with nofib's compiles detected 37.

The builds of containers, megaparsec and vector by the stage-2 compiler,
measured by each module's allocation, detected 37, and took the build, the four
tests and nofib's compiles from 45 to 48.

Running nofib for compile cost alone is hardly worthwhile: on the series
its compiles added one detection. Where nofib is run for speed anyway,
its compile figures come free, its speed runs building each program once at each
optimisation level; the packages' compile figures come likewise with the builds
for their speed benchmarks.

Only two instruments detected commits that nothing else did: the scaling probes
of [Asymptotics of compilation](#asymptotics-of-compilation), four,
and the build of A2T, one.

#### Instruments by kind of change

The instruments that serve depend on the kind of change. The first two kinds
below are classed from the commits' messages, and the third also
by a measurement:

* Work in a pass made cheaper, 25 commits: the four tests detected all 25,
  the build and nofib's compiles 20, the testsuite's rows 19.
* New or changed work in a pass, 35 commits: the scaling probes detected 27,
  the four tests 19, nofib's compiles 14, the build 12, the testsuite's rows 7.
* A change in how GHC's own code is compiled, better or worse, 9 commits.
  A commit is of this kind where its message says that it changes generated code
  and where a compile's instructions by the stage-2 compiler less those
  by the stage-1 compiler (the difference under GHC's tests as benchmarks above)
  pass their noise and 0.1% in 8 or more of the 15 compiles of the four tests
  and of a test of !16269. Only instruction counts by the stage-2 compiler show
  this kind in its own right: independently of that definition, nofib's compile
  instructions detected all nine, and T9961 at `-O` detected no other commit
  by the stage-2 compiler and none by the stage-1 compiler. Allocation hardly
  moves with this kind, so an allocation instrument detects such a commit only
  where the commit also changes a pass's work, as the first two kinds do.

#### Configuration

This line in `_build/hadrian.settings` makes the build write each module's
allocation by pass, for summing by module; it changes no object:

```
stage1.*.ghc.hs.opts += -ddump-timings -ddump-to-file
```

On the series, each module of the four tests was compiled alone
under `+RTS -A3G -V0`, its instructions counted
by `perf stat -e instructions:u`, the lowest of three runs, and its allocation
by the RTS.

Besides the compiler, compile allocation moved with the working directory
and `TMPDIR`, and a package build's link and whole-program compiles
with the units in the cabal store.

#### Noise

On the series the build was the quietest instrument: the geometric mean of GHC's
2216 quiet modules had a noise of 0.0014%, against 0.023% for the testsuite's
compiler performance tests and 0.041% to 0.073% for nofib's compiles. This noise
comes from ten pairs of commits that change comments only.

Among hundreds of components, one crossing its bar is to be expected,
not evidence: with each of the ten pairs left out in turn, some module of GHC's
own crossed the noise of the other nine at 9 of the 10. So a detection
in this part and the next counts a commit only where an instrument's geometric
mean passed its bar and its noise, or where more components moved than at any
left-out pair, 80% of them one way.

#### Interpreting the results

For an effect's size, the build serves better than nofib: its modules rank
the commits as nofib's `-O1` and `-O2` compiles do (rank correlation 0.91
and 0.92; 0.69 against `-O0`), at a thirtieth to a fiftieth of nofib's noise.
But a size holds for its workload only: at the six commits that moved the build
past 0.2%, nofib's `-O2` compiles moved a median 1.39 times as much,
and the testsuite's rows 0.93 times (0.52 to 1.63).

Even all the instruments together leave commits undetected: they detected 54
of the 62, and nothing detected the other eight, whose messages claim moves
of at most 0.054% by the stage-1 compiler. For compile cost that sensitivity may
be enough. Generated code is another matter: a systematic improvement
of the assembly is better confirmed by a measured gain than by the absence
of a measured loss.

#### Known limitations

Beyond one series and one machine:

* The tests are master's and one of !16269, none written for the changes
  measured: the four and the 129 rows are the same tests and ways at the series'
  tip, and the series adds 44 tests, none a compiler performance test.
* The compile figures' noise comes from ten pairs of commits only.
* GHC's own code is not separated from the two stages' other difference
  (a commit's own change to GHC's source, compiled by two different compilers),
  which moved even at commits that change no generated code.

### Asymptotics of compilation

Generated sources can probe how the compiler's cost grows with the size N of one
structure that the NCG walks. The scaling probes tried on the series are twenty
such sources, Haskell and Cmm. They are unpublished at this time, in particular
because their generator is in Python and LLM-generated. Among them:

* N strict unpacked `Double` fields, T3294's shape;
* loops in sequence, each calling an unknown function;
* N unsafe C calls in sequence;
* N calls each live to the end, and the same with an allocation before each
  call, so N heap checks;
* loops over a lazy list;
* an N-way case jumping to one join point;
* a case entering one of N loops, each with two back edges;
* a chain of N loops, each copying the last one's variable, with nothing reading
  the last;
* N nested loops;
* a loop carrying or rotating N variables;
* N if-else diamonds in one loop;
* a loop of N writes of one variable;
* a join point taking N `Int#`s.

Each probe is compiled to assembly at N = 50, 100, 200 and 400, at the levels
it names (`-O0`, `-O1` or `-O2`), by the stage-2 compilers of the change
and of its base, under `+RTS -A3G -V0`, recording bytes allocated,
the compiler's instructions, assembly lines and collections.

A row, one probe at one level by one measure, is judged by its increments,
its cost from one N to the next. A cost the same at every N, such
as the compile's start-up, cancels in them, where in a ratio of totals it weighs
less as N grows and so moves the ratio. At each doubling of N, q is the change's
increment divided by the base's. A row is flagged:

* *order* where q rises at every doubling, by 2% or more from the first doubling
  to the last, and the change's increment less the base's rises at every
  doubling too: the change's cost grows faster in order than the base's, as N^2
  or N log N against N;
* *factor* where, not flagged *order*, q is 1.01 or more at every doubling:
  the change's cost per unit of N is above the base's by a share, q less 1,
  that does not rise as *order* requires.

Neither flags a cost the change adds at every N alike, nor a saving (q under 1)
that gains at least as much at each doubling as at the one before, even where q
rises toward 1 because the base grows faster. The bars, 1% and 2%, stand well
above the noise: between two runs of one compiler, q departed from 1 by at most
0.09% and moved by at most 0.16% from one doubling to the next. Beside q
the probes report the base's own growth, as its exponent over the last doubling:
on T3294's shape, assembly grows about as N^1.9 and allocation as N^2.3.

In an earlier form of the series the probes showed two costs growing faster
than master's, both fixed before its final form:

* on the chain of N loops, the compiler allocated 9.18 times master's at N =
  400, until a later change to liveness brought it to 0.643 times;
* on the N C calls, its instruction count grew faster than master's, until
  another change took the growth away.

Against its parent, no commit of the final series flags a row by *order*,
and ten flag rows by *factor*, at 1.0% to 30.8% more per unit of N, the largest
being commit 59's in assembly on the N nested loops. Two of them, both at `-O0`,
are costs their commits accept:

* commit 32's on the loop of N writes, linear in N, as a stated trade;
* commit 26's in allocation on `stale` (N branches in sequence, each arm passing
  a variable, written afresh, to a call), as its message states, though the tip
  against master flags nothing there.

Over the whole series, the tip as the change and master as the base, the probes
flag no row by *order*, and by *factor* only the assembly lines of three probes,
at `-O1` and `-O2` alike: on the N nested loops, 30.8% more lines per unit of N
than master's; on the N loops with two back edges each, 13.3%; on the chain of N
loops, 12.5%. The other way round, master as the change and the tip as the base,
they flag every probe that master compiles, nineteen of the twenty, in 76
of their 108 rows: twelve probes by *order*, and seven by *factor* only,
master's cost per unit of N 6% to 23% above the tip's. The largest moves, each
flagged by *order*, master's figure as a multiple of the tip's from N = 50 to N
= 400, at `-O1` (`-O2` alike): on the N if-else diamonds, instructions 1.57
to 12.8 times and allocation 2.47 to 19.1 times; on the N nested loops,
instructions 1.55 to 3.24 times; on the chain of N loops, instructions 1.12
to 2.17 times. On the twentieth probe, the join point taking N `Int#`s, master's
compiler panics at every size and at both its levels, `-O1` and `-O2` (#27638,
which !16891 fixes), so no ratio exists there.

As a curiosity, the probes can also compare one compiler with itself, its lower
optimisation level as the base. Master's compiler, at `-O1` against `-O0`, flags
16 of the 19 probes it compiles, 13 of them by *order*. Two of the three probes
not flagged, the N calls with and without an allocation before each, cost
asymptotically less at `-O1` than at `-O0`: at `-O0` their compile grows about
as N^2. At `-O2` against `-O1` master's compiler flags 8 probes, all
by *factor*, `-O2` adding 3.5% to 13% per unit of N, and none by *order*.
The series' tip gives a similar picture: at `-O1` against `-O0` it flags 17
of the 20 probes, 11 by *order*; at `-O2` against `-O1` it flags 9 probes, all
by *factor*. In lay terms: turning optimisation on makes compiling the probe
programs asymptotically more costly for more than half of the probes, while
going from `-O1` to `-O2` makes compiling them a few percent costlier on some
probes without making the asymptotics worse. These asymptotics are measured at N
up to 400 only, and past that a trend can change.

Run at each commit, the probes show an effect's existence, not only its scale.
Their instruction counts and allocation, with noise of 0.009% and 0.021% (24
of 144 rows' allocation left out as noisy), detected 52 of the 62 commits,
the most of any instrument, four of them detected by no other.

What the labelled statements cover
----------------------------------

The labelled statements were first written from an examination
of the machine-independent passes (the CFG, block layout, liveness and both
register allocators), and of the x86-64, i386 and AArch64 code generators where
those passes depend on them. The examination left out the PowerPC, RISC-V,
LoongArch and wasm32 code generators and `GHC.CmmToAsm.Dwarf`, reading them only
where the overview or a labelled statement states a fact about them, and the BUG
statements in that code came from a later review; in that code, the absence
of a BUG, WIP or TODO statement says nothing. Nor did the examination reach
every function of the parts it covered, so the absence of a BUG statement does
not mean that the code is correct. Note [Labels in NCG comments] says what
a comment older than the labels does not claim.
