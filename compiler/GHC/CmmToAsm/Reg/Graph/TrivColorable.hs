module GHC.CmmToAsm.Reg.Graph.TrivColorable (
        trivColorable,
)

where

import GHC.Prelude

import GHC.Platform.Reg.Class
import qualified GHC.Platform.Reg.Class.Unified   as Unified
import GHC.Platform.Reg
import GHC.CmmToAsm.Reg.Target (targetClassOfReg)

import GHC.Data.Graph.Base

import GHC.Types.Unique.Set ( nonDetEltsUniqSet, UniqSet )
import GHC.Platform
import GHC.Utils.Panic

-- trivColorable ---------------------------------------------------------------

-- trivColorable function for the graph coloring allocator
--
--      This gets hammered by scanGraph during register allocation,
--      so needs to be fairly efficient.
--
--      NOTE:   This only works where the register classes are disjoint.
--
--      The number of allocatable regs is hard coded in here so we can do
--              a fast comparison in trivColorable.
--
--      It's ok if these numbers are _less_ than the actual number of free
--              regs, but they can't be more or the register conflict
--              graph won't color.
--
--      If the graph doesn't color then the allocator will panic, but it won't
--              generate bad object code or anything nasty like that.
--
--      Look at rts/include/stg/MachRegs.h to get the numbers.
--


-- Disjoint registers ----------------------------------------------------------
--
--      Adds to count the registers of a class, up to maxCount.
--
accSqueeze
        :: Int
        -> Int
        -> (reg -> Bool)
        -> UniqSet reg
        -> Int

accSqueeze count maxCount ofClass us = acc count (nonDetEltsUniqSet us)
  -- See Note [Unique Determinism and code generation]
  where acc count [] = count
        acc count _ | count >= maxCount = count
        acc count (r:rs) = acc (if ofClass r then count + 1 else count) rs

{- Note [accSqueeze]
~~~~~~~~~~~~~~~~~~~~
BL 2007/09
Doing a nice fold over the UniqSet makes trivColorable use
32% of total compile time and 42% of total alloc when compiling SHA1.hs from darcs.
Therefore the UniqFM is made non-abstract and we use custom fold.

MS 2010/04
When converting UniqFM to use Data.IntMap, the fold cannot use UniqFM internal
representation any more. But it is imperative that the accSqueeze stops
the folding if the count gets greater or equal to maxCount. We thus convert
UniqFM to a (lazy) list, do the fold and stops if necessary, which was
the most efficient variant tried. Benchmark compiling 10-times SHA1.hs follows.
(original = previous implementation, folding = fold of the whole UFM,
 lazyFold = the current implementation,
 hackFold = using internal representation of Data.IntMap)

                                 original  folding   hackFold  lazyFold
 -O -fasm (used everywhere)      31.509s   30.387s   30.791s   30.603s
                                 100.00%   96.44%    97.72%    97.12%
 -fregs-graph                    67.938s   74.875s   62.673s   64.679s
                                 100.00%   110.21%   92.25%    95.20%
 -fregs-iterative                89.761s   143.913s  81.075s   86.912s
                                 100.00%   160.33%   90.32%    96.83%
 -fnew-codegen                   38.225s   37.142s   37.551s   37.119s
                                 100.00%   97.17%    98.24%    97.11%
 -fnew-codegen -fregs-graph      91.786s   91.51s    87.368s   86.88s
                                 100.00%   99.70%    95.19%    94.65%
 -fnew-codegen -fregs-iterative  206.72s   343.632s  194.694s  208.677s
                                 100.00%   166.23%   94.18%    100.95%
-}

trivColorable
        :: Platform
        -> Triv VirtualReg RegClass RealReg
trivColorable platform rc conflicts exclusions =
  let arch = platformArch platform
      allocatableRegsThisClass = allocatableRegs arch rc
      count2 = accSqueeze 0       allocatableRegsThisClass ((rc ==) . classOfVirtualReg (platformArch platform)) conflicts
      count3 = accSqueeze count2  allocatableRegsThisClass ((rc ==) . targetClassOfReg platform . RegReal) exclusions
  in count3 < allocatableRegsThisClass

allocatableRegs :: Arch -> RegClass -> Int
allocatableRegs arch rc =
  case arch of
    ArchX86 -> case rc of
      Unified.RcInteger       -> 3
      Unified.RcFloatOrVector -> 8
        -- in x86 32bit mode sse2 there are only
        -- 8 XMM registers xmm0 ... xmm7
    ArchX86_64    -> case rc of
      Unified.RcInteger       -> 5
      Unified.RcFloatOrVector -> 10
        -- in x86_64 there are 16 XMM registers
        -- xmm0 .. xmm15, here 10 is a
        -- "don't need to solve conflicts" count that
        -- was chosen at some point in the past.
    ArchPPC       -> case rc of
      Unified.RcInteger       -> 16
      Unified.RcFloatOrVector -> 26
    ArchPPC_64 _  -> case rc of
      Unified.RcInteger       -> 15
      Unified.RcFloatOrVector -> 20
    ArchARM _ _ _ -> panic "trivColorable ArchARM"
    ArchAArch64   -> case rc of
      Unified.RcInteger       -> 17
        -- N.B. x18 is reserved by the platform on AArch64/Darwin
        -- 32 - Base - Sp - Hp - R1..R6 - SpLim - IP0 - SP - LR - FP - X18
        -- -> 32 - 15 = 17
        -- (one stack pointer for Haskell, one for C)
      Unified.RcFloatOrVector -> 22
        -- 32 - F1..F4, D1..D4, XMM1..XMM2 - it's odd but see Note [AArch64 Register assignments] for our reg use.
        -- Seems we reserve different registers for F1..F4, D1..D4 and XMM1..XMM2 somehow, we should fix this.
    ArchAlpha     -> panic "trivColorable ArchAlpha"
    ArchMipseb    -> panic "trivColorable ArchMipseb"
    ArchMipsel    -> panic "trivColorable ArchMipsel"
    ArchS390X     -> panic "trivColorable ArchS390X"
    ArchRISCV64   -> case rc of
      -- TODO for Sven Tennie
      Unified.RcInteger       -> 14
      Unified.RcFloatOrVector -> 20
    ArchLoongArch64   -> case rc of
      Unified.RcInteger       -> 16
      Unified.RcFloatOrVector -> 24
    ArchJavaScript-> panic "trivColorable ArchJavaScript"
    ArchWasm32    -> panic "trivColorable ArchWasm32"
    ArchUnknown   -> panic "trivColorable ArchUnknown"
