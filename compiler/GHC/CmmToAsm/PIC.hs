{-
  This module handles generation of position independent code and
  dynamic-linking related issues for the native code generator.

  This depends on both the architecture and OS, so we define it here
  instead of in one of the architecture specific modules.

  Things outside this module which are related to this:

  + module CLabel
    - DynamicLinkerLabels - several kinds:
        CodeStub, SymbolPtr, GotSymbolPtr, GotSymbolOffset
    - labelDynamic predicate
  + module Cmm
    - The GlobalReg datatype has a PicBaseReg constructor
  + codeGen & RTS
    - When tablesNextToCode, no absolute addresses are stored in info tables
      any more. Instead, offsets from the info label are used.
  + NCG
    - cmmToCmm calls cmmMakeDynamicReference for the labels in a procedure's
      code, and the code generators for those that they make themselves
      (e.g. for floating point literals).
    - makeImportsDoc calls pprGotDeclaration and pprImportedSymbol
      for the symbols whose pointers PowerPC's code loads (symbolPtrsOf).
    - cmmTopCodeGen of x86 and PowerPC calls initializePicBase to generate
      code to initialize the PIC base register when needed.
-}

module GHC.CmmToAsm.PIC (
        cmmMakeDynamicReference,
        ReferenceKind(..),
        pprImportedSymbol,
        pprGotDeclaration,

        initializePicBase_ppc,
        initializePicBase_x86
)

where

import GHC.Prelude

import qualified GHC.CmmToAsm.PPC.Instr as PPC
import qualified GHC.CmmToAsm.PPC.Regs  as PPC
import qualified GHC.CmmToAsm.X86.Instr as X86

import GHC.Platform
import GHC.Platform.Reg
import GHC.CmmToAsm.Config
import GHC.CmmToAsm.Types
import GHC.CmmToAsm.Utils (entryBlocks)


import GHC.Cmm.Dataflow.Label
import GHC.Cmm
import GHC.Cmm.CLabel
import GHC.Cmm.Utils (cmmLoadBWord)

import GHC.Utils.Outputable

import GHC.Data.FastString



data ReferenceKind
        = DataReference
        | CallReference
        | JumpReference
        deriving(Eq)

-- | A position-independent, dynamic-linking-aware reference to a label
cmmMakeDynamicReference :: NCGConfig -> ReferenceKind -> CLabel -> CmmExpr
cmmMakeDynamicReference config kind lbl
  -- quite simple (for now)
  | os == OSAIX
  = if kind == DataReference then viaSymbolPtr else direct

  -- Regular calls are handled by the runtime linker, which does not generate
  -- stubs for function descriptors in tail calls. So a jump loads the
  -- function descriptor at the call site.
  | ppc64
  = if kind == CallReference then direct else viaSymbolPtr

  -- ELF tries to pretend to the main application code that dynamic linking does
  -- not exist: without PIC, and if we don't dynamically link to Haskell code,
  -- it actually manages to do so without messing things up.
  -- Wasm's backend handles dynamic references itself.
  | not (ncgPIC config || ncgExternalDynamicRefs config) || arch == ArchWasm32
  = direct

  -- Windows: without -dynamic we assume that all our code will be linked into
  -- one file. With it, a symbol of another file (.exe or .dll) is accessed
  -- by the symbol pointer __imp_SYMBOL.
  -- AArch64: for a call or a jump that goes too far the linker builds a veneer.
  | os == OSMinGW32 || arch == ArchAArch64
  = if ncgExternalDynamicRefs config && dynamic then viaSymbolPtr else direct

  -- What is left is ELF, and Mach-O on x86_64.
  -- PowerPC32 Linux is especially broken, see pprImportedSymbol.
  | arch == ArchPPC, kind == DataReference
  = viaSymbolPtr

  -- %rip + foo on x86_64, the address of the GOT + foo@gotoff on i386
  | not dynamic, kind == DataReference, not loadsGotEntry
  = picBasePlus GotSymbolOffset

  | not dynamic
  = direct

  -- We get an implicit symbol stub.
  | kind == CallReference, os == OSDarwin || not (ncgPIC config)
  = direct

  -- i386's stubs require the address of the GOT in %ebx.
  | kind == CallReference, arch /= ArchX86
  = viaStub

  -- Not by a stub: Mach-O's have the stack alignment right for regular calls
  -- only, and an ELF linker takes any reference to a stub as a hint that the
  -- label is code, and in an executable makes data references to it ones to
  -- the stub.
  | otherwise
  = viaSymbolPtr
  where
    platform = ncgPlatform config
    arch     = platformArch platform
    os       = platformOS platform
    ppc64    = case arch of { ArchPPC_64 _ -> True; _ -> False }
    -- True of foreign labels without -dynamic too, on Windows only of some.
    dynamic  = labelDynamic (ncgThisModule config) platform
                            (ncgExternalDynamicRefs config) lbl

    direct  = CmmLit $ CmmLabel lbl
    viaStub = linkerLabel CodeStub
    viaSymbolPtr
      | loadsGotEntry   = linkerLabel SymbolPtr
      | os == OSMinGW32 = cmmLoadBWord platform $ linkerLabel SymbolPtr
      | otherwise       = cmmLoadBWord platform $ picBasePlus GotSymbolPtr
    linkerLabel info = CmmLit $ CmmLabel $ mkDynamicLinkerLabel info lbl

    -- These targets have no PIC base register, and evaluating the label
    -- of a symbol pointer loads from the GOT.
    loadsGotEntry = arch `elem` [ArchAArch64, ArchRISCV64, ArchLoongArch64]

    -- both ABI versions of ppc64 default to medium code model
    picBasePlus info =
      CmmMachOp (MO_Add (if ppc64 then W32 else wordWidth platform))
        [ CmmReg (CmmGlobal $ GlobalRegUse PicBaseReg (bWord platform))
        , linkerLabel info ]

--------------------------------------------------------------------------------
-- Emit GOT declaration
-- Output whatever needs to be output once per .s file.
pprGotDeclaration :: NCGConfig -> HDoc
pprGotDeclaration config = case (arch,os) of
   -- Emit XCOFF TOC section
   (_, OSAIX)
        -> lines_ [ text ".toc"
                  , text ".tc ghc_toc_table[TC],.LCTOC1"
                  , text ".csect ghc_toc_table[RW]"
                    -- See Note [.LCTOC1 in PPC PIC code]
                  , text ".set .LCTOC1,$+0x8000"
                  ]


   -- PPC 64 ELF v1 needs a Table Of Contents (TOC)
   (ArchPPC_64 ELF_V1, _)
        -> line $ text ".section \".toc\",\"aw\""

   -- In ELF v2 we also need to tell the assembler that we want ABI
   -- version 2. This would normally be done at the top of the file
   -- right after a file directive, but I could not figure out how
   -- to do that.
   (ArchPPC_64 ELF_V2, _)
        -> lines_ [ text ".abiversion 2",
                    text ".section \".toc\",\"aw\""
                  ]

   (ArchPPC, _)
        | ncgPIC config || ncgExternalDynamicRefs config
        -> lines_ [
                -- See Note [.LCTOC1 in PPC PIC code]
                text ".section \".got2\",\"aw\"",
                text ".LCTOC1 = .+32768" ]

   _ -> empty
 where
   platform = ncgPlatform config
   arch     = platformArch platform
   os       = platformOS   platform


--------------------------------------------------------------------------------
-- The symbol pointer to an imported symbol, an entry of the table that
-- pprGotDeclaration opens.

pprImportedSymbol :: Platform -> CLabel -> HDoc
pprImportedSymbol platform lbl

   -- XCOFF / AIX
   --
   -- Similar to PPC64 ELF v1, there's dedicated TOC register (r2). To
   -- workaround the limitation of a global TOC we use an indirect TOC
   -- with the label `ghc_toc_table`.
   --
   -- See also GCC's `-mminimal-toc` compilation mode or
   -- http://www.ibm.com/developerworks/rational/library/overview-toc-aix/
   --
   -- NB: No DSO-support yet

   -- ELF / Linux
   --
   --    PowerPC Linux is just plain broken.
   --    While it's theoretically possible to use GOT offsets larger
   --    than 16 bit, the standard crt*.o files don't, which leads to
   --    linker errors as soon as the GOT size exceeds 16 bit.
   --    Also, the assembler doesn't support @gotoff labels.
   --    In order to be able to use a larger GOT, we have to circumvent the
   --    entire GOT mechanism and do it ourselves (this is also what GCC does).

   = lines_ [ ppr_lbl (mkDynamicLinkerLabel SymbolPtr lbl) <> char ':',
              pointer <+> ppr_lbl lbl ]
 where
   ppr_lbl = pprAsmLabel platform
   pointer | target32Bit platform = text "\t.long"
           | otherwise            = text "\t.quad"

--------------------------------------------------------------------------------
-- Generate code to calculate the address that should be put in the
-- PIC base register. cmmTopCodeGen calls this for every CmmProc that
-- accessed that register.

-- Put instructions at the beginning of every block that is an entry point.
atEntryPoints
        :: [instr] -> NatCmmDecl statics instr -> NatCmmDecl statics instr
atEntryPoints new proc = fmap (\(ListGraph bs) -> ListGraph (map add bs)) proc
  where
    entries = setFromList (entryBlocks proc)
    add b@(BasicBlock bID insns)
      | bID `setMember` entries = BasicBlock bID (new ++ insns)
      | otherwise               = b

-- Get a pointer to our own fake GOT, which is defined on a per-module basis.
-- This is exactly how GCC does it in linux:
--     bcl 20,31,.L1
-- .L1:
--     mflr 30
--     addis 30,30,.LCTOC1-.L1@ha
--     addi 30,30,.LCTOC1-.L1@l
-- The FETCHPC pseudo-instruction is expanded to the first two during
-- pretty-printing, with the local label 1 for .L1.
-- TODO: below we use it over temporary register, it can and should be
-- optimised by picking correct PIC reg.
--
-- On 64-bit ELF v2 the pretty-printer emits the code that loads the TOC
-- pointer into register 2, from the address of the callee in register 12:
-- spill slot allocation might add instructions before the first BasicBlock,
-- and that violates the ABI.
initializePicBase_ppc
        :: Reg -> NatCmmDecl statics PPC.Instr -> NatCmmDecl statics PPC.Instr
initializePicBase_ppc picReg = atEntryPoints
        [ PPC.FETCHPC picReg
        , PPC.ADDIS picReg picReg (PPC.HA gotOffset)
        , PPC.ADD picReg picReg (PPC.RIImm (PPC.LO gotOffset))
        , PPC.MR PPC.r30 picReg ]
  where
    gotOffset = PPC.ImmLit (fsLit ".LCTOC1-1b")

-- We cheat a bit here by defining a pseudo-instruction named FETCHGOT
-- which pretty-prints as:
--              call 1f
-- 1:           popl %picReg
--              addl __GLOBAL_OFFSET_TABLE__+.-1b, %picReg
initializePicBase_x86
        :: Reg -> NatCmmDecl statics X86.Instr -> NatCmmDecl statics X86.Instr
initializePicBase_x86 picReg = atEntryPoints [X86.FETCHGOT picReg]
