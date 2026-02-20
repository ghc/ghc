{-# LANGUAGE UndecidableInstances #-}

module GHC.CmmToAsm.Dwarf.Types
  ( -- * Dwarf information
    DwarfInfo(..)
  , DwarfProcName(..)
  , pprDwarfInfo
  , pprAbbrevDecls
    -- * Dwarf string deduplication
  , DwarfString
  , dwarfStringFromString
  , dwarfStringFromFastString
  , dwarfInfoStrings
  , DwarfStringTable
  , mkDwarfStringTable
  , dwarfStringsSection
    -- * Dwarf address range table
  , DwarfARange(..)
  , pprDwarfARanges
    -- * Dwarf frame
  , DwarfFrame(..), DwarfFrameProc(..), DwarfFrameBlock(..)
  , pprDwarfFrame
    -- * Utilities
  , pprByte
  , pprHalf
  , pprData4'
  , pprDwWord
  , pprWord
  , pprLEBWord
  , pprLEBInt
  , wordAlign
  , sectionOffset
  )
  where

import GHC.Prelude

import GHC.Cmm.DebugBlock
import GHC.Cmm.CLabel
import GHC.Cmm.Expr
import GHC.Utils.Encoding
import GHC.Data.FastString
import GHC.Data.Maybe (expectJust)
import GHC.Utils.Outputable
import GHC.Platform
import GHC.Types.Unique
import GHC.Platform.Reg
import GHC.Utils.Misc

import GHC.CmmToAsm.Dwarf.Constants

import qualified Data.ByteString as BS
import qualified GHC.Utils.Monad.StrictState as S
import Control.Monad (zipWithM, join)
import qualified Data.Map as Map
import Data.Word
import Data.Char
import GHC.Types.Unique.DFM
import GHC.Types.Unique.FM (UniqFM, listToUFM, lookupUFM)

import GHC.Platform.Regs

-- * DwarfString: deduplicated strings for @.debug_str@

{- Note [DWARF string deduplication]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Much of what we emit in .debug_info is strings: the compile unit's name,
producer and compilation directory, the name and linkage name of every
subprogram, the name of every block, and the source file of every source note
(DW_AT_ghc_span_file). A string attribute can take one of two forms:

  * DW_FORM_string: the null-terminated string itself, inside the DIE.

  * DW_FORM_strp: a 4-byte offset (in the 32-bit DWARF format we emit) into
    a per-module .debug_str section that holds each distinct string once.
    DW_FORM_strp has existed since DWARF 2.

DW_FORM_strp only saves space for strings that are repeated. A module's
source path appears once per source note, which can mean thousands of copies
in a large module (#17609), but each label appears only once. Every
DW_FORM_strp reference also costs a relocation in the object file (24 bytes
of .rela.debug_info on x86-64 ELF), which the linker resolves and drops. So
we choose the form per attribute:

  * DW_FORM_strp for the attributes whose strings repeat: the source name of
    a subprogram (`go`, `$wgo` and `showsPrec` each name many subprograms),
    DW_AT_ghc_span_file (the source notes of a module refer to a handful of
    files: its own and those of code inlined into it), and the three strings
    of the compile unit (its name is also the file of the module's own
    source notes, and the linker merges the producer and compilation
    directory across modules, see below).

  * DW_FORM_string for the attributes whose strings are labels, which are
    unique within a module: the linkage name of a subprogram, the name of a
    block, and the name of a subprogram that has no source note, which is
    named after its block label instead ('DwarfProcLabelName'). The form of
    an attribute is fixed by the abbreviation, so subprograms named this way
    have their own pair of abbreviations.

Labels are nearly all of the strings at -g2, which emits no source notes.
Putting them in .debug_str would make every object larger, and the
'FastString's we would need for them (see below) would stay in the global
table for the rest of the session. The one gain would be at link time:
modules compiled in separate processes reuse the same block uniques, and so
the same block labels, and the linker would merge those copies (see below).
For a -g3 build of the ghc library that saves about 2% of the linked DWARF,
which does not justify the costs above.

How the DW_FORM_strp strings are emitted:

  * Every such field of 'DwarfInfo' is a 'DwarfString', a newtype over
    'FastString'. Two 'DwarfString's are the same string exactly when their
    'FastString's share a 'Unique', so deduplication costs nothing beyond
    building the 'FastString'. Source names and file names are 'FastString's
    already, and of a compile unit's strings only its name differs between
    modules, so this adds almost nothing to the table.

  * 'dwarfInfoStrings' collects every 'DwarfString' in the DIE tree, and
    'mkDwarfStringTable' numbers the distinct ones, from 0, in the order in
    which they first occur. 'dwarfStringsSection' emits each once, as a local
    label `.Ldwstr_<n>` followed by the null-terminated bytes. 'dwarfGen'
    emits this section after the others.

  * A reference ('pprDwarfString') is a 'sectionOffset' from that label to
    the start of .debug_str (`.Lsection_str`). We never compute offsets
    ourselves: this is a `.long .Ldwstr_<n>`, which the assembler turns into
    a relocation. (The NCG only emits DWARF for ELF.)

Ordering and determinism: the order of the strings decides the offset of each,
and so the contents of .debug_str and the relocations against it, so it must
be the same every time the module is compiled (Note [Object determinism] in
GHC.StgToCmm). It must not follow the 'FastString' uniques: they come from a
single counter for the whole process, so their order depends on what else the
session has compiled, and on how its threads interleaved. Hence the
'UniqDFM', which keeps the order of first occurrence.

For the same reason the labels are named after the index of the string, not
its unique, although they are local to the assembly file. On x86-64 the
assembler turns a relocation against a local label into one against the
section, plus an offset, and drops the label. The RISC-V assemblers of GNU
binutils and LLVM, and the LoongArch one of GNU binutils, keep the relocation
against the label itself, so the label is written to the object's symbol
table (as are GCC's `.LASF<n>` labels for its .debug_str). The test
DwarfStrDeterminism compares the assembly as well as the object, so that it
catches a unique in a label name on x86-64 too.

On ELF, .debug_str is declared as mergeable strings (`"MS",@progbits,1`,
i.e. SHF_MERGE|SHF_STRINGS with 1-byte entries), as GCC and Clang declare it.
This is required: Clang's integrated assembler rejects a .debug_str section
declared with any other flags. It also lets the linker deduplicate strings
across modules, rewriting each relocation to point at the single merged copy.
Merging splits the section at NUL bytes, so it relies on no string containing
one, which holds for the names and paths we emit.
-}

-- | A string that will be emitted in the @.debug_str@ section and referenced
-- via @DW_FORM_strp@ offsets from @.debug_info@. The underlying 'FastString'
-- provides identity-based deduplication through its 'Unique'.
-- See Note [DWARF string deduplication].
newtype DwarfString = DwarfString FastString

instance Uniquable DwarfString where
  getUnique (DwarfString fs) = getUnique fs

instance Eq DwarfString where
  a == b = getUnique a == getUnique b

-- | Create a 'DwarfString' from a regular 'String'.
dwarfStringFromString :: String -> DwarfString
dwarfStringFromString = DwarfString . mkFastString

-- | Create a 'DwarfString' from a 'FastString'.
dwarfStringFromFastString :: FastString -> DwarfString
dwarfStringFromFastString = DwarfString

-- | The distinct 'DwarfString's of a compile unit, numbered from 0 in the
-- order in which they first occur in its DIE tree.
-- See Note [DWARF string deduplication].
data DwarfStringTable = DwarfStringTable
  { dstIndex   :: !(UniqFM DwarfString Int) -- ^ The number of each string
  , dstStrings :: [DwarfString]             -- ^ The strings, in that order
  }

-- | Number the distinct strings of a list in the order of their first
-- occurrence.
mkDwarfStringTable :: [DwarfString] -> DwarfStringTable
mkDwarfStringTable strs =
  DwarfStringTable { dstIndex = listToUFM (zip distinct [0..])
                   , dstStrings = distinct }
  where
    distinct = eltsUDFM $ listToUDFM [(s, s) | s <- strs]

-- | The assembly label of the string with the given number in the
-- @.debug_str@ section. The label must not contain the 'Unique' of the
-- string. See Note [DWARF string deduplication].
dwarfStringLabel :: IsLine doc => Int -> doc
dwarfStringLabel n = text ".Ldwstr_" <> int n

-- | Emit a reference to a 'DwarfString' as a 4-byte offset into @.debug_str@.
-- This is the encoding used with @DW_FORM_strp@ in 32-bit DWARF.
-- See Note [DWARF string deduplication].
pprDwarfString :: IsDoc doc => Platform -> DwarfStringTable -> DwarfString -> doc
pprDwarfString platform tbl s =
  sectionOffset platform (dwarfStringLabel n) dwarfStrLabel
  where
    n = expectJust (lookupUFM (dstIndex tbl) s)
{-# SPECIALIZE pprDwarfString :: Platform -> DwarfStringTable -> DwarfString -> SDoc #-}
{-# SPECIALIZE pprDwarfString :: Platform -> DwarfStringTable -> DwarfString -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Emit the definition of the string with the given number in the
-- @.debug_str@ section: its label followed by the null-terminated string.
pprDwarfStringDef :: IsDoc doc => Int -> DwarfString -> doc
pprDwarfStringDef n (DwarfString fs) =
  line (dwarfStringLabel n <> colon) $$
  pprFastString fs

-- | Emit a null-terminated FastString constant for the @.debug_str@ section.
-- We use 'pprString' which handles UTF-8 encoding and character escaping.
pprFastString :: IsDoc doc => FastString -> doc
pprFastString fs = pprString (unpackFS fs)

-- | Collect all 'DwarfString's referenced by a 'DwarfInfo' tree, in the
-- order in which 'pprDwarfInfo' emits them.
dwarfInfoStrings :: DwarfInfo -> [DwarfString]
dwarfInfoStrings = go
  where
    go (DwarfCompileUnit { dwChildren = kids, dwName = n
                         , dwProducer = p, dwCompDir = d }) =
      n : p : d : concatMap go kids
    go (DwarfSubprogram { dwChildren = kids, dwProcName = name }) =
      case name of
        DwarfProcSourceName n -> n : concatMap go kids
        DwarfProcLabelName _  -> concatMap go kids
    go (DwarfBlock { dwChildren = kids }) = concatMap go kids
    go (DwarfSrcNote { dwSpanFile = f }) = [f]

-- | Generate the @.debug_str@ section, which defines each string of the
-- table once, in the order in which the strings first occur. The order must
-- not depend on the 'FastString' uniques, for object determinism.
-- See Note [DWARF string deduplication].
dwarfStringsSection :: IsDoc doc => Platform -> DwarfStringTable -> doc
dwarfStringsSection platform tbl =
  dwarfStrSection platform $$
  line (dwarfStrLabel <> colon) $$
  vcat (zipWith pprDwarfStringDef [0..] (dstStrings tbl))
{-# SPECIALIZE dwarfStringsSection :: Platform -> DwarfStringTable -> SDoc #-}
{-# SPECIALIZE dwarfStringsSection :: Platform -> DwarfStringTable -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Individual dwarf records. Each one will be encoded as an entry in
-- the @.debug_info@ section.
data DwarfInfo
  = DwarfCompileUnit { dwChildren :: [DwarfInfo]
                     , dwName :: DwarfString
                     , dwProducer :: DwarfString
                     , dwCompDir :: DwarfString
                     , dwLowLabel :: CLabel
                     , dwHighLabel :: CLabel }
  | DwarfSubprogram { dwChildren :: [DwarfInfo]
                    , dwProcName :: DwarfProcName
                    , dwLabel :: CLabel
                    , dwParent :: Maybe CLabel
                      -- ^ label of DIE belonging to the parent tick
                    }
  | DwarfBlock { dwChildren :: [DwarfInfo]
               , dwLabel :: CLabel
               , dwMarker :: Maybe CLabel
               }
  | DwarfSrcNote { dwSpanFile :: DwarfString
                 , dwSpanStartLine :: Int
                 , dwSpanStartCol :: Int
                 , dwSpanEndLine :: Int
                 , dwSpanEndCol :: Int
                 }

-- | The @DW_AT_name@ of a subprogram, which decides its form.
-- See Note [DWARF string deduplication].
data DwarfProcName
  = DwarfProcSourceName DwarfString
    -- ^ The name from the procedure's source note. Many procedures share a
    -- name, so it goes in @.debug_str@.
  | DwarfProcLabelName String
    -- ^ A procedure without a source note is named after its block label,
    -- which is unique, so the name is written inline.

-- | Abbreviation codes used for encoding above records in the
-- @.debug_info@ section.
data DwarfAbbrev
  = DwAbbrNull          -- ^ Pseudo, used for marking the end of lists
  | DwAbbrCompileUnit
  | DwAbbrSubprogram
  | DwAbbrSubprogramWithParent
  | DwAbbrBlockWithoutCode
  | DwAbbrBlock
  | DwAbbrGhcSrcNote
  | DwAbbrSubprogramLabelName
    -- ^ As 'DwAbbrSubprogram', for a 'DwarfProcLabelName'
  | DwAbbrSubprogramLabelNameWithParent
    -- ^ As 'DwAbbrSubprogramWithParent', for a 'DwarfProcLabelName'
  deriving (Eq, Enum)

-- | Generate assembly for the given abbreviation code
pprAbbrev :: IsDoc doc => DwarfAbbrev -> doc
pprAbbrev = pprLEBWord . fromIntegral . fromEnum

-- | Abbreviation declaration. This explains the binary encoding we
-- use for representing 'DwarfInfo'. Be aware that this must be updated
-- along with 'pprDwarfInfo'.
pprAbbrevDecls :: IsDoc doc => Platform -> Bool -> doc
pprAbbrevDecls platform haveDebugLine =
  let mkAbbrev abbr tag chld flds =
        let fld (tag, form) = pprLEBWord tag $$ pprLEBWord form
        in pprAbbrev abbr $$ pprLEBWord tag $$ pprByte chld $$
           vcat (map fld flds) $$ pprByte 0 $$ pprByte 0
      -- These are shared between the subprogram abbreviations, which differ
      -- in the form of the name (see 'DwarfProcName') and in whether there
      -- is a parent
      subprogramAttrs nameForm =
           [ (dW_AT_name, nameForm)
           , (dW_AT_linkage_name, dW_FORM_string)
           , (dW_AT_external, dW_FORM_flag)
           , (dW_AT_low_pc, dW_FORM_addr)
           , (dW_AT_high_pc, dW_FORM_addr)
           , (dW_AT_frame_base, dW_FORM_block1)
           ]
  in dwarfAbbrevSection platform $$
     line (dwarfAbbrevLabel <> colon) $$
     mkAbbrev DwAbbrCompileUnit dW_TAG_compile_unit dW_CHILDREN_yes
       ([(dW_AT_name,     dW_FORM_strp)
       , (dW_AT_producer, dW_FORM_strp)
       , (dW_AT_language, dW_FORM_data4)
       , (dW_AT_comp_dir, dW_FORM_strp)
       , (dW_AT_use_UTF8, dW_FORM_flag_present)  -- not represented in body
       , (dW_AT_low_pc,   dW_FORM_addr)
       , (dW_AT_high_pc,  dW_FORM_addr)
       ] ++
       (if haveDebugLine
        then [ (dW_AT_stmt_list, dW_FORM_data4) ]
        else [])) $$
     mkAbbrev DwAbbrSubprogram dW_TAG_subprogram dW_CHILDREN_yes
       (subprogramAttrs dW_FORM_strp) $$
     mkAbbrev DwAbbrSubprogramWithParent dW_TAG_subprogram dW_CHILDREN_yes
       (subprogramAttrs dW_FORM_strp ++ [(dW_AT_ghc_tick_parent, dW_FORM_ref_addr)]) $$
     mkAbbrev DwAbbrBlockWithoutCode dW_TAG_lexical_block dW_CHILDREN_yes
       [ (dW_AT_name, dW_FORM_string)
       ] $$
     mkAbbrev DwAbbrBlock dW_TAG_lexical_block dW_CHILDREN_yes
       [ (dW_AT_name, dW_FORM_string)
       , (dW_AT_low_pc, dW_FORM_addr)
       , (dW_AT_high_pc, dW_FORM_addr)
       ] $$
     mkAbbrev DwAbbrGhcSrcNote dW_TAG_ghc_src_note dW_CHILDREN_no
       [ (dW_AT_ghc_span_file, dW_FORM_strp)
       , (dW_AT_ghc_span_start_line, dW_FORM_data4)
       , (dW_AT_ghc_span_start_col, dW_FORM_data2)
       , (dW_AT_ghc_span_end_line, dW_FORM_data4)
       , (dW_AT_ghc_span_end_col, dW_FORM_data2)
       ] $$
     mkAbbrev DwAbbrSubprogramLabelName dW_TAG_subprogram dW_CHILDREN_yes
       (subprogramAttrs dW_FORM_string) $$
     mkAbbrev DwAbbrSubprogramLabelNameWithParent dW_TAG_subprogram dW_CHILDREN_yes
       (subprogramAttrs dW_FORM_string ++ [(dW_AT_ghc_tick_parent, dW_FORM_ref_addr)]) $$
     pprByte 0
{-# SPECIALIZE pprAbbrevDecls :: Platform -> Bool -> SDoc #-}
{-# SPECIALIZE pprAbbrevDecls :: Platform -> Bool -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Generate assembly for DWARF data
pprDwarfInfo :: IsDoc doc => Platform -> Bool -> DwarfStringTable -> DwarfInfo -> doc
pprDwarfInfo platform haveSrc strs d
  = case d of
      DwarfCompileUnit {dwChildren = kids} -> hasChildren kids
      DwarfSubprogram  {dwChildren = kids} -> hasChildren kids
      DwarfBlock       {dwChildren = kids} -> hasChildren kids
      DwarfSrcNote {}                      -> noChildren
  where
    hasChildren kids =
        pprDwarfInfoOpen platform haveSrc strs d $$
        vcat (map (pprDwarfInfo platform haveSrc strs) kids) $$
        pprDwarfInfoClose
    noChildren = pprDwarfInfoOpen platform haveSrc strs d
{-# SPECIALIZE pprDwarfInfo :: Platform -> Bool -> DwarfStringTable -> DwarfInfo -> SDoc #-}
{-# SPECIALIZE pprDwarfInfo :: Platform -> Bool -> DwarfStringTable -> DwarfInfo -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Print a CLabel name in a ".stringz \"LABEL\""
pprLabelString :: IsDoc doc => Platform -> CLabel -> doc
pprLabelString platform label =
   pprString'                  -- we don't need to escape the string as labels don't contain exotic characters
    $ pprCLabel platform label -- pretty-print as C label (foreign labels may be printed differently in Asm)

-- | Prints assembler data corresponding to DWARF info records. Note
-- that the binary format of this is parameterized in @abbrevDecls@ and
-- has to be kept in synch.
pprDwarfInfoOpen :: IsDoc doc => Platform -> Bool -> DwarfStringTable -> DwarfInfo
                 -> doc
pprDwarfInfoOpen platform haveSrc strs (DwarfCompileUnit _ name producer compDir lowLabel
                                                highLabel) =
  pprAbbrev DwAbbrCompileUnit
  $$ pprDwarfString platform strs name
  $$ pprDwarfString platform strs producer
  $$ pprData4 dW_LANG_Haskell
  $$ pprDwarfString platform strs compDir
     -- Offset due to Note [Info Offset]
  $$ pprWord platform (pprAsmLabel platform lowLabel <> text "-1")
  $$ pprWord platform (pprAsmLabel platform highLabel)
  $$ if haveSrc
     then sectionOffset platform dwarfLineLabel dwarfLineLabel
     else empty
pprDwarfInfoOpen platform _ strs (DwarfSubprogram _ name label parent) =
  line (pprAsmLabel platform (mkAsmTempDieLabel label) <> colon)
  $$ pprAbbrev abbrev
  $$ nameValue
  $$ pprLabelString platform label
  $$ pprFlag (externallyVisibleCLabel label)
     -- Offset due to Note [Info Offset]
  $$ pprWord platform (pprAsmLabel platform label <> text "-1")
  $$ pprWord platform (pprAsmLabel platform $ mkAsmTempProcEndLabel label)
  $$ pprByte 1
  $$ pprByte dW_OP_call_frame_cfa
  $$ parentValue
  where
    (abbrev, nameValue) = case name of
      DwarfProcSourceName s ->
        ( case parent of Nothing -> DwAbbrSubprogram
                         Just _  -> DwAbbrSubprogramWithParent
        , pprDwarfString platform strs s )
      DwarfProcLabelName s ->
        ( case parent of Nothing -> DwAbbrSubprogramLabelName
                         Just _  -> DwAbbrSubprogramLabelNameWithParent
        , pprString s )
    parentValue = maybe empty pprParentDie parent
    pprParentDie sym = sectionOffset platform (pprAsmLabel platform sym) dwarfInfoLabel
pprDwarfInfoOpen platform _ _ (DwarfBlock _ label Nothing) =
  line (pprAsmLabel platform (mkAsmTempDieLabel label) <> colon)
  $$ pprAbbrev DwAbbrBlockWithoutCode
  $$ pprLabelString platform label
pprDwarfInfoOpen platform _ _ (DwarfBlock _ label (Just marker)) =
  line (pprAsmLabel platform (mkAsmTempDieLabel label) <> colon)
  $$ pprAbbrev DwAbbrBlock
  $$ pprLabelString platform label
  $$ pprWord platform (pprAsmLabel platform marker)
  $$ pprWord platform (pprAsmLabel platform $ mkAsmTempEndLabel marker)
pprDwarfInfoOpen platform _ strs (DwarfSrcNote file startLine startCol endLine endCol) =
  pprAbbrev DwAbbrGhcSrcNote
  $$ pprDwarfString platform strs file
  $$ pprData4 (fromIntegral startLine)
  $$ pprHalf (fromIntegral startCol)
  $$ pprData4 (fromIntegral endLine)
  $$ pprHalf (fromIntegral endCol)

-- | Close a DWARF info record with children
pprDwarfInfoClose :: IsDoc doc => doc
pprDwarfInfoClose = pprAbbrev DwAbbrNull

-- | A DWARF address range. This is used by the debugger to quickly locate
-- which compilation unit a given address belongs to. This type assumes
-- a non-segmented address-space.
data DwarfARange
  = DwarfARange
    { dwArngStartLabel :: CLabel
    , dwArngEndLabel   :: CLabel
    }

-- | Print assembler directives corresponding to a DWARF @.debug_aranges@
-- address table entry.
pprDwarfARanges :: IsDoc doc => Platform -> [DwarfARange] -> Unique -> doc
pprDwarfARanges platform arngs unitU =
  let wordSize = platformWordSizeInBytes platform
      paddingSize = 4 :: Int
      -- header is 12 bytes long.
      -- entry is 8 bytes (32-bit platform) or 16 bytes (64-bit platform).
      -- pad such that first entry begins at multiple of entry size.
      pad n = vcat $ replicate n $ pprByte 0
      -- Fix for #17428
      initialLength = 8 + paddingSize + (1 + length arngs) * 2 * wordSize
  in pprDwWord (int initialLength)
     $$ pprHalf 2
     $$ sectionOffset platform (pprAsmLabel platform $ mkAsmTempLabel $ unitU) dwarfInfoLabel
     $$ pprByte (fromIntegral wordSize)
     $$ pprByte 0
     $$ pad paddingSize
     -- body
     $$ vcat (map (pprDwarfARange platform) arngs)
     -- terminus
     $$ pprWord platform (char '0')
     $$ pprWord platform (char '0')
{-# SPECIALIZE pprDwarfARanges :: Platform -> [DwarfARange] -> Unique -> SDoc #-}
{-# SPECIALIZE pprDwarfARanges :: Platform -> [DwarfARange] -> Unique -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

pprDwarfARange :: IsDoc doc => Platform -> DwarfARange -> doc
pprDwarfARange platform arng =
    -- Offset due to Note [Info Offset].
    pprWord platform (pprAsmLabel platform (dwArngStartLabel arng) <> text "-1")
    $$ pprWord platform length
  where
    length = pprAsmLabel platform (dwArngEndLabel arng)
             <> char '-' <> pprAsmLabel platform (dwArngStartLabel arng)

-- | Information about unwind instructions for a procedure. This
-- corresponds to a "Common Information Entry" (CIE) in DWARF.
data DwarfFrame
  = DwarfFrame
    { dwCieLabel :: CLabel
    , dwCieInit  :: UnwindTable
    , dwCieProcs :: [DwarfFrameProc]
    }

-- | Unwind instructions for an individual procedure. Corresponds to a
-- "Frame Description Entry" (FDE) in DWARF.
data DwarfFrameProc
  = DwarfFrameProc
    { dwFdeProc    :: CLabel
    , dwFdeHasInfo :: Bool
    , dwFdeBlocks  :: [DwarfFrameBlock]
      -- ^ List of blocks. Order must match asm!
    }

-- | Unwind instructions for a block. Will become part of the
-- containing FDE.
data DwarfFrameBlock
  = DwarfFrameBlock
    { dwFdeBlkHasInfo :: Bool
    , dwFdeUnwind     :: [UnwindPoint]
      -- ^ these unwind points must occur in the same order as they occur
      -- in the block
    }

instance OutputableP Platform DwarfFrameBlock where
  pdoc env (DwarfFrameBlock hasInfo unwinds) = braces $ ppr hasInfo <+> pdoc env unwinds

-- | Header for the @.debug_frame@ section. Here we emit the "Common
-- Information Entry" record that establishes general call frame
-- parameters and the default stack layout.
pprDwarfFrame :: forall doc. IsDoc doc => Platform -> DwarfFrame -> doc
pprDwarfFrame platform DwarfFrame{dwCieLabel=cieLabel,dwCieInit=cieInit,dwCieProcs=procs}
  = let cieStartLabel= mkAsmTempDerivedLabel cieLabel (fsLit "_start")
        cieEndLabel = mkAsmTempEndLabel cieLabel
        length      = pprAsmLabel platform cieEndLabel <> char '-' <> pprAsmLabel platform cieStartLabel
        spReg       = dwarfGlobalRegNo platform Sp
        retReg      = dwarfReturnRegNo platform
        wordSize    = platformWordSizeInBytes platform
        pprInit :: (GlobalReg, Maybe UnwindExpr) -> doc
        pprInit (g, uw) = pprSetUnwind platform g (Nothing, uw)

        -- Preserve C stack pointer: This necessary to override that default
        -- unwinding behavior of setting $sp = CFA.
        preserveSp = case platformArch platform of
          ArchX86    -> pprByte dW_CFA_same_value $$ pprLEBWord 4
          ArchX86_64 -> pprByte dW_CFA_same_value $$ pprLEBWord 7
          _          -> empty
    in vcat [ line (pprAsmLabel platform cieLabel <> colon)
            , pprData4' length -- Length of CIE
            , line (pprAsmLabel platform cieStartLabel <> colon)
            , pprData4' (text "-1")
                               -- Common Information Entry marker (-1 = 0xf..f)
            , pprByte 3        -- CIE version (we require DWARF 3)
            , pprByte 0        -- Augmentation (none)
            , pprByte 1        -- Code offset multiplicator
            , pprByte (128-fromIntegral wordSize)
                               -- Data offset multiplicator
                               -- (stacks grow down => "-w" in signed LEB128)
            , pprByte retReg   -- virtual register holding return address
            ] $$
       -- Initial unwind table
       vcat (map pprInit $ Map.toList cieInit) $$
       vcat [ -- RET = *CFA
              pprByte (dW_CFA_offset+retReg)
            , pprByte 0

              -- Preserve C stack pointer
            , preserveSp

              -- Sp' = CFA
              -- (we need to set this manually as our (STG) Sp register is
              -- often not the architecture's default stack register)
            , pprByte dW_CFA_val_offset
            , pprLEBWord (fromIntegral spReg)
            , pprLEBWord 0
            ] $$
       wordAlign platform $$
       line (pprAsmLabel platform cieEndLabel <> colon) $$
       -- Procedure unwind tables
       vcat (map (pprFrameProc platform cieLabel cieInit) procs)
{-# SPECIALIZE pprDwarfFrame :: Platform -> DwarfFrame -> SDoc #-}
{-# SPECIALIZE pprDwarfFrame :: Platform -> DwarfFrame -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Writes a "Frame Description Entry" for a procedure. This consists
-- mainly of referencing the CIE and writing state machine
-- instructions to describe how the frame base (CFA) changes.
pprFrameProc :: IsDoc doc => Platform -> CLabel -> UnwindTable -> DwarfFrameProc -> doc
pprFrameProc platform frameLbl initUw (DwarfFrameProc procLbl hasInfo blocks)
  = let fdeLabel    = mkAsmTempDerivedLabel procLbl (fsLit "_fde")
        fdeEndLabel = mkAsmTempDerivedLabel procLbl (fsLit "_fde_end")
        procEnd     = mkAsmTempProcEndLabel procLbl
        ifInfo str  = if hasInfo then text str else empty
                      -- see Note [Info Offset]
    in vcat [ whenPprDebug $ line $ text "# Unwinding for" <+> pprAsmLabel platform procLbl <> colon
            , pprData4' (pprAsmLabel platform fdeEndLabel <> char '-' <> pprAsmLabel platform fdeLabel)
            , line (pprAsmLabel platform fdeLabel <> colon)
            , pprData4' (pprAsmLabel platform frameLbl <> char '-' <> dwarfFrameLabel)    -- Reference to CIE
            , pprWord platform (pprAsmLabel platform procLbl <> ifInfo "-1") -- Code pointer
            , pprWord platform (pprAsmLabel platform procEnd <> char '-' <>
                                 pprAsmLabel platform procLbl <> ifInfo "+1") -- Block byte length
            ] $$
       vcat (S.evalState (mapM (pprFrameBlock platform) blocks) initUw) $$
       wordAlign platform $$
       line (pprAsmLabel platform fdeEndLabel <> colon)

-- | Generates unwind information for a block. We only generate
-- instructions where unwind information actually changes. This small
-- optimisations saves a lot of space, as subsequent blocks often have
-- the same unwind information.
pprFrameBlock :: forall doc. IsDoc doc => Platform -> DwarfFrameBlock -> S.State UnwindTable doc
pprFrameBlock platform (DwarfFrameBlock hasInfo uws0) =
    vcat <$> zipWithM pprFrameDecl (True : repeat False) uws0
  where
    pprFrameDecl :: Bool -> UnwindPoint -> S.State UnwindTable doc
    pprFrameDecl firstDecl (UnwindPoint lbl uws) = S.state $ \oldUws ->
        let -- Did a register's unwind expression change?
            isChanged :: GlobalReg -> Maybe UnwindExpr
                      -> Maybe (Maybe UnwindExpr, Maybe UnwindExpr)
            isChanged g new
                -- the value didn't change
              | Just new == old = Nothing
                -- the value was and still is undefined
              | Nothing <- old
              , Nothing <- new  = Nothing
                -- the value changed
              | otherwise       = Just (join old, new)
              where
                old = Map.lookup g oldUws

            changed = Map.toList $ Map.mapMaybeWithKey isChanged uws

        in if oldUws == uws
             then (empty, oldUws)
             else let -- see Note [Info Offset]
                      needsOffset = firstDecl && hasInfo
                      lblDoc = pprAsmLabel platform lbl <>
                               if needsOffset then text "-1" else empty
                      doc = pprByte dW_CFA_set_loc $$ pprWord platform lblDoc $$
                            vcat (map (uncurry $ pprSetUnwind platform) changed)
                  in (doc, uws)

-- Note [Info Offset]
-- ~~~~~~~~~~~~~~~~~~
-- GDB was pretty much written with C-like programs in mind, and as a
-- result they assume that once you have a return address, it is a
-- good idea to look at (PC-1) to unwind further - as that's where the
-- "call" instruction is supposed to be.
--
-- Now on one hand, code generated by GHC looks nothing like what GDB
-- expects, and in fact going up from a return pointer is guaranteed
-- to land us inside an info table! On the other hand, that actually
-- gives us some wiggle room, as we expect IP to never *actually* end
-- up inside the info table, so we can "cheat" by putting whatever GDB
-- expects to see there. This is probably pretty safe, as GDB cannot
-- assume (PC-1) to be a valid code pointer in the first place - and I
-- have seen no code trying to correct this.
--
-- Note that this will not prevent GDB from failing to look-up the
-- correct function name for the frame, as that uses the symbol table,
-- which we can not manipulate as easily.
--
-- We apply this offset in several places:
--
--  * unwind information in .debug_frames
--  * the subprogram and lexical_block DIEs in .debug_info
--  * the ranges in .debug_aranges
--
-- In the latter two cases we apply the offset unconditionally.
--
-- There's a GDB patch to address this at [1]. At the moment of writing
-- it's not merged, so I recommend building GDB with the patch if you
-- care about unwinding. The hack above doesn't cover every case.
--
-- [1] https://sourceware.org/ml/gdb-patches/2018-02/msg00055.html

-- | Get DWARF register ID for a given GlobalReg
dwarfGlobalRegNo :: Platform -> GlobalReg -> Word8
dwarfGlobalRegNo p UnwindReturnReg = dwarfReturnRegNo p
dwarfGlobalRegNo p reg = maybe 0 (dwarfRegNo p . RegReal) $ globalRegMaybe p reg

-- | Generate code for setting the unwind information for a register,
-- optimized using its known old value in the table. Note that "Sp" is
-- special: We see it as synonym for the CFA.
pprSetUnwind :: IsDoc doc => Platform
             -> GlobalReg
                -- ^ the register to produce an unwinding table entry for
             -> (Maybe UnwindExpr, Maybe UnwindExpr)
                -- ^ the old and new values of the register
             -> doc
pprSetUnwind plat g  (_, Nothing)
  = pprUndefUnwind plat g
pprSetUnwind _    Sp (Just (UwReg s _), Just (UwReg s' o')) | s == s'
  = if o' >= 0
    then pprByte dW_CFA_def_cfa_offset $$ pprLEBWord (fromIntegral o')
    else pprByte dW_CFA_def_cfa_offset_sf $$ pprLEBInt o'
pprSetUnwind plat Sp (_, Just (UwReg (GlobalRegUse s' _) o'))
  = if o' >= 0
    then pprByte dW_CFA_def_cfa $$
         pprLEBRegNo plat s' $$
         pprLEBWord (fromIntegral o')
    else pprByte dW_CFA_def_cfa_sf $$
         pprLEBRegNo plat s' $$
         pprLEBInt o'
pprSetUnwind plat Sp (_, Just uw)
  = pprByte dW_CFA_def_cfa_expression $$ pprUnwindExpr plat False uw
pprSetUnwind plat g  (_, Just (UwDeref (UwReg (GlobalRegUse Sp _) o)))
  | o < 0 && ((-o) `mod` platformWordSizeInBytes plat) == 0 -- expected case
  = pprByte (dW_CFA_offset + dwarfGlobalRegNo plat g) $$
    pprLEBWord (fromIntegral ((-o) `div` platformWordSizeInBytes plat))
  | otherwise
  = pprByte dW_CFA_offset_extended_sf $$
    pprLEBRegNo plat g $$
    pprLEBInt o
pprSetUnwind plat g  (_, Just (UwDeref uw))
  = pprByte dW_CFA_expression $$
    pprLEBRegNo plat g $$
    pprUnwindExpr plat True uw
pprSetUnwind plat g  (_, Just (UwReg (GlobalRegUse g' _) 0))
  | g == g'
  = pprByte dW_CFA_same_value $$
    pprLEBRegNo plat g
pprSetUnwind plat g  (_, Just uw)
  = pprByte dW_CFA_val_expression $$
    pprLEBRegNo plat g $$
    pprUnwindExpr plat True uw

-- | Print the register number of the given 'GlobalReg' as an unsigned LEB128
-- encoded number.
pprLEBRegNo :: IsDoc doc => Platform -> GlobalReg -> doc
pprLEBRegNo plat = pprLEBWord . fromIntegral . dwarfGlobalRegNo plat

-- | Generates a DWARF expression for the given unwind expression. If
-- @spIsCFA@ is true, we see @Sp@ as the frame base CFA where it gets
-- mentioned.
pprUnwindExpr :: IsDoc doc => Platform -> Bool -> UnwindExpr -> doc
pprUnwindExpr platform spIsCFA expr
  = let pprE (UwConst i)
          | i >= 0 && i < 32 = pprByte (dW_OP_lit0 + fromIntegral i)
          | otherwise        = pprByte dW_OP_consts $$ pprLEBInt i -- lazy...
        pprE (UwReg r@(GlobalRegUse Sp _) i)
          | spIsCFA
                              = if i == 0
                                then pprByte dW_OP_call_frame_cfa
                                else pprE (UwPlus (UwReg r 0) (UwConst i))
        pprE (UwReg (GlobalRegUse g _) i)
                              = pprByte (dW_OP_breg0+dwarfGlobalRegNo platform g) $$
                                pprLEBInt i
        pprE (UwDeref u)      = pprE u $$ pprByte dW_OP_deref
        pprE (UwLabel l)      = pprByte dW_OP_addr $$ pprWord platform (pprAsmLabel platform l)
        pprE (UwPlus u1 u2)   = pprE u1 $$ pprE u2 $$ pprByte dW_OP_plus
        pprE (UwMinus u1 u2)  = pprE u1 $$ pprE u2 $$ pprByte dW_OP_minus
        pprE (UwTimes u1 u2)  = pprE u1 $$ pprE u2 $$ pprByte dW_OP_mul
    in line (text "\t.uleb128 2f-1f") $$ -- DW_FORM_block length
       -- computed as the difference of the following local labels 2: and 1:
       line (text "1:") $$
       pprE expr $$
       line (text "2:")

-- | Generate code for re-setting the unwind information for a
-- register to @undefined@
pprUndefUnwind :: IsDoc doc => Platform -> GlobalReg -> doc
pprUndefUnwind plat g  = pprByte dW_CFA_undefined $$
                         pprLEBRegNo plat g


-- | Align assembly at (machine) word boundary
wordAlign :: IsDoc doc => Platform -> doc
wordAlign plat =
  line $ text "\t.align " <> case platformOS plat of
    OSDarwin -> case platformWordSize plat of
      PW8 -> char '3'
      PW4 -> char '2'
    _other   -> int (platformWordSizeInBytes plat)
{-# SPECIALIZE wordAlign :: Platform -> SDoc #-}
{-# SPECIALIZE wordAlign :: Platform -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Assembly for a single byte of constant DWARF data
pprByte :: IsDoc doc => Word8 -> doc
pprByte x = line $ text "\t.byte " <> integer (fromIntegral x)
{-# SPECIALIZE pprByte :: Word8 -> SDoc #-}
{-# SPECIALIZE pprByte :: Word8 -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Assembly for a two-byte constant integer
pprHalf :: IsDoc doc => Word16 -> doc
pprHalf x = line $ text "\t.short" <+> integer (fromIntegral x)
{-# SPECIALIZE pprHalf :: Word16 -> SDoc #-}
{-# SPECIALIZE pprHalf :: Word16 -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Assembly for a constant DWARF flag
pprFlag :: IsDoc doc => Bool -> doc
pprFlag f = pprByte (if f then 0xff else 0x00)

-- | Assembly for 4 bytes of dynamic DWARF data
pprData4' :: IsDoc doc => Line doc -> doc
pprData4' x = line (text "\t.long " <> x)
{-# SPECIALIZE pprData4' :: SDoc -> SDoc #-}
{-# SPECIALIZE pprData4' :: HLine -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Assembly for 4 bytes of constant DWARF data
pprData4 :: IsDoc doc => Word -> doc
pprData4 = pprData4' . integer . fromIntegral

-- | Assembly for a DWARF word of dynamic data. This means 32 bit, as
-- we are generating 32 bit DWARF.
pprDwWord :: IsDoc doc => Line doc -> doc
pprDwWord = pprData4'
{-# SPECIALIZE pprDwWord :: SDoc -> SDoc #-}
{-# SPECIALIZE pprDwWord :: HLine -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Assembly for a machine word of dynamic data. Depends on the
-- architecture we are currently generating code for.
pprWord :: IsDoc doc => Platform -> Line doc -> doc
pprWord plat s =
  line $ case platformWordSize plat of
    PW4 -> text "\t.long " <> s
    PW8 -> text "\t.quad " <> s
{-# SPECIALIZE pprWord :: Platform -> SDoc -> SDoc #-}
{-# SPECIALIZE pprWord :: Platform -> HLine -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Prints a number in "little endian base 128" format. The idea is
-- to optimize for small numbers by stopping once all further bytes
-- would be 0. The highest bit in every byte signals whether there
-- are further bytes to read.
pprLEBWord :: IsDoc doc => Word -> doc
pprLEBWord x | x < 128   = pprByte (fromIntegral x)
             | otherwise = pprByte (fromIntegral $ 128 .|. (x .&. 127)) $$
                           pprLEBWord (x `shiftR` 7)
{-# SPECIALIZE pprLEBWord :: Word -> SDoc #-}
{-# SPECIALIZE pprLEBWord :: Word -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Same as @pprLEBWord@, but for a signed number
pprLEBInt :: IsDoc doc => Int -> doc
pprLEBInt x | x >= -64 && x < 64
                        = pprByte (fromIntegral (x .&. 127))
            | otherwise = pprByte (fromIntegral $ 128 .|. (x .&. 127)) $$
                          pprLEBInt (x `shiftR` 7)
{-# SPECIALIZE pprLEBInt :: Int -> SDoc #-}
{-# SPECIALIZE pprLEBInt :: Int -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

-- | Generates a dynamic null-terminated string. If required the
-- caller needs to make sure that the string is escaped properly.
pprString' :: IsDoc doc => Line doc -> doc
pprString' str = line (text "\t.asciz \"" <> str <> char '"')

-- | Generate a string constant. We take care to escape the string.
pprString :: IsDoc doc => String -> doc
pprString str
  = pprString' $ hcat $ map escapeChar $
    if str `lengthIs` utf8EncodedLength str
    then str
    else map (chr . fromIntegral) $ BS.unpack $ utf8EncodeByteString str

-- | Escape a single non-unicode character
escapeChar :: IsLine doc => Char -> doc
escapeChar '\\' = text "\\\\"
escapeChar '\"' = text "\\\""
escapeChar '\n' = text "\\n"
escapeChar c
  | isAscii c && isPrint c && c /= '?' -- prevents trigraph warnings
  = char c
  | otherwise
  = char '\\' <> char (intToDigit (ch `div` 64)) <>
                 char (intToDigit ((ch `div` 8) `mod` 8)) <>
                 char (intToDigit (ch `mod` 8))
  where ch = ord c

-- | Generate an offset into another section. This is tricky because
-- this is handled differently depending on platform: Mac Os expects
-- us to calculate the offset using assembler arithmetic. Linux expects
-- us to just reference the target directly, and will figure out on
-- their own that we actually need an offset. Finally, Windows has
-- a special directive to refer to relative offsets. Fun.
sectionOffset :: IsDoc doc => Platform -> Line doc -> Line doc -> doc
sectionOffset plat target section =
  case platformOS plat of
    OSDarwin  -> pprDwWord (target <> char '-' <> section)
    OSMinGW32 -> line (text "\t.secrel32 " <> target)
    _other    -> pprDwWord target
{-# SPECIALIZE sectionOffset :: Platform -> SDoc -> SDoc -> SDoc #-}
{-# SPECIALIZE sectionOffset :: Platform -> HLine -> HLine -> HDoc #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable
