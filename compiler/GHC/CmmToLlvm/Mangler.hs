-- -----------------------------------------------------------------------------
-- | GHC LLVM Mangler
--
-- This script processes the assembly produced by LLVM. It rewrites the
-- symbols of type \@function to \@object, except the symbols that GHC marks
-- as functions (see Note [LLVM function symbols]). On riscv64 and loongarch64
-- it also rewrites calls to avoid PLT entries. On Darwin it removes the
-- .subsections_via_symbols directive.
--

module GHC.CmmToLlvm.Mangler ( llvmFixupAsm, llvmFunctionSymbolMarker ) where

import GHC.Prelude

import GHC.Platform ( Platform, platformArch, Arch(..) )
import GHC.Utils.Exception (try)
import GHC.Utils.Outputable ( IsLine, text, ftext, char, (<>), (<+>) )
import GHC.Data.FastString ( FastString )

import Control.Applicative ( (<|>) )
import qualified Data.ByteString.Char8 as B
import qualified Data.Set as Set
import System.IO

-- Note [LLVM function symbols]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- With tables-next-to-code, the LLVM backend puts an info table in the prefix
-- data of its entry function foo_info$def, and foo_info is an alias of this
-- function (Note [Llvm Forward References] in GHC.CmmToLlvm.Base). llc gives
-- the ELF type @function to each function and to each alias of a function,
-- thus also to the info table labels. Some of these must be @object (see
-- Note [ELF symbol type of code labels] in GHC.Cmm.CLabel), and only the code
-- generator knows which ones: the assembly does not tell.
--
-- Thus the code generator writes a marker in module-level inline assembly for
-- each exported symbol that can stay a @function (GHC.CmmToLlvm.Ppr):
--
--   module asm "# ghc_function_symbol foo_info"
--
-- llc writes the module-level assembly at the start of the file, before the
-- functions, and it keeps comments (with the comment syntax of the target,
-- e.g. "//" on aarch64). The mangler removes the markers and keeps @function
-- for these symbols. It changes all the other @function types to @object.
-- Without markers (e.g. a .ll file from another tool), all the symbols are
-- @object.

-- | Keyword of the marker of a function symbol.
-- See Note [LLVM function symbols]
function_symbol_keyword :: String
function_symbol_keyword = "ghc_function_symbol"

-- | The module-level assembly line that marks a function symbol, for the
-- LLVM IR. See Note [LLVM function symbols]
llvmFunctionSymbolMarker :: IsLine doc => FastString -> doc
llvmFunctionSymbolMarker name =
  text "module asm \"#" <+> text function_symbol_keyword <+> ftext name <> char '"'

-- | Parse a marker line in the output of llc: return the name of the
-- function symbol. See Note [LLVM function symbols]
parse_function_symbol_marker :: B.ByteString -> Maybe B.ByteString
parse_function_symbol_marker l = do
  let l1 = B.dropWhile is_space l
  -- An explicit chain, not firstJusts: this runs on each line of assembly.
  l2 <- B.stripPrefix (B.pack "#") l1
    <|> B.stripPrefix (B.pack "//") l1
    <|> B.stripPrefix (B.pack "@") l1
  l3 <- B.stripPrefix (B.pack function_symbol_keyword) (B.dropWhile is_space l2)
  let name = B.takeWhile (not . is_space) (B.dropWhile is_space l3)
  if B.null name then Nothing else Just name

-- | Whitespace in a line of assembly. '\r' is for files with CRLF line ends.
is_space :: Char -> Bool
is_space c = c == ' ' || c == '\t' || c == '\r'

-- | Read in assembly file and process
llvmFixupAsm :: Platform -> FilePath -> FilePath -> IO ()
llvmFixupAsm platform f1 f2 = {-# SCC "llvm_mangler" #-}
  withBinaryFile f1 ReadMode $ \r -> withBinaryFile f2 WriteMode $ \w -> do
      go r w Set.empty
      hClose r
      hClose w
      return ()
  where
    -- funs: the function symbols, see Note [LLVM function symbols]
    go :: Handle -> Handle -> Set.Set B.ByteString -> IO ()
    go r w funs = do
      e_l <- try $ B.hGetLine r ::IO (Either IOError B.ByteString)
      case e_l of
        Right l
          | Just fun <- parse_function_symbol_marker l
          -> go r w (Set.insert fun funs)
          | otherwise
          -> do B.hPutStrLn w (rewriteLine platform (rewrites funs) l)
                go r w funs
        Left _  -> return ()

-- | These are the rewrites that the mangler will perform
rewrites :: Set.Set B.ByteString -> [Rewrite]
rewrites funs = [rewriteSymType funs, rewriteCall, rewriteJump]

type Rewrite = Platform -> B.ByteString -> Maybe B.ByteString

-- | Rewrite a line of assembly source with the given rewrites,
-- taking the first rewrite that applies.
rewriteLine :: Platform -> [Rewrite] -> B.ByteString -> B.ByteString
rewriteLine platform rewrites l
  -- We disable .subsections_via_symbols on darwin and ios, as the llvm code
  -- gen uses prefix data for the info table.  This however does not prevent
  -- llvm from generating .subsections_via_symbols, which in turn with
  -- -dead_strip, strips the info tables, and therefore breaks ghc.
  | isSubsectionsViaSymbols l =
    (B.pack "## no .subsection_via_symbols for ghc. We need our info tables!")
  | otherwise =
    case firstJust $ map (\rewrite -> rewrite platform rest) rewrites of
      Nothing        -> l
      Just rewritten -> B.concat $ [symbol, B.pack "\t", rewritten]
  where
    isSubsectionsViaSymbols = B.isPrefixOf (B.pack ".subsections_via_symbols")

    (symbol, rest) = splitLine l

    firstJust :: [Maybe a] -> Maybe a
    firstJust (Just x:_) = Just x
    firstJust []         = Nothing
    firstJust (_:rest)   = firstJust rest

-- | This rewrites the @.type@ directives of function symbols to \@object,
-- except for the given function symbols. A linker can redirect a function
-- symbol to the Procedure Linkage Table (PLT). This is bad for some info table
-- labels: we expect the info table directly before the symbol's location.
-- See Note [LLVM function symbols].
rewriteSymType :: Set.Set B.ByteString -> Rewrite
rewriteSymType funs _ l
  | Just args <- B.stripPrefix (B.pack ".type") l
    -- "\tfoo,@function" -> "foo"
  , not (B.takeWhile (/= ',') (B.dropWhile is_space args) `Set.member` funs)
  = Just $ rewrite '@' $ rewrite '%' l
  | otherwise = Nothing
  where
    rewrite :: Char -> B.ByteString -> B.ByteString
    rewrite prefix = replaceOnce funcType objType
      where
        funcType = prefix `B.cons` B.pack "function"
        objType  = prefix `B.cons` B.pack "object"

-- | This rewrites (tail) calls to avoid creating PLT entries for
-- functions on riscv64. The replacement will load the address from the
-- GOT, which is resolved to point to the real address of the function.
rewriteCall :: Rewrite
rewriteCall platform l
  | not isRISCV64 = Nothing
  | isCall l      = Just $ replaceCall "call" "jalr" "ra" l
  | isTail l      = Just $ replaceCall "tail" "jr" "t1" l
  | otherwise     = Nothing
  where
    isRISCV64 = platformArch platform == ArchRISCV64
    isCall = B.isPrefixOf (B.pack "call\t")
    isTail = B.isPrefixOf (B.pack "tail\t")

    replaceCall call jump reg l =
        appendInsn (jump ++ "\t" ++ reg) $ removePlt $
        replaceOnce (B.pack call) (B.pack ("la\t" ++ reg ++ ",")) l
      where
        removePlt = replaceOnce (B.pack "@plt") (B.pack "")
        appendInsn i = (`B.append` B.pack ("\n\t" ++ i))

-- | This rewrites bl and b jump inst to avoid creating PLT entries for
-- functions on loongarch64, because there is no separate call instruction
-- for function calls in loongarch64. Also, this replacement will load
-- the function address from the GOT, which is resolved to point to the
-- real address of the function.
rewriteJump :: Rewrite
rewriteJump platform l
  | not isLoongArch64 = Nothing
  | isBL l            = Just $ replaceJump "bl" "$ra" "$ra" l
  | isB l             = Just $ replaceJump "b" "$zero" "$t0" l
  | otherwise         = Nothing
  where
    isLoongArch64 = platformArch platform == ArchLoongArch64
    isBL = B.isPrefixOf (B.pack "bl\t")
    isB = B.isPrefixOf (B.pack "b\t")

    replaceJump jump rd rj l =
        appendInsn ("jirl" ++ "\t" ++ rd ++ ", " ++ rj ++ ", 0") $ removeBracket $
        replaceOnce (B.pack (jump ++ "\t%plt(")) (B.pack ("la\t" ++ rj ++ ", ")) l
      where
        removeBracket = replaceOnce (B.pack ")") (B.pack "")
        appendInsn i = (`B.append` B.pack ("\n\t" ++ i))

-- | @replaceOnce match replace bs@ replaces the first occurrence of the
-- substring @match@ in @bs@ with @replace@.
replaceOnce :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
replaceOnce matchBS replaceOnceBS = loop
  where
    loop :: B.ByteString -> B.ByteString
    loop cts =
        case B.breakSubstring matchBS cts of
          (hd,tl) | B.null tl -> hd
                  | otherwise -> hd `B.append` replaceOnceBS `B.append`
                                 B.drop (B.length matchBS) tl

-- | This function splits a line of assembly code into the label and the
-- rest of the code.
splitLine :: B.ByteString -> (B.ByteString, B.ByteString)
splitLine l = (symbol, B.dropWhile is_space rest)
  where
    (symbol, rest) = B.span (not . is_space) l
