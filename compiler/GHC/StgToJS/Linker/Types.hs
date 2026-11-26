{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  GHC.StgToJS.Linker.Types
-- Copyright   :  (c) The University of Glasgow 2001
-- License     :  BSD-style (see the file LICENSE)
--
-- Maintainer  :  Jeffrey Young  <jeffrey.young@iohk.io>
--                Luite Stegeman <luite.stegeman@iohk.io>
--                Sylvain Henry  <sylvain.henry@iohk.io>
--                Josh Meredith  <josh.meredith@iohk.io>
-- Stability   :  experimental
--
-----------------------------------------------------------------------------

module GHC.StgToJS.Linker.Types
  ( JSLinkConfig (..)
  , LinkPlan (..)
  , ArchiveBlockInfoCache (..)
  , ArchiveStamp (..)
  , newArchiveBlockInfoCache
  )
where

import GHC.StgToJS.Object

import GHC.Unit.Types
import GHC.Utils.Outputable (Outputable(..),text,ppr, hang, IsDoc (vcat), IsLine (hcat))

import Data.Map.Strict      (Map)
import Data.Set             (Set)
import qualified Data.Set        as S

import System.IO
import Data.IORef
import Data.Time (UTCTime)

import Prelude

--------------------------------------------------------------------------------
-- Linker Config
--------------------------------------------------------------------------------

data JSLinkConfig = JSLinkConfig
  { lcNoJSExecutables :: !Bool         -- ^ Dont' build JS executables
  , lcNoHsMain        :: !Bool         -- ^ Don't generate Haskell main entry
  , lcNoRts           :: !Bool         -- ^ Don't dump the generated RTS
  , lcNoStats         :: !Bool         -- ^ Disable .stats file generation
  , lcForeignRefs     :: !Bool         -- ^ Dump .frefs (foreign references) files
  , lcCombineAll      :: !Bool         -- ^ Generate all.js (combined js) + wrappers
  , lcForceEmccRts    :: !Bool
      -- ^ Force the link with the emcc rts. Use this if you plan to dynamically
      -- load wasm modules made from C files (e.g. in iserv).
  , lcLinkCsources    :: !Bool
      -- ^ Link C sources (compiled to JS/Wasm) with Haskell code compiled to
      -- JS. This implies the use of the Emscripten RTS to load this code.
  }

data LinkPlan = LinkPlan
  { lkp_block_info :: !(Map Module LocatedBlockInfo)
      -- ^ Block information. Strict: see Note [Strict LinkPlan fields]

  , lkp_dep_blocks :: !(Set BlockRef)
      -- ^ Blocks to link

  , lkp_archives   :: !(Set FilePath)
      -- ^ Archives to load JS and Cc sources from (JS code corresponding to
      -- Haskell code is handled with blocks above)

  , lkp_objs_js   :: !(Set FilePath)
      -- ^ JS objects to link

  , lkp_objs_cc   :: !(Set FilePath)
      -- ^ Cc objects to link
  }

-- Note [Strict LinkPlan fields]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The JS interpreter keeps the total LinkPlan of what it has linked so far
-- (jsLinkState). Each new link (e.g. one per TH splice) sets it to
--
--   total = incrementLinkPlan old new
--     lkp_block_info total = M.union (lkp_block_info old) (lkp_block_info new)
--
-- Nothing reads lkp_block_info of the total. If the field is lazy, the
-- thunk is never forced and it keeps every block info map ever loaded
-- alive. Each map holds the block info of all the dependency archives, thus
-- memory grows linearly with the number of splices (#28190: 9 GB of live
-- data for 301 splices). The strict field forces the union: M.union is
-- left-biased, so the new map can then be collected.

-- | Block info of each archive with the stamp of the archive, cached across
-- links.
-- See Note [Archive block info cache] in GHC.StgToJS.Linker.Linker
newtype ArchiveBlockInfoCache = ArchiveBlockInfoCache
  { archiveBlockInfos :: IORef (Map FilePath (ArchiveStamp, [LocatedBlockInfo])) }

-- | Modification time and size of an archive file.
-- See Note [Archive block info cache] in GHC.StgToJS.Linker.Linker
data ArchiveStamp = ArchiveStamp !UTCTime !Integer
  deriving (Eq)

newArchiveBlockInfoCache :: IO ArchiveBlockInfoCache
newArchiveBlockInfoCache = ArchiveBlockInfoCache <$> newIORef mempty

instance Outputable LinkPlan where
  ppr s = hang (text "LinkPlan") 2 $ vcat
            -- Hidden because it's too verbose and it's not really part of the
            -- plan, just meta info used to retrieve actual block contents
            -- [ hcat [ text "Block info: ", ppr (lkp_block_info s)]
            [ hcat [ text "Blocks: ", ppr (S.size (lkp_dep_blocks s))]
            , hang (text "Archives:") 2 (vcat (fmap text (S.toList (lkp_archives s))))
            , hang (text "Extra JS objects:") 2 (vcat (fmap text (S.toList (lkp_objs_js s))))
            , hang (text "Extra Cc objects:") 2 (vcat (fmap text (S.toList (lkp_objs_cc s))))
            ]
