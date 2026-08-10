{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module GHCi.StaticPtrTable ( sptAddEntry, sptRemoveEntry ) where

import Prelude -- See note [Why do we import Prelude here?]
import Data.Word
import Foreign
import GHC.Fingerprint
import GHCi.RemoteTypes

-- | Used by GHCi to add an SPT entry for a set of interactive bindings.
sptAddEntry :: Fingerprint -> HValue -> IO ()
sptAddEntry (Fingerprint a b) (HValue x) = do
    -- The entry and its key (fingerprint) live in one block, entry first, so
    -- that the key is freed with the entry when 'sptRemoveEntry' removes it.
    sptr <- newStablePtr x
    ent_ptr <- mallocBytes (key_offset + 2 * sizeOf a)
    poke ent_ptr (castStablePtrToPtr sptr)
    let fpr_ptr = ent_ptr `plusPtr` key_offset
    pokeArray fpr_ptr [a,b]
    spt_insert_stableptr fpr_ptr ent_ptr
  where
    key_offset = max (sizeOf (undefined :: Ptr ())) (alignment a)

foreign import ccall "hs_spt_insert_stableptr"
    spt_insert_stableptr :: Ptr Word64 -> Ptr (Ptr ()) -> IO ()

sptRemoveEntry :: Fingerprint -> IO ()
sptRemoveEntry (Fingerprint a b) = withArray [a,b] spt_remove

foreign import ccall "hs_spt_remove"
    spt_remove :: Ptr Word64 -> IO ()
