module GHC.Linker.Finder
    ( findObjectLinkableMaybe
    , findObjectLinkableLazy
    , findByteCodeLinkableLazy
    , mkObjectLinkable
    ) where

import GHC.Prelude

import GHC.Unit.Module (Module, ModLocation (..), ml_obj_file, ml_bytecode_file)
import GHC.Linker.Types
import GHC.Driver.Env
import GHC.Utils.Fingerprint
import System.IO.Unsafe (unsafeInterleaveIO)
import GHC.Data.OsPath
import qualified GHC.ByteCode.Serialize as ByteCode
import qualified Data.List.NonEmpty as NE

findObjectLinkableMaybe ::
  Module ->
  ModLocation ->
  IO (Maybe Linkable)
findObjectLinkableMaybe mod locn = do
  let obj_fn = ml_obj_file locn
  exists <- doesFileExist (ml_obj_file_ospath locn)
  if not exists
    then return Nothing
    else do
      obj_hash <- getFileHash obj_fn
      return (Just (mkObjectLinkable mod obj_fn obj_hash))

findObjectLinkableLazy ::
  Module ->
  ModLocation ->
  IO (Maybe Linkable)
findObjectLinkableLazy mod locn = do
  let obj_fn = ml_obj_file locn
  exists <- doesFileExist (ml_obj_file_ospath locn)
  if exists
    then do
      hash <- unsafeInterleaveIO (getFileHash obj_fn)
      pure (Just (mkObjectLinkable mod obj_fn hash))
    else do
      pure Nothing

findByteCodeLinkableLazy ::
  HscEnv ->
  Module ->
  ModLocation ->
  IO (Maybe (LinkableWith ModuleByteCode))
findByteCodeLinkableLazy hsc_env mod loc =
  ByteCode.readBinByteCodeHash fn >>= \case
    Nothing   -> pure Nothing
    Just hash -> do
      bco <- unsafeInterleaveIO $ do
        ByteCode.readBinByteCode hsc_env fn
      pure (Just (Linkable hash mod bco))
  where
  fn = ml_bytecode_file loc

mkObjectLinkable :: Module -> FilePath -> Fingerprint -> Linkable
mkObjectLinkable mod obj_fn obj_hash =
  Linkable obj_hash mod (NE.singleton (DotO obj_fn ModuleObject))
  -- We used to look for _stub.o files here, but that was a bug (#706)
  -- Now GHC merges the stub.o into the main .o (#3687)
