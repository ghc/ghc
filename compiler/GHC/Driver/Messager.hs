module GHC.Driver.Messager
  ( Messager(..)
  , reportMessagerDone
  , noopMsg
  , oneShotMsg
  , batchMsg
  , batchMultiMsg
  , showModuleIndex
  -- * Backpack
  , backpackProgressMsg
  , mkBackpackMsg
  ) where

import GHC.Prelude
import GHC.Driver.Env
import GHC.Unit.Module.Graph
import GHC.Iface.Recomp
import GHC.Utils.Logger
import GHC.Utils.Outputable
import GHC.Utils.Error
import GHC.Unit.State
import GHC.Driver.DynFlags (verbosity)
import GHC.Unit.Module.ModIface (ModIface)
import Control.Monad.IO.Class (MonadIO, liftIO)
import System.Mem (getAllocationCounter)
import Data.Time (getCurrentTime)

data Messager =
  Messager
  { messageStart :: !(Maybe (StartMessage (IO ())))
  , messageDone :: !(Maybe (DoneMessage (IO ())))
  }

type StartMessage a = HscEnv -> (Int,Int) -> RecompileRequired -> ModuleGraphNode -> a
type DoneMessage a = HscEnv -> (Int,Int) -> ModuleGraphNode -> ModIface -> a

reportMessagerDone :: (MonadIO m, Monad m) => Messager -> HscEnv -> (Int, Int) -> ModuleGraphNode -> (a -> ModIface) -> m a -> m a
reportMessagerDone (Messager {messageDone = Just messageDone}) hsc_env progress node getIface k = do
  alloc0 <- liftIO getAllocationCounter
  -- TODO: elapsed
  start <- liftIO getCurrentTime
  r <- k
  end <- liftIO getCurrentTime
  alloc1 <- liftIO getAllocationCounter
  liftIO $ messageDone hsc_env progress node (getIface r)
  pure r

--------------------------------------------------------------
-- Progress displayers.
--------------------------------------------------------------

noopMsg :: Messager
noopMsg = Messager Nothing Nothing

oneShotMsg :: Messager
oneShotMsg = noopMsg { messageStart = Just messageStart }
  where
    messageStart hsc_env _ recomp _ =
      case recomp of
          UpToDate -> compilationProgressMsg (hsc_logger hsc_env) $ text "compilation IS NOT required"
          NeedsRecompile _ -> return ()

batchMsg :: Messager
batchMsg = noopMsg { messageStart = Just $ batchMsgWith (\_ _ _ _ -> empty) }

batchMultiMsg :: Messager
batchMultiMsg = noopMsg { messageStart = Just $ batchMsgWith (\_ _ _ node -> brackets (ppr (mgNodeUnitId node))) }

batchMsgWith :: StartMessage SDoc -> StartMessage (IO ())
batchMsgWith extra hsc_env_start mod_index recomp node =
      case recomp of
        UpToDate
          | logVerbAtLeast logger 2 -> showMsg (text "Skipping") empty
          | otherwise -> return ()
        NeedsRecompile reason0 -> showMsg (text herald) $ case reason0 of
          MustCompile            -> empty
          (RecompBecause reason) -> text " [" <> pprWithUnitState state (ppr reason) <> text "]"
    where
        herald = case node of
                    LinkNode {} -> "Linking"
                    InstantiationNode {} -> "Instantiating"
                    ModuleNode {} -> "Compiling"
                    UnitNode {} -> "Loading"
        hsc_env = hscSetActiveUnitId (mgNodeUnitId node) hsc_env_start
        dflags = hsc_dflags hsc_env
        logger = hsc_logger hsc_env
        state  = hsc_units hsc_env
        showMsg msg reason =
            compilationProgressMsg logger $
            (showModuleIndex mod_index <>
            msg <+> showModMsg dflags node)
                <> extra hsc_env mod_index recomp node
                <> reason

{- **********************************************************************
%*                                                                      *
        Progress Messages: Module i of n
%*                                                                      *
%********************************************************************* -}

showModuleIndex :: (Int, Int) -> SDoc
showModuleIndex (i,n) = text "[" <> pad <> int i <> text " of " <> int n <> text "] "
  where
    -- compute the length of x > 0 in base 10
    len x = ceiling (logBase 10 (fromIntegral x+1) :: Float)
    pad = text (replicate (len n - len i) ' ') -- TODO: use GHC.Utils.Ppr.RStr

-- | Print a compilation progress message, but with indentation according
-- to @level@ (for nested compilation).
backpackProgressMsg :: Int -> Logger -> SDoc -> IO ()
backpackProgressMsg level logger msg =
    compilationProgressMsg logger $ text (replicate (level * 2) ' ') -- TODO: use GHC.Utils.Ppr.RStr
                                    <> msg
-- | Creates a 'Messager' for Backpack compilation; this is basically
-- a carbon copy of 'batchMsg' but calling 'backpackProgressMsg', which
-- handles indentation.
mkBackpackMsg :: Int -> Messager
mkBackpackMsg level = noopMsg {messageStart = Just $ mkBackpackMsg' level}

mkBackpackMsg' :: Int -> StartMessage (IO ())
mkBackpackMsg' level = \hsc_env mod_index recomp node ->
      let dflags = hsc_dflags hsc_env
          logger = hsc_logger hsc_env
          state = hsc_units hsc_env
          showMsg msg reason =
            backpackProgressMsg level logger $ pprWithUnitState state $
                showModuleIndex mod_index <>
                msg <> showModMsg dflags node
                    <> reason
      in case node of
        InstantiationNode _ _ ->
          case recomp of
            UpToDate
              | verbosity (hsc_dflags hsc_env) >= 2 -> showMsg (text "Skipping  ") empty
              | otherwise -> return ()
            NeedsRecompile reason0 -> showMsg (text "Instantiating ") $ case reason0 of
              MustCompile -> empty
              RecompBecause reason -> text " [" <> pprWithUnitState state (ppr reason) <> text "]"
        ModuleNode {} ->
          case recomp of
            UpToDate
              | verbosity (hsc_dflags hsc_env) >= 2 -> showMsg (text "Skipping  ") empty
              | otherwise -> return ()
            NeedsRecompile reason0 -> showMsg (text "Compiling ") $ case reason0 of
              MustCompile -> empty
              RecompBecause reason -> text " [" <> pprWithUnitState state (ppr reason) <> text "]"
        LinkNode _ _ -> showMsg (text "Linking ")  empty
        UnitNode {} -> showMsg (text "Package ") empty
