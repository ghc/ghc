-- | The 'TPipelineClass' and 'MonadUse' classes and associated types
module GHC.Driver.Pipeline.Monad (
  TPipelineClass, MonadUse(..)

  , PipeEnv(..)
  , PipelineOutput(..)
  , EarlyLinkables(..)
  ) where

import GHC.Prelude
import Control.Monad.IO.Class
import qualified Data.Kind as K
import GHC.Driver.Phases
import GHC.Driver.Backend (PipelineOutput(..))
import GHC.Unit.Module.ModIface (ModIface)
import Control.Monad.Catch (MonadMask)

-- The interface that the pipeline monad must implement.
type TPipelineClass (f :: K.Type -> K.Type) (m :: K.Type -> K.Type)
  = (Functor m, MonadIO m, Applicative m, Monad m, MonadMask m, MonadUse f m)

-- | Lift a `f` action into an `m` action.
class MonadUse f m where
  use :: f a -> m a

-- PipeEnv: invariant information passed down through the pipeline
data PipeEnv = PipeEnv {
       stop_phase   :: StopPhase,   -- ^ Stop just after this phase
       src_filename :: String,      -- ^ basename of original input source
       src_basename :: String,      -- ^ basename of original input source
       src_suffix   :: String,      -- ^ its extension
       start_phase  :: Phase,
       output_spec  :: PipelineOutput, -- ^ says where to put the pipeline output
       publish_iface :: Maybe (ModIface -> EarlyLinkables -> IO ())
         -- ^ Called once the final interface is written, before the rest of
         -- the backend runs; 'Nothing' outside of @--make -fearly-interface@.
         -- See Note [Early interfaces in --make] in "GHC.Driver.Make".
  }

-- | Which parts of the home module linkable the rest of the pipeline will
-- produce, known at the point 'publish_iface' is called.
data EarlyLinkables = EarlyLinkables
  { el_bytecode :: !Bool
  , el_object   :: !Bool
  }

