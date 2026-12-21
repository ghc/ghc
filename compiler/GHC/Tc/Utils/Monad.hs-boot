
module GHC.Tc.Utils.Monad where

import GHC.Driver.Env.Types ( HscEnv )
import GHC.Tc.Types ( TcRnIf )

getTopEnv :: TcRnIf gbl lcl HscEnv
setTopEnv :: HscEnv -> TcRnIf gbl lcl ()
