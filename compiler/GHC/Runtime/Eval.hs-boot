

module GHC.Runtime.Eval where


import GHC.Unit ( Module )
import Data.Either
import GHC.Driver.Env.Types ( HscEnv )
import GHC.Prelude ( IO, String )
import GHC.Types.Name.Reader ( GlobalRdrEnv )

mkTopLevEnv :: HscEnv -> Module -> IO (Either String GlobalRdrEnv)
