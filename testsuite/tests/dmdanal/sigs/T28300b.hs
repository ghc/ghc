-- #28300, item 3, as it shows up in Control.Monad.Catch:
--    instance MonadThrow STM where throwM = throwSTM
-- That gave a "tidyTopIdInfo" warning when building the exceptions package.
--
-- g = f is really  g = \d. f ($fExceptionExceptionWithContext d),
-- and the dictionary application is not cheap.  So arityType gives
-- g an expensive lambda before the dead end, and safeArityType used to trim
-- it, giving g arity 1 and no divergence; but exprBotStrictness_maybe saw
-- divergence after 3 args, hence the warning.  Now g gets arity 3 and a
-- bottoming signature.  See Note [Eta expansion of bottoming functions]
-- in GHC.Core.Opt.Arity.
module T28300b where

import Control.Exception (Exception, ExceptionWithContext)
import GHC.Conc (STM, throwSTM)

f :: Exception e => e -> STM a
f = throwSTM
{-# NOINLINE f #-}

g :: Exception e => ExceptionWithContext e -> STM a
g = f
