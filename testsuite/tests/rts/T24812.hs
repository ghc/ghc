{-# OPTIONS_GHC -finfo-table-map -forig-thunk-info #-}

import Control.Exception.Backtrace
  (BacktraceMechanism(IPEBacktrace), setBacktraceMechanismState)

throwsError :: Int
throwsError = error "uncaughtError"
{-# NOINLINE throwsError #-}

main :: IO ()
main = do
  setBacktraceMechanismState IPEBacktrace True
  print throwsError
