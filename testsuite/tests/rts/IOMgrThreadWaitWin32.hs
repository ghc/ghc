-- No Windows I/O manager implements waitRead#/waitWrite#, so on Windows
-- GHC.Conc.threadWaitRead and threadWaitWrite must raise an exception that the
-- caller can catch, rather than reach the primop, which aborts the RTS.
-- The STM variants must raise it too, rather than fork a thread that does.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (void)
import GHC.Conc (threadWaitRead, threadWaitWrite, threadWaitReadSTM, threadWaitWriteSTM)

main :: IO ()
main = do
  check "threadWaitRead"     (threadWaitRead 0)
  check "threadWaitWrite"    (threadWaitWrite 1)
  check "threadWaitReadSTM"  (void (threadWaitReadSTM 0))
  check "threadWaitWriteSTM" (void (threadWaitWriteSTM 1))

check :: String -> IO () -> IO ()
check name act = do
  r <- try act :: IO (Either SomeException ())
  putStrLn (name ++ ": " ++ either (const "exception") (const "returned") r)
