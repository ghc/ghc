-- c_sigprocmask reports an error with -1 and errno, as sigprocmask does.

import Control.Exception
import Foreign.C.Error
import Foreign.Marshal.Alloc
import Foreign.Ptr
import System.Posix.Internals

main :: IO ()
main = allocaBytes sizeof_sigset_t $ \set -> do
  _ <- c_sigemptyset set
  -- 12345 is not a valid value for how.
  r <- try (throwErrnoIfMinus1_ "sigprocmask" (c_sigprocmask 12345 set nullPtr))
  putStrLn $ case r of
    Left e -> "reported: " ++ show (e :: IOException)
    Right () -> "not reported"
