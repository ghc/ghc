import Control.Exception (ErrorCall, try)
import GHC.IO.Device (IODevice(..), RawIO(..))
import GHC.IO.Buffer (newByteBuffer)
import GHC.IO.BufferedIO (BufferedIO(..), readBuf)
import GHC.IO.Handle (mkFileHandle)
import System.IO

main :: IO ()
main = do
  h <- mkTestHandle
  _ :: Either ErrorCall String <- try (hGetContents' h)
  closed <- hIsClosed h
  if closed then return () else error "Not closed"

mkTestHandle :: IO Handle
mkTestHandle = mkFileHandle FakeDevice "fake_device" ReadMode Nothing noNewlineTranslation

data FakeDevice = FakeDevice

instance IODevice FakeDevice where
  ready = undefined
  close = undefined
  devType = undefined

instance RawIO FakeDevice where
  read = undefined
  readNonBlocking = undefined
  write = undefined
  writeNonBlocking = undefined

instance BufferedIO FakeDevice where
  newBuffer _ = newByteBuffer 1
  fillReadBuffer = readBuf
  fillReadBuffer0 = undefined
  flushWriteBuffer = undefined
  flushWriteBuffer0 = undefined
