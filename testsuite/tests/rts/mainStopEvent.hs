import Control.Concurrent (myThreadId)
import GHC.Conc (labelThread)

main :: IO ()
-- Just ensure we can reliably find the thread by the label
main = myThreadId >>= \t -> labelThread t "main"
