import Language.Haskell.TH.Syntax

main = print $(lift "Hello World")
