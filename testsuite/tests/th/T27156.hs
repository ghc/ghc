{-# LANGUAGE TemplateHaskell #-}

import T27156Lib ( intQuoteString )


x :: String
x = $$(intQuoteString)

main :: IO ()
main = print x
