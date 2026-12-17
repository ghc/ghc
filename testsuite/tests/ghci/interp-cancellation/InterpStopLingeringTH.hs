{-# LANGUAGE TemplateHaskell #-}
module InterpStopLingeringTH where

-- The splice starts the external interpreter.
$(return [])
