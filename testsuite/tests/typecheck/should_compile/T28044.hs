{-# LANGUAGE DataKinds #-}

module T28044 where

import T28044a

use :: N "abc" -> N "abc"
use = fromF
