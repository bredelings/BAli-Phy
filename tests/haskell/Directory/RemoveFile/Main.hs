{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>=))
import System.Directory (doesPathExist, removeFile)
import System.IO

-- Both calls use the public one-path interface. Only the second should fail,
-- which distinguishes successful removal from silently ignoring a missing entry.
main = do
  writeFile "obtained-remove" ""
  removeFile "obtained-remove"
  doesPathExist "obtained-remove" >>= print
  removeFile "obtained-remove"
