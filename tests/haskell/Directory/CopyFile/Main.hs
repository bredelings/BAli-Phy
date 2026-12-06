{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>=))
import System.Directory (copyFile)
import System.IO

-- Exercise replacement through the public API, including an empty replacement.
-- Copying only to new files misses both overwrite failures and stale trailing bytes.
main = do
  writeFile "obtained-new" "new"
  writeFile "obtained-destination" "previous contents"
  copyFile "obtained-new" "obtained-destination"
  readFile' "obtained-destination" >>= print
  writeFile "obtained-new" ""
  copyFile "obtained-new" "obtained-destination"
  readFile' "obtained-destination" >>= print
