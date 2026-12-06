{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>=))
import System.Directory (copyFile)
import System.IO

-- Release the read handle before the next copy. An open reader can prevent replacement on Windows.
readBack = do
  h <- openFile "obtained-destination" ReadMode
  hGetContents' h >>= print
  hClose h

-- Exercise replacement through the public API, including an empty replacement.
-- Copying only to new files misses both overwrite failures and stale trailing bytes.
main = do
  writeFile "obtained-new" "new"
  writeFile "obtained-destination" "previous contents"
  copyFile "obtained-new" "obtained-destination"
  readBack
  writeFile "obtained-new" ""
  copyFile "obtained-new" "obtained-destination"
  readBack
