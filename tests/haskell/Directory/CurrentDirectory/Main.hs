{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad (return)
import Data.Eq ((==))
import Data.Bool (Bool(False))
import Data.Function (($))
import qualified Data.Exception as E
import System.Directory
import System.IO

-- Nest directory changes around ordinary IO. The inner exception and the outer normal return
-- must each restore the caller's directory, even when the caller ignores its lazy result.
main = do
  original <- getCurrentDirectory
  createDirectoryIfMissing False "obtained-subdir"
  withCurrentDirectory "obtained-subdir" $ do
    writeFile "marker" ""
    here <- getCurrentDirectory
    print (here == original)
    E.catch (withCurrentDirectory ".." (E.throw (E.IOException "stop")))
            (\_ -> return ())
    restored <- getCurrentDirectory
    print (restored == here)
    return (E.throw (E.IOException "unused"))
  restored <- getCurrentDirectory
  print (restored == original)
  doesPathExist "obtained-subdir/marker" >>= print
