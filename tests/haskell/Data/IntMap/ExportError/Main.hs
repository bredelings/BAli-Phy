{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Compiler.Error (error)
import Compiler.Num (fromInteger)
import qualified Data.IntMap as IntMap
import qualified Data.IntSet as IntSet
import Foreign.IntMap (exportIntMap, exportIntMapToVector, keysSet)
import Foreign.Vector (vector_size)
import System.Environment (getArgs)
import System.IO (IO, print, putStrLn)

-- Both exports must demand the entries even when only the result size is used.
-- Successful exports cannot show whether an error in an unused entry is reported.
main :: IO ()
main = do
    let entries = IntMap.fromList [(1, ()), (2, error "bad map value")]
    args <- getArgs
    case args of
        ["map"] -> print (IntSet.size (keysSet (exportIntMap entries)))
        ["vector"] -> print (vector_size (exportIntMapToVector entries))
        _ -> putStrLn "expected map or vector"
