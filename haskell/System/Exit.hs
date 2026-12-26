{-# LANGUAGE NoImplicitPrelude #-}
module System.Exit (ExitCode(..), exitWith, exitSuccess, exitFailure) where

import Compiler.Error (error)
import Compiler.IO
import Data.Eq
import Data.Ord
import Text.Read
import Text.Show

data ExitCode = ExitSuccess | ExitFailure Int
    deriving (Eq, Ord, Read, Show)

foreign import vcall @U "Environment:" exitWithRaw :: Int -> IO a

exitWith :: ExitCode -> IO a
exitWith code = exitWithRaw (status code)
    where
      status ExitSuccess = 0#
      status (ExitFailure n)
          | n == 0#   = error "exitWith: invalid argument (ExitFailure 0)"
          | otherwise = n

exitSuccess :: IO a
exitSuccess = exitWith ExitSuccess

exitFailure :: IO a
exitFailure = exitWith (ExitFailure 1#)
