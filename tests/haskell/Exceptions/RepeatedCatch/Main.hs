{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Compiler.Base (seq)
import Compiler.Num
import Data.Exception
import System.IO (IO, print, putStrLn)

bad :: Int
bad = throw (IOException "boom")

handle message _ = putStrLn message

-- Check that ordinary IO can catch the same exception twice; distinct markers verify both catches.
main = do
  catch (print bad) (handle "first caught")
  catch (print bad) (handle "second caught")
  -- The direct catches cannot detect seq skipping an inline e-op and its exception.
  -- This case becomes redundant if scrutinees always occupy their own registers.
  catch ((bad + 1) `seq` putStrLn "skipped") (handle "addition caught")
