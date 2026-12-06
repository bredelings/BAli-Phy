{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>=))
import System.IO

-- Query buffered output and a handle positioned inside a file. Reading the file back catches
-- a size query that moved the cursor, or a relative seek applied to both sides of a filebuf.
main = do
  h <- openBinaryFile "obtained-position.txt" WriteMode
  hPutStr h "abcd"
  hFileSize h >>= print
  hSeek h AbsoluteSeek 1
  hFileSize h >>= print
  hPutChar h 'X'
  hClose h
  r <- openBinaryFile "obtained-position.txt" ReadWriteMode
  hGetLine r >>= putStrLn
  hSeek r AbsoluteSeek 0
  hSeek r RelativeSeek 1
  hTell r >>= print
  hGetChar r >>= print
  hClose r
