{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>=))
import System.IO

-- A blank line and an unterminated last line both succeed. Only the next read fails.
-- Successful reads alone cannot detect a reader that returns empty lines forever at EOF.
main = do
  h <- openFile "lines.txt" ReadMode
  hGetLine h >>= print
  hGetLine h >>= print
  hGetLine h >>= print
