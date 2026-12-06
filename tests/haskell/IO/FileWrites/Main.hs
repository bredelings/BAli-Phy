{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import Compiler.Base (String)
import Control.Monad (return)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO
  ( IO, IOMode(ReadMode), appendFile, hClose, hGetChar, hGetContents', hGetLine,
    hIsClosed, openFile, print, putStrLn, writeFile )

-- Check that the String and Text convenience functions write to their named files rather than stdout.
-- Direct Handle operations do not exercise the convenience functions' choice of destination.
main :: IO ()
main = do
  writeFile "obtained-string.txt" "one"
  appendFile "obtained-string.txt" " two"
  stringHandle <- openFile "obtained-string.txt" ReadMode
  -- Reading the last line without a newline reaches EOF. Closing it should still succeed.
  stringContents <- hGetLine stringHandle
  hClose stringHandle
  putStrLn stringContents

  -- Check closure before inspecting the returned string. Checking its contents alone
  -- would also pass if the file were left open until the caller demanded the result.
  h <- openFile "obtained-string.txt" ReadMode
  _ <- hGetChar h
  rest <- hGetContents' h
  closed <- hIsClosed h
  print closed
  putStrLn rest

  TIO.writeFile "obtained-text.txt" (T.pack "three")
  TIO.appendFile "obtained-text.txt" (T.pack " four")
  textContents <- TIO.readFile "obtained-text.txt"
  TIO.putStrLn textContents
  return ()
