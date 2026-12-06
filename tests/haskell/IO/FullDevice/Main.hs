{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Control.Monad ((>>))
import Data.List (replicate)
import System.Environment (getArgs)
import System.IO

-- ReadWriteMode requires an existing device. The marker distinguishes a failed write
-- from a failure to open the device, since both terminate the program with status 1.
tryOutput open action = do
    h <- open "/dev/full" ReadWriteMode
    putStrLn "opened /dev/full"
    action h

-- A disk-full error must stop the program even if buffering delays it until flush or close.
-- Ordinary file tests only exercise successful writes.
main :: IO ()
main = do
    args <- getArgs
    case args of
        ["write"] -> tryOutput openFile (\h -> hPutStr h (replicate 65536 'x'))
        ["flush"] -> tryOutput openFile (\h -> hPutChar h 'x' >> hFlush h)
        ["close"] -> tryOutput openBinaryFile (\h -> hPutStr h "x" >> hClose h)
        _ -> putStrLn "expected write, flush, or close"
