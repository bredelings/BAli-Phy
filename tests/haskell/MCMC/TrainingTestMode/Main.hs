{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import BAliPhy.Run
import BAliPhy.Run.Training (runWithTraining)
import Compiler.Num
import Control.Monad (return)
import Data.Function (($))
import Data.JSON (toJSON)
import Probability.Random (inTraining)
import System.IO (IO)

-- Test mode should inspect the ordinary model even when training was requested.
-- The flag distinguishes the two modes even for a state where the cap leaves the density unchanged.
main :: IO ()
main = runWithTraining 10 (ModelRunOptions 1 [JSON] TestMode) $ do
    training <- inTraining
    return [("inTraining", toJSON training)]
