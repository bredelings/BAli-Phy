{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import BAliPhy.Run
import BAliPhy.Run.Training (runWithTraining)
import Compiler.Num
import Control.Monad (return)
import Data.Function (($))
import Data.Functor (fmap)
import Data.Ord ((<))
import MCMC (logLikelihood)
import Probability.Distribution.Normal (normal)
import Probability.Logger (makeJSONLogger)
import Probability.Random
import System.IO (IO, stdout)

-- Context logger tests run under a single target. Check that the driver changes an observed
-- density before logging the boundary, even when training ends at the final log entry.
main :: IO ()
main = runWithTraining 1 (ModelRunOptions 1 [] (UseMCMCDirectory ".")) $ do
    training <- inTraining
    observe 0 (normal (if training then 2 else 0) 1)
    let fields = contextFields ["lowerLikelihood" %=! fmap (< (-2)) logLikelihood]
        values = LoggerValues [] fields
    addLogger $ makeJSONLogger stdout values
    return (parameterLogValues values)
