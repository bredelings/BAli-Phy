{-# LANGUAGE NoImplicitPrelude #-}
module Main where

import Compiler.Floating (log)
import Compiler.Fractional
import Compiler.Num
import Control.Monad (return)
import Data.Function (($))
import Data.List (map)
import Data.OldList (replicate)
import Data.Ord ((<))
import qualified Data.Vector.Unboxed as U
import MCMC (condLogOdds, condLogOddsValues, condPr, runMCMC)
import MCMC.Types (simpleTransitionKernel, runContextAction)
import Probability.Distribution.List (iid)
import Probability.Distribution.Uniform (uniform)
import Probability.Random (addMove, condition, makeMCMCState, modifiable, prior)
import System.IO (IO, putStrLn)
import Text.Show (show)

-- Report conditional probabilities for dimension changes, an impossible state, and a constant selector.
report dimensionSelector restrictedSelector = simpleTransitionKernel (\context -> do
  dimensionLogOdds <- runContextAction (condLogOddsValues dimensionSelector 3) context
  restrictedLogOdds <- runContextAction (condLogOddsValues restrictedSelector 3) context
  fixedLogOdds <- runContextAction (condLogOdds (1 :: Int) 1 3) context
  dimensionProb <- runContextAction (condPr dimensionSelector 1 3) context
  restrictedProb <- runContextAction (condPr restrictedSelector 2 3) context
  fixedProb <- runContextAction (condPr (1 :: Int) 1 3) context
  let equalMassOdds x = abs (x - log (1/2)) < 1e-14
  putStrLn (show (map equalMassOdds (U.toList dimensionLogOdds), U.toList restrictedLogOdds, fixedLogOdds))
  putStrLn (show (abs (dimensionProb - 1/3) < 1e-14, restrictedProb, fixedProb)))

-- Give all dimension-changing states equal mass and make the third restricted state impossible.
model = do
  let dimensionSelector = modifiable (0 :: Int)
      restrictedSelector = modifiable (0 :: Int)
  _ <- prior $ iid dimensionSelector (uniform 0 1)
  condition (restrictedSelector < 2)
  addMove 1 (report dimensionSelector restrictedSelector)
  return []

main :: IO ()
main = do
  mcmcState <- makeMCMCState model
  runMCMC 1 mcmcState
