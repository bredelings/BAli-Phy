module BAliPhy.Run.Training (runWithTraining) where

import BAliPhy.Run
import Data.JSON (Object)
import MCMC
import MCMC.Moves.Context (setAtomicModifiableValueInContext)
import Probability.Random

foreign import bpcall "MCMC:" runIterationRange :: Int -> Int -> Bool -> ContextIndex -> IO ()

-- Clear the training flag after n iterations, before logging the resulting state.
runWithTraining :: Int -> ModelRunOptions -> Random Object -> IO ()
runWithTraining n options model
    | runMode options == TestMode = do
        context <- makeMCMCState model
        printInitialModel (logFormats options) context
    | otherwise = do
        let training = modifiable (n > 0)
            end = iterations options
        context <- makeModel (runMCMCStrictWithTraining training 1.0 model)
        putStrLn $ "Training iterations requested: " ++ show n
        if end < n then runMCMC end context
        else do
            runIterationRange 0 n False context
            setAtomicModifiableValueInContext training False context
            runIterationRange n end True context
