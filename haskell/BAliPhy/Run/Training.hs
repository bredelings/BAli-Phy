module BAliPhy.Run.Training (runWithTraining, runWithTrainingTo) where

import BAliPhy.Run
import Data.JSON (Object)
import MCMC
import MCMC.Moves.Context (setAtomicModifiableValueInContext)
import Probability.Random

-- Clear the training flag after n iterations, before logging the resulting state.
runWithTraining :: Int -> ModelRunOptions -> Random Object -> IO ()
runWithTraining = runWithTrainingTo Nothing

-- Use the caller's output directory for both ranges of the same chain.
runWithTrainingTo :: Maybe FilePath -> Int -> ModelRunOptions -> Random Object -> IO ()
runWithTrainingTo destination n options model
    | runMode options == TestMode = do
        context <- makeMCMCState model
        printInitialModel (logFormats options) context
    | otherwise = do
        let training = modifiable (n > 0)
            end = iterations options
        context <- makeModel (runMCMCStrictWithTraining training 1.0 model)
        putStrLn $ "Training iterations requested: " ++ show n
        sampler <- createSampler destination
        if end < n then runMCMCWith sampler end context
        else do
            runIterationRange sampler 0 n False context
            setAtomicModifiableValueInContext training False context
            runIterationRange sampler n end True context
