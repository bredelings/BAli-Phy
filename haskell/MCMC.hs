module MCMC (module MCMC,
             module MCMC.Types,
             module MCMC.Moves,
             module MCMC.Loggers)
where

import MCMC.Types
import MCMC.Moves    
import MCMC.Loggers
    
foreign import bpcall "MCMC:" createSampler :: IO Sampler
foreign import bpcall "MCMC:" runIterationRange :: Sampler -> Int -> Int -> Bool -> ContextIndex -> IO ()

runMCMCWith :: Sampler -> Int -> ContextIndex -> IO ()
runMCMCWith sampler end = runIterationRange sampler 0 end True

runMCMC :: Int -> ContextIndex -> IO ()
runMCMC end context = do
    sampler <- createSampler
    runMCMCWith sampler end context

