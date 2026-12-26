module MCMC (module MCMC,
             module MCMC.Types,
             module MCMC.Moves,
             module MCMC.Loggers)
where

import MCMC.Types
import MCMC.Moves    
import MCMC.Loggers
    
foreign import vcall @U "MCMC:" createSamplerRaw :: CPPString -> IO Sampler

createSampler :: Maybe FilePath -> IO Sampler
createSampler destination = createSamplerRaw (list_to_string (maybe "" id destination))

foreign import vcall @U "MCMC:" runIterationRange :: Sampler -> Int -> Int -> Bool -> ContextIndex -> IO ()

runMCMCWith :: Sampler -> Int -> ContextIndex -> IO ()
runMCMCWith sampler end = runIterationRange sampler 0 end True

runMCMC :: Int -> ContextIndex -> IO ()
runMCMC = runMCMCTo Nothing

-- A custom program may omit the report path when it has no analysis directory.
runMCMCTo :: Maybe FilePath -> Int -> ContextIndex -> IO ()
runMCMCTo destination end context = do
    sampler <- createSampler destination
    runMCMCWith sampler end context

