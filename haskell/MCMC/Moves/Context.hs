module MCMC.Moves.Context where

import MCMC.Types

foreign import vcall @U "MCMC:" copyContext :: ContextIndex -> IO ContextIndex

foreign import vcall @U "MCMC:" releaseContext :: ContextIndex -> IO ()

foreign import vcall @U "MCMC:" switchToContext :: ContextIndex -> ContextIndex -> IO ()

foreign import vcall RU "MCMC:" getAtomicModifiableValueInContext :: Modifiable a -> ContextIndex -> IO a

foreign import vcall RUU "MCMC:" setAtomicModifiableValueInContext :: Modifiable a -> a -> ContextIndex -> IO ()

