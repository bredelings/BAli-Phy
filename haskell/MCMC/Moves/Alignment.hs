module MCMC.Moves.Alignment where

import MCMC.Types
import Data.IntMap (IntMap)
import Bio.Alignment (PairwiseAlignment)

foreign import vcall RRUU "MCMC:" walkTreeSampleAlignmentsRaw :: Modifiable t -> IntMap PairwiseAlignment -> Sampler -> ContextIndex -> IO ()
walkTreeSampleAlignments tree as = TransitionKernel $ walkTreeSampleAlignmentsRaw tree as

foreign import vcall RUU "MCMC:" walkTreeSampleNNIandARaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
walkTreeSampleNNIandA tree = TransitionKernel $ walkTreeSampleNNIandARaw tree

foreign import vcall RRUU "MCMC:" realignFromTipsRaw :: Modifiable t -> IntMap PairwiseAlignment -> Sampler -> ContextIndex -> IO ()
realignFromTips tree as = TransitionKernel $ realignFromTipsRaw tree as


