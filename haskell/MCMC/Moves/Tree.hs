module MCMC.Moves.Tree where

import MCMC.Types
import Tree

-- This is "unsafe" because it doesn't update alignments
foreign import bpcall "MCMC:" fnprUnsafeProposalRaw :: Modifiable t -> Int -> ContextIndex -> IO (Log Double)
fnprUnsafeProposal tree branch = Proposal $ fnprUnsafeProposalRaw tree branch

foreign import bpcall "MCMC:" walkTreeSampleNNIRaw :: Modifiable t -> ContextIndex -> IO ()
walkTreeSampleNNI tree = simpleTransitionKernel $ walkTreeSampleNNIRaw tree

foreign import bpcall "MCMC:" walkTreeSampleNNIandBranchLengthsRaw :: Modifiable t -> ContextIndex -> IO ()
walkTreeSampleNNIandBranchLengths tree = simpleTransitionKernel $ walkTreeSampleNNIandBranchLengthsRaw tree

foreign import bpcall "MCMC:" walkTimeTreeSampleNNIandNodeTimesRaw :: Modifiable t -> ContextIndex -> IO ()
walkTimeTreeSampleNNIandNodeTimes tree = simpleTransitionKernel $ walkTimeTreeSampleNNIandNodeTimesRaw tree

foreign import bpcall "MCMC:" walkTreeSampleBranchLengthsRaw :: Modifiable t -> ContextIndex -> IO ()
walkTreeSampleBranchLengths tree = simpleTransitionKernel $ walkTreeSampleBranchLengthsRaw tree                                                             
foreign import bpcall "MCMC:" sampleSPRAllRaw :: Modifiable t -> ContextIndex -> IO ()
sampleSPRAll tree = simpleTransitionKernel $ sampleSPRAllRaw tree

foreign import bpcall "MCMC:" sampleSPRNodesRaw :: Modifiable t -> ContextIndex -> IO ()
sampleSPRNodes tree = simpleTransitionKernel $ sampleSPRNodesRaw tree

foreign import bpcall "MCMC:" sampleSPRFlatRaw :: Modifiable t -> ContextIndex -> IO ()
sampleSPRFlat tree = simpleTransitionKernel $ sampleSPRFlatRaw tree
