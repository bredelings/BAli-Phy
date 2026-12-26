module MCMC.Moves.Tree where

import MCMC.Types
import Tree

-- This is "unsafe" because it doesn't update alignments
foreign import vcall RUU "MCMC:" fnprUnsafeProposalRaw :: Modifiable t -> Int -> ContextIndex -> IO (Log Double)
fnprUnsafeProposal tree branch = Proposal $ fnprUnsafeProposalRaw tree branch

foreign import vcall RUU "MCMC:" walkTreeSampleNNIRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
walkTreeSampleNNI tree = TransitionKernel $ walkTreeSampleNNIRaw tree

foreign import vcall RUU "MCMC:" walkTreeSampleNNIandBranchLengthsRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
walkTreeSampleNNIandBranchLengths tree = TransitionKernel $ walkTreeSampleNNIandBranchLengthsRaw tree

foreign import vcall RUU "MCMC:" walkTimeTreeSampleNNIandNodeTimesRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
walkTimeTreeSampleNNIandNodeTimes tree = TransitionKernel $ walkTimeTreeSampleNNIandNodeTimesRaw tree

foreign import vcall RUU "MCMC:" walkTreeSampleBranchLengthsRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
walkTreeSampleBranchLengths tree = TransitionKernel $ walkTreeSampleBranchLengthsRaw tree                                                             
foreign import vcall RUU "MCMC:" sampleSPRAllRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
sampleSPRAll tree = TransitionKernel $ sampleSPRAllRaw tree

foreign import vcall RUU "MCMC:" sampleSPRNodesRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
sampleSPRNodes tree = TransitionKernel $ sampleSPRNodesRaw tree

foreign import vcall RUU "MCMC:" sampleSPRFlatRaw :: Modifiable t -> Sampler -> ContextIndex -> IO ()
sampleSPRFlat tree = TransitionKernel $ sampleSPRFlatRaw tree
