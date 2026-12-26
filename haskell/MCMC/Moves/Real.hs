module MCMC.Moves.Real where

import MCMC.Types
import MCMC.Moves.MH
import Data.Foldable (toList)

foreign import vcall RRU "MCMC:" sliceSampleRaw :: Modifiable Double -> BuiltinBounds -> ContextIndex -> IO ()
sliceSample x bnds = simpleTransitionKernel $ sliceSampleRaw x (c_range bnds)

foreign import vcall RRRU "MCMC:" uniformIndependenceProposalRaw
    :: Modifiable Double -> Double -> Double -> ContextIndex -> IO (Log Double)
uniformIndependenceProposal x l u = Proposal $ uniformIndependenceProposalRaw x l u

foreign import vcall RRU "MCMC:" scaleGroupsSliceRaw :: [Double] -> [Double] -> ContextIndex -> IO ()

foreign import vcall RRU "MCMC:" scaleGroupsProposalRaw :: [Double] -> [Double] -> ContextIndex -> IO (Log Double)

scaleGroupsSlice xs ys = simpleTransitionKernel $ scaleGroupsSliceRaw (toList xs) (toList ys)

scaleGroupSlice xs = scaleGroupsSlice xs []

scaleGroupsProposal xs ys = Proposal $ scaleGroupsProposalRaw (toList xs) (toList ys)

scaleGroupProposal xs = scaleGroupsProposal xs []

scaleGroupsMH xs ys = metropolisHastings $ scaleGroupsProposal xs ys
