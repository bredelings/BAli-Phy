module MCMC.Moves.Integer where

import Range
import MCMC.Types

-- Transition kernel: Perform gibbs sampling on modifiable x, which takes values [0..n-1], in context c
foreign import vcall RRU "MCMC:" gibbsSampleCategoricalRaw :: Modifiable Int -> Int -> ContextIndex -> IO ()
gibbsSampleCategorical i n = simpleTransitionKernel (gibbsSampleCategoricalRaw i n)

foreign import vcall RRRU "MCMC:" gibbsSampleCategoricalSubsetRaw :: Modifiable Int -> Int -> Int -> ContextIndex -> IO ()

-- Limit categorical Gibbs updates to seven values so their cost does not grow with the category count.
gibbsSampleCategoricalBounded i n = simpleTransitionKernel (gibbsSampleCategoricalSubsetRaw i n 7)

foreign import vcall RRRU "MCMC:" discreteUniformAvoidMHRaw :: Modifiable Int -> Int -> Int -> ContextIndex -> IO ()
discreteUniformAvoidMH i l u = simpleTransitionKernel (discreteUniformAvoidMHRaw i l u)

-- It would be nice if we could (i) seq x and bounds HERE, and (ii) convert range to bounds HERE.
-- But the seq needs to be done during changeable execution, and we execute the IO unchangeably.
foreign import vcall RRU "MCMC:" incDecMHRaw :: Modifiable Int -> BuiltinBounds -> ContextIndex -> IO ()
incDecMH x bnds = simpleTransitionKernel $ incDecMHRaw x (c_range bnds)

foreign import vcall RRU "MCMC:" sliceSampleIntegerRaw :: Modifiable Int -> BuiltinBounds -> ContextIndex -> IO ()
sliceSampleInteger x bnds = simpleTransitionKernel $ sliceSampleIntegerRaw x (c_range bnds)

-- Use a positive width fixed along the integer conditional and at most 50 blocks.
foreign import vcall RRRU "MCMC:" sliceSampleIntegerSteppingOutRaw :: Modifiable Int -> BuiltinBounds -> Int -> ContextIndex -> IO ()
sliceSampleIntegerSteppingOut x bnds width =
    simpleTransitionKernel $ sliceSampleIntegerSteppingOutRaw x (c_range bnds) width
