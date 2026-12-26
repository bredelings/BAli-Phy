module Probability.Distribution.Normal where

import Probability.Random
import MCMC

foreign import vcall @U "Distribution:" normal_density :: Double -> Double -> Double -> Log Double
foreign import vcall @U "Distribution:" normal_cdf :: Double -> Double -> Double -> Double
foreign import vcall @U "Distribution:" normal_quantile :: Double -> Double -> Double -> Double
foreign import vcall @F "Distribution:" sample_normal :: Double -> Double -> IO Double

data Normal = Normal Double Double

instance Dist Normal where
    type Result Normal = Double
    distName _ = "Normal"

instance IOSampleable Normal where
    sampleIO (Normal mu sigma) = sample_normal mu sigma

instance HasPdf Normal where
    pdf (Normal mu sigma) x = normal_density mu sigma x

instance Dist1D Normal where
    cdf (Normal mu sigma) x = normal_cdf mu sigma x

instance ContDist1D Normal where
    quantile (Normal mu sigma) p = normal_quantile mu sigma p

instance MaybeMean Normal where
    maybeMean (Normal mu _) = Just mu

instance Mean Normal

instance MaybeVariance Normal where
    maybeStdDev   (Normal _ sigma) = Just $ sigma

instance Variance Normal

instance HasAnnotatedPdf Normal where
    annotatedDensities dist@(Normal mu sigma) x = do
                                               in_edge "mu" mu
                                               in_edge "sigma" sigma
                                               return (densityWithProperties dist x)


{-
  So, to sample something for MCMC we need
  - pure sampling routine.
  + MCMC-specific:
    - effect
    - (distName dist)
    - annotatedDensities dist
OR
  - sampling routine made up of other sampling actions.
 -}
instance Sampleable Normal where
    sample dist@(Normal mu sigma) = RanDistribution2 dist normal_effect

normal_bounds = realLine
normal_effect x = add_move $ sliceSample x normal_bounds

normal mu sigma = Normal mu sigma
