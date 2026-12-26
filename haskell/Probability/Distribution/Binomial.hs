module Probability.Distribution.Binomial
    (Binomial(..), binomial, binomial_bounds, binomial_effect)
where

import Probability.Random
import MCMC

foreign import vcall @U "Distribution:" binomial_cdf_from_logs :: Int -> Double -> Double -> Double -> Double
foreign import vcall @U "Distribution:" binomial_density_from_logs :: Int -> Double -> Double -> Int -> Log Double
foreign import vcall @F "Distribution:" sample_binomial_from_logs :: Int -> Double -> Double -> IO Int

data Binomial = Binomial Int Prob

instance Dist Binomial where
    type Result Binomial = Int
    distName _ = "binomial"

instance IOSampleable Binomial where
    sampleIO (Binomial n p) = sample_binomial_from_logs n (ln p) (ln (1-p))

instance HasPdf Binomial where
    pdf (Binomial n p) x = binomial_density_from_logs n (ln p) (ln (1-p)) x

instance Dist1D Binomial where
    cdf (Binomial n p) = binomial_cdf_from_logs n (ln p) (ln (1-p))
    lower_bound (Binomial n p) = Just 0
    upper_bound (Binomial n p) = Just n

instance MaybeMean Binomial where
    maybeMean (Binomial n p) = Just $ fromIntegral n * (toFloating p)

instance Mean Binomial

instance MaybeVariance Binomial where
    maybeVariance (Binomial n p) = Just $ toFloating $ fromIntegral n * p * (1-p)

instance Variance Binomial

instance HasAnnotatedPdf Binomial

instance Sampleable Binomial where
    sample dist@(Binomial n _) = RanDistribution2 dist (binomial_effect n)

binomial :: Int -> Prob -> Binomial
binomial = Binomial

binomial_bounds n = integer_between 0 n

binomial_effect n x = do
  add_move $ sliceSampleInteger x (binomial_bounds n)
  add_move $ incDecMH x (binomial_bounds n)
