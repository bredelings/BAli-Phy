module Probability.Distribution.NegativeBinomial
    (NegativeBinomial(..), negativeBinomial, negative_binomial_bounds, negative_binomial_effect)
where

import Probability.Random
import MCMC

foreign import vcall @U "Distribution:" negative_binomial_cdf_from_logs :: Int -> Double -> Double -> Double -> Double
foreign import vcall @U "Distribution:" negative_binomial_density_from_logs
    :: Int -> Double -> Double -> Int -> Log Double
foreign import vcall @F "Distribution:" sample_negative_binomial_from_logs :: Int -> Double -> Double -> IO Int

data NegativeBinomial = NegativeBinomial Int Prob

instance Dist NegativeBinomial where
    type Result NegativeBinomial = Int

instance IOSampleable NegativeBinomial where
    sampleIO (NegativeBinomial r p) = sample_negative_binomial_from_logs r (ln p) (ln (1 - p))

instance HasPdf NegativeBinomial where
    pdf (NegativeBinomial r p) = negative_binomial_density_from_logs r (ln p) (ln (1-p))

instance Dist1D NegativeBinomial where
    cdf (NegativeBinomial r p) = negative_binomial_cdf_from_logs r (ln p) (ln (1-p))
    lower_bound _ = Just 0

instance MaybeMean NegativeBinomial where
    maybeMean (NegativeBinomial r p) = Just $ fromIntegral r * toFloating ((1-p)/p)

instance Mean NegativeBinomial

instance MaybeVariance NegativeBinomial where
    maybeVariance (NegativeBinomial r p) = Just $ fromIntegral r * toFloating ((1-p)/(p*p))

instance Variance NegativeBinomial

instance HasAnnotatedPdf NegativeBinomial

instance Sampleable NegativeBinomial where
    sample dist@(NegativeBinomial r p) = RanDistribution2 dist (negative_binomial_effect r)

negative_binomial_bounds = integer_above 0

negative_binomial_effect r x = do
    add_move $ sliceSampleInteger x negative_binomial_bounds
    add_move $ incDecMH x negative_binomial_bounds

negativeBinomial :: Int -> Prob -> NegativeBinomial
negativeBinomial = NegativeBinomial
