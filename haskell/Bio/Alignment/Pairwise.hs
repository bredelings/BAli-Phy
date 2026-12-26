module Bio.Alignment.Pairwise where

import Compiler.FFI.Import (CInput(..), COutput(..))
import Data.Bit (Bit)
import qualified Data.Vector.Unboxed as U
import Numeric.LinearAlgebra
import Numeric.LinearAlgebra.Data
import Control.DeepSeq
import Numeric.Log

data PairHMM

foreign import vcall @U "Alignment:transition_counts" transitionCountsNative :: PairwiseAlignment -> NativeMatrix Int

foreign import vcall @U "Alignment:pairwise_alignment_probability_from_counts" pairwiseProbabilityNative :: NativeMatrix Int -> PairHMM -> Log Double

transition_counts alignment = matrixFromNative 5 5 (transitionCountsNative alignment)

pairwise_alignment_probability_from_counts counts hmm =
    pairwiseProbabilityNative (nativeMatrix counts) hmm

data PairwiseAlignment = PairwiseAlignment

-- Pass the opaque native alignment unchanged at translated FFI boundaries.
instance CInput PairwiseAlignment
instance COutput PairwiseAlignment

foreign import vcall @U "Alignment:" numInsert :: PairwiseAlignment -> Int

foreign import vcall @U "Alignment:" numMatch :: PairwiseAlignment -> Int

foreign import vcall @U "Alignment:" numDelete :: PairwiseAlignment -> Int

foreign import vcall @U "Alignment:" numIndels :: PairwiseAlignment -> Int

foreign import vcall @U "Alignment:" lengthIndels :: PairwiseAlignment -> Int

foreign import ecall "Alignment:" pairwise_alignment_length1 :: PairwiseAlignment -> Int

foreign import ecall "Alignment:" pairwise_alignment_length2 :: PairwiseAlignment -> Int

foreign import trcall @U "Bits:pairwise_alignment_from_bits" pairwise_alignment_from_bits :: U.Vector Bit -> U.Vector Bit -> PairwiseAlignment

foreign import vcall @U "Alignment:unaligned_pairwise_alignment" unaligned_pairwise_alignment :: Int -> Int -> PairwiseAlignment

foreign import vcall @U "Alignment:left_aligned_pairwise_alignment" left_aligned_pairwise_alignment :: Int -> Int -> PairwiseAlignment

foreign import vcall @U "Alignment:flip_alignment" flip_alignment :: PairwiseAlignment -> PairwiseAlignment

instance NFData PairHMM

instance NFData PairwiseAlignment

foreign import vcall @U "Alignment:" showPairwiseAlignmentRaw :: PairwiseAlignment -> CPPString

instance Show PairwiseAlignment where
    show = unpack_cpp_string . showPairwiseAlignmentRaw
