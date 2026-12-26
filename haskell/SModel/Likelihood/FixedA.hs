module SModel.Likelihood.FixedA  where 

import Tree
import Bio.Alphabet
import Bio.Alignment
import Data.Bit (Bit)
import Data.Bit.Internal (CBitVector, bitVectorNativeOwner)
import Data.Foldable
import Numeric.LinearAlgebra
import Numeric.LinearAlgebra.Data
import Data.Maybe (maybeToList)
import Foreign.Vector
import Numeric.ProbDensity (ProbDensity)
import Bio.Sequence

import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Vector.Unboxed as U

import SModel.Likelihood.CLV

-- peeling for SEV
foreign import trcall @U "LikelihoodSEV:calcProbAtRoot" calcProbAtRoot :: EVector CondLikes -> EVector CondLikes -> Matrix Double -> U.Vector Int -> ProbDensity
foreign import trcall @U "LikelihoodSEV:calcProbAtRootVariable" calcProbAtRootVariable :: EVector CondLikes -> EVector CondLikes -> Matrix Double -> U.Vector Int -> ProbDensity
foreign import trcall @U "LikelihoodSEV:calcProbVariable" calcProbVariable :: EVector CondLikes -> EVector CondLikes -> Matrix Double -> U.Vector Int -> ProbDensity
foreign import trcall @U "LikelihoodSEV:calcProb" calcProb :: EVector CondLikes -> EVector CondLikes -> Matrix Double -> U.Vector Int -> ProbDensity
foreign import trcall @U "LikelihoodSEV:peelBranchTowardRoot" peelBranchTowardRoot :: EVector CondLikes -> EVector CondLikes -> EVector (NativeMatrix Double) -> CondLikes
foreign import trcall @U "LikelihoodSEV:peelBranchAwayFromRoot" peelBranchAwayFromRoot :: EVector CondLikes -> EVector CondLikes -> EVector (NativeMatrix Double) -> Matrix Double -> CondLikes

peelBranch toward nodeCLs branchCLs ps f | toward    = peelBranchTowardRoot   nodeCLs branchCLs ps
                                         | otherwise = peelBranchAwayFromRoot nodeCLs branchCLs ps f

-- ancestral sequence sampling for SEV
foreign import trcall @U "LikelihoodSEV:sampleRootSequence" sampleRootSequence :: EVector CondLikes -> EVector CondLikes -> Matrix Double -> U.Vector Int -> ComponentStateSequence
foreign import trcall @U "LikelihoodSEV:sampleSequence" sampleSequence :: ComponentStateSequence -> EVector CondLikes -> EVector (NativeMatrix Double) -> EVector CondLikes -> U.Vector Int -> ComponentStateSequence
foreign import trcall @U "LikelihoodSEV:sampleSequenceTowardRoot" sampleSequenceTowardRoot ::
    ComponentStateSequence -> EVector CondLikes -> EVector (NativeMatrix Double) ->
    EVector CondLikes -> Matrix Double -> U.Vector Int -> ComponentStateSequence

-- TEMPORARY EVECTOR ADAPTER: the fixed-alignment builtin still embeds a boxed
-- row in an EPair.
-- Remove this wrapper when the raw interface accepts an unboxed row and mask separately.
foreign import trcall @U "LikelihoodSEV:simpleSequenceLikelihoods" simpleSequenceLikelihoodsRaw :: Alphabet -> AmbiguityDatabase -> U.Vector Int -> Int -> EPair (EVector Int) CBitVector -> CondLikes

simpleSequenceLikelihoods alpha ambiguities smap nModels (sequence, mask) =
    simpleSequenceLikelihoodsRaw alpha ambiguities smap nModels
        (c_pair' (toLegacySequenceVector sequence, bitVectorNativeOwner mask))

-- Could we move the conversion from sequence-with-gaps to (sequence,bitvector) into here?
simpleNodeCLVs :: Alphabet -> AmbiguityDatabase -> U.Vector Int -> Int -> IntMap (Maybe (U.Vector Int, U.Vector Bit)) -> IntMap (Maybe CondLikes)
simpleNodeCLVs alpha ambiguities smap nModels seqs = (sequenceToCL <$>) <$> seqs
    where sequenceToCL = simpleSequenceLikelihoods alpha ambiguities smap nModels

{- Note:
   An alternative implementation would be to pass in a frequency matrix full of 1.0s.
   But actually, maybe in that case we want to collect the matrices and multiply them all at once, and there
     isn't really a matrix of 1s in the mix.
 -}

cachedConditionalLikelihoodsWith peelBranch t nodeCLVs ps f
    = let clvs = getEdgesSet t & IntMap.fromSet clvForBranch
          clvForBranch b = let p = ps IntMap.! b
                               inEdges = edgesBeforeEdgeSet t b
                               clsIn = IntMap.restrictKeysToVector clvs inEdges
                               node = sourceNode t b
                               nodeCLs = toVector $ maybeToList $ nodeCLVs IntMap.! node
                           in peelBranch b nodeCLs clsIn p f
      in clvs

peelLikelihoodWith calcProb nodeCLVs t cls f alpha smap root counts
    = let inEdges = edgesTowardNodeSet t root
          nModels = rows f
          nodeCLs = toVector $ maybeToList $ nodeCLVs IntMap.! root
          clsIn = IntMap.restrictKeysToVector cls inEdges
      in calcProb nodeCLs clsIn f counts

-- EqRev
cachedConditionalLikelihoodsEqRev = cachedConditionalLikelihoodsWith (\b nodeCLs clsIn p f -> peelBranchTowardRoot nodeCLs clsIn p)

peelLikelihoodEqRev = peelLikelihoodWith calcProbAtRoot

-- EqNonRev + NonEq
                 
cachedConditionalLikelihoodsNonRev t = cachedConditionalLikelihoodsWith (\b -> peelBranch (towardRoot t b)) t

peelLikelihoodNonRev = peelLikelihoodWith calcProb

-- EqRev | variable
                       
peelLikelihoodVariable = peelLikelihoodWith calcProbAtRootVariable

-- EqNonRev + NonEq | variable

peelLikelihoodVariableNonRev = peelLikelihoodWith calcProbVariable

sampleAncestralSequences reversible t root nodeCLVs alpha ps f cl smap col_to_compressed =
    let rt = addRoot root t
        ancestor_seqs = IntMap.fromSet ancestor_for_node (getNodesSet t)
        ancestor_for_node n = ancestor_for_branch n (branchToParent rt n)
        ancestor_for_branch n Nothing = let nodeCLs = toVector $ maybeToList $ nodeCLVs IntMap.! n
                                            inEdges = edgesTowardNodeSet t n
                                            clsIn = IntMap.restrictKeysToVector cl inEdges
                                        in sampleRootSequence nodeCLs
                                                              clsIn
                                                              f
                                                              col_to_compressed
        ancestor_for_branch n (Just to_p) = let parent_seq = ancestor_seqs IntMap.! (targetNode t to_p)
                                                b0 = reverseEdge to_p
                                                ps_for_b0 = ps IntMap.! b0
                                                inEdges = edgesBeforeEdgeSet t to_p
                                                clsIn = IntMap.restrictKeysToVector cl inEdges
                                                nodeCLs = toVector $ maybeToList $ nodeCLVs IntMap.! n
                                            in if reversible || not (towardRoot t b0)
                                               then sampleSequence parent_seq nodeCLs ps_for_b0 clsIn col_to_compressed
                                               else sampleSequenceTowardRoot parent_seq nodeCLs ps_for_b0 clsIn f
                                                                                   col_to_compressed
    in ancestor_seqs
                                                                       
