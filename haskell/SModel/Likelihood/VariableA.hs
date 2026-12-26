module SModel.Likelihood.VariableA  where 

import Tree
import Bio.Alphabet
import Bio.Alignment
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

-- peeling for connected-CLVs
foreign import trcall @U "Likelihood:" simpleSequenceLikelihoods :: Alphabet -> AmbiguityDatabase -> U.Vector Int -> Int -> U.Vector Int -> CondLikes
foreign import trcall @U "Likelihood:calcProbAtRoot" calcProbAtRoot :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> Matrix Double -> ProbDensity
foreign import trcall @U "Likelihood:calcProb" calcProb :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> Matrix Double -> ProbDensity
foreign import trcall @U "Likelihood:peelBranchTowardRoot" peelBranchTowardRoot :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> Matrix Double -> CondLikes
foreign import trcall @U "Likelihood:peelBranchAwayFromRoot" peelBranchAwayFromRoot :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> Matrix Double -> CondLikes

foreign import trcall @U "Likelihood:calcProbNonEq" calcProbNonEq :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> Matrix Double -> ProbDensity
foreign import vcall @U "Likelihood:peelBranchTowardRootNonEq" peelBranchTowardRootNonEq :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> CondLikes
foreign import trcall @U "Likelihood:peelBranchAwayFromRootNonEq" peelBranchAwayFromRootNonEq :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> Matrix Double -> CondLikes

foreign import trcall @U "Likelihood:propagateFrequencies" propagateFrequenciesNative :: Matrix Double -> EVector (NativeMatrix Double) -> Matrix Double

propagateFrequencies frequencies probabilities = overrideMatrixDims (rows frequencies) (cols frequencies)
    (propagateFrequenciesNative frequencies probabilities)

peelBranch toward nodeCLs branchCLs asIn ps eqF | toward    = peelBranchTowardRoot   nodeCLs branchCLs asIn ps eqF
                                                | otherwise = peelBranchAwayFromRoot nodeCLs branchCLs asIn ps eqF

peelBranchNonEq toward nodeCLs branchCLs asIn ps rootF | toward    = peelBranchTowardRootNonEq   nodeCLs branchCLs asIn ps
                                                       | otherwise = peelBranchAwayFromRootNonEq nodeCLs branchCLs asIn ps rootF

-- ancestral sequence sampling for connected-CLVs
foreign import trcall @U "Likelihood:sampleRootSequence" sampleRootSequence :: EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> Matrix Double -> ComponentStateSequence

foreign import trcall @U "Likelihood:sampleBranchSequence" sampleBranchSequence :: ComponentStateSequence -> PairwiseAlignment -> EVector CondLikes -> EVector CondLikes -> EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> Matrix Double -> ComponentStateSequence
foreign import trcall @U "Likelihood:sampleBranchSequenceTowardRoot" sampleBranchSequenceTowardRoot ::
    ComponentStateSequence -> PairwiseAlignment -> EVector CondLikes -> EVector CondLikes ->
    EVector PairwiseAlignment -> EVector (NativeMatrix Double) -> Matrix Double -> ComponentStateSequence

simpleNodeCLVs :: Alphabet -> AmbiguityDatabase -> U.Vector Int -> Int -> IntMap (Maybe (U.Vector Int)) -> IntMap (Maybe CondLikes)
simpleNodeCLVs alpha ambiguities smap nModels seqs = (sequenceToCL <$>) <$> seqs
    where sequenceToCL = simpleSequenceLikelihoods alpha ambiguities smap nModels

cachedConditionalLikelihoodsWith peelBranch t nodeCLVs as ps f
    = let lc    = getEdgesSet t & IntMap.fromSet lcf
          lcf b = let p = ps IntMap.! b
                      inEdges = edgesBeforeEdgeSet t b
                      nodeCLV = toVector $ maybeToList $ nodeCLVs IntMap.! (sourceNode t b)
                      branchCLVs = IntMap.restrictKeysToVector lc inEdges
                      asIn  = IntMap.restrictKeysToVector as inEdges
                  in peelBranch b nodeCLV branchCLVs asIn p f
      in lc

peelLikelihoodWith  calcProbAtRoot t nodeCLVs cls as f root
    = let inEdges = edgesTowardNodeSet t root
          nodeCLV = toVector $ maybeToList $ nodeCLVs IntMap.! root
          clsIn = IntMap.restrictKeysToVector cls inEdges
          asIn  = IntMap.restrictKeysToVector as inEdges
      in calcProbAtRoot nodeCLV clsIn asIn f

--- Eq Rev
cachedConditionalLikelihoodsEqRev = cachedConditionalLikelihoodsWith (\_ -> peelBranchTowardRoot)

peelLikelihoodEqRev = peelLikelihoodWith calcProbAtRoot

--- Eq NonRev
cachedConditionalLikelihoodsEqNonRev t = cachedConditionalLikelihoodsWith (\b -> peelBranch (towardRoot t b)) t

peelLikelihoodEqNonRev = peelLikelihoodWith calcProb

-- NonEq
cachedConditionalLikelihoodsNonEq t = cachedConditionalLikelihoodsWith (\b -> peelBranchNonEq (towardRoot t b)) t

peelLikelihoodNonEq = peelLikelihoodWith calcProbNonEq

-- Generic

frequenciesOnTree t f ps = let fs = getNodesSet t & IntMap.fromSet getF
                               getF node | Just b <- branchFromParent t node = propagateFrequencies (fs IntMap.! sourceNode t b) (ps IntMap.! b)
                                         | otherwise      = f
                           in fs

sampleAncestralSequences reversible t root nodeCLVs as ps f cl =
    let rt = addRoot root t
        ancestor_seqs = IntMap.fromSet ancestor_for_node $ getNodesSet t

        ancestor_for_node n = ancestor_for_branch n (branchToParent rt n)

        ancestor_for_branch n Nothing = let inEdges = edgesTowardNodeSet t n
                                            nodeCLV = toVector $ maybeToList $ nodeCLVs IntMap.! root
                                            clsIn = IntMap.restrictKeysToVector cl inEdges
                                            asIn  = IntMap.restrictKeysToVector as inEdges
                                        in sampleRootSequence nodeCLV clsIn asIn f

        ancestor_for_branch n (Just to_p) = let parent_seq = ancestor_seqs IntMap.! (targetNode t to_p)
                                                b0 = reverseEdge to_p
                                                ps_for_b0 = ps IntMap.! b0
                                                a0 = as IntMap.! b0
                                                inEdges = edgesBeforeEdgeSet t to_p
                                                clsIn = IntMap.restrictKeysToVector cl inEdges
                                                asIn  = IntMap.restrictKeysToVector as inEdges
                                                nodeCLV = toVector $ maybeToList $ nodeCLVs IntMap.! (sourceNode t to_p)
                                            in if reversible || not (towardRoot t b0)
                                               then sampleBranchSequence parent_seq a0 nodeCLV clsIn asIn ps_for_b0 f
                                               else sampleBranchSequenceTowardRoot parent_seq a0 nodeCLV clsIn asIn
                                                                                   ps_for_b0 f
    in ancestor_seqs
