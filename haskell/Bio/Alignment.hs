{-# LANGUAGE TypeFamilies #-}
module Bio.Alignment (module Bio.Alignment,
                      module Bio.Sequence,
                      module Bio.Alignment.Matrix,
                      module Bio.Alignment.Pairwise,
                      module Bio.Alignment.Class) where

import Tree
import Compiler.FFI.Import (CInput, COutput)
import Compiler.FFI.Runtime (RuntimeValue)
import Data.Bit (Bit)
import Data.Foldable
import Data.Maybe (catMaybes, fromMaybe)
import Parameters
import Foreign.Vector
import Foreign.Pair
import Bio.Sequence
import Bio.Alphabet -- for Alphabet type
import Bio.Alignment.Matrix
import Bio.Alignment.Pairwise
import Bio.Alignment.Class

import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import qualified Data.Vector.Unboxed as U
import Data.Vector.Unboxed.Internal (doubleVectorFromNativeWithLength,
                                     intVectorFromNative,
                                     intVectorNativeView)
import Foreign.NativeVector (NativeVector)

import qualified Data.Text as Text
import Data.Text (Text)

import Foreign.IntMap (EIntMap)
import qualified Foreign.IntMap as FIM

import qualified Data.Map as Map

import Data.JSON

import qualified Data.JSON.Encoding as E
import Data.Vector.Unboxed.Internal (removeMinusOnes)

-- Store the sampled substitution component and state for each site in two
-- unboxed primitive arrays while retaining their domain-specific JSON rules.
newtype ComponentStateSequence = ComponentStateSequence (U.Vector (Int,Int))
    deriving newtype (CInput, COutput)

-- Project the state array without copying or inspecting the component array.
componentStates :: ComponentStateSequence -> U.Vector Int
componentStates (ComponentStateSequence values) = snd (U.unzip values)

foreign import vcall @U "Alignment:leaf_sequence_counts" builtin_leaf_sequence_counts :: AlignmentMatrix -> Int -> EVector Int -> EVector (EVector Int)

branch_hmms (model,_) tree scale = getUEdgesSet tree & IntMap.fromSet (model $ fmap (scale *) $ branchLengthsSet tree)

seqlength as tree node = pairwise_alignment_length1 (as IntMap.! b) where
    b = head $ edgesOutOfNode tree node

-- We can't just do forall t.AlignmentOnTree t, because then any constraints on t will be on existential variables, resulting in ambiguity.
data AlignmentOnTree t = AlignmentOnTree t Int (IntMap Int) (IntMap PairwiseAlignment)

pairwiseAlignments (AlignmentOnTree _ _ _ as) = as

instance IsGraph t => Alignment (AlignmentOnTree t) where
    alignmentLength a@(AlignmentOnTree t _ _ as) = (sequenceLength a node0) + sum [numInsert (as IntMap.! b) | b <- allEdgesFromNode t node0]
                                                       where node0 = head $ getNodes t
    numSequences   (AlignmentOnTree _ n _  _) = n
    sequenceLength (AlignmentOnTree t n ls as) node =
        case IntMap.lookup node ls of Just length -> length
                                      Nothing -> case edgesOutOfNode t node of
                                                   (b:_) -> pairwise_alignment_length1 (as IntMap.! b)
                                                   _ -> error "sequenceLength: no length for degree-0 node!"


mkSequenceLengthsMap a@(AlignmentOnTree tree _ _ _) = getNodesSet tree & IntMap.fromSet (\node -> sequenceLength a node)

type EAlignment = EVector (EPair CPPString (EVector Int))

-- TEMPORARY EVECTOR ADAPTER: compression still uses nested boxed sequence rows.
-- Remove both conversions when the compression builtins accept unboxed rows.
toEAlignment a = toVector [ c_pair (Text.toCppString label) (toLegacySequenceVector indices)
                          | (label, indices) <- a ]
fromEAlignment ea = map convert $ vectorToList ea
  where
    convert value = let (label, indices) = pair_from_c value
                    in (Text.fromCppString label, fromLegacySequenceVector indices)

-- Current a' is an alignment, while counts and mapping use contiguous native
-- Int storage wrapped with their Haskell dimensions below.
foreign import vcall @U "Alignment:compress_alignment" builtin_compress_alignment :: EAlignment ->
                                                                                   EPair EAlignment (EPair (NativeVector Int) (NativeVector Int))
-- Wrap both native integer results while retaining the compressed alignment's
-- existing runtime representation.
compressAlignment a = (compressed, counts, mapping)
    where tmp123 = builtin_compress_alignment (toEAlignment a)
          (compressed', tmp23) = pair_from_c tmp123
          (countsNative, mappingNative) = pair_from_c tmp23
          counts = intVectorFromNative countsNative
          mapping = intVectorFromNative mappingNative
          compressed = fromEAlignment compressed'

-- Return compressed sequences with their unboxed column multiplicities.
foreign import vcall @U "Alignment:compress_alignment_var_nonvar" builtin_compress_alignment_var_nonvar :: EAlignment -> Alphabet ->
                                                                                                         EPair EAlignment (NativeVector Int)
-- Wrap the native multiplicities paired with the expanded compressed rows.
compressAlignmentVarNonvar a alphabet = (compressed, counts)
    where tmp12 = builtin_compress_alignment_var_nonvar (toEAlignment a) alphabet
          (compressed', countsNative) = pair_from_c tmp12
          counts = intVectorFromNative countsNative
          compressed = fromEAlignment compressed'

totalNumIndels (AlignmentOnTree t _ _ as) = sum [numIndels (as IntMap.! b) | b <- allEdgesFromNode t node0]
                                         where node0 = head $ getNodes t

totalLengthIndels (AlignmentOnTree t _ _ as) = sum [lengthIndels (as IntMap.! b) | b <- allEdgesFromNode t node0]
                                         where node0 = head $ getNodes t

-- Alignment -> Int -> EVector Int -> [EVector Int]
leaf_sequence_counts a n counts = vectorToList $ builtin_leaf_sequence_counts a n counts

{-
  OK, so what do we use the original alignment matrix for?
  * the alphabet
  * the original sequences.

  Right now, I think the node names still correspond to the input alignment names.
  But when the node names stop being [0..n_sequences-1], we will need a way to
  1. construct the alignment from a list of Sequence objects
  2. get a list (leafNodes ++ internalNodes)
  3. for each node, get the leaf label
  4. use smap to project the state to an alphabet letter.
  5. turn the list of Sequence objects into an alignment.
Maybe we want a map from String -> EVector Int.

That would lose the comments on the fastas though.
-}

foreign import vcall @U "Alignment:select_alignment_columns" builtin_select_alignment_columns :: AlignmentMatrix -> Int -> Int -> NativeVector Int -> AlignmentMatrix
select_alignment_columns alignment sites =
    builtin_select_alignment_columns alignment offset count native
  where
    (offset, count, native) = intVectorNativeView (U.fromList sites)

foreign import vcall @U "Alignment:select_alignment_pairs" builtin_select_alignment_pairs :: AlignmentMatrix -> EVector (EPair Int Int) -> Alphabet -> AlignmentMatrix
select_alignment_pairs alignment sites doublets = builtin_select_alignment_pairs alignment sites' doublets
    where sites' = toVector $ map (\(x,y) -> c_pair x y) sites

alignmentOnTreeFromSequences tree (Aligned sequences) = AlignmentOnTree tree numSequences lengths pairwiseAs
    where -- observedSequences :: IntMap (Maybe (U.Vector Int))
          observedSequences = observationsOnTree tree $ getSequences sequences
          observedMasks = fmap (fmap bitmaskFromSequence) observedSequences
          -- What is going on here with addAllMissingAncestors?
          allSequences = minimallyConnectCharacters observedMasks tree (addAllMissingAncestors observedSequences tree)
          numSequences = length $ getSequences sequences
          lengths = getNodesSet tree & IntMap.fromSet (\node -> U.length $ stripGaps $ allSequences IntMap.! node)
          bits = fmap bitmaskFromSequence allSequences
          alignmentForBranch b = pairwise_alignment_from_bits (bits IntMap.! source) (bits IntMap.! target)
                                 where source = sourceNode tree b
                                       target = targetNode tree b
          pairwiseAs = getEdgesSet tree & IntMap.fromSet alignmentForBranch


find_sequence label sequences = find (\s -> fst s == label) sequences

-- Associate observations with all labeled nodes, including internal nodes; unlabeled nodes get Nothing.
-- Check both directions before exposing the map so evaluating only part cannot silently drop observations.
observationsOnTree :: (IsGraph t, Eq (LabelType t), Show (LabelType t)) => t -> [(LabelType t, v)] -> IntMap (Maybe v)
observationsOnTree tree observations
    | null unmatchedObservations && null unobservedNodes =
        getNodesSet tree & IntMap.fromSet observationForNode
    | otherwise = error $ "Observations do not match the labeled tree nodes.\n"
                       ++ describe "Observation labels with no tree node" unmatchedObservations
                       ++ describe "Tree-node labels with no observation" unobservedNodes
  where
    labels = [label | node <- getNodes tree, Just label <- [getLabel tree node]]
    observationLabels = map fst observations
    unmatchedObservations = filter (`notElem` labels) observationLabels
    unobservedNodes = filter (`notElem` observationLabels) labels
    observationForNode node = getLabel tree node >>= (`lookup` observations)
    describe _ [] = ""
    describe title names = "\n  " ++ title ++ ":\n" ++ concatMap (\name -> "    " ++ show name ++ "\n") names

getSequencesOnTree :: (IsGraph t, LabelType t ~ Text) => [Sequence] -> t -> IntMap (Maybe Sequence)
getSequencesOnTree sequence_data tree = getNodesSet tree & IntMap.fromSet sequence_for_node where
    sequence_for_node node = case getLabel tree node of
                               Nothing ->  Nothing
                               Just label ->
                                   case find_sequence label sequence_data of
                                     Just sequence -> Just sequence
                                     Nothing -> error $ "No such sequence " ++ Text.unpack label

getLabelled :: IsGraph t => t -> (LabelType t -> a -> b) -> IntMap a -> [b]
getLabelled tree f things = catMaybes $ fmap go $ IntMap.toList things where
    go (node, thing) = case getLabel tree node of
                         Just label -> Just $ f label thing
                         Nothing -> Nothing

sequencesFromTree tree isequences = [(label, isequence) | n <- leafNodes tree ++ internalNodes tree,
                                                             let label = addAncestralLabel n (getLabels tree),
                                                             let isequence = isequences IntMap.! n]

labeledNodeMap tree objects = Map.fromList [(label, objects IntMap.! n) | n <- nodes tree, Just label <- [getLabels tree IntMap.! n]]

instance Show ComponentStateSequence where
    show (ComponentStateSequence values) = show values


-- Ideally we'd like to do
--    type NodeAlignment = EPair Int BranchAlignments
-- but this creates recursive type synonyms, which are not allowed.

-- We hack around this by removing the definition of NodeAlignment.
-- Then NodeAlignment needs a foreign import to construct it.

-- This constructs an all-insert alignment.
data NodeAlignment -- NodeAlignment SourceNode Int (EVector BranchAlignment)
foreign import vcall @U "Alignment:" mkNodeAlignment :: Int -> Int -> EVector BranchAlignment -> NodeAlignment

data BranchAlignment -- BranchAlignment TargetNode PairwiseAlignment (EVector BranchAlignment)
instance RuntimeValue BranchAlignment
foreign import vcall @U "Alignment:" mkBranchAlignment :: Int -> PairwiseAlignment -> EVector BranchAlignment -> BranchAlignment

-- Export the recursive branch structure while consuming graph edge views
-- directly from their unboxed representation.
exportAlignmentOnTree :: IsTree t => AlignmentOnTree t -> NodeAlignment
exportAlignmentOnTree a@(AlignmentOnTree tree _ _ as) = mkNodeAlignment root (sequenceLength a root) (branchAlignments $ edgesOutOfNodeVector tree root)
    where root = head $ getNodes tree
          branchAlignments edges = toVector [ mkBranchAlignment (targetNode tree e) (as IntMap.! e) (branchAlignments $ edgesAfterEdgeVector tree e) | e <- U.toList edges]

foreign import trcall @U "Alignment:" substituteLetters :: U.Vector Int -> EVector Int -> U.Vector Int

foreign import vcall @U "Alignment:" constructPositionSequencesRaw :: NodeAlignment -> EIntMap (EVector Int)
constructPositionSequences a = FIM.importIntMap $ constructPositionSequencesRaw $ exportAlignmentOnTree a

alignedSequences alignment@(AlignmentOnTree tree _ _ _) sequences = getNodesSet tree & IntMap.fromSet stateSequenceForNode
    where positionSequences = constructPositionSequences alignment
          stateSequenceForNode n = substituteLetters (sequences IntMap.! n) (positionSequences IntMap.! n)

class ToFasta a where
    toFasta :: a -> Text

instance ToFasta CharacterData where
    toFasta (CharacterData a ambiguities sequences) =
        fastaSeqs [(label,sequenceToText a ambiguities sequence) | (label,sequence) <- sequences]

instance ToFasta UnalignedCharacterData where
    toFasta (Unaligned d) = toFasta d

instance ToFasta AlignedCharacterData where
    toFasta (Aligned d) = toFasta d

align alignment (Unaligned (CharacterData alphabet ambiguities seqs)) =
    Aligned (CharacterData alphabet ambiguities alignedSeqs)
    where AlignmentOnTree tree _ _ _ = alignment
          seqsOnTree = fromMaybe (error "No label") <$> observationsOnTree tree seqs
          alignedSeqsOnTree = alignedSequences alignment seqsOnTree
          alignedSeqs = getLabelled tree (,) alignedSeqsOnTree

instance Alignment AlignedCharacterData where
    alignmentLength (Aligned (CharacterData _ _ seqs)) = U.length $ snd $ head seqs
    numSequences (Aligned (CharacterData _ _ seqs)) = length seqs
    sequenceLength (Aligned (CharacterData _ _ seqs)) index = U.length $ stripGaps $ snd $ (seqs !! index)


-- In both cases we normalize the oldest taxon to have time 0.
-- Would we ever want to specify the present as being older that the oldest taxon?
data TimeDirection = Forward | Backward

foreign import vcall @U "Alignment:" getTaxonAgesRaw :: EVector CPPString -> CPPString -> Int -> NativeVector Double

getTaxonAges labels regex direction = zip labels (U.toList ages)
    where cppLabels = toVector (map Text.toCppString labels)
          cppRegex = pack_cpp_string regex
          convert Forward  = 0
          convert Backward = 1
          cppDirection = convert direction
          ages = doubleVectorFromNativeWithLength (length labels)
                                                   (getTaxonAgesRaw cppLabels cppRegex cppDirection)

class AncestralAlignment a where
    ancestralAlignment :: (IsTree t, LabelType t ~ Text) => t -> a -> U.Vector Int -> Alphabet -> IntMap ComponentStateSequence -> AlignedCharacterData

instance AncestralAlignment (IntMap (Maybe (U.Vector Bit))) where
    ancestralAlignment tree observedMasks smap alphabet componentStateSequences =
--    This also needs the map from columns to compressed columns:
      let ancestralLetterSequences = statesToLetters smap . componentStates <$> componentStateSequences
          connectedLetterSequences = minimallyConnectCharacters observedMasks tree ancestralLetterSequences
      in Aligned (mkExactCharacterData alphabet $ sequencesFromTree tree connectedLetterSequences)


instance IsTree t => AncestralAlignment (AlignmentOnTree t) where
    ancestralAlignment rtree alignment smap alphabet componentStateSequences =
        Aligned $ mkExactCharacterData alphabet (sequencesFromTree rtree alignedLetterSequences)
        where letterSequences = statesToLetters smap . componentStates <$> componentStateSequences
              alignedLetterSequences = alignedSequences alignment letterSequences

leafAlignment tree sequenceData = observationsOnTree tree $ fmap (fmap bitmaskFromSequence) $ getSequences sequenceData

foreign import trcall @U "Likelihood:" observedColumns :: U.Vector Bit -> U.Vector Int
foreign import trcall @U "Likelihood:" selectComponentStates :: U.Vector Int -> ComponentStateSequence -> ComponentStateSequence

-- These uncompressed column selections depend only on the fixed observations, not the tree
-- or sampled states. Sharing this binding avoids rebuilding selections at each logging event.
fixedLeafColumns :: HasSequences d => d -> Map.Map Text (U.Vector Int)
fixedLeafColumns sequenceData = Map.fromList [(label, observedColumns (bitmaskFromSequence sequence))
                                            | (label, sequence) <- getSequences sequenceData]

-- Column selections depend only on the observations; node encoders also depend on the tree.
-- Keep both preparation steps independent of the sampled states supplied for each output.
fixedLeafStateEncoding :: (HasSequences d, IsTree t, LabelType t ~ Text) => d -> t
                      -> IntMap ComponentStateSequence -> Encoding
fixedLeafStateEncoding sequenceData tree = encodeNodeStates nodeEncoders
    where columns = fixedLeafColumns sequenceData
          nodeEncoders = prepareNodeEncoders columns tree

-- Associate each named node with its JSON key and encoder, keeping entries in label order.
-- Only observed leaves need column selection; other named nodes use ordinary encoding.
prepareNodeEncoders :: (IsTree t, LabelType t ~ Text) => Map.Map Text (U.Vector Int) -> t
                    -> [(Key, Int, ComponentStateSequence -> Encoding)]
prepareNodeEncoders columns tree = Map.elems (Map.fromList
    [(label, (toJSONKey label, node, encoderForNode node label))
    | node <- nodes tree, Just label <- [getLabels tree IntMap.! node]])
    where encoderForNode node label = case Map.lookup label columns of
              Just selected | isLeafNode tree node -> encodeLeafStates selected
              _ -> toEncoding

-- Look up the current sampled states and apply the prepared encoders to form a JSON object.
encodeNodeStates :: [(Key, Int, ComponentStateSequence -> Encoding)]
                 -> IntMap ComponentStateSequence -> Encoding
encodeNodeStates nodeEncoders nodeStates = E.pairs (foldr (<>) E.Empty
    [E.pair key (encoder (nodeStates IntMap.! node)) | (key, node, encoder) <- nodeEncoders])

-- Exclude auxiliary leaf states at unobserved columns, then encode both selected arrays directly.
-- Observed columns are ordered and unique, so a full-length selection is the identity.
encodeLeafStates :: U.Vector Int -> ComponentStateSequence -> Encoding
encodeLeafStates columns sampledStates@(ComponentStateSequence values) =
    E.pairs (E.pairStr "categories" (toEncoding categories) <>
             E.pairStr "states" (toEncoding states))
    where ComponentStateSequence selectedStates
              | U.length columns == U.length values = sampledStates
              | otherwise = selectComponentStates columns sampledStates
          (categories, states) = U.unzip selectedStates


instance ToJSON ComponentStateSequence where
    toJSON = error "ComponentStateSequence.toJSON: not implemented"

    -- Samplers initialize and overwrite both arrays together, so -1 marks the same absent
    -- characters in each. Independent native filtering retains corresponding ungapped positions.
    -- Fixed leaves use observation selections above because root auxiliaries need not be -1.
    toEncoding (ComponentStateSequence values) =
        E.pairs (E.pairStr "categories" (toEncoding (removeMinusOnes categories)) <>
                 E.pairStr "states" (toEncoding (removeMinusOnes states)))
      where
        (categories, states) = U.unzip values
