{-# LANGUAGE OverloadedStrings #-}
module Main where

import Bio.Alignment
import Bio.Alphabet
import Bio.Sequence
import IModel
import MCMC
import Probability
import Probability.Distribution.PhyloAlignment
import Probability.Logger
import Probability.Random
import SModel
import System.Environment (getArgs)
import Tree
import Tree.Newick
import qualified Data.IntMap as IntMap
import qualified Data.Map as Map

-- Initialize the five branch paths from the supplied homology. Keep only the tip lengths
-- fixed so that the alignment samplers can change both ancestral sequences.
model tree aligned observations logger = do
    let lengths = getSequenceLengths observations
        fixed = IntMap.fromList [(n, lengths Map.! name) | n <- getNodes tree,
                                                           Just name <- [getLabel tree n]]
        AlignmentOnTree _ _ _ paths = alignmentOnTreeFromSequences tree aligned
        initial = AlignmentOnTree tree (numNodes tree) fixed paths
        dist = phyloAlignment tree (rs07WithInvariant 0.04 2 0 tree) 1 lengths
        subst = jukes_cantor dna
    alignment <- RanDistribution3 dist alignment_effect triggeredModifiableAlignment (return initial)
    props <- observe observations (phyloCTMC tree alignment subst 1)
    let states = prop_anc_cat_states props
    addLogger $ logger $ toFasta $ ancestralAlignment tree alignment (getSMap subst) dna states
    return []

-- Write iteration zero and each subsequent quartet alignment, including both ancestral rows.
main = do
    [start, output, iterations] <- getArgs
    tree <- dropInternalLabels <$> readBranchLengthTree "tree.nwk"
    seqs <- loadSequences start
    logger <- alignmentLogger output
    chain <- makeMCMCState $ model tree (mkAlignedCharacterData dna seqs)
                                       (mkUnalignedCharacterData dna seqs) logger
    runMCMC (read iterations) chain
