module SModel.Codons (module SModel.Codons) where 

import Bio.Alphabet
import qualified Data.Map as Map
import SModel.ReversibleMarkov
import SModel.Property
import SModel.Nucleotides
import Numeric.LinearAlgebra
import Markov (CTMC(..))
import Reversible
import Numeric.LinearAlgebra.Data

type TripletAlphabet = Alphabet
type CodonAlphabet = TripletAlphabet

foreign import trcall @U "SModel:singletToTripletSym" singletToTripletNative :: TripletAlphabet -> Matrix Double -> Matrix Double
foreign import trcall @U "SModel:f3x4_frequencies" f3x4Native :: TripletAlphabet -> Vector Double -> Vector Double -> Vector Double -> Vector Double
foreign import trcall @U "SModel:singlet_to_triplet_rates" tripletRatesNative :: TripletAlphabet -> Matrix Double -> Matrix Double -> Matrix Double -> Matrix Double
foreign import trcall @U "SModel:multiNucleotideMutationRates" multiNucleotideNative :: TripletAlphabet -> Double -> Double -> Matrix Double -> Vector Double -> Matrix Double
foreign import trcall @U "SModel:dNdS_matrix" dNdSNative :: CodonAlphabet -> Double -> Matrix Double

singletToTripletSym alphabet rates = squareFor alphabet
    (singletToTripletNative alphabet rates)

f3x4_frequencies_builtin alphabet pi1 pi2 pi3 = overrideVectorSize (alphabetSize alphabet)
    (f3x4Native alphabet pi1 pi2 pi3)

singlet_to_triplet_rates alphabet rates1 rates2 rates3 = squareFor alphabet
    (tripletRatesNative alphabet rates1 rates2 rates3)

multiNucleotideMutationRates alphabet v2 v3 rates frequencies =
    overrideMatrixDims dimension dimension
        (multiNucleotideNative alphabet v2 v3 rates frequencies)
  where dimension = alphabetSize alphabet

dNdS_matrix alphabet omega = squareFor alphabet (dNdSNative alphabet omega)

squareFor alphabet = overrideMatrixDims dimension dimension
  where dimension = alphabetSize alphabet

f3x4_frequencies a pi1 pi2 pi3 = let pi1' = fromList pi1
                                     pi2' = fromList pi2
                                     pi3' = fromList pi3
                                  in toList $ f3x4_frequencies_builtin a pi1' pi2' pi3'

f3x4'_frequencies a pi1 pi2 pi3 = Map.fromList $ zip (getLetters a) (f3x4_frequencies a pi1' pi2' pi3')
    where pi1' = get_ordered_elements nucLetters pi1 "frequencies"
          pi2' = get_ordered_elements nucLetters pi2 "frequencies"
          pi3' = get_ordered_elements nucLetters pi3 "frequencies"
          nucLetters = getLetters (getNucleotides a)

f1x4_frequencies a pi = f3x4_frequencies a pi pi pi

f1x4'_frequencies a pi = f3x4'_frequencies a pi pi pi

gy94_ext sym w pi a = gtr a (singletToTripletSym a sym) pi & dNdS w

gy94 k w pi a = gy94_ext  sym w pi a where sym = hky85_sym (getNucleotides a) k

mg94_ext a w q = q & x3 a & dNdS w
mg94k a k pi w  = hky85 nuc_a k pi & mg94_ext a w where nuc_a = getNucleotides a
mg94  a   pi w  = f81     pi nuc_a & mg94_ext a w where nuc_a = getNucleotides a

-- Multiply nucleotide root frequencies across positions and normalize over the allowed codons
-- or triplets. Under detailed balance, these remain stationary after excluding stop codons.
-- For EqNonRev, instead use the equilibrium limit starting from these frequencies, including
-- for reducible matrices. For NonEq, retain the normalized products as root frequencies.
x3x3 a m1 m2 m3 =
    case rv of
        EqNonRev -> eqMarkovFrom a smap (getLettersVector a) q pi
        _        -> setReversibility rv $ markov a smap (getLettersVector a) q pi
  where
    rv = minimum $ fmap getReversibility [m1,m2,m3]
    smap = simpleSMap a
    q = singlet_to_triplet_rates a (getQ m1) (getQ m2) (getQ m3)
    pi = f3x4_frequencies_builtin a (getStartFreqs m1) (getStartFreqs m2) (getStartFreqs m3)

x3_sym a s = singlet_to_triplet_rates a s s s
x3 a q = x3x3 a q q q

-- Construct and scale rates using nucleotide equilibrium frequencies. For EqNonRev, use
-- the codon equilibrium limit starting from their normalized products, including for reducible
-- matrices. For NonEq, retain root frequencies calculated from the nucleotide root distribution.
mnm a v2 v3 nucModel =
    case rv of
        EqNonRev -> eqMarkovFrom a smap (getLettersVector a) q pi
        _        -> setReversibility rv $ markov a smap (getLettersVector a) q pi
  where
    rv = getReversibility nucModel
    smap = simpleSMap a
    q = multiNucleotideMutationRates a v2 v3 (getQ nucModel) (getEqFreqs nucModel)
    pi' = getStartFreqs nucModel
    pi = f3x4_frequencies_builtin a pi' pi' pi'

-- Add codon dN/dS effects to the rate matrix and tag every codon state with
-- the chosen omega value and whether it represents positive selection.
-- Multiplying forward and reverse rates by the same factor preserves detailed balance,
-- but need not preserve a non-reversible equilibrium distribution. For EqNonRev, use the
-- equilibrium limit starting from the input frequencies, including for reducible matrices.
-- For NonEq, leave root frequencies unchanged.
-- NOTE: maybe this should be t*(q * dNdS_matrix) in order to avoid losing scaling factors?  Probably this doesn't matter at the moment.
dNdS omega m@(Markov a s names _ _ _) =
    setComponentCondition positiveSelectionInModelConditionName (omega > 1) $
    setConstantStateProperty posSelectionPropertyName posSelection $
    setConstantStateProperty dNdSPropertyName omega $
    case rv of
        EqNonRev -> eqMarkovFrom a s names q pi
        _        -> setReversibility rv $ markov a s names q pi
  where
    rv = getReversibility m
    pi = getStartFreqs m
    q = (getQ m) * dNdS_matrix a omega
    posSelection = if omega > 1 then 1 else 0
