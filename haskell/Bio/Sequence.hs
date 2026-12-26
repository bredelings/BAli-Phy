module Bio.Sequence where

import qualified Data.Map as Map
import qualified Data.Set as Set
import System.FilePath (FilePath)
import Bio.Alphabet
import Compiler.FFI.Import (CInput)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Bit (Bit)
import qualified Data.Vector.Unboxed as U
import Data.Vector.Unboxed.Internal (intVectorFromNativeWithLength)
import Foreign.NativeVector (NativeVector)
import Foreign.Vector (EVector, vector_size, vectorToList)
import Foreign.Pair (EPair, c_fst, c_snd, c_pair)
import Foreign.String (CPPString)

-- Opaque handle to the C++ `sequence` used while loading sequence files.
data ESequence
instance CInput ESequence

foreign import trcall @U "Alignment:sequence_name" sequenceName :: ESequence -> Text
foreign import trcall @U "Alignment:" sequenceDataRaw :: ESequence -> Text

type Sequence = (Text,Text)

-- Map Text Text would be nicer, but discards the order of the sequences.
type Sequences = [Sequence]

mkSequence :: ESequence -> Sequence
mkSequence s = (sequenceName s, sequenceDataRaw s)

foreign import trcall @U "Alignment:statesToLetters" statesToLetters :: U.Vector Int -> U.Vector Int -> U.Vector Int

foreign import trcall @U "Alignment:loadSequences" loadSequencesRaw :: String -> IO (EVector ESequence)
loadSequences :: String -> IO [Sequence]
loadSequences filename = fmap (fmap mkSequence . vectorToList) $ loadSequencesRaw filename

-- Compare named files by taxon membership, retaining the first file's ordering on success.
-- The guard checks every file before exposing the list, so forcing the result also checks fixed-tree runs.
commonTaxa :: [(FilePath, [Text])] -> [Text]
commonTaxa [] = []
commonTaxa files@((_, names):_)
    | null mismatches = names
    | otherwise = error $ "Partition files must contain the same set of sequence names.\n\n"
                       ++ concatMap describeFile mismatches
                       ++ "Sequence order may differ, but names must match exactly."
  where
    fileSets = [(filename, Set.fromList taxa) | (filename, taxa) <- files]
    -- Count each name once per file, keeping the earliest source for the diagnostic.
    addFile sources (filename, taxa) = foldl addName sources (Set.toList taxa)
      where
        -- Retain the first source while accumulating file occurrences for this name.
        addName m name = Map.insert name entry m
          where entry = case Map.lookup name m of
                          Nothing -> (1 :: Int, filename)
                          Just (count, first) -> (count + 1, first)
    sources = foldl addFile Map.empty fileSets
    allNames = Map.keySet sources
    mismatches = [(filename, taxa, missing) | (filename, taxa) <- fileSets,
                    let missing = Set.toList (Set.difference allNames taxa), not (null missing)]
    -- List missing names in sorted order and files in input order; counts refer to files, not partitions.
    describeFile (filename, taxa, missing) =
        "  Missing from " ++ show filename ++ " (" ++ show (Set.size taxa) ++ " sequences):\n"
        ++ concatMap describeName missing ++ "\n"
    -- Include prevalence only when more than two files make it informative.
    describeName name = "    " ++ show (T.unpack name) ++ " — present in " ++ location ++ "\n"
      where
        (count, first) = sources Map.! name
        location | length files < 3 = show first
                 | otherwise = show count ++ " of " ++ show (length files)
                               ++ " files, including " ++ show first

foreign import trcall @U "Alignment:getRange" getRange :: String -> Int -> U.Vector Int
foreign import trcall @U "Alignment:" selectRangeRaw :: U.Vector Int -> Text -> Text
selectRange :: String -> [Sequence] -> [Sequence]
selectRange range sequences = let maxLength = maximum [ T.length $ snd s | s <- sequences ]
                                  range' = getRange range maxLength
                                  select (name, chars) = (name, selectRangeRaw range' chars)
                               in fmap select sequences

reorderSequences names sequences | length names /= length sequences  = error "Sequences.reorderSequences: different number of names and sequences!"
                                  | otherwise = [ sequences_map Map.! name | name <- names ]
    where sequences_map = Map.fromList [ (fst sequence, sequence) | sequence <- sequences ]

getSequenceLengths sequenceData = Map.fromList [(label, U.length sequence) | (label, sequence) <- getSequences sequenceData]

foreign import trcall @U "Likelihood:" bitmaskFromSequence :: U.Vector Int -> U.Vector Bit
foreign import trcall @U "Likelihood:" stripGaps :: U.Vector Int -> U.Vector Int
foreign import trcall @U "Likelihood:" maskSequence :: U.Vector Bit -> U.Vector Int -> U.Vector Int

fastaSeq (label, seq) = T.concat [T.singleton '>', label, T.singleton '\n', seq, T.singleton '\n']

fastaSeqs sequences = T.concat [fastaSeq s | s <- sequences]

data CharacterData = CharacterData Alphabet AmbiguityDatabase [(Text, U.Vector Int)]
newtype AlignedCharacterData = Aligned CharacterData
newtype UnalignedCharacterData = Unaligned CharacterData

instance HasAlphabet CharacterData where
    getAlphabet (CharacterData a _ _) = a

instance HasAlphabet AlignedCharacterData where
    getAlphabet (Aligned d) = getAlphabet d

instance HasAlphabet UnalignedCharacterData where
    getAlphabet (Unaligned d) = getAlphabet d

class HasSequences d where
    -- If we change the sequences to observations, then does this generalization still work?
    getSequences :: d -> [(Text, U.Vector Int)]

instance HasSequences CharacterData where
    getSequences (CharacterData _ _ d) = d

instance HasSequences AlignedCharacterData where
    getSequences (Aligned d) = getSequences d

instance HasSequences UnalignedCharacterData where
    getSequences (Unaligned d) = getSequences d

class HasAmbiguities d where
    getAmbiguities :: d -> AmbiguityDatabase

instance HasAmbiguities CharacterData where
    getAmbiguities (CharacterData _ ambiguities _) = ambiguities

instance HasAmbiguities AlignedCharacterData where
    getAmbiguities (Aligned d) = getAmbiguities d

instance HasAmbiguities UnalignedCharacterData where
    getAmbiguities (Unaligned d) = getAmbiguities d

getTaxa d = map fst $ getSequences d


foreign import vcall @U "Alignment:emptyAmbiguityDatabase" emptyAmbiguityDatabase :: Alphabet -> AmbiguityDatabase

-- Construct character data whose codes are exact states or global special codes.
-- Database-local ambiguity codes must instead retain the database that encoded them.
mkExactCharacterData :: Alphabet -> [(Text, U.Vector Int)] -> CharacterData
mkExactCharacterData alphabet sequences = CharacterData alphabet (emptyAmbiguityDatabase alphabet) sequences

foreign import vcall @U "Alignment:encodeCharacterData"
    encodeCharacterDataRaw :: Alphabet -> EVector (EPair CPPString CPPString) ->
                              EPair AmbiguityDatabase (EVector (EPair CPPString (EVector Int)))

-- Encode all input rows together so every negative ambiguity code refers to the
-- one database stored in the resulting CharacterData value.
mkCharacterData :: Alphabet -> Sequences -> CharacterData
mkCharacterData alphabet sequences = CharacterData alphabet ambiguities encoded
    where input = toVector [c_pair (T.toCppString label) (T.toCppString sequence) |
                            (label, sequence) <- sequences]
          encodedResult = encodeCharacterDataRaw alphabet input
          ambiguities = c_fst encodedResult
          encodedRaw = c_snd encodedResult
          encoded = [(T.fromCppString $ c_fst row, fromLegacySequenceVector $ c_snd row) |
                     row <- vectorToList encodedRaw]

mkUnalignedCharacterData alphabet sequences = Unaligned (CharacterData alphabet ambiguities indices')
    where CharacterData _ ambiguities indices = mkCharacterData alphabet sequences
          indices' = map (\(label,is) -> (label, stripGaps is)) indices

checkSameLengths (CharacterData _ _ []) = error "Cannot align an empty sequence collection!"
checkSameLengths d@(CharacterData _ _ ((_, first):rest))
    | all ((U.length first ==) . U.length . snd) rest = d
    | otherwise = error "Sequences have different lengths!"

mkAlignedCharacterData alphabet sequences = Aligned $ checkSameLengths $ mkCharacterData alphabet sequences

unalign (Aligned (CharacterData a ambiguities sequences)) =
    Unaligned (CharacterData a ambiguities [(l, stripGaps s) | (l,s) <- sequences])

-- TEMPORARY EVECTOR ADAPTER: copy directly between native Int storage and the boxed rows still
-- used by nested foreign interfaces. Delete these conversions when those interfaces accept
-- U.Vector Int.
foreign import trcall @U "NativeVector:intVectorToEVector"
    toLegacySequenceVector :: U.Vector Int -> EVector Int

foreign import vcall @U "NativeVector:eVectorIntToNativeVector"
    eVectorIntToNativeVector :: EVector Int -> NativeVector Int

fromLegacySequenceVector :: EVector Int -> U.Vector Int
fromLegacySequenceVector vector =
    intVectorFromNativeWithLength (vector_size vector) (eVectorIntToNativeVector vector)
