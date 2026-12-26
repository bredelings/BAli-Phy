{-# LANGUAGE NoImplicitPrelude #-}
module Data.Vector.Internal
    ( fromListNDefault
    , fromIndexedList
    , replaceIndexed
    , accumIndexed
    ) where

import Compiler.Base (seq)
import Compiler.Num
import qualified Data.IntMap as IntMap
import qualified Data.OldList as List
import Foreign.CList (reverseSpine)
import Data.Vector (Vector)
import qualified Data.Vector as Vector

foreign import vcall URU "Vector:boxedFromReversedPrefix" fromReversedPrefix :: Int -> a -> [a] -> Vector a

-- Take the prefix before traversing the spine so even the first unused cell stays lazy.
fromListNDefault :: Int -> a -> [a] -> Vector a
fromListNDefault n def xs = fromReversedPrefix n def (reverseSpine (List.take n xs))

foreign import vcall @U "Vector:boxedReplaceFromMap" replaceFromMap
    :: Vector a -> IntMap.IntMap a -> Vector a

fromIndexedList :: Int -> a -> [(Int,a)] -> Vector a
fromIndexedList n def = replaceIndexed (Vector.replicate n def)

-- Each insert replaces the previous entry without evaluating either value.
replaceIndexed :: Vector a -> [(Int,a)] -> Vector a
replaceIndexed base xs = replaceFromMap base (List.foldl' put IntMap.empty xs)
  where
    put updates (i,x) = IntMap.insert i x updates

-- Force each result before moving on, including results superseded by a later
-- update to the same index. The combining function controls demand on both inputs.
accumIndexed :: (a -> b -> a) -> Vector a -> [(Int,b)] -> Vector a
accumIndexed combine base xs = replaceFromMap base (List.foldl' step IntMap.empty xs)
  where
    step updates (i,x) =
        let old = IntMap.findWithDefault (base Vector.! i) i updates
            new = combine old x
        in i `seq` new `seq` IntMap.insert i new updates
