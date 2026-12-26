{-# LANGUAGE NoImplicitPrelude #-}
module Data.Vector.Internal
    ( fromListNDefault
    , fromIndexedList
    , replaceIndexed
    , accumIndexed
    ) where

import Compiler.Num
import qualified Data.OldList as List
import Foreign.CList (reverseSpine)
import Data.Vector (Vector)

foreign import vcall URU "Vector:boxedFromReversedPrefix" fromReversedPrefix :: Int -> a -> [a] -> Vector a

-- Take the prefix before traversing the spine so even the first unused cell stays lazy.
fromListNDefault :: Int -> a -> [a] -> Vector a
fromListNDefault n def xs = fromReversedPrefix n def (reverseSpine (List.take n xs))

foreign import bpcall "Vector:boxedFromIndexedList" fromIndexedList :: Int -> a -> [(Int,a)] -> Vector a
foreign import bpcall "Vector:boxedReplaceIndexed" replaceIndexed :: Vector a -> [(Int,a)] -> Vector a
foreign import bpcall "Vector:boxedAccumIndexed" accumIndexed :: (a -> b -> a) -> Vector a -> [(Int,b)] -> Vector a
