{-# LANGUAGE NoImplicitPrelude #-}
module Foreign.NativeVector
    ( NativeVector, sizedIntVectorFromListNative, sizedDoubleVectorFromListNative ) where

import Compiler.FFI.Runtime (RuntimeValue)
import qualified Data.OldList as List
import Foreign.Vector (EVector, listToVector)

-- Native numeric vectors select their Eigen representation through the
-- nominal element type.
type role NativeVector nominal
data NativeVector a

instance RuntimeValue (NativeVector a)

foreign import vcall @U "NativeVector:sizedIntVectorFromList"
    intVectorFromValues :: Int -> EVector Int -> NativeVector Int
foreign import vcall @U "NativeVector:sizedDoubleVectorFromList"
    doubleVectorFromValues :: Int -> EVector Double -> NativeVector Double

-- Bound the Haskell traversal first. The native conversion diagnoses a short
-- prefix and never demands any part of an excess tail.
sizedIntVectorFromListNative :: Int -> [Int] -> NativeVector Int
sizedIntVectorFromListNative count xs = intVectorFromValues count (listToVector (List.take count xs))

sizedDoubleVectorFromListNative :: Int -> [Double] -> NativeVector Double
sizedDoubleVectorFromListNative count xs = doubleVectorFromValues count (listToVector (List.take count xs))
