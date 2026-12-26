{-# LANGUAGE NoImplicitPrelude #-}
module Foreign.NativeVector
    ( NativeVector, sizedIntVectorFromListNative, sizedDoubleVectorFromListNative ) where

import Compiler.FFI.Runtime (RuntimeValue)

-- Native numeric vectors select their Eigen representation through the
-- nominal element type.
type role NativeVector nominal
data NativeVector a

instance RuntimeValue (NativeVector a)

foreign import bpcall "NativeVector:sizedIntVectorFromList"
    sizedIntVectorFromListNative :: Int -> [Int] -> NativeVector Int
foreign import bpcall "NativeVector:sizedDoubleVectorFromList"
    sizedDoubleVectorFromListNative :: Int -> [Double] -> NativeVector Double
