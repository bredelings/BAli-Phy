module Data.IntSet where

import Prelude hiding (map,empty,elems,filter,toVector)
import Compiler.FFI.Import (CInput)
import Data.Functor
import qualified Data.List as L
import qualified Data.Vector.Unboxed as U
import Data.Vector.Unboxed.Internal (intVectorFromNative)
import Foreign.NativeVector (NativeVector)
import Data.Foldable (foldr)
import Control.DeepSeq

data IntSet

-- IntSet is already represented by the opaque value expected by native builtins.
instance CInput IntSet

type Key = Int

foreign import ecall "IntSet:" empty :: IntSet

foreign import ecall "IntSet:" singleton :: Key -> IntSet

-- NOTE: This fallback performs one persistent insertion per list element.
-- Replace it if IntSet gains a worthwhile native bulk builder.
fromList []     = empty
fromList (k:ks) = insert k $ fromList ks

foreign import vcall @U "IntSet:" insert :: Key -> IntSet -> IntSet

foreign import vcall @U "IntSet:" delete :: Key -> IntSet -> IntSet

foreign import ecall "IntSet:" member :: Int -> IntSet -> Bool

notMember k = not . member k

-- lookupLT
-- lookupGT
-- lookupLE
-- lookup GE

null m = size m == 0

foreign import ecall "IntSet:" size :: IntSet -> Int

foreign import vcall @U "IntSet:" union :: IntSet -> IntSet -> IntSet

unions :: Foldable f => f (IntSet) -> IntSet
unions sets = foldr union empty sets

foreign import vcall @U "IntSet:" difference :: IntSet -> IntSet -> IntSet

(\\) = difference

foreign import vcall @U "IntSet:" isSubsetOf :: IntSet -> IntSet -> Bool

isProperSubsetOf :: IntSet -> IntSet -> Bool
isProperSubsetOf s1 s2 = (s1 `isSubsetOf` s2) && (size s1 < size s2)

foreign import vcall @U "IntSet:" intersection :: IntSet -> IntSet -> IntSet

foreign import vcall @U "IntSet:" disjoint :: IntSet -> IntSet -> Int

foreign import vcall @U "IntSet:keys" keysNative :: IntSet -> NativeVector Int

-- elems, toList and toVector follow the native set's unspecified traversal order.
elems m = U.toList (toVector m)

toList m = elems m

toVector = intVectorFromNative . keysNative

foreign import trcall @U "IntSet:" toAscVector :: IntSet -> U.Vector Int

-- Reuse the native numeric ordering when exposing the ascending keys as a lazy list.
toAscList = U.toList . toAscVector

toDescList = L.reverse . toAscList

filter :: (Key -> Bool) -> IntSet -> IntSet
filter p set = fromList $ L.filter p $ toList set

-- partition :: (Key -> Bool) -> IntSet -> (IntSet, IntSet)
-- split :: Key -> IntSet -> (IntSet, IntSet)
-- splitMember :: Key -> IntSet -> (IntSet, Bool, IntSet)
-- splitRoot :: IntSet -> [IntSet]

map :: (Key -> Key) -> IntSet -> IntSet
map f set = fromList $ L.map f $ toList set
-- mapMonotonic :: (Key -> Key) -> IntSet -> IntSet

-- findMin :: IntSet -> Key
-- findMax :: IntSet -> Key
-- deleteMin :: IntSet -> IntSet
-- deleteMax :: IntSet -> IntSet
-- deleteFindMin :: IntSet -> (Key, IntSet)
-- deleteFindMax :: IntSet -> (Key, IntSet)
-- maxView :: IntSet -> Maybe (Key, IntSet)
-- minView :: IntSet -> Maybe (Key, IntSet) 

instance Show (IntSet) where
    show m = show $ toList m

foreign import vcall @U "IntSet:" mapNegate :: IntSet -> IntSet

instance NFData IntSet
