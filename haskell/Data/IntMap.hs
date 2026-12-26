module Data.IntMap
    ( IntMap, Key, empty, singleton, fromSet, fromDistinctKeysAndValues
    , fromList, fromListWith, insert, insertWith, delete
    , lookup, (!?), (!), findWithDefault, member, notMember, null, size
    , union, unionWith, difference, (\\), intersection, intersectionWith
    , _disjoint, disjoint, map, mapWithKey, elems, keysNative, keysVector
    , keys, assocs, keysSet, toList, restrictKeys, withoutKeys
    , restrictKeysToVector, forceAll
    ) where

import Prelude hiding (map,empty,lookup,(!),null)
import Compiler.FFI.Import (COutput)
import Data.Functor
import qualified Data.Foldable as F
import qualified Data.Traversable as T    
import qualified Data.Vector as V
import Foreign.Vector (EVector)
import Foreign.CList (reverseValues)
import qualified Data.Vector.Unboxed as U
import Data.Vector.Unboxed.Internal (intVectorFromNative)
import Foreign.NativeVector (NativeVector)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Control.DeepSeq
import qualified Data.JSON as J


data IntMap a

-- An IntMap already has the runtime representation returned by native builtins, so translated
-- results need no conversion.
instance COutput (IntMap a)

type Key = Int

foreign import ecall "IntMap:" empty :: IntMap a

foreign import vcall UR "IntMap:" singleton :: Key -> a -> IntMap a

foreign import vcall RU "IntMap:" fromSet :: (Key -> a) -> IntSet -> IntMap a

foreign import trcall "IntMap:" fromDistinctKeysAndValues :: U.Vector Int -> V.Vector a -> IntMap a

fromList []     = empty
fromList ((k,v):kvs) = insert k v $ fromList kvs

fromListWith :: (a -> a -> a) -> [(Key,a)] -> IntMap a
fromListWith f = F.foldl' (\m (k,v) -> insertWith f k v m) empty

-- FromListWithKey :: (Key -> a -> a -> a) -> [(Key,a)] -> IntMap a

foreign import vcall URU "IntMap:" insert :: Key -> a -> IntMap a -> IntMap a

foreign import vcall RURU "IntMap:" insertWith :: (a -> a -> a) -> Key -> a -> IntMap a -> IntMap a

-- insertWithKey :: (Key -> a -> a -> a) -> Key -> a -> IntMap a -> IntMap a

-- insertLookupWithKey :: (Key -> a -> a -> a) -> Key -> a -> IntMap a -> (Maybe a, IntMap a)

foreign import vcall @U "IntMap:" delete :: Key -> IntMap a -> IntMap a

-- adjust :: (a -> a) -> Key -> IntMap a -> IntMap a

-- adjustWithKey :: (Key -> a -> a) -> Key -> IntMap a -> IntMap a

-- update :: (a -> Maybe a) -> Key -> IntMap a -> IntMap a

-- updateWithKey :: (Key -> a -> Maybe a) -> Key -> IntMap a -> IntMap a

-- updateLookupWithKey :: (Key -> a -> Maybe a) -> Key -> IntMap a -> (Maybe a, IntMap a)

-- alter :: (Maybe a -> Maybe a) -> Key -> IntMap a -> IntMap a

-- alterF :: Functor f => (Maybe a -> f (Maybe a)) -> Key -> IntMap a -> f (IntMap a)

foreign import vcall @U "IntMap:lookup" lookup :: Int -> IntMap a -> Maybe a

infixl 9 !?
m !? k = lookup k m

foreign import vcall @U "IntMap:subscript" (!) :: IntMap a -> Int -> a

foreign import vcall RUU "IntMap:findWithDefault" findWithDefault :: a -> Int -> IntMap a -> a

foreign import ecall "IntMap:" member :: Int -> IntMap a -> Bool

notMember k = not . member k

-- lookupLT
-- lookupGT
-- lookupLE
-- lookup GE
            
null m = size m == 0

foreign import ecall "IntMap:" size :: IntMap a -> Int

foreign import vcall @U "IntMap:" union :: IntMap a -> IntMap a -> IntMap a
                                        
foreign import vcall RUU "IntMap:" unionWith :: (a -> a -> a) -> IntMap a -> IntMap a -> IntMap a

-- foreign import bpcall "IntMap:" unionWithKey :: (Key -> a -> a -> a) > IntMap a -> IntMap a -> IntMap a
                                        
-- unions :: Foldable f => f (IntMap a) -> IntMap a
-- unionsWith :: Foldable f => (a -> a -> a) -> f (IntMap a) -> IntMap a

foreign import vcall @U "IntMap:" difference :: IntMap a -> IntMap b -> IntMap a

(\\) = difference

-- differenceWith :: (a -> b -> Maybe a) -> IntMap a -> IntMap b -> IntMap a 

-- differenceWithKey :: (Key -> a -> b -> Maybe a) -> IntMap a -> IntMap b -> IntMap a

foreign import vcall @U "IntMap:" intersection :: IntMap a -> IntMap b -> IntMap a

foreign import vcall RUU "IntMap:" intersectionWith :: (a -> b -> c) -> IntMap a -> IntMap b -> IntMap c

-- intersectionWithKey :: (Key -> a -> b -> c) -> IntMap a -> IntMap b -> IntMap c

foreign import vcall @U "IntMap:disjoint" _disjoint :: IntMap a -> IntMap a -> Int
disjoint m1 m2 = case _disjoint m1 m2 of
                   0 -> False
                   _ -> True

-- compose :: IntMap a -> IntMap Int -> IntMap a


foreign import vcall RU "IntMap:map" map :: (a -> b) -> IntMap a -> IntMap b

foreign import vcall RU "IntMap:mapWithKey" mapWithKey :: (Key -> a -> b) -> IntMap a -> IntMap b

---

-- keys, elems, assocs and toList follow the same unspecified key order for a given map.
elems m = [ m!k | k <- keys m]

foreign import vcall @U "IntMap:keys" keysNative :: IntMap a -> NativeVector Int
keysVector = intVectorFromNative . keysNative
keys m = U.toList (keysVector m)

assocs m = [ (k,m!k) | k <- keys m]

foreign import vcall @U "IntMap:" keysSet :: IntMap a -> IntSet

toList m = [ (k,m!k) | k <- keys m]

-- filter :: (a -> bool) -> IntMap a -> IntMap a
-- filterWithKey :: (Key -> a -> Bool) -> IntMap a -> IntMap a
foreign import vcall @U "IntMap:" restrictKeys :: IntMap a -> IntSet -> IntMap a
foreign import vcall @U "IntMap:" withoutKeys  :: IntMap a -> IntSet -> IntMap a
-- partition :: (a -> Bool) -> IntMap a -> (IntMap a, IntMap a)
-- partitionWithKey :: (Key -> a -> Bool) -> IntMap a -> (IntMap a, IntMap a)
-- mapMaybe :: (a -> Maybe b) -> IntMap a -> IntMap b
-- mapMaybeWithKey :: (Key -> a -> Maybe b) -> IntMap a -> IntMap b 
-- mapEither :: (a -> Either b c) -> IntMap a -> (IntMap b, IntMap c)
-- mapEitherWithKey :: (Key -> a -> Either b c) -> IntMap a -> (IntMap b, IntMap c) 
-- split :: Key -> IntMap a -> (IntMap a, IntMap a)
-- splitLookup :: Key -> IntMap a -> (IntMap a, Maybe a, IntMap a) 
-- splitRoot :: IntMap a -> [IntMap a] 

-- isSubmapOf :: Eq a => IntMap a -> IntMap a -> Bool
-- isSubmapOfBy :: (a -> b -> Bool) -> IntMap a -> IntMap b -> Bool
-- isProperSubmapOf :: Eq a => IntMap a -> IntMap a -> Bool
-- isProperSubmapOfBy :: (a -> b -> Bool) -> IntMap a -> IntMap b -> Bool

-- lookupMin :: IntMap a -> Maybe (Key, a) 
-- lookupMax :: IntMap a -> Maybe (Key, a) 
-- findMin :: IntMap a -> (Key, a) 
-- findMax :: IntMap a -> (Key, a) 
-- deleteMin :: IntMap a -> IntMap a 
-- deleteMax :: IntMap a -> IntMap a 


instance Functor IntMap where
    fmap = map

instance Show a => Show (IntMap a) where
    show m = show $ toList m

instance Foldable IntMap where
    toList = elems
    length = size

instance Traversable IntMap where
    traverse f m = fromList <$> sequenceA [ ((,) k) <$> (f v) | (k,v) <- toList m]

instance J.ToJSON a => J.ToJSON (IntMap a) where
    toJSON im = J.toJSON [ (key, im!key) | key <- keys im]

foreign import vcall @U "Vector:reverseListToVector" fromReversedValues :: [a] -> EVector a

-- Parallel selections on different maps must follow the same set traversal order.
restrictKeysToVector :: IntMap a -> IntSet -> EVector a
restrictKeysToVector m ks = fromReversedValues (reverseValues [m ! k | k <- IntSet.elems ks])

-- Demand every entry without retaining its value. The map determines which entries exist.
forceAll :: IntMap a -> ()
forceAll m = go (elems m)
  where
    go [] = ()
    go (x:xs) = x `seq` go xs

-- This will be very slow!
-- Maybe faster would be something like (forceAll $ fmap rnf m)
instance {-# OVERLAPPABLE #-} NFData a => NFData (IntMap a) where
    rnf m = forceAll $ rnf <$> m

instance NFData (IntMap Int) where
    rnf m = forceAll m

instance NFData (IntMap Double) where
    rnf m = forceAll m

instance NFData (IntMap Char) where
    rnf m = forceAll m
