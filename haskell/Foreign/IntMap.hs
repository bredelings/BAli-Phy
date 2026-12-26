module Foreign.IntMap
    ( EIntMap, keysSet, (!), exportIntMap, exportIntMapToVector, importIntMap ) where

import Prelude hiding ((!))
import qualified Data.IntMap as IM
import Data.IntMap (IntMap)
import Data.IntSet (IntSet)
import Foreign.Vector (EVector)
import Foreign.CList (reverseValues)

data EIntMap a

foreign import vcall @U "IntMap:ekeysSet" keysSet :: EIntMap a -> IntSet

foreign import vcall @U "IntMap:esubscript" (!) :: EIntMap a -> Int -> a

foreign import vcall @U "IntMap:exportIntMap" packEntries :: IntMap a -> [a] -> EIntMap a
foreign import vcall @U "Vector:reverseListToVector" packValues :: [a] -> EVector a

exportIntMap :: IntMap a -> EIntMap a
exportIntMap m = packEntries m (reverseValues (IM.elems m))

exportIntMapToVector :: IntMap a -> EVector a
exportIntMapToVector m = packValues (reverseValues (IM.elems m))

importIntMap m = keysSet m & IM.fromSet (m !)

