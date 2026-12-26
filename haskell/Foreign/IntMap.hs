module Foreign.IntMap where

import Prelude hiding ((!))
import qualified Data.IntMap as IM
import Data.IntMap (IntMap)
import Data.IntSet (IntSet)
import Foreign.Vector (EVector)

data EIntMap a

foreign import vcall @U "IntMap:ekeysSet" keysSet :: EIntMap a -> IntSet

foreign import vcall @U "IntMap:esubscript" (!) :: EIntMap a -> Int -> a

foreign import vcall @U "IntMap:" exportIntMap :: IntMap a -> EIntMap a

foreign import vcall @U "IntMap:toVector" exportIntMapToVector :: IntMap a -> EVector a

importIntMap m = keysSet m & IM.fromSet (m !)

