module Data.JSON.Types.Foreign where

import Compiler.FFI.Runtime (RuntimeValue)
import qualified Data.Text as T
import Data.Text (Text)
import Data.String
import Data.JSON.Types.Internal    
import Data.JSON.Types.ToJSON
import Data.JSON.Encoding (Encoding, unsafeToEncoding)
    
data CJSON

data EJSON

instance RuntimeValue EJSON

foreign import vcall @U "Foreign:c_json" builtin_c_json :: EJSON -> CJSON

toCJSON :: ToJSON v => v -> CJSON
toCJSON = builtin_c_json . deep_eval_json . toJSON

foreign import vcall @U "Foreign:" ejson_array   :: EVector EJSON -> EJSON
foreign import vcall @U "Foreign:" ejson_object  :: EVector (EPair CPPString EJSON) -> EJSON
foreign import vcall @U "Foreign:" ejson_inumber :: Int -> EJSON
foreign import vcall @U "Foreign:" ejson_fnumber :: Double -> EJSON
foreign import vcall @U "Foreign:" ejson_string  :: CPPString -> EJSON
foreign import vcall @U "Foreign:" ejson_bool    :: Bool -> EJSON
foreign import vcall @R "Foreign:" ejson_null    :: EJSON

foreign import vcall @U "Foreign:" cjson_to_bytestring :: CJSON -> CPPString

cjsonToText :: CJSON -> Text
cjsonToText = T.fromCppString . cjson_to_bytestring

cjsonToEncoding :: CJSON -> Encoding
cjsonToEncoding = unsafeToEncoding . cjsonToText

-- QUESTION: Is this faster than "encode"?
--jsonToText :: Value -> Text
--jsonToText = cjsonToText . toCJSON

deep_eval_json :: Value -> EJSON
deep_eval_json (Array xs)  = ejson_array $ toVector $ map deep_eval_json xs
deep_eval_json (Object xs) = ejson_object $ toVector [c_pair (T.toCppString key) (deep_eval_json value) | (Key key, value) <- xs]
deep_eval_json (INumber i) = ejson_inumber i
deep_eval_json (FNumber f) = ejson_fnumber f
deep_eval_json (Bool b)    = ejson_bool b
deep_eval_json (String s)  = ejson_string (T.toCppString s)
deep_eval_json Null        = ejson_null
