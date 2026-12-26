{-# LANGUAGE NoImplicitPrelude #-}
module Compiler.Error (error) where

import Foreign.String

foreign import vcall @U "Prelude:error" builtin_error :: CPPString -> a

error :: [Char] -> a
error x = builtin_error (list_to_string x)

