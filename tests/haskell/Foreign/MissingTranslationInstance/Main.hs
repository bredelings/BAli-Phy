{-# LANGUAGE NoImplicitPrelude #-}
module Main where

data Missing

foreign import trcall @U "Vector:boxedLength"
    missingTranslation :: Missing -> Int
