module MCMC.Loggers where

import           Numeric.Log
import           Numeric.Prob (fromLogOdds, toFloating)
import           Numeric.Pow (ln)
import           MCMC.Types (ContextAction(..), ContextIndex, Modifiable)
import           Data.JSON
import qualified Data.Vector.Unboxed as U
import           Effect (Effect)
import qualified Data.Text as T

type GetContextFields = Int -> ContextIndex -> IO CJSON
type LogSample = Int -> CJSON -> IO ()
type LoggerAction = (GetContextFields, LogSample)

foreign import vcall @F "MCMC:" registerLogger :: LoggerAction -> IO Effect

foreign import vcall @U "MCMC:" logJSONRaw :: ContextIndex -> Int -> IO CJSON
logJSONLine context iter = cjsonToText <$> logJSONRaw context iter
foreign import vcall @U "MCMC:" jsonToTableLineRaw :: CJSON -> CPPString
logTableLine context iter = T.fromCppString . jsonToTableLineRaw <$> logJSONRaw context iter

foreign import vcall @U "MCMC:prior" priorRaw :: ContextIndex -> IO (Log Double)
foreign import vcall @U "MCMC:likelihood" likelihoodRaw :: ContextIndex -> IO (Log Double)
foreign import vcall @U "MCMC:posterior" posteriorRaw :: ContextIndex -> IO (Log Double)

prior :: ContextAction (Log Double)
prior = ContextAction priorRaw

likelihood :: ContextAction (Log Double)
likelihood = ContextAction likelihoodRaw

posterior :: ContextAction (Log Double)
posterior = ContextAction posteriorRaw

logPrior :: ContextAction Double
logPrior = ln <$> prior

logLikelihood :: ContextAction Double
logLikelihood = ln <$> likelihood

logPosterior :: ContextAction Double
logPosterior = ln <$> posterior

foreign import trcall RUU "MCMC:condLogOddsRaw" condLogOddsValuesRaw
  :: Modifiable Int -> Int -> ContextIndex -> IO (U.Vector Double)

condLogOddsValues :: Modifiable Int -> Int -> ContextAction (U.Vector Double)
condLogOddsValues selector count = ContextAction (condLogOddsValuesRaw selector count)

-- Select one state's log odds from the complete conditional distribution.
condLogOdds :: Modifiable Int -> Int -> Int -> ContextAction Double
condLogOdds selector target count = do
  values <- condLogOddsValues selector count
  return (values U.! target)

-- Convert the selected state's log odds to an ordinary probability.
condPr :: Modifiable Int -> Int -> Int -> ContextAction Double
condPr selector target count = do
  value <- condLogOdds selector target count
  return (toFloating (fromLogOdds value) :: Double)

-- Compute matching log-odds and probability fields from one binary-indicator candidate distribution.
binaryIndicatorFields :: T.Text -> Modifiable Int -> ContextAction Object
binaryIndicatorFields label selector = do
  logOdds <- condLogOdds selector 1 2
  return [ (toJSONKey (T.append (T.pack "LogOdds") label), toJSON logOdds)
         , (toJSONKey (T.append (T.pack "Pr") label),
            toJSON (toFloating (fromLogOdds logOdds) :: Double))
         ]

-- Report each categorical state's conditional probability and its odds against all other states.
categoricalIndicatorFields :: T.Text -> Modifiable Int -> Int -> ContextAction Object
categoricalIndicatorFields label selector count = do
  logOdds <- condLogOddsValues selector count
  return $ concat
    [ [ (toJSONKey (fieldName "LogOdds" index), toJSON value)
      , (toJSONKey (fieldName "Pr" index),
         toJSON (toFloating (fromLogOdds value) :: Double))
      ]
    | (index, value) <- zip [0..] (U.toList logOdds)
    ]
  where
    fieldName prefix index =
      T.concat [T.pack prefix, label, T.pack "[", T.pack (show index), T.pack "]"]
