module Parameters where

import Range
import Foreign.String     -- for list_to_string
import Effect             -- for Effect
import Numeric.ProbDensity (ProbDensity)

-- An Effect may be a node in a graph??

foreign import vcall @R "Modifiables:" modifiable :: a -> a

foreign import vcall @U "Modifiables:" registerPrior :: Effect -> ProbDensity -> IO Effect

foreign import vcall @U "Modifiables:" registerLikelihood :: a -> ProbDensity -> IO Effect

foreign import vcall RUU "Modifiables:registerInEdge" builtin_registerInEdge :: a -> Effect -> CPPString -> IO Effect
registerInEdge var dist role = builtin_registerInEdge var dist (list_to_string role)

foreign import vcall UF "Modifiables:" registerOutEdge :: Effect -> a -> IO Effect

-- FIXME: Eliminate the CPPString, and allow each dist to only have one property
foreign import vcall URU "Modifiables:registerDistProperty" builtinRegisterDistProperty :: d -> a -> CPPString -> IO Effect
registerDistProperty dist value property = builtinRegisterDistProperty dist value (list_to_string property)

foreign import vcall @U "Modifiables:registerDist" builtinRegisterDist :: CPPString -> Int -> IO Effect
-- The extra parameter to prevent invocations out of functions being floated
-- out of let statements by referencing a local variable.
registerDistSample  name = builtinRegisterDist (list_to_string name) 0
registerDistObserve name = builtinRegisterDist (list_to_string name) 1

foreign import vcall @R "Modifiables:changeable_apply" ($?) :: (a -> b) -> a -> b

-- Make into an IO operation to prevent  floating.
foreign import vcall @R "Modifiables:" modifiable_apply :: (a -> b) -> a -> IO b
modifiableIO action = modifiable_apply unsafePerformIO action
