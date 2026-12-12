module MCMC.Types (module MCMC.Types,
                   module Numeric.Log,
                   module Range)
    where

import Numeric.Log
import Range
import Compiler.FFI.Import (CInput)

data Sampler

newtype ContextIndex = ContextIndex Int
    deriving newtype CInput

newtype ContextAction a =
    ContextAction { runContextAction :: ContextIndex -> IO a }

instance Functor ContextAction where
    fmap f action =
        ContextAction $ \context -> fmap f (runContextAction action context)

instance Applicative ContextAction where
    pure value = ContextAction $ \_ -> pure value

    -- Evaluate both applicative operands against the same context.
    function <*> action = ContextAction $ \context -> do
        f <- runContextAction function context
        value <- runContextAction action context
        pure (f value)

instance Monad ContextAction where
    -- Run both sides of a dependent calculation against the same context.
    action >>= next = ContextAction $ \context -> do
        value <- runContextAction action context
        runContextAction (next value) context

-- Pass the same sampler to nested kernels with runTK. For a custom kernel that
-- takes just the context, replace "TransitionKernel f" with "simpleTransitionKernel f".
data TransitionKernel = TransitionKernel (Sampler -> ContextIndex -> IO ())

simpleTransitionKernel :: (ContextIndex -> IO ()) -> TransitionKernel
simpleTransitionKernel kernel = TransitionKernel $ \_ -> kernel

runTK :: Sampler -> ContextIndex -> TransitionKernel -> IO ()
runTK sampler c (TransitionKernel kernel) = kernel sampler c

data Proposal = Proposal (ContextIndex -> IO (Log Double))

-- It is unfortunate that modifiable-ness is not visible at the type level.
type Modifiable a = a
