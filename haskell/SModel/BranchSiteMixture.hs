module SModel.BranchSiteMixture where

import           Probability.Distribution.Discrete
import           Numeric.LinearAlgebra
import           Bio.Alphabet (HasSMap(..), HasAlphabet(..))
import           Foreign.Vector
import           Graph
import qualified Numeric.LinearAlgebra as M
import           SModel.Rate
import           SModel.Simple
import           SModel.Property
import           Markov (CTMC(..), qExp)
import           SModel.MixtureModel (averageStartFreqs)
import           Reversible
import qualified Data.Map as Map
import qualified Data.Vector.Unboxed as U

{- NOTE: As branch lengths approach 0, this approaches a CTMC model with Q = meanMatrix Qs -}

data BranchSiteMixture m =
    BranchSiteMixture
        (Discrete m)
        IsEqSame
        ComponentAnnotations

instance Scalable m => Scalable (BranchSiteMixture m) where
    scaleBy x (BranchSiteMixture d e annotations) =
        BranchSiteMixture (scaleBy x d) e (scaleComponentAnnotations x annotations)

-- The model rate is the average of the Q matrix rates.
instance RateModel m => RateModel (BranchSiteMixture m) where
    rate (BranchSiteMixture d _ _) = rate d

instance HasAlphabet m => HasAlphabet (BranchSiteMixture m) where
    getAlphabet (BranchSiteMixture d _ _) = getAlphabet d

instance HasSMap m => HasSMap (BranchSiteMixture m) where
    getSMap (BranchSiteMixture d _ _) = getSMap q
        where Discrete ((q,_):_) = d

{- How should we scale the rate matrices?
   All Q matrices should be scaled by the same amount.

   The BUSTED paper does not specify a rescaling factor for the Q matrices.
   However, it says that branch lengths are fixed after optimization under a GTR model.
   Thus it makes sense to define the average rate to be 1.

   Currently (Dec 2024) phyloCTMC sets the average rate to be 1, so we do not need to
     divide by the model rate in branchTransitionP.
 -}

meanMatrix (Discrete mps) = foldl1 (+) [scale p m | (m,p) <- mps]


{-
  If there is a single model, then the reversibility and stationarity are the same as the single model.
  If we claim that all the models have the same equilibrium then the total is EqRev if all of them are, and EqNonRev, if all of them are, and NonEq otherwise.
  If any of the models is NonEq, then this is NonEq.
-}

instance CheckReversible m => CheckReversible (BranchSiteMixture m) where
    getReversibility (BranchSiteMixture (Discrete [(m,_)]) _       _) = getReversibility m
    getReversibility (BranchSiteMixture ms                 SameEqs _) = getReversibility ms
    getReversibility _                                               = NonEq

instance (HasSMap m, CTMC m, HasAlphabet m, HasBranchLengths t, SimpleSModel t m) => SimpleSModel t (BranchSiteMixture m) where
    branchTransitionP (SModelOnTree tree (BranchSiteMixture m r _)) b = [ meanMatrix $ (qExp . scaleBy (branchLength tree b)) <$> m ]
    distribution _ = [1]
    stateLetters (SModelOnTree _ smodel) = getSMap model
        where BranchSiteMixture (Discrete models) _ _ = smodel
              (model,_):_ = models
    -- BUSTED's stationary components share equilibrium frequencies, so any component supplies its
    -- root frequencies. For MaybeDiffEqs we average the component starting frequencies by weight.
    -- This choice is independent of component order up to rounding. The mixture need not have
    -- a common equilibrium across branch lengths, and this average need not be stationary.
    componentFrequencies (SModelOnTree _ (BranchSiteMixture models SameEqs _)) =
        [getStartFreqs (component models 0)]
    componentFrequencies (SModelOnTree _ (BranchSiteMixture models MaybeDiffEqs _)) =
        [averageStartFreqs models]

instance HasSMap m => HasStateProperties (BranchSiteMixture m) where
    getStatePropertyFunctions (BranchSiteMixture _ _ (ComponentAnnotations properties _)) = properties
    setStateProperty name property (BranchSiteMixture d e (ComponentAnnotations properties conditions)) =
        BranchSiteMixture d e (ComponentAnnotations (Map.insert name property properties) conditions)
    nPropertyStates model = U.length (getSMap model)

instance HasComponentConditions (BranchSiteMixture m) where
    getComponentConditions (BranchSiteMixture _ _ (ComponentAnnotations _ conditions)) = conditions
    setComponentCondition name value (BranchSiteMixture d e (ComponentAnnotations properties conditions)) =
        BranchSiteMixture d e (ComponentAnnotations properties (Map.insert name value conditions))

-- Matrix mixtures do not lift inner component properties yet.  Direct
-- homogeneous properties, such as ASRV rate tags, are still well-defined.
instance (HasSMap m, HasProperties t m) => HasProperties t (BranchSiteMixture m) where
    getProperties (SModelOnTree _ model) = statePropertyMapToComponentPropertyMap $ getStateProperties model
    getConditions (SModelOnTree tree model@(BranchSiteMixture components _ _)) =
        mergeOrConditionMaps (getComponentConditions model) (getConditions (SModelOnTree tree components))
