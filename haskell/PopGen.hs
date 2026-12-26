module PopGen where

import Compiler.FFI.Import (CInput)
import Probability
import Range
import Bio.Alignment.Matrix
import Numeric.LinearAlgebra
import Numeric.LinearAlgebra.Data
import qualified Data.Vector.Unboxed as U
import Data.Vector.Unboxed.Internal (intVectorNativeView)

data VVI -- Vector<Vector<int>>

instance CInput VVI

foreign import vcall @U "PopGen:read_phase_file" builtin_read_phase_file :: CPPString -> IO (EVector (EVector Int))
foreign import vcall @U "PopGen:read_phase2_file" builtin_read_phase2_file :: CPPString -> IO (EVector (EVector Int))
foreign import vcall @U "PopGen:remove_2nd_allele" remove_2nd_allele :: EVector a -> EVector a
foreign import vcall @U "PopGen:allele_frequency_spectrum" allele_frequency_spectrum :: EVector Int -> EVector Int

read_phase_file filename = fmap (map vectorToList . vectorToList) $ builtin_read_phase_file (list_to_string filename)

read_phase2_file filename = fmap (map vectorToList . vectorToList) $ builtin_read_phase2_file (list_to_string filename)

----------------------------------
foreign import vcall @U "PopGen:ewens_sampling_probability" ewens_sampling_probability :: Double -> EVector Int -> Log Double

data AFS = AFS Double

instance Dist AFS where
    type Result AFS = EVector Int
    distName _ = "afs"

instance HasPdf AFS where
    pdf (AFS args) = ewens_sampling_probability args

instance HasAnnotatedPdf AFS

afs args = AFS args

----------------------------------
foreign import vcall @U "PopGen:ewens_sampling_group_probability" ewens_sampling_group_probability :: Double -> VVI -> Log Double
data AFSGroup = AFSGroup Double

instance Dist AFSGroup where
    type Result AFSGroup = VVI
    distName _ = "afsGroup"

instance HasPdf AFSGroup where
    pdf (AFSGroup args) = ewens_sampling_group_probability args

instance HasAnnotatedPdf AFSGroup


afsGroup args = AFSGroup args

---------------------------------
foreign import trcall @U "PopGen:ewens_sampling_mixture_probability" ewensSamplingMixtureNative :: Vector Double -> Vector Double -> VVI -> Log Double
ewens_sampling_mixture_probability thetas ps x = ewensSamplingMixtureNative
    (fromList thetas) (fromList ps) x

data AFSMixture = AFSMixture [Double] [Double]

instance Dist AFSMixture where
    type Result AFSMixture = VVI
    distName _ = "afsMixture"

instance HasPdf AFSMixture where
    pdf (AFSMixture thetas ps) = ewens_sampling_mixture_probability thetas ps

instance HasAnnotatedPdf AFSMixture


afsMixture thetas ps = AFSMixture thetas ps

----------------------------------------
data SelfingCoalescence = SelfingCoalescence Int Double

foreign import vcall @U "PopGen:selfing_coalescence_probability" builtin_selfing_coalescence_probability :: Int -> Double -> Int -> Int -> NativeVector Int -> Log Double
selfing_coalescence_probability n_loci s indicators =
    builtin_selfing_coalescence_probability n_loci s offset count native
  where
    (offset, count, native) = intVectorNativeView (U.fromList indicators)

instance Dist SelfingCoalescence where
    type Result SelfingCoalescence = [Int]
    distName _ = "selfing_coalescence"

instance HasPdf SelfingCoalescence where
    pdf (SelfingCoalescence n_loci s) = selfing_coalescence_probability n_loci s

instance HasAnnotatedPdf SelfingCoalescence

selfing_coalescence n_loci s = SelfingCoalescence n_loci s

----------------------------------------

data LiStephens2003 = LiStephens2003 (U.Vector Int) [(Double,Double,Double)]

foreign import vcall @U "SMC:" li_stephens_2003_composite_likelihood_raw :: Int -> Int -> NativeVector Int -> EVector (EVector Double) -> AlignmentMatrix -> Log Double

li_stephens_2003_composite_likelihood sites rhoFunc alignment =
    li_stephens_2003_composite_likelihood_raw offset count native rhoFuncRaw alignment
  where
    (offset, count, native) = intVectorNativeView sites
    rhoFuncRaw = toVector [toVector [x,start,end] | (x,start,end) <- rhoFunc]

instance Dist LiStephens2003 where
    type Result LiStephens2003 = AlignmentMatrix
    distName _ = "li_stephens_2003"

instance HasPdf LiStephens2003 where
    pdf (LiStephens2003 locs rho) = li_stephens_2003_composite_likelihood locs rho

instance HasAnnotatedPdf LiStephens2003

li_stephens_2003 locs rho = LiStephens2003 (U.fromList locs) rho


----------------------------------------

data WilsonMcVean2006 = WilsonMcVean2006 (Matrix Double) [(Double,Double,Double)] Double

foreign import trcall @U "SMC:wilson_mcvean_2006_composite_likelihood_raw" wilsonMcVeanNative :: Matrix Double -> EVector (EVector Double) -> Double -> AlignmentMatrix -> Log Double

wilson_mcvean_2006_composite_likelihood q rhos theta alignment = wilsonMcVeanNative q rhosRaw theta alignment
    where rhosRaw = toVector [toVector [x,start,end] | (x,start,end) <- rhos]

instance Dist WilsonMcVean2006 where
    type Result WilsonMcVean2006 = AlignmentMatrix
    distName _ = "wilson_mcvean_2006"

instance HasPdf WilsonMcVean2006 where
    pdf (WilsonMcVean2006 q rhos theta) = wilson_mcvean_2006_composite_likelihood q rhos theta

instance HasAnnotatedPdf WilsonMcVean2006

wilson_mcvean_2006 q rhos theta = WilsonMcVean2006 q rhos theta
