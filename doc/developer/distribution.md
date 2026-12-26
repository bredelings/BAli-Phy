% Add a probability distribution to BAli-Phy

Each probability distribution is defined in a module for that distribution.  For example, the normal distribution is defined in `Probability.Distribution.Normal`, which is located at [haskell/Probability/Distribution/Normal.hs](https://github.com/bredelings/BAli-Phy/blob/master/haskell/Probability/Distribution/Normal.hs).  

To make a new distribution `mydist`, you should follow these steps, using the normal distribution as a template:

1. create a new Haskell module `Probability.Distribution.MyDist` in `haskell/Probability/Distribution/MyDist.hs` using `Normal.hs` as a template.
2. create a new c++ function `value_function_mydist_density` in `src/builtins/Distribution.cc` using `value_function_normal_density` as a template.
3. create a new c++ function `value_function_sample_mydist` in `src/builtins/Distribution.cc` using `value_function_sample_normal` as a template.
4. create a new JSON binding in `bindings/distributions/mydist.json` using `bindings/distributions/Normal.json` as a template.

## Declaring the density and sampler

The normal distribution uses [`vcall`](builtin.md#declaring-which-arguments-to-evaluate) for
both operations. The density depends on the two parameters and the observation. The sampler
needs the parameter values to draw a sample, but changing them should not redraw it.

``` Haskell
foreign import vcall @U "Distribution:" normal_density :: Double -> Double -> Double -> Log Double
foreign import vcall @F "Distribution:" sample_normal :: Double -> Double -> IO Double

instance IOSampleable Normal where
    sampleIO (Normal mu sigma) = sample_normal mu sigma

instance HasPdf Normal where
    pdf (Normal mu sigma) x = normal_density mu sigma x
```

The density takes the observation as its last argument. The sampler returns an `IO` action.
A distribution with a quantile function can also implement `ContDist1D`, as in `Normal.hs`.

## C++ sample

Both parameters have already been evaluated when the sampler runs.

``` C++
extern "C" closure value_function_sample_normal(const ValueArgs& args)
{
    double a1 = args.value(0).as_double();
    double a2 = args.value(1).as_double();

    return { gaussian(a1, a2) };
}
```

## C++ density

Return the `log_double_t` density in a `closure`, as in `value_function_normal_density`.
