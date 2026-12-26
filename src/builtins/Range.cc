#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/value-args.hh"
#include "util/bounds.hh"

extern "C" closure value_function_get_bounds(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& L = arg0.as_<R::RMaybe>();
    const auto& arg1 = args.value(1);
    const auto& U = arg1.as_<R::RMaybe>();

    Box<bounds<double>> b;

    if (L)
        b.lower_bound = L->as_double();
    if (U)
        b.upper_bound = U->as_double();
  
    return b;
}

extern "C" closure value_function_get_integer_bounds(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& L = arg0.as_<R::RMaybe>();
    const auto& arg1 = args.value(1);
    const auto& U = arg1.as_<R::RMaybe>();

    Box<bounds<haskell_int>> b;

    if (L)
        b.lower_bound = L->as_int();
    if (U)
        b.upper_bound = U->as_int();
  
    return b;
}
