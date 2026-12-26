#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"
#include "util/dense-matrix.hh"

#include "immer/set.hpp"
#include <algorithm>
#include <limits>

typedef Box<immer::set<haskell_int>> IntSet;

using std::vector;

extern "C" R::Exp simple_function_empty(vector<R::Exp>& /*args*/)
{
    IntSet S;

    return S;
}

extern "C" R::Exp simple_function_singleton(vector<R::Exp>& args)
{
    auto key = get_arg(args).as_int();

    IntSet S;

    S = S.insert(key);

    return S;
}

extern "C" R::Exp simple_function_size(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    auto& S = arg0.as_<IntSet>();

    return static_cast<haskell_int>(S.size());
}

extern "C" R::Exp simple_function_member(vector<R::Exp>& args)
{
    auto e= get_arg(args).as_int();

    auto arg1 = get_arg(args);
    auto& S = arg1.as_<IntSet>();

    return (bool)S.find(e);
}

extern "C" closure value_function_delete(const ValueArgs& args)
{
    auto e = args.value(0).as_int();

    const auto& arg1 = args.value(1);
    auto S = arg1.as_<IntSet>();

    S = S.erase(e);

    return S;
}


extern "C" closure value_function_insert(const ValueArgs& args)
{
    auto e = args.value(0).as_int();

    auto S = args.value(1).as_<IntSet>();

    S = S.insert(e);

    return S;
}

// Export keys directly into contiguous native Int storage; Haskell obtains
// the logical length from the completed native owner.
extern "C" closure value_function_keys(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S = arg0.as_<IntSet>();

    if (S.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"IntSet.keys: key count exceeds the native indexing limit";

    int count = static_cast<int>(S.size());
    object_ptr<Box<DenseVector<haskell_int>>> keys(new Box<DenseVector<haskell_int>>(count));
    int index = 0;
    for(auto& k: S)
        (*keys)(index++) = k;

    return keys;
}

// Copy an IntSet into one native vector and sort the contiguous integers numerically.
extern "C" closure builtin_function_toAscVector(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& S = arg0.as_<IntSet>();

    if (S.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"IntSet.toAscVector: key count exceeds the native indexing limit";

    int count = static_cast<int>(S.size());
    object_ptr<Box<DenseVector<haskell_int>>> keys(new Box<DenseVector<haskell_int>>(count));
    int index = 0;
    for(auto& key: S)
        (*keys)(index++) = key;

    if (count > 1)
        std::sort(keys->data(), keys->data() + count);

    return keys;
}

extern "C" closure value_function_union(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();
    const auto& arg1 = args.value(1);
    auto& S2 = arg1.as_<IntSet>();

    // Loop over the smaller map
    if (S2.size() < S1.size())
    {
        auto S3 = S1;
        for(auto& k: S2)
            S3 = S3.insert(k);
        return S3;
    }
    else
    {
        auto S3 = S2;
        for(auto& k: S1)
            S3 = S3.insert(k);
        return S3;
    }
}

extern "C" closure value_function_difference(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();
    const auto& arg1 = args.value(1);
    auto& S2 = arg1.as_<IntSet>();

    // Loop over the smaller map
    if (S1.size() < S2.size())
    {
        IntSet S3;
        for(auto& k: S1)
            if (not S2.find(k))
                S3 = S3.insert(k);
        return S3;
    }
    else
    {
        auto S3 = S1;
        for(auto& k: S2)
            S3 = S3.erase(k);
        return S3;
    }
}

extern "C" closure value_function_isSubsetOf(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();
    const auto& arg1 = args.value(1);
    auto& S2 = arg1.as_<IntSet>();

    for(auto k: S1)
        if (not S2.find(k))
            return false;

    return true;
}


extern "C" closure value_function_disjoint(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();
    const auto& arg1 = args.value(1);
    auto& S2 = arg1.as_<IntSet>();

    // Loop over the smaller map
    bool disjoint = true;
    if (S1.size() < S2.size())
    {
        for(auto& k: S1)
            if (S2.find(k))
                disjoint = false;
    }
    else
    {
        for(auto& k: S2)
            if (S1.find(k))
                disjoint = false;
    }

    if (disjoint)
        return true;
    else
        return false;
}

extern "C" closure value_function_intersection(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();
    const auto& arg1 = args.value(1);
    auto& S2 = arg1.as_<IntSet>();

    // Optimized for the case when one set is very small.
    IntSet S3;
    if (S1.size() < S2.size())
    {
        for(auto& k: S1)
            if (S2.find(k))
                S3 = S3.insert(k);
    }
    else
    {
        for(auto& k: S2)
            if (S1.find(k))
                S3 = S3.insert(k);
    }
    return S3;
}

extern "C" closure value_function_mapNegate(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& S1 = arg0.as_<IntSet>();

    IntSet S2;
    for(auto b: S1)
	S2 = S2.insert(static_cast<haskell_int>(-std::uint64_t(b)));

    return S2;
}
