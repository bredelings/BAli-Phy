#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"
#include "computation/operation.hh"
#include "computation/runtime/ast.hh"
#include "Vector.hh"
#include "util/dense-matrix.hh"

#include "computation/machine/gcobject.hh"
#include "immer/set.hpp"
#include <map>
#include <limits>
#include <memory>

using std::vector;

typedef Box<immer::set<haskell_int>> IntSet;

extern "C" R::Exp simple_function_empty(vector<R::Exp>& /*args*/)
{
    IntMap m;

    return m;
}

extern "C" closure value_function_singleton(const ValueArgs& args)
{
    auto key = args.value(0).as_int();

    int v_reg = args.reg_for_slot(1);

    IntMap m;

    m.insert(key,v_reg);

    return {m};
}

extern "C" R::Exp simple_function_size(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    auto& m = arg0.as_<IntMap>();


    return static_cast<haskell_int>(m.size());
}

extern "C" R::Exp simple_function_member(vector<R::Exp>& args)
{
    auto key = get_arg(args).as_int();

    auto arg1 = get_arg(args);
    auto& m = arg1.as_<IntMap>();

    return m.has_key(key);
}

// Return a lazy Maybe: Just retains the existing value register without evaluating it.
extern "C" closure value_function_lookup(const ValueArgs& args)
{
    auto key = args.value(0).as_int();
    const auto& map_value = args.value(1);
    auto result = map_value.as_<IntMap>().lookup(key);
    if (result)
        return {R::ConstructorApp("Data.Maybe.Just", 1, {R::IndexVar(0)}), {*result}};
    return {R::ConstructorApp("Data.Maybe.Nothing", 0, {})};
}

// Forward the selected register directly; neither candidate is forced during selection.
extern "C" closure value_function_findWithDefault(const ValueArgs& args)
{
    auto key = args.value(1).as_int();
    const auto& map_value = args.value(2);
    auto result = map_value.as_<IntMap>().lookup(key);
    int result_reg = result ? *result : args.reg_for_slot(0);
    return {R::IndexVar(0), {result_reg}};
}

// Return the entry by reference so the lookup does not demand the stored value.
extern "C" closure value_function_subscript(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto key = args.value(1).as_int();
    const auto& m = arg0.as_<IntMap>();

    auto result = m.lookup(key);
    if (not result)
        throw myexception()<<"IntMap.!: key "<<key<<" not found in map of size "<<m.size();

    return {R::IndexVar(0), {*result}};
}

extern "C" closure value_function_map(const ValueArgs& args)
{
    const auto& m = args.value(1).as_<IntMap>();

    IntMap m2;

    for(auto& [k,r1]: m)
    {
        int r2 = args.allocate(closure(R::apply(R::IndexVar(1), {R::IndexVar(0)}),
                                       {args.reg_for_slot(0), r1}));
        m2.insert(k,r2);
    }

    return m2;
}

extern "C" closure value_function_mapWithKey(const ValueArgs& args)
{
    const auto& m = args.value(1).as_<IntMap>();

    IntMap m2;

    for(auto& [k,r_val]: m)
    {
        int r_key = args.allocate({k});
        int r_val2 = args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                           {args.reg_for_slot(0), r_key, r_val}));
        m2.insert(k,r_val2);
    }

    return m2;
}

extern "C" closure value_function_delete(const ValueArgs& args)
{
    auto key = args.value(0).as_int();

    auto m = args.value(1).as_<IntMap>();

    m.erase(key);

    return m;
}


extern "C" closure value_function_insert(const ValueArgs& args)
{
    auto key = args.value(0).as_int();

    int v_reg = args.reg_for_slot(1);

    auto m = args.value(2).as_<IntMap>();

    m.insert(key,v_reg);

    return m;
}

extern "C" closure value_function_insertWith(const ValueArgs& args)
{
    int f_reg = args.reg_for_slot(0);
    auto key   = args.value(1).as_int();
    int new_reg = args.reg_for_slot(2);

    auto m = args.value(3).as_<IntMap>();

    if (m.has_key(key))
    {
        int old_reg = m[key];
        int combined_reg = args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                 {f_reg, new_reg, old_reg}));
        m.insert(key, combined_reg);
    }
    else
        m.insert(key, new_reg);

    return m;
}

// Export keys directly into contiguous native Int storage; Haskell obtains
// the logical length from the completed native owner.
extern "C" closure value_function_keys(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& m = arg0.as_<IntMap>();

    if (m.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"IntMap.keys: key count exceeds the native indexing limit";

    int count = static_cast<int>(m.size());
    object_ptr<Box<DenseVector<haskell_int>>> keys(new Box<DenseVector<haskell_int>>(count));
    int index = 0;
    for(auto& [k,v]: m)
        (*keys)(index++) = k;

    return keys;
}

extern "C" closure value_function_union(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);

    auto& m1 = arg0.as_<IntMap>();
    auto& m2 = arg1.as_<IntMap>();

    // Loop over the smaller map
    if (m2.size() < m1.size())
    {
        // Prefer the left value on collisions
        auto m3 = m1;
        for(auto& [k,v]: m2)
        {
            if (not m3.has_key(k))
                m3.insert(k,v);
        }
        return m3;
    }
    else
    {
        // Prefer the left value on collisions
        auto m3 = m2;
        for(auto& [k,v]: m1)
            m3.insert(k,v);
        return m3;
    }
}

extern "C" closure value_function_unionWith(const ValueArgs& args)
{
    const auto& left = args.value(1).as_<IntMap>();
    const auto& right = args.value(2).as_<IntMap>();

    // Iterate over the smaller map, keeping the original argument order for collisions.
    // Allocate all applications before copying any lazy references into the result.
    // GC can redirect the inputs during allocation, but cannot update a local map.
    bool smaller_left = left.size() <= right.size();
    const auto& small = smaller_left ? left : right;
    const auto& large = smaller_left ? right : left;
    vector<int> applications;
    for (const auto& [key, value]: small)
        if (auto other = large.lookup(key))
        {
            int x = smaller_left ? value : *other;
            int y = smaller_left ? *other : value;
            applications.push_back(args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                          {args.reg_for_slot(0), x, y})));
        }

    auto result = large;
    auto next = applications.begin();
    for (const auto& [key, value]: small)
        result.insert(key, large.has_key(key) ? *next++ : value);
    return result;
}

extern "C" closure value_function_difference(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    auto& m1 = arg0.as_<IntMap>();
    auto& m2 = arg1.as_<IntMap>();

    // Loop over the smaller map
    if (m1.size() < m2.size())
    {
        IntMap m3;
        for(auto& [k,v]: m1)
        {
            if (not m2.has_key(k))
                m3.insert(k,v);
        }
        return m3;
    }
    else
    {
        // Prefer the left value on collisions
        auto m3 = m1;
        for(auto& [k,v]: m2)
            m3.erase(k);
        return m3;
    }
}

extern "C" closure value_function_disjoint(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    auto& m1 = arg0.as_<IntMap>();
    auto& m2 = arg1.as_<IntMap>();

    // Loop over the smaller map
    int E = 1;
    if (m1.size() < m2.size())
    {
        for(auto& [k,v]: m1)
            if (m2.has_key(k))
                E = 0;
    }
    else
    {
        for(auto& [k,v]: m2)
            if (m1.has_key(k))
                E = 0;
    }
    return E;
}

extern "C" closure value_function_intersection(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    auto& m1 = arg0.as_<IntMap>();
    auto& m2 = arg1.as_<IntMap>();

    // Left-biased intersection - use the value from the left map

    // Loop over the smaller map
    IntMap m3;
    if (m1.size() < m2.size())
    {
        for(auto& [k,v1]: m1)
            if (m2.has_key(k))
                m3.insert(k,v1);
    }
    else
    {
        for(auto& [k,v2]: m2)
            if (m1.has_key(k))
            {
                int v1 = m1[k];
                m3.insert(k,v1);
            }
    }
    return m3;
}

extern "C" closure value_function_intersectionWith(const ValueArgs& args)
{
    const auto& m1 = args.value(1).as_<IntMap>();
    const auto& m2 = args.value(2).as_<IntMap>();

    // Loop over the smaller map
    IntMap m3;
    if (m1.size() < m2.size())
    {
        for(auto& [k,v1_reg]: m1)
        {
            if (m2.has_key(k))
            {
                int v2_reg = m2[k];
                int v3_reg = args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {args.reg_for_slot(0), v1_reg, v2_reg}));
                m3.insert(k, v3_reg);
            }
        }

    }
    else
    {
        for(auto& [k,v2_reg]: m2)
        {
            if (m1.has_key(k))
            {
                int v1_reg = m1[k];
                int v3_reg = args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {args.reg_for_slot(0), v1_reg, v2_reg}));
                m3.insert(k, v3_reg);
            }
        }

    }
    return m3;
}

extern "C" closure value_function_fromSet(const ValueArgs& args)
{
    const auto& S = args.value(1).as_<IntSet>();

    IntMap m;
    for(auto& k: S)
    {
        int r1 = args.allocate(k);
        int r2 = args.allocate(closure(R::apply(R::IndexVar(1), {R::IndexVar(0)}),
                                       {args.reg_for_slot(0), r1}));
        m.insert(k,r2);
    }

    return m;
}

// Pair an unboxed key view with lazy boxed-vector element registers without
// evaluating the values or allocating intermediate Haskell associations.
extern "C" closure builtin_function_fromDistinctKeysAndValues(OperationArgs& Args)
{
    int key_offset = Args.evaluate_slot_to_value(0).as_cpp_int();
    int key_count = Args.evaluate_slot_to_value(1).as_cpp_int();
    auto keys_value = Args.evaluate_slot_to_value(2);
    const auto& keys = keys_value.as_<Box<DenseVector<haskell_int>>>();

    int values_reg = Args.evaluate_slot_use(3);
    const auto& value_regs = boxed_vector_element_regs(Args.memory().closure_at(values_reg));
    if (static_cast<std::size_t>(key_count) != value_regs.size())
        throw myexception()<<"IntMap.fromDistinctKeysAndValues: key length "<<key_count
                           <<" differs from value length "<<value_regs.size();

    IntMap result;
    for (int index = 0; index < key_count; index++)
        result.insert(keys(key_offset + index), value_regs[index]);

    if (result.size() != key_count)
        throw myexception()<<"IntMap.fromDistinctKeysAndValues: duplicate key";

    return result;
}

extern "C" closure value_function_keysSet(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& m = arg0.as_<IntMap>();

    IntSet keys;

    for(auto& [k,v]: m)
        keys = keys.insert(k);

    return keys;
}


extern "C" closure value_function_restrictKeys(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& map0 = arg0.as_<IntMap>();

    const auto& arg1 = args.value(1);
    auto& keys = arg1.as_<IntSet>();

    object_ptr<IntMap> result = new IntMap;;

    for(auto& k: keys)
	if (map0.has_key(k))
	    result->insert(k, map0[k]);

    return result;
}

namespace
{
    // The interpreter has evaluated every selected entry in traversal order.
    closure pack_values(const ValueArgs& args)
    {
        object_ptr<R::RVector> values(new R::RVector);
        values->reserve(args.n_args());
        for (int i = 0; i < args.n_args(); ++i)
            values->push_back(args.value(i));
        return values;
    }

    // The payload's map determines the order of its values. The first input is the
    // already observed map, and the following inputs are exactly its entries.
    closure pack_map(const ValueArgs& args)
    {
        const auto& map = args.value(0).as_<IntMap>();
        object_ptr<R::RIntMap> result(new R::RIntMap);
        int slot = 1;
        for (const auto& [key, _]: map)
            result->emplace(key, args.value(slot++));
        return result;
    }

    // Discard all forced values, including their registers, once the block has run.
    closure return_unit(const ValueArgs&)
    {
        return closure(R::ConstructorApp("()", 0, {}));
    }

    // Collect the original entry registers in the native order used by keys and elems.
    closure::Env_t entry_regs(const IntMap& map)
    {
        closure::Env_t entries;
        entries.reserve(map.size());
        for (auto [_, r]: map)
            entries.push_back(r);
        return entries;
    }

    const object_ptr<const Operation> unit_after_forces = new Operation(return_unit, "IntMap:returnUnit");
    const object_ptr<const Operation> pack_vector_entries = new Operation(pack_values, "IntMap:packValues");
    const object_ptr<const Operation> pack_map_entries = new Operation(pack_map, "IntMap:packMap");
}

// Parallel selections on different maps must follow the same set traversal order.
extern "C" closure value_function_restrictKeysToVector(const ValueArgs& args)
{
    const auto& map = args.value(0).as_<IntMap>();
    const auto& keys = args.value(1).as_<IntSet>();
    closure::Env_t entries;
    entries.reserve(keys.size());
    for (auto key: keys)
        entries.push_back(map[key]);
    return make_use_force_block(std::move(entries), use_force_mode::use, pack_vector_entries);
}

extern "C" closure value_function_withoutKeys(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto result = arg0.as_<IntMap>();

    const auto& arg1 = args.value(1);
    auto& keys = arg1.as_<IntSet>();

    for(auto& k: keys)
	result.erase(k);

    return result;
}

extern "C" closure value_function_esubscript(const ValueArgs& args)
{
    auto key = args.value(1).as_int();

    const auto& arg0 = args.value(0);
    auto& m = arg0.as_<R::RIntMap>();

    return m.at(key);
}

extern "C" closure value_function_ekeysSet(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    auto& m = arg0.as_<R::RIntMap>();

    IntSet keys;

    for(auto& [k,v]: m)
        keys = keys.insert(k);

    return keys;
}

// The map may change. Its value and the entry registers it selects remain
// fixed in the returned block, even if the values at those entries change.
extern "C" closure value_function_exportIntMap(const ValueArgs& args)
{
    const auto& map = args.value(0).as_<IntMap>();
    closure::Env_t entries;
    entries.reserve(1 + map.size());
    entries.push_back(args.retain_used_value(0));
    for (auto [_, r]: map)
        entries.push_back(r);
    return make_use_force_block(std::move(entries), use_force_mode::use, pack_map_entries);
}

// A USE observes each value, whereas forceAll only demands it.
extern "C" closure value_function_toVector(const ValueArgs& args)
{
    auto entries = entry_regs(args.value(0).as_<IntMap>());
    return make_use_force_block(std::move(entries), use_force_mode::use, pack_vector_entries);
}

extern "C" closure value_function_forceAll(const ValueArgs& args)
{
    auto entries = entry_regs(args.value(0).as_<IntMap>());
    return make_use_force_block(std::move(entries), use_force_mode::force, unit_after_forces);
}
