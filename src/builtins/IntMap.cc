#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/operation.hh"
#include "computation/runtime/ast.hh"
#include "Vector.hh"
#include "util/dense-matrix.hh"

#include "computation/machine/gcobject.hh"
#include "immer/set.hpp"
#include <map>
#include <limits>
#include <memory>

#include <ranges>

namespace views = std::views;

using std::vector;

typedef Box<immer::set<haskell_int>> IntSet;

extern "C" R::Exp simple_function_empty(vector<R::Exp>& /*args*/)
{
    IntMap m;

    return m;
}

extern "C" closure builtin_function_singleton(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(0).as_int();

    int v_reg = Args.reg_for_slot(1);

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
extern "C" closure builtin_function_lookup(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(0).as_int();
    auto map_value = Args.evaluate_slot_to_value(1);
    auto result = map_value.as_<IntMap>().lookup(key);
    if (result)
        return {R::ConstructorApp("Data.Maybe.Just", 1, {R::IndexVar(0)}), {*result}};
    return {R::ConstructorApp("Data.Maybe.Nothing", 0, {})};
}

// Forward the selected register directly; neither candidate is forced during selection.
extern "C" closure builtin_function_findWithDefault(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(1).as_int();
    auto map_value = Args.evaluate_slot_to_value(2);
    auto result = map_value.as_<IntMap>().lookup(key);
    int result_reg = result ? *result : Args.reg_for_slot(0);
    return {R::IndexVar(0), {result_reg}};
}

extern "C" closure builtin_function_subscript(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(1).as_int();

    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& m = arg0.as_<IntMap>();

    if (not m.has_key(key))
        throw myexception()<<"IntMap.!: key "<<key<<" not found in map of size "<<m.size();

    int result_reg = m[key];

    return {R::IndexVar(0), {result_reg}};
}

extern "C" closure builtin_function_map(OperationArgs& Args)
{
    int f_reg = Args.reg_for_slot(0);

    auto arg1 = Args.evaluate_slot_to_value(1);
    auto& m = arg1.as_<IntMap>();

    IntMap m2;

    for(auto& [k,r1]: m)
    {
        int r2 = Args.allocate(closure(R::apply(R::IndexVar(1), {R::IndexVar(0)}),
                                       {f_reg, r1}));
        m2.insert(k,r2);
    }

    return m2;
}

extern "C" closure builtin_function_mapWithKey(OperationArgs& Args)
{
    int f_reg = Args.reg_for_slot(0);

    auto arg1 = Args.evaluate_slot_to_value(1);
    auto& m = arg1.as_<IntMap>();

    IntMap m2;

    for(auto& [k,r_val]: m)
    {
        int r_key = Args.allocate({k});
        int r_val2 = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                           {f_reg, r_key, r_val}));
        m2.insert(k,r_val2);
    }

    return m2;
}

extern "C" closure builtin_function_delete(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(0).as_int();

    auto m = Args.evaluate_slot_to_value(1).as_<IntMap>();

    m.erase(key);

    return m;
}


extern "C" closure builtin_function_insert(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(0).as_int();

    int v_reg = Args.reg_for_slot(1);

    auto m = Args.evaluate_slot_to_value(2).as_<IntMap>();

    m.insert(key,v_reg);

    return m;
}

extern "C" closure builtin_function_insertWith(OperationArgs& Args)
{
    int f_reg = Args.reg_for_slot(0);
    auto key   = Args.evaluate_slot_to_value(1).as_int();
    int new_reg = Args.reg_for_slot(2);

    auto m = Args.evaluate_slot_to_value(3).as_<IntMap>();

    if (m.has_key(key))
    {
        int old_reg = m[key];
        int combined_reg = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                 {f_reg, new_reg, old_reg}));
        m.insert(key, combined_reg);
    }
    else
        m.insert(key, new_reg);

    return m;
}

// Export keys directly into contiguous native Int storage; Haskell obtains
// the logical length from the completed native owner.
extern "C" closure builtin_function_keys(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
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

extern "C" closure builtin_function_union(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto arg1 = Args.evaluate_slot_to_value(1);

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

extern "C" closure builtin_function_unionWith(OperationArgs& Args)
{
    int f_reg = Args.reg_for_slot(0);
    auto arg1 = Args.evaluate_slot_to_value(1);
    auto arg2 = Args.evaluate_slot_to_value(2);
    auto& m1 = arg1.as_<IntMap>();
    auto& m2 = arg2.as_<IntMap>();

    // optimize: loop over whichever of m1 or m2 is smaller
    if (m2.size() < m1.size())
    {
        auto m3 = m1;
        for(auto& [key, v2_reg]: m2)
        {
            if (m3.has_key(key))
            {
                int v1_reg = m3[key];
                int v3_reg = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {f_reg, v1_reg, v2_reg}));
                m3.insert(key, v3_reg);
            }
            else
                m3.insert(key, v2_reg);
        }

        return m3;
    }
    else
    {
        auto m3 = m2;
        for(auto& [key, v1_reg]: m1)
        {
            if (m3.has_key(key))
            {
                int v2_reg = m3[key];
                int v3_reg = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {f_reg, v1_reg, v2_reg}));
                m3.insert(key, v3_reg);
            }
            else
                m3.insert(key, v1_reg);
        }

        return m3;
    }
}

extern "C" closure builtin_function_difference(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto arg1 = Args.evaluate_slot_to_value(1);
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

extern "C" closure builtin_function_disjoint(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto arg1 = Args.evaluate_slot_to_value(1);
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

extern "C" closure builtin_function_intersection(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto arg1 = Args.evaluate_slot_to_value(1);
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

extern "C" closure builtin_function_intersectionWith(OperationArgs& Args)
{
    auto arg1 = Args.evaluate_slot_to_value(1);
    auto arg2 = Args.evaluate_slot_to_value(2);

    int f_reg = Args.reg_for_slot(0);
    auto& m1 = arg1.as_<IntMap>();
    auto& m2 = arg2.as_<IntMap>();

    // Loop over the smaller map
    IntMap m3;
    if (m1.size() < m2.size())
    {
        for(auto& [k,v1_reg]: m1)
        {
            if (m2.has_key(k))
            {
                int v2_reg = m2[k];
                int v3_reg = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {f_reg, v1_reg, v2_reg}));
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
                int v3_reg = Args.allocate(closure(R::apply(R::IndexVar(2), {R::IndexVar(1), R::IndexVar(0)}),
                                                   {f_reg, v1_reg, v2_reg}));
                m3.insert(k, v3_reg);
            }
        }

    }
    return m3;
}

extern "C" closure builtin_function_fromSet(OperationArgs& Args)
{
    int f_reg = Args.reg_for_slot(0);

    auto arg1 = Args.evaluate_slot_to_value(1);
    auto& S = arg1.as_<IntSet>();

    IntMap m;
    for(auto& k: S)
    {
        int r1 = Args.allocate(k);
        int r2 = Args.allocate(closure(R::apply(R::IndexVar(1), {R::IndexVar(0)}),
                                       {f_reg, r1}));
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

extern "C" closure builtin_function_keysSet(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& m = arg0.as_<IntMap>();

    IntSet keys;

    for(auto& [k,v]: m)
        keys = keys.insert(k);

    return keys;
}


extern "C" closure builtin_function_restrictKeys(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& map0 = arg0.as_<IntMap>();

    auto arg1 = Args.evaluate_slot_to_value(1);
    auto& keys = arg1.as_<IntSet>();

    object_ptr<IntMap> result = new IntMap;;

    for(auto& k: keys)
	if (map0.has_key(k))
	    result->insert(k, map0[k]);

    return result;
}

// Build selected IntMap values directly; sibling entry USEs inherit only the
// map and key-set contingencies, never earlier entry values.
extern "C" closure builtin_function_restrictKeysToVector(OperationArgs& Args)
{
    auto [map_arg,map_is_cont] = Args.evaluate_slot_to_value_with_contingency(0);
    const auto& map = map_arg.as_<IntMap>();

    // The order for a specific keys object should remain unchanged.
    auto [keys_arg, keys_are_cont] = Args.evaluate_slot_to_value_with_contingency(1);
    auto& keys = keys_arg.as_<IntSet>();

    object_ptr<R::RVector> result = new R::RVector;
    result->reserve(keys.size());

    for(auto key: keys)
    {
        int r = map[key];
        int value_reg = Args.evaluate_reg_use(r, map_is_cont | keys_are_cont);
        result->push_back(Args.memory().closure_at(value_reg).get_code());
    }
    return result;
}

extern "C" closure builtin_function_withoutKeys(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto result = arg0.as_<IntMap>();

    auto arg1 = Args.evaluate_slot_to_value(1);
    auto& keys = arg1.as_<IntSet>();

    for(auto& k: keys)
	result.erase(k);

    return result;
}

extern "C" closure builtin_function_esubscript(OperationArgs& Args)
{
    auto key = Args.evaluate_slot_to_value(1).as_int();

    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& m = arg0.as_<R::RIntMap>();

    return m.at(key);
}

extern "C" closure builtin_function_ekeysSet(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    auto& m = arg0.as_<R::RIntMap>();

    IntSet keys;

    for(auto& [k,v]: m)
        keys = keys.insert(k);

    return keys;
}

extern "C" closure builtin_function_forceAll(OperationArgs& Args)
{
    auto map_arg = Args.evaluate_slot_to_value_with_contingency(0);
    auto& map = map_arg.value.as_<IntMap>();

    // Entry FORCEs are siblings controlled only by the map representation.
    for(auto& [_,r]: map)
	Args.evaluate_reg_force(r, map_arg.edge_contingency);

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_exportIntMap(OperationArgs& Args)
{
    auto [map_arg, map_is_cont] = Args.evaluate_slot_to_value_with_contingency(0);
    auto& map = map_arg.as_<IntMap>();

    object_ptr<R::RIntMap>  m2(new R::RIntMap);

    // The local IntMap object is not a machine GC root, so pin all entry regs
    // while evaluating values discovered through the map.
    std::vector<int> tmp;
    for(auto& [_,reg]: map)
    {
        Args.stack_push(reg);
        tmp.push_back(reg);
    }

    // Entry USEs are siblings controlled only by the map representation.
    for(auto& [key,reg]: map)
    {
        int value_reg = Args.evaluate_reg_use(reg, map_is_cont);
        auto value = Args.memory().closure_at(value_reg).get_code();
	m2->insert({key, value});
    }

    // Unreserve the value regs
    for(auto& reg: tmp | views::reverse)
    {
        Args.stack_pop(reg);
    }

    return m2;
}

extern "C" closure builtin_function_toVector(OperationArgs& Args)
{
    auto [map_arg, map_is_cont] = Args.evaluate_slot_to_value_with_contingency(0);
    auto& map = map_arg.as_<IntMap>();

    object_ptr<R::RVector>  v(new R::RVector);
    // The local IntMap object is not a machine GC root, so pin all entry regs
    // while evaluating values discovered through the map.
    std::vector<int> tmp;
    for(auto& [_,reg]: map)
    {
        Args.stack_push(reg);
        tmp.push_back(reg);
    }

    // Entry USEs are siblings controlled only by the map representation.
    for(auto& [key,reg]: map)
    {
        int value_reg = Args.evaluate_reg_use(reg, map_is_cont);
        v->push_back( Args.memory().closure_at(value_reg).get_code() );
    }

    // Unreserve the value regs
    for(auto& reg: tmp | views::reverse)
    {
        Args.stack_pop(reg);
    }

    return v;
}
