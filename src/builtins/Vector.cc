#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include <algorithm>
#include <vector>
#include <limits>
#include "Vector.hh"
#include "computation/machine/gcobject.hh"
#include "computation/operation.hh"
#include "util/myexception.hh"
#include "util/utf8.hh"
#include "computation/machine/graph_register.hh"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"

using std::vector;

namespace
{
    // Construct a boxed Vector whose elements refer to the supplied machine
    // registers without forcing the values stored in those registers.
    closure make_boxed_vector(closure::Env_t registers)
    {
        if (registers.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
            throw myexception()<<"Boxed Vector length exceeds the native indexing limit";
        int length = static_cast<int>(registers.size());
        std::vector<Runtime::Exp> elements(length);
        for(int i = 0; i < length; i++)
            elements[i] = Runtime::IndexVar(length - 1 - i);

        closure result;
        result.Env = std::move(registers);
        result.set_code(Runtime::ConstructorApp("Vector", length,
                                                std::move(elements)));
        return result;
    }

    // The Haskell fold links each new cell to the WHNF of the previous cell. Recover
    // the original order without evaluating any registers. Heads can still be lazy.
    closure::Env_t read_reversed_list(const ValueArgs& args, int slot)
    {
        closure::Env_t elements;
        auto cell = &args.value_closure(slot);
        while (cell->n_constructor_slots())
        {
            elements.push_back(cell->reg_for_constructor_slot(0));
            cell = &args.value_at(cell->reg_for_constructor_slot(1));
        }
        std::reverse(elements.begin(), elements.end());
        return elements;
    }

    const R::Exp cons = R::ConstructorApp(":", 2, {R::IndexVar(1), R::IndexVar(0)});

    bool is_clist_nil(const R::Exp& xs)
    {
        // c_nil is represented by an integer sentinel, and the legacy walker
        // stopped on any integer.
        return xs.is_int();
    }

    R::Exp clist_first(const R::Exp& xs)
    {
        return xs.as_<R::RPair>().first;
    }

    R::Exp clist_second(const R::Exp& xs)
    {
        return xs.as_<R::RPair>().second;
    }
}

// Generate a lazy boxed Vector by retaining one application of the supplied
// function for every index from zero to the requested length minus one.
extern "C" closure value_function_boxedGenerate(const ValueArgs& args)
{
    int length = args.value(0).as_cpp_int();
    if (length < 0)
        throw myexception()<<"Data.Vector.generate: negative length "<<length;

    closure::Env_t elements;
    elements.reserve(length);
    for(int i = 0; i < length; i++)
    {
        int index_reg = args.allocate(i);
        int element_reg = args.allocate(
            closure(Runtime::apply(Runtime::IndexVar(1), {Runtime::IndexVar(0)}),
                    {args.reg_for_slot(1), index_reg}));
        elements.push_back(element_reg);
    }
    return make_boxed_vector(std::move(elements));
}

// Replicate one lazy element register directly, avoiding per-index function
// applications while retaining sharing between every result position.
extern "C" closure value_function_boxedReplicate(const ValueArgs& args)
{
    int length = args.value(0).as_cpp_int();
    if (length < 0)
        throw myexception()<<"Data.Vector.replicate: negative length "<<length;
    if (length == 0)
        return make_boxed_vector(closure::Env_t{});

    int value_reg = args.reg_for_slot(1);
    return make_boxed_vector(closure::Env_t(length, value_reg));
}

// The spine has already been traversed. Only the lazy element references survive.
extern "C" closure value_function_boxedFromReversedList(const ValueArgs& args)
{
    return make_boxed_vector(read_reversed_list(args, 0));
}

// Pad a short prefix with a single shared, unevaluated default.
extern "C" closure value_function_boxedFromReversedPrefix(const ValueArgs& args)
{
    int length = args.value(0).as_cpp_int();
    if (length < 0)
        throw myexception()<<"Data.Vector.Internal.fromListNDefault: negative length "<<length;

    auto elements = read_reversed_list(args, 2);
    elements.resize(length, args.reg_for_slot(1));
    return make_boxed_vector(std::move(elements));
}

// Haskell resolves duplicate updates in source order. Copy the vector once
// and replace the affected registers without demanding the stored values.
extern "C" closure value_function_boxedReplaceFromMap(const ValueArgs& args)
{
    auto elements = boxed_vector_element_regs(args.value_closure(0));
    const auto& updates = args.value(1).as_<IntMap>();
    for (const auto& [index, r]: updates)
    {
        if (index < 0 or static_cast<std::size_t>(index) >= elements.size())
            throw myexception()<<"Data.Vector.Internal: index "<<index
                               <<" is outside vector length "<<elements.size();
        elements[index] = r;
    }
    return make_boxed_vector(std::move(elements));
}

// Return the number of lazy element registers stored by a boxed Vector.
extern "C" closure builtin_function_boxedLength(OperationArgs& Args)
{
    const closure& value = Args.evaluate_reg_to_closure(Args.reg_for_slot(0));
    return {static_cast<int>(boxed_vector_element_regs(value).size())};
}

// Return one lazy boxed Vector element after validating its zero-based index.
extern "C" closure value_function_boxedIndex(const ValueArgs& args)
{
    extern long total_index_op;
    total_index_op++;

    int index = args.value(1).as_cpp_int();
    const auto& elements = boxed_vector_element_regs(args.value_closure(0));
    int length = static_cast<int>(elements.size());
    if (index < 0 or index >= length)
        throw myexception()<<"Data.Vector.!: index "<<index
                           <<" is outside vector length "<<length;
    return closure(Runtime::IndexVar(0), {elements[index]});
}

// Copy a contiguous range of lazy element registers into a new boxed Vector.
extern "C" closure value_function_boxedSlice(const ValueArgs& args)
{
    int start = args.value(0).as_cpp_int();
    int count = args.value(1).as_cpp_int();
    const auto& value_elements = boxed_vector_element_regs(args.value_closure(2));
    int length = static_cast<int>(value_elements.size());
    if (start < 0 or count < 0 or start > length or count > length - start)
        throw myexception()<<"Data.Vector.slice: invalid slice ("<<start<<","<<count
                           <<") for vector length "<<length;
    if (start == 0 and count == length)
        return closure(Runtime::IndexVar(0), {args.retain_used_value(2)});

    closure::Env_t elements(value_elements.begin() + start,
                            value_elements.begin() + start + count);
    return make_boxed_vector(std::move(elements));
}

// Concatenate two boxed Vectors by copying their lazy element register
// references into one result environment.
extern "C" closure value_function_boxedAppend(const ValueArgs& args)
{
    const auto& left = boxed_vector_element_regs(args.value_closure(0));
    const auto& right = boxed_vector_element_regs(args.value_closure(1));

    if (right.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()) - left.size())
        throw myexception()<<"Data.Vector.++: result length exceeds the native indexing limit";
    if (left.empty())
        return closure(Runtime::IndexVar(0), {args.retain_used_value(1)});
    if (right.empty())
        return closure(Runtime::IndexVar(0), {args.retain_used_value(0)});

    closure::Env_t elements;
    elements.reserve(left.size() + right.size());
    elements.insert(elements.end(), left.begin(), left.end());
    elements.insert(elements.end(), right.begin(), right.end());
    return make_boxed_vector(std::move(elements));
}

int vector_value_size(const R::Exp& value)
{
    return value.as_<R::RVector>().size();
}

R::Exp vector_value_at(const R::Exp& value, int index)
{
    return value.as_<R::RVector>()[index];
}

extern "C" R::Exp simple_function_sizeOfString(vector<R::Exp>& args)
{
    return static_cast<haskell_int>(get_arg(args).as_string().size());
}

extern "C" R::Exp simple_function_getStringElement(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    const std::string& s = arg0.as_string();
    int i = get_arg(args).as_cpp_int();

    // Compatibility/raw-byte helper.  Text callers should use
    // decodeUtf8CharAt rather than interpreting this byte as a Char.
    return static_cast<char32_t>(static_cast<unsigned char>(s[i]));
}

// Decode one UTF-8 scalar from a CPPString and return the scalar plus the next
// byte offset, so Haskell can lazily unpack a String without bulk allocation.
extern "C" R::Exp simple_function_decodeUtf8CharAt(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    const std::string& s = arg0.as_string();
    int offset = get_arg(args).as_cpp_int();

    if (offset < 0)
        throw myexception()<<"decodeUtf8CharAt: negative byte offset "<<offset;

    auto decoded = utf8::decode_next(s, static_cast<std::size_t>(offset));
    if (not decoded)
        throw myexception()<<"decodeUtf8CharAt: invalid UTF-8 at byte offset "<<offset;

    if (decoded->next_byte > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"decodeUtf8CharAt: next byte offset exceeds the native indexing limit.";

    return R::RPair(decoded->code_point, static_cast<int>(decoded->next_byte));
}

// Return a byte-indexed CPPString slice, preserving the original register for
// full-string slices and rejecting invalid Haskell Int offsets explicitly.
extern "C" closure builtin_function_cppSubString(OperationArgs& Args)
{
    int offset = Args.evaluate_slot_to_value(1).as_cpp_int();
    int length = Args.evaluate_slot_to_value(2).as_cpp_int();
    std::string s = Args.evaluate_slot_to_value(0).as_string();

    if (offset < 0)
        throw myexception()<<"cppSubString: negative offset "<<offset<<".";

    if (length < 0)
        throw myexception()<<"cppSubString: negative length "<<length<<".";

    auto start = static_cast<std::size_t>(offset);
    auto n = static_cast<std::size_t>(length);

    if (start > s.size())
        throw myexception()<<"cppSubString: offset "<<offset<<" is past string size "<<s.size()<<".";

    if (n > s.size() - start)
        throw myexception()<<"cppSubString: length "<<length<<" exceeds string size "<<s.size()<<" at offset "<<offset<<".";

    if (start == 0 and n == s.size())
	return {R::IndexVar(0),{Args.reg_for_slot(0)}};
    else
	return {s.substr(start,n)};
}

extern "C" R::Exp simple_function_vector_size(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    return vector_value_size(arg0);
}

extern "C" closure builtin_function_set_vector_index(OperationArgs& Args)
{
    auto arg0 = Args.evaluate_slot_to_value(0);
    int i = Args.evaluate_slot_to_value(1).as_cpp_int();
    auto x = Args.evaluate_slot_to_value(2);

    auto& v = const_cast<R::RVector&>(arg0.as_<R::RVector>());
    v[i] = std::move(x);

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" R::Exp simple_function_get_vector_index(vector<R::Exp>& args)
{
    auto arg0 = get_arg(args);
    int i = get_arg(args).as_cpp_int();
    return vector_value_at(arg0, i);
}

extern "C" closure value_function_clist_to_vector(const ValueArgs& args)
{
    R::Exp xs = args.value(0);

    object_ptr<R::RVector> v (new R::RVector);

    for(; not is_clist_nil(xs); xs = clist_second(xs))
        v->push_back(clist_first(xs));

    return v;
}

// Store the values observed by the USE block so a consumer can read the list
// directly, even if a head or tail was computed by a changeable reduction.
extern "C" closure value_function_consValue(const ValueArgs& args)
{
    return {cons, {args.retain_used_value(0), args.retain_used_value(1)}};
}

// Retain the original head for a lazy boxed vector, and only observe the tail.
extern "C" closure value_function_consRef(const ValueArgs& args)
{
    return {cons, {args.reg_for_slot(0), args.retain_used_value(1)}};
}

// Recover source order from the strict left fold in Foreign.CList.
extern "C" closure value_function_reverseListToVector(const ValueArgs& args)
{
    object_ptr<R::RVector> v(new R::RVector);
    auto xs = &args.value_closure(0);
    while (xs->n_constructor_slots())
    {
        v->push_back(args.value_at(xs->reg_for_constructor_slot(0)).get_code());
        xs = &args.value_at(xs->reg_for_constructor_slot(1));
    }
    std::reverse(v->begin(), v->end());
    return v;
}

// Encode in source order so multi-byte UTF-8 sequences remain intact.
extern "C" closure value_function_reversedCharsToString(const ValueArgs& args)
{
    std::string s;
    for (int r: read_reversed_list(args, 0))
        s += utf8::encode(args.value_at(r).get_code().as_char());
    return s;
}

extern "C" closure builtin_function_emptyString(OperationArgs& /*Args*/)
{
    std::string s;

    return s;
}

extern "C" closure value_function_showObject(const ValueArgs& args)
{
    const auto& arg = args.value(0);
    return arg.print();
}
