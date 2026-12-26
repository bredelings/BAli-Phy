#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "builtins/native-vector-input.hh"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"
#include "util/dense-matrix.hh"
#include "util/myexception.hh"

#include <algorithm>
#include <limits>
#include <type_traits>
#include <utility>
#include <vector>

using std::vector;

namespace
{

// Read a runtime scalar using the representation selected by its native
// vector element type.
template <typename T>
T native_scalar(const R::Exp& value)
{
    if constexpr (std::is_same_v<T, haskell_int>)
        return value.as_int();
    else
        return value.as_double();
}

// Allocate a native constant vector using the scalar's runtime representation.
template <typename T>
closure constant_vector(T value, int count)
{
    if (count < 0)
        throw myexception()<<"constant vector: negative extent "<<count;
    auto result = new Box<DenseVector<T>>(count);
    result->setConstant(value);
    return result;
}

// Haskell has already limited the input to the requested prefix.
template <typename T>
closure sized_vector_from_list(const ValueArgs& args)
{
    int count = args.value(0).as_cpp_int();
    if (count < 0)
        throw myexception()<<"vector (|>): size must be nonnegative, but got "<<count;
    const auto& values = args.value(1).as_<R::RVector>();
    if (not std::cmp_equal(values.size(), count))
        throw myexception()<<"vector (|>): expected "<<count<<" elements, but got "<<values.size();

    auto result = new Box<DenseVector<T>>(count);
    for (int i = 0; i < count; ++i)
        (*result)(i) = native_scalar<T>(values[i]);
    return result;
}

// Each input is ((offset, length), owner). Copy only the logical slice,
// in list order, and check that the slices fill the cached result length.
template<typename T>
closure concat_unboxed_numeric_vectors(const ValueArgs& args)
{
    int expected_count = args.value(0).as_cpp_int();
    if (expected_count < 0)
        throw myexception()<<"Data.Vector.Unboxed.concat: negative result length "<<expected_count;

    object_ptr<Box<DenseVector<T>>> result = new Box<DenseVector<T>>(expected_count);
    std::size_t total = expected_count;
    std::size_t offset = 0;
    for (const auto& input: args.value(1).as_<R::RVector>())
    {
        const auto& range = R::rpair_first(input);
        int start = R::rpair_first(range).as_cpp_int();
        int count = R::rpair_second(range).as_cpp_int();
        const auto& owner = R::rpair_second(input).as_checked<Box<DenseVector<T>>>();
        auto values = checked_native_vector_view<T>(owner, start, count, "Data.Vector.Unboxed.concat");
        if (values.size() > total - offset)
            throw myexception()<<"Data.Vector.Unboxed.concat: input lengths exceed cached result length";
        if (not values.empty())
            std::copy(values.begin(), values.end(), result->data() + offset);
        offset += values.size();
    }

    if (offset != total)
        throw myexception()<<"Data.Vector.Unboxed.concat: input lengths do not match cached result length";
    return result;
}

}

// Construct a fixed-length Int vector without evaluating an excess list tail.
extern "C" closure value_function_sizedIntVectorFromList(const ValueArgs& args)
{
    return sized_vector_from_list<haskell_int>(args);
}

// Construct a fixed-length Double vector without evaluating an excess list tail.
extern "C" closure value_function_sizedDoubleVectorFromList(const ValueArgs& args)
{
    return sized_vector_from_list<double>(args);
}

// Concatenate sliced Int views without unpacking their elements in Haskell.
extern "C" closure value_function_concatIntVectors(const ValueArgs& args)
{
    return concat_unboxed_numeric_vectors<haskell_int>(args);
}

// Concatenate sliced Double views through the same native numeric implementation.
extern "C" closure value_function_concatDoubleVectors(const ValueArgs& args)
{
    return concat_unboxed_numeric_vectors<double>(args);
}

// Copy one logical unboxed Int view directly into the legacy boxed runtime representation.
extern "C" closure builtin_function_intVectorToEVector(OperationArgs& Args)
{
    auto input = read_native_vector_input<haskell_int, ForeignDemand::use>(
        Args, 0, "NativeVector.intVectorToEVector");
    auto values = input.view();

    object_ptr<R::RVector> result(new R::RVector);
    result->reserve(values.size());
    for(auto value: values)
        result->push_back(value);
    return result;
}

// Copy a legacy boxed Int vector directly into contiguous native storage.
extern "C" closure value_function_eVectorIntToNativeVector(const ValueArgs& args)
{
    const auto& value = args.value(0);
    const auto& values = value.as_checked<R::RVector>();
    if (values.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"NativeVector.eVectorIntToNativeVector: vector length exceeds the native indexing limit";

    int count = static_cast<int>(values.size());
    object_ptr<Box<DenseVector<haskell_int>>> result(new Box<DenseVector<haskell_int>>(count));
    for(int index = 0; index < count; index++)
        (*result)(index) = values[index].as_int();
    return result;
}

// Construct a constant vector without allocating a Haskell element list.
extern "C" closure builtin_function_vectorKonstNative(OperationArgs& Args)
{
    auto value = Args.evaluate_slot_to_value(0);
    int count = Args.evaluate_slot_to_value(1).as_cpp_int();
    if (value.is_int())
        return constant_vector(value.as_int(), count);
    if (value.is_double())
        return constant_vector(value.as_double(), count);
    throw myexception()<<"constant vector: unsupported scalar representation";
}

// Return one native vector element after checking its zero-based index.
extern "C" R::Exp simple_function_vectorAtIndex(vector<R::Exp>& args)
{
    auto value = get_arg(args);
    int index = get_arg(args).as_cpp_int();
    if (value.is_a<Box<DenseVector<haskell_int>>>() )
    {
        const auto& native = value.as_<Box<DenseVector<haskell_int>>>();
        if (index < 0 or index >= native.size())
            throw myexception()<<"vector atIndex: index "<<index
                               <<" is outside vector length "<<native.size();
        return native(index);
    }
    if (value.is_a<Box<DenseVector<double>>>() )
    {
        const auto& native = value.as_<Box<DenseVector<double>>>();
        if (index < 0 or index >= native.size())
            throw myexception()<<"vector atIndex: index "<<index
                               <<" is outside vector length "<<native.size();
        return native(index);
    }
    throw myexception()<<"Unsupported native vector representation "<<value.print();
}

// Report the physical extent of a complete native Int owner so Haskell can
// establish the initial logical length of an offset-zero unboxed vector.
extern "C" R::Exp simple_function_intVectorSize(vector<R::Exp>& args)
{
    auto value = get_arg(args);
    auto count = value.as_<Box<DenseVector<haskell_int>>>().size();
    if (count > std::numeric_limits<int>::max())
        throw myexception()<<"native Int vector length exceeds the native indexing limit";
    return static_cast<int>(count);
}

// Report the physical extent of a complete native Double owner so Haskell can
// establish the initial logical length of an offset-zero unboxed vector.
extern "C" R::Exp simple_function_doubleVectorSize(vector<R::Exp>& args)
{
    auto value = get_arg(args);
    auto count = value.as_<Box<DenseVector<double>>>().size();
    if (count > std::numeric_limits<int>::max())
        throw myexception()<<"native Double vector length exceeds the native indexing limit";
    return static_cast<int>(count);
}

// Read an Int element after the Haskell view has established its bounds.
extern "C" R::Exp simple_function_unsafeIntIndex(vector<R::Exp>& args)
{
    auto value = get_arg(args);
    int index = get_arg(args).as_cpp_int();
    return value.as_<Box<DenseVector<haskell_int>>>()(index);
}

// Read a Double element after the Haskell view has established its bounds.
extern "C" R::Exp simple_function_unsafeDoubleIndex(vector<R::Exp>& args)
{
    auto value = get_arg(args);
    int index = get_arg(args).as_cpp_int();
    return value.as_<Box<DenseVector<double>>>()(index);
}

// Remove only the missing-character sentinel, preserving order within the logical slice.
// Count first so the result owns exactly the retained elements, with no boxed intermediate.
extern "C" closure builtin_function_removeMinusOnes(OperationArgs& Args)
{
    auto input = read_native_vector_input<haskell_int, ForeignDemand::use>(Args, 0, "NativeVector.removeMinusOnes");
    auto values = input.view();
    auto count = std::count_if(values.begin(), values.end(), [](haskell_int value) { return value != -1; });
    object_ptr<Box<DenseVector<haskell_int>>> result(new Box<DenseVector<haskell_int>>(count));
    std::copy_if(values.begin(), values.end(), result->data(), [](haskell_int value) { return value != -1; });
    return result;
}
