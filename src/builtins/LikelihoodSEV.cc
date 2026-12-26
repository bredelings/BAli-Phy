#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
//#define DEBUG_RATE_MATRIX
#include "builtins/native-vector-input.hh"
#include "computation/machine/value-args.hh"
#include "sequence/alphabet.hh"
#include "substitution/ops.hh"
#include "substitution/likelihoodSEV.hh"
#include "util/myexception.hh"

using std::vector;
using std::istringstream;
using std::istream;
using std::valarray;

using std::cerr;
using std::endl;
using std::abs;

using Alphabet = PtrBox<alphabet>;
using Ambiguities = Box<ambiguity_database>;

#include "substitution/cache.hh"
#include "dp/hmm.hh"
using boost::dynamic_bitset;

namespace
{

// Move a sampled structure-of-arrays result into two unboxed-vector owners
// without copying either primitive array.
closure component_state_result(ComponentStateVectors values)
{
    assert(values.components.size() == values.states.size());
    object_ptr<Box<DenseVector<haskell_int>>> components(
        new Box<DenseVector<haskell_int>>(std::move(values.components)));
    object_ptr<Box<DenseVector<haskell_int>>> states(
        new Box<DenseVector<haskell_int>>(std::move(values.states)));
    return R::RPair(components, states);
}

}

// Decode the smap after the alphabet/database and retain the legacy pair in slot 6.
extern "C" closure value_function_simpleSequenceLikelihoods(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    auto smap_input = read_native_vector_input<haskell_int>(
        args, 2, "LikelihoodSEV.simpleSequenceLikelihoods smap");
    const auto& arg5 = args.value(5);
    const auto& arg6 = args.value(6);

    return substitution::simple_sequence_likelihoods2_SEV(arg6,                 // sequence/bits
							  *arg0.as_<Alphabet>(), // alphabet
							  arg1.as_<Ambiguities>(), // ambiguities
							  smap_input.view(),     // smap
							  arg5.as_cpp_int());        // n_models
}

extern "C" closure value_function_peelBranchTowardRoot(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);

    return substitution::peel_branch_toward_root_SEV(arg0.as_<R::RVector>(),        // LCN
						     arg1.as_<R::RVector>(),        // LCB
						     arg2.as_<R::RVector>());       // transition_P
}

extern "C" closure value_function_peelBranchAwayFromRoot(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    const auto& arg3 = args.value(3);

    return substitution::peel_branch_away_from_root_SEV(arg0.as_<R::RVector>(),        // LCN
							arg1.as_<R::RVector>(),        // LCB
							arg2.as_<R::RVector>(),        // transition_P
							arg3.as_<Box<DenseMatrix<double>>>());   // WF
}

extern "C" closure value_function_sampleSequence(const ValueArgs& args)
{
    auto component_input =
        read_native_vector_input<haskell_int>(
            args, 0, "LikelihoodSEV.sampleSequence components");
    auto state_input = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.sampleSequence states");
    const auto& arg6 = args.value(6);
    const auto& arg7 = args.value(7);
    const auto& arg8 = args.value(8);
    auto column_input = read_native_vector_input<haskell_int>(
        args, 9, "LikelihoodSEV.sampleSequence columns");
    auto parent_components = component_input.view();
    auto parent_states = state_input.view();
    auto columns = column_input.view();
    if (parent_components.size() != parent_states.size())
        throw myexception()<<"LikelihoodSEV.sampleSequence: component and state lengths differ";
    if (parent_components.size() != columns.size())
        throw myexception()<<"LikelihoodSEV.sampleSequence: parent and column-map lengths differ";

    auto result = substitution::sample_sequence_SEV(
        parent_components, parent_states,
	arg6.as_<R::RVector>(), // LCN
	arg7.as_<R::RVector>(), // transition_ps
	arg8.as_<R::RVector>(), // LCB
	columns);
    return component_state_result(std::move(result));
}

// Sample the process-parent states conditional on an already sampled process-child sequence.
extern "C" closure value_function_sampleSequenceTowardRoot(const ValueArgs& args)
{
    auto component_input = read_native_vector_input<haskell_int>(
        args, 0, "LikelihoodSEV.sampleSequenceTowardRoot components");
    auto state_input = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.sampleSequenceTowardRoot states");
    const auto& arg6 = args.value(6);
    const auto& arg7 = args.value(7);
    const auto& arg8 = args.value(8);
    const auto& arg9 = args.value(9);
    auto column_input = read_native_vector_input<haskell_int>(
        args, 10, "LikelihoodSEV.sampleSequenceTowardRoot columns");
    auto child_components = component_input.view();
    auto child_states = state_input.view();
    auto columns = column_input.view();
    if (child_components.size() != child_states.size())
        throw myexception()<<"LikelihoodSEV.sampleSequenceTowardRoot: component and state lengths differ";
    if (child_components.size() != columns.size())
        throw myexception()<<"LikelihoodSEV.sampleSequenceTowardRoot: child and column-map lengths differ";

    auto result = substitution::sample_sequence_toward_root_SEV(
        child_components, child_states,
        arg6.as_<R::RVector>(),                    // LCN
        arg7.as_<R::RVector>(),                    // transition_ps
        arg8.as_<R::RVector>(),                    // LCB
        arg9.as_<Box<DenseMatrix<double>>>(),       // F
        columns);
    return component_state_result(std::move(result));
}

extern "C" closure value_function_calcProb(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    auto counts = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.calcProb");

    ProbDensity Pr = substitution::calc_prob_SEV(arg0.as_<R::RVector>(),       // sequences
						  arg1.as_<R::RVector>(),       // LCB
						  arg2.as_<Box<DenseMatrix<double>>>(),   // FF
						  counts.view());               // counts
    return new Box<ProbDensity>(Pr);
}

extern "C" closure value_function_calcProbAtRoot(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    auto count_input = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.calcProbAtRoot");
    auto count_view = count_input.view();
    Eigen::Map<const DenseVector<haskell_int>> counts(
        count_view.data(), static_cast<Eigen::Index>(count_view.size()));

    ProbDensity Pr = substitution::calc_prob_at_root_SEV(arg0.as_<R::RVector>(),       // sequences
							  arg1.as_<R::RVector>(),       // LCB
							  arg2.as_<Box<DenseMatrix<double>>>(),   // F
							  counts);                      // counts
    return new Box<ProbDensity>(Pr);
}

extern "C" closure value_function_calcProbAtRootVariable(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    auto counts = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.calcProbAtRootVariable");

    ProbDensity Pr = substitution::calc_prob_at_root_variable_SEV(arg0.as_<R::RVector>(),       // sequences
								   arg1.as_<R::RVector>(),       // LCB
								   arg2.as_<Box<DenseMatrix<double>>>(),   // F
								   counts.view());               // counts
    return new Box<ProbDensity>(Pr);
}

// Collect the variable-site condition at any node while preserving the non-reversible process root.
extern "C" closure value_function_calcProbVariable(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    auto counts = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.calcProbVariable");

    ProbDensity Pr = substitution::calc_prob_variable_SEV(arg0.as_<R::RVector>(),       // sequences
						   arg1.as_<R::RVector>(),       // LCB
						   arg2.as_<Box<DenseMatrix<double>>>(),   // FF
						   counts.view());               // counts
    return new Box<ProbDensity>(Pr);
}

extern "C" closure value_function_sampleRootSequence(const ValueArgs& args)
{
    const auto& arg0 = args.value(0);
    const auto& arg1 = args.value(1);
    const auto& arg2 = args.value(2);
    auto columns = read_native_vector_input<haskell_int>(
        args, 3, "LikelihoodSEV.sampleRootSequence columns");

    auto result = substitution::sample_root_sequence_SEV(
        arg0.as_<R::RVector>(),                    // LCN
        arg1.as_<R::RVector>(),                    // LCB
        arg2.as_<Box<DenseMatrix<double>>>(),       // F
        columns.view());                            // compressed_col_for_col
    return component_state_result(std::move(result));
}
