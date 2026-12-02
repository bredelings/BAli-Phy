#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/context.hh"
#include "computation/runtime/interchangeable.hh"
#include "util/myexception.hh"
#include "computation/machine/graph_register.hh"
#include "computation/machine/effects.hh"
#include "util/rng.hh"
#include "util/log-level.hh"
#include "probability/choose.hh"
#include "computation/runtime/modifiable.hh"
#include "mcmc/slice-sampling.hh"
#include "computation/operations.hh"      // for is_seq( )
#include "models/TreeInterface.hh"
#include "mcmc/sample.hh"
#include "util/dense-matrix.hh"

#include "dp/dp-matrix.hh"

#include <algorithm>
#include <cmath>
#include <limits>
#include <numeric>
#include <unordered_set>

using boost::dynamic_pointer_cast;

using std::pair;
using std::optional;
using std::vector;
using std::shared_ptr;

extern "C" closure builtin_function_registerTransitionKernelRaw(OperationArgs& Args)
{
    double rate = Args.evaluate_slot_to_value(0).as_double();

    int r_transition_kernel = Args.evaluate_reg_use(Args.reg_for_slot(1));

    R::Exp E = R::ConstructorApp("Effect.TransitionKernel", 2,
                                 {rate, R::IndexVar(0)});

    int r_effect = Args.allocate(closure{std::move(E), {r_transition_kernel}});

    Args.set_effect(r_effect);

    return {R::IndexVar(0), {r_effect}};
}

extern "C" closure builtin_function_registerLogger(OperationArgs& Args)
{
    int r_logger = Args.evaluate_reg_force(Args.reg_for_slot(0));

    R::Exp E = R::ConstructorApp("Effect.Logger", 2,
                                 {R::IndexVar(0)});

    int r_effect = Args.allocate(closure{std::move(E), {r_logger}});

    Args.set_effect(r_effect);

    return {R::IndexVar(0), {r_effect}};
}

// Resample each indicator from its two-state conditional and accumulate the
// inverse selection probability used to collapse over that indicator.
log_double_t get_multiplier(context_ref& C1, const vector<int>& I_regs)
{
    log_double_t multiplier(1);

    for(int r : I_regs)
    {
        int i = C1.get_reg_value(r).as_cpp_int();

        context C2 = C1;
        C2.set_reg_value(r, 1-i);
        ProbDensity ratio = C2.probability_ratios(C1).total_ratio();
        vector<ChoiceWeight> weights{ChoiceWeight(1.0), ChoiceWeight(ratio)};
        auto probabilities = choice_probabilities(weights);
        int choice = choose(probabilities);
        if (choice == 1)
            C1 = C2;
        multiplier /= probabilities[choice];
    }
    return multiplier;
}

extern "C" closure builtin_function_sum_out_coals(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    if (log_verbose >= 3) std::cerr<<"\n\n[sum_out_coals]\n";

    int c1 = Args.evaluate_slot_to_value(2).as_cpp_int();

    reg_heap& M = Args.memory();
    context_ref C1(M, c1);

    //------------- 1a. Get argument X -----------------
    int t_reg = -1;
    if (auto time_mod = context_ptr(C1, Args.reg_for_slot(0)).modifiable())
        t_reg = time_mod->get_reg();
    else
        throw myexception()<<"sum_out_coals: time variable is not modifiable!";

    //------------- 1b. Get arguments Y_i  -----------------
    vector<int> I_regs;

    auto I_ptrs = context_ptr(C1, Args.reg_for_slot(1)).list_elements();
    for(auto& I_ptr: I_ptrs)
    {
        if (auto I_mod = I_ptr.modifiable())
            I_regs.push_back( I_mod->get_reg() );
        else
            throw myexception()<<"sum_out_coals: indicator variable is not modifiable!";
    }

    //------------- 2. For t1, sample Is and sum over the Is ------------//
    int t1 = C1.evaluate_reg(t_reg).as_cpp_int();

    // The sum is this multiplier times the probability of the current Is.
    auto multiplier1 = get_multiplier(C1, I_regs);

    //------------- 3. Figure out the multiplier for summing over all the Is for t2 ------------//
    int t2 = t1 + 1;
    if (uniform() < 0.5)
    {
	t2 = t1 - 1;
	if (t2 < 0)
	    t2 = 0;
    }

    // Indicators have already been resampled, so the reflected proposal can return immediately.
    if (t2 == t1)
        return closure(R::ConstructorApp("()", 0, {}));

    context C2 = C1;
    C2.set_reg_value(t_reg, t2);
    // Evaluate the proposed-time context before using it as the base for indicator alternatives.
    C2.evaluate_program();

    auto multiplier2 = get_multiplier(C2, I_regs);

    //------------- 5. Choose to accept or not, depending on the relative probabilities.
    ProbDensity ratio = C2.probability_ratios(C1).total_ratio();

    vector<ChoiceWeight> time_weights{
        ChoiceWeight(ProbDensity(multiplier1)),
        ChoiceWeight(ratio * ProbDensity(multiplier2))
    };
    int choice = choose(time_weights);

    //------------- 6. Set x depending on the choice
    if (choice == 1)
	C1 = C2;
    
    return closure(R::ConstructorApp("()", 0, {}));
}

struct categorical_candidates
{
    vector<int> values;
    vector<optional<context>> contexts;
    vector<ProbDensity> weights;
};

// Construct connected candidates for the requested category values and their relative weights.
// Rerooting at an adjacent candidate reverses only that edge, so each ratio gives W[i+1]/W[i].
categorical_candidates make_categorical_candidates(context_ref& C, int selector_reg, int count,
                                                   const vector<int>& values)
{
    if (values.empty())
        throw myexception()<<"categorical selector has no candidate values";
    if (values.front() < 0 or values.back() >= count)
        throw myexception()<<"categorical candidate values are not in range [0, "<<count<<")";
    if (not std::is_sorted(values.begin(), values.end()) or
        std::adjacent_find(values.begin(), values.end()) != values.end())
        throw myexception()<<"categorical candidate values are not strictly increasing";

    int current = C.get_reg_value(selector_reg).as_cpp_int();
    if (current < 0 or current >= count)
        throw myexception()<<"categorical selector value "<<current<<" is not in range [0, "<<count<<")";
    auto current_iter = std::lower_bound(values.begin(), values.end(), current);
    if (current_iter == values.end() or *current_iter != current)
        throw myexception()<<"categorical candidate values do not contain current value "<<current;
    int current_index = current_iter - values.begin();

    categorical_candidates result{values, vector<optional<context>>(values.size()),
                                  vector<ProbDensity>(values.size(), 0.0)};
    result.contexts[current_index].emplace(C);
    result.weights[current_index] = 1.0;

    for(int i = current_index - 1; i >= 0; i--)
    {
        result.contexts[i].emplace(*result.contexts[i + 1]);
        result.contexts[i]->set_reg_value(selector_reg, values[i]);
        result.weights[i] = result.weights[i + 1] *
                            result.contexts[i]->probability_ratios(*result.contexts[i + 1]).total_ratio();
    }

    for(unsigned i = current_index + 1; i < values.size(); i++)
    {
        result.contexts[i].emplace(*result.contexts[i - 1]);
        result.contexts[i]->set_reg_value(selector_reg, values[i]);
        result.weights[i] = result.weights[i - 1] *
                            result.contexts[i]->probability_ratios(*result.contexts[i - 1]).total_ratio();
    }

    return result;
}

// Choose among connected categorical candidates and commit the selected execution context.
// The connected weights include each candidate's program-execution density, including lazy choices.
int choose_categorical_candidate(context_ref& C, int selector_reg, int count,
                                 const vector<int>& values)
{
    auto candidate_set = make_categorical_candidates(C, selector_reg, count, values);
    vector<ChoiceWeight> weights(candidate_set.weights.begin(), candidate_set.weights.end());
    int candidate_index = choose(weights);
    int selected_value = candidate_set.values[candidate_index];

    if (selected_value != C.get_reg_value(selector_reg).as_int())
        C = *candidate_set.contexts[candidate_index];

    return selected_value;
}

// Select a uniformly random subset containing the current category, bounded by max_candidates.
// Rejection makes every ordering of the distinct alternatives equiprobable, so every subset has
// probability 1 / choose(count - 1, size - 1), which is identical from each state in the subset.
vector<int> make_categorical_subset(int current, int count, int max_candidates)
{
    if (count <= 0)
        throw myexception()<<"categorical selector has non-positive value count "<<count;
    if (max_candidates <= 0)
        throw myexception()<<"categorical selector has non-positive candidate limit "<<max_candidates;

    int subset_size = std::min(count, max_candidates);
    vector<int> values;
    values.reserve(subset_size);

    if (subset_size == count)
    {
        values.resize(count);
        std::iota(values.begin(), values.end(), 0);
        return values;
    }

    values.push_back(current);
    while (values.size() < static_cast<unsigned>(subset_size))
    {
        int candidate = uniform_int(0, count - 1);
        if (std::find(values.begin(), values.end(), candidate) == values.end())
            values.push_back(candidate);
    }
    std::sort(values.begin(), values.end());
    return values;
}

// gibbs_sample_categorical x n pr
extern "C" closure builtin_function_gibbsSampleCategoricalRaw(OperationArgs& Args)
{
    if (log_verbose >= 3) std::cerr<<"\n\n[gibbs_sample_categorical]\n";

    assert(not Args.evaluate_changeables());

    //------------- 1a. Get argument X -----------------
    int x_reg = Args.evaluate_slot_unchangeable(0);

    //------------- 1b. Get range [0,n) for X ----------
    int n_values_reg = Args.evaluate_slot_unchangeable(1);

    //------------- 1c. Get context index --------------
    int c1 = Args.evaluate_slot_to_value(2).as_cpp_int();

    //------------- 2. Find the location of the variable -------------//
    auto& M = Args.memory();
    auto x_mod_reg = M.find_modifiable_reg(x_reg);
    if (not x_mod_reg)
        throw myexception()<<"gibbs_sample_categorical: reg "<<x_reg<<" not modifiable!";

    //------------- 3. Get initial value x1 for variable -------------//
    context_ref C1(M, c1);
    // This  (i) drops references to previous execution contexts and
    //      (ii) ensures that all computations will be shared forwards.
    C1.evaluate_program();

    int x1 = C1.get_reg_value(*x_mod_reg).as_cpp_int();

    int n_values = C1.get_reg_value(n_values_reg).as_cpp_int();
    if (n_values <= 0)
        throw myexception()<<"categorical selector has non-positive value count "<<n_values;
    if (log_verbose >= 3) std::cerr<<"   gibbs_sample_categorical: <"<<x_reg<<">   [0, "<<n_values-1<<"]\n";

    //------------- 4. Figure out probability of each value ----------//

    // Let C[i] be these connected candidates and rho[i](C) the density of generating them from C[i].
    // For W[i] = pi(C[i])*rho[i](C), choosing i proportional to W[i] is reversible because
    // W[i]*W[j]/sum(W) is symmetric in i and j. ProbDensity retains zero factors until ratios cancel.
    vector<int> candidate_values(n_values);
    std::iota(candidate_values.begin(), candidate_values.end(), 0);
    //------------- 5. Get new value x2 for variable -----------------//
    int x2 = choose_categorical_candidate(C1, *x_mod_reg, n_values, candidate_values);

    if (log_verbose >= 3) std::cerr<<"   gibbs_sample_categorical: <"<<x_reg<<">   "<<x1<<" -> "<<x2<<"\n";

    return closure(R::ConstructorApp("()", 0, {}));
}

// Gibbs-sample a categorical selector from a uniformly chosen bounded subset of its values.
extern "C" closure builtin_function_gibbsSampleCategoricalSubsetRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    int selector_reg = Args.evaluate_slot_unchangeable(0);
    int count_reg = Args.evaluate_slot_unchangeable(1);
    int max_candidates_reg = Args.evaluate_slot_unchangeable(2);
    int context_index = Args.evaluate_slot_to_value(3).as_cpp_int();

    auto& M = Args.memory();
    auto modifiable_reg = M.find_modifiable_reg(selector_reg);
    if (not modifiable_reg)
        throw myexception()<<"gibbs_sample_categorical_subset: reg "<<selector_reg<<" not modifiable!";

    context_ref C(M, context_index);
    // Drop obsolete contexts and share every computation retained by the selected candidate.
    C.evaluate_program();

    int current = C.get_reg_value(*modifiable_reg).as_cpp_int();
    int count = C.get_reg_value(count_reg).as_cpp_int();
    int max_candidates = C.get_reg_value(max_candidates_reg).as_cpp_int();
    auto candidate_values = make_categorical_subset(current, count, max_candidates);

    // For a subset S containing x and y, q(S|x) = q(S|y). Multiplying the symmetric
    // subset proposal by the connected Gibbs update therefore preserves detailed balance.
    int selected = choose_categorical_candidate(C, *modifiable_reg, count, candidate_values);
    if (log_verbose >= 3)
        std::cerr<<"   gibbs_sample_categorical_subset: <"<<selector_reg<<">   "
                 <<current<<" -> "<<selected<<" from "<<candidate_values.size()<<" candidates\n";

    return closure(R::ConstructorApp("()", 0, {}));
}

// For candidate collection C, W[i] = pi(C[i])*rho[i](C) defines the Gibbs conditional W[i]/sum(W).
// Return log(W[i]/sum(j != i, W[j])); the corresponding conditional probabilities have posterior
// expectation because the extended joint has marginal pi.
extern "C" closure builtin_function_condLogOddsRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    int selector_reg = Args.evaluate_slot_unchangeable(0);
    int count = Args.evaluate_slot_to_value(1).as_cpp_int();
    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();

    if (count <= 0)
        throw myexception()<<"condLogOddsRaw: value count "<<count<<" is not positive";

    auto& M = Args.memory();
    context_ref C(M, context_index);
    C.evaluate_program();

    object_ptr<Box<DenseVector<double>>> log_odds = new Box<DenseVector<double>>(count);
    auto modifiable_reg = C.find_modifiable_reg(selector_reg);
    if (not modifiable_reg)
    {
        if (not M.reg_is_constant(selector_reg))
            throw myexception()<<"condLogOddsRaw: selector reg "<<selector_reg
                               <<" is neither constant nor modifiable";

        int value = C.get_reg_value(selector_reg).as_cpp_int();
        if (value < 0 or value >= count)
            throw myexception()<<"condLogOddsRaw: selector value "<<value
                               <<" is not in range [0, "<<count<<")";
        for(int i = 0; i < count; i++)
            (*log_odds)(i) = value == i ? std::numeric_limits<double>::infinity()
                                        : -std::numeric_limits<double>::infinity();
        return log_odds;
    }

    vector<int> candidate_values(count);
    std::iota(candidate_values.begin(), candidate_values.end(), 0);
    auto candidate_set = make_categorical_candidates(C, *modifiable_reg, count, candidate_values);
    vector<ChoiceWeight> choice_weights(candidate_set.weights.begin(), candidate_set.weights.end());
    auto weights = choice_probabilities(choice_weights);
    vector<log_double_t> suffix_weights(count + 1, 0.0);
    for(int i = count - 1; i >= 0; i--)
        suffix_weights[i] = weights[i] + suffix_weights[i + 1];

    log_double_t prefix_weight = 0.0;
    for(int i = 0; i < count; i++)
    {
        auto alternative_weight = prefix_weight + suffix_weights[i + 1];
        (*log_odds)(i) = log(weights[i] / alternative_weight);
        prefix_weight += weights[i];
    }
    return log_odds;
}

template <typename T>
using Bounds = Box<bounds<T>>;

// Propose globally within the current integer range, including recovery from an out-of-range value.
Proposal uniform_avoid_mh_proposal(int a_reg, int b_reg, int x_reg)
{
    return [=](context_ref& C)
           {
               // 1. Find the modifiable
               auto x_mod_reg = C.find_modifiable_reg(x_reg);
               if (not x_mod_reg)
                   throw myexception()<<"discreteUniformAvoidMH: reg "<<x_reg<<" not modifiable!";

               // 2. Get the current bounds and value
               auto a = C.evaluate_reg(a_reg).as_int();
               auto b = C.evaluate_reg(b_reg).as_int();
               auto x1 = C.get_reg_value(*x_mod_reg).as_int();

               // Empty ranges have no proposal.  Other variables may still repair their bounds.
               if (a > b)
                   return 1.0;

               // 3. Propose a new value
               haskell_int x2;
               if (x1 < a or x1 > b)
               {
                   // This asymmetric step is used only from a zero- or NaN-density state.  Once
                   // inside the target support, the ordinary reversible proposal below applies.
                   x2 = uniform_int(a, b);
               }
               else
               {
                   if (a == b)
                       return 1.0;
                   x2 = uniform_int(a,b-1);
                   if (x2 >= x1) x2++;
               }

               // 4. Set the new value
               C.set_reg_value(*x_mod_reg, x2);

               // 5. Return the proposal ratio
               return 1.0;
           };
}

bool perform_MH_(reg_heap& M, int context_index, const Proposal& proposal)
{
    // 1. Construct a reference to the context
    context_ref C1(M, context_index);

    // 2. Make a duplicate context to modify
    context C2 = C1;

    // 3. Propose a new state. Exceptions are fatal because changeable evaluation cannot be rolled back.
    log_double_t proposal_ratio = proposal(C2);

    // 4. Accept or reject the proposal
    return perform_MH(C1, C2, proposal_ratio);
}

// Update the supplied proposal context using the uniform's current bounds. The existing MH
// wrapper owns context copying and acceptance, including downstream changes in dimension.
extern "C" closure builtin_function_uniformIndependenceProposalRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    int x_reg = Args.evaluate_slot_unchangeable(0);
    int lower_reg = Args.evaluate_slot_unchangeable(1);
    int upper_reg = Args.evaluate_slot_unchangeable(2);
    int context_index = Args.evaluate_slot_to_value(3).as_cpp_int();

    auto& M = Args.memory();
    context_ref C1(M, context_index);
    // Keep bound evaluation, sampling, and mutation in one builtin to avoid several interpreted
    // IO calls per proposal. The context evaluator already supports derived bound expressions.
    double lower = C1.evaluate_reg(lower_reg).as_double();
    double upper = C1.evaluate_reg(upper_reg).as_double();
    if (not std::isfinite(lower) or not std::isfinite(upper) or not (lower < upper))
        return {log_double_t(1.0)};

    auto x_mod_reg = C1.find_modifiable_reg(x_reg);
    if (not x_mod_reg)
        throw myexception()<<"uniformIndependenceProposal: reg "<<x_reg<<" not modifiable!";

    C1.set_reg_value(*x_mod_reg, std::lerp(lower, upper, uniform()));

    // Bounds are parents of the sampled variable and do not change when it changes, so the
    // proposal density is constant over valid support. Ratio 1 also deliberately lets an
    // exceptional zero/NaN state enter support; ordinary detailed balance applies thereafter.
    return {log_double_t(1.0)};
}


// gibbs_sample_categorical x n pr
extern "C" closure builtin_function_discreteUniformAvoidMHRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    //------------- 1a. Get the proposal ---------------
    int x_reg = Args.evaluate_slot_unchangeable(0);

    int a_reg = Args.evaluate_slot_unchangeable(1);
    int b_reg = Args.evaluate_slot_unchangeable(2);

    if (log_verbose >= 3) std::cerr<<"\n\n[discrete_uniform_avoid_mh] <"<<x_reg<<">\n";

    //------------- 1d. Get context index --------------
    int c1 = Args.evaluate_slot_to_value(3).as_cpp_int();

    //------------- 2. Perform the proposal ------------
    auto& M = Args.memory();

    auto proposal = uniform_avoid_mh_proposal(a_reg, b_reg, x_reg);

    perform_MH_(M, c1, proposal);

    //------------- 4. Return () -----------------------
    return closure(R::ConstructorApp("()", 0, {}));
}



// Propose a local integer change using bounds evaluated from the current execution context.
Proposal inc_dec_mh_proposal(int x_reg, int n, int range_reg)
{
    return [=](context_ref& C)
           {
               // 1. Find the modifiable
               auto x_mod_reg = C.find_modifiable_reg(x_reg);
               if (not x_mod_reg)
                   throw myexception()<<"incDecMH: reg "<<x_reg<<" not modifiable!";

               auto range_arg = C.evaluate_reg(range_reg);
               if (not range_arg.is_a<Bounds<haskell_int>>())
                   throw myexception()<<"incDecMH: random variable range is not integer bounds";
               const auto& range = range_arg.as_<Bounds<haskell_int>>();

               // 2. Get the current value.  The global uniform move repairs values outside a
               // newly valid interval; a local step cannot do so reversibly.
               auto x1 = C.get_reg_value(*x_mod_reg).as_int();
               if ((range.lower_bound and range.upper_bound and
                    *range.lower_bound > *range.upper_bound) or not range.in_range(x1))
                   return 1.0;

               // 3. Propose a new value
               auto delta = uniform_int(1,n);
               if (uniform() <= 0.5)
                   delta = -delta;
               // A proposal outside the representable support stays at x1, like any other
               // out-of-bounds proposal. Test before adding to avoid signed overflow.
               using limits = std::numeric_limits<haskell_int>;
               if ((delta > 0 and x1 > limits::max() - delta) or (delta < 0 and x1 < limits::min() - delta))
                   return 1.0;
               auto x2 = x1 + delta;

               // 4. Cancel move if its outside of the bounds
               if (not range.in_range(x2))
                   x2 = x1;
               // This retains symmetry between an item on the edge of the range, and its neighbor.

               // 5. Set the new value
               if (x1 != x2)
                   C.set_reg_value(*x_mod_reg, x2);

               // 6. Return the proposal ratio
               return 1.0;
           };
}

// inc_dec_mh x bounds context state
extern "C" closure builtin_function_incDecMHRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get the proposal ---------------
    int x_reg = Args.evaluate_slot_unchangeable(0);

    if (log_verbose >= 3) std::cerr<<"\n\n[incDecMH] <"<<x_reg<<">\n";

    //------------- 1b. Keep the range expression so changing bounds are read by each proposal. --------------
    int range_reg = Args.evaluate_slot_unchangeable(1);

    //------------- 1c. Get context index --------------
    int c1 = Args.evaluate_slot_to_value(2).as_cpp_int();
    context_ref C1(M, c1);

    //------------- 2. Perform the proposal ------------
    auto proposal = inc_dec_mh_proposal(x_reg, 2, range_reg);

    if (log_verbose >= 3) std::cerr<<C1.get_logged_parameters()<<"\n";

    perform_MH_(M, c1, proposal);

    if (log_verbose >= 3) std::cerr<<C1.get_logged_parameters()<<"\n";

    //------------- 4. Return () -----------------------
    return closure(R::ConstructorApp("()", 0, {}));
}

// slice_sample_real_random_variable x context state
extern "C" closure builtin_function_sliceSampleRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    // 2. context index = int
    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();
    context_ref C(M,context_index);

    auto evaluate_slot = [&](int slot) -> const Runtime::Exp& {return C.evaluate_reg(Args.reg_for_slot(slot));};

    // 0. x = reg to sample
    int x_reg = Args.reg_for_slot(0);
    if (auto x_mod_reg = C.find_modifiable_reg(x_reg))
        x_reg = *x_mod_reg;
    else
        throw myexception()<<"sliceSample: reg "<<x_reg<<" is not a modifiable!";

    if (log_verbose >= 3) std::cerr<<"\n\n[sliceSample] <"<<x_reg<<">\n";

    // 1. bounds
    auto bnds = evaluate_slot(1);

    //------------- 3. Get initial value x1 for variable -------------//
    if (not bnds.is_a<Bounds<double>>())
        throw myexception()<<"random variable doesn't have a range that is bounds<double>";

    random_variable_slice_function logp(C, bnds.as_<Bounds<double>>(), x_reg);

    // Tuning this would be better.
    // However, we now find slice boundaries by doubling instead of stepping out.
    // Therefore the cost of not being tuned is more limited.
    double w = 1.0;

    // NOTE: Although this function returns a value, we are expecting the
    //       slice_sample routine to the variable to the final value.
    slice_sample(logp, w, 50);

    if (log_verbose >= 3) std::cerr<<"   - Posterior evaluated "<<logp.count<<" times.\n";

    return closure(R::ConstructorApp("()", 0, {}));
}

static closure slice_sample_integer_move(OperationArgs& Args, integer_slice_method method)
{
    assert(not Args.evaluate_changeables());
    bool stepping = method == integer_slice_method::stepping_out;
    context_ref C(Args.memory(), Args.evaluate_slot_to_value(stepping ? 3 : 2).as_cpp_int());
    auto reg = C.find_modifiable_reg(Args.reg_for_slot(0));
    if (not reg) throw myexception()<<"sliceSampleInteger: variable is not modifiable";

    auto bnds = C.evaluate_reg(Args.reg_for_slot(1));
    if (not bnds.is_a<Bounds<haskell_int>>())
        throw myexception()<<"sliceSampleInteger: expected integer bounds";
    haskell_int width = stepping ? C.evaluate_reg(Args.reg_for_slot(2)).as_int() : 1;
    if (log_verbose >= 3) std::cerr<<"\n[sliceSampleInteger] <"<<*reg<<">\n";
    slice_sample_integer(C, *reg, bnds.as_<Bounds<haskell_int>>(), method, width);
    if (log_verbose >= 3) std::cerr<<C.get_logged_parameters()<<"\n";
    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_sliceSampleIntegerRaw(OperationArgs& Args)
{
    return slice_sample_integer_move(Args, integer_slice_method::doubling);
}

extern "C" closure builtin_function_sliceSampleIntegerSteppingOutRaw(OperationArgs& Args)
{
    return slice_sample_integer_move(Args, integer_slice_method::stepping_out);
}

// slice_sample_real_random_variable x context state
extern "C" closure builtin_function_scaleGroupsSliceRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    if (log_verbose >= 3) std::cerr<<"\n\n[scaleGroupsSlice]\n";

    auto& M = Args.memory();

    // 2. context index = int
    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();
    context_ref C(M,context_index);

    // 0. scales
    auto scales = context_ptr(C, Args.reg_for_slot(0)).list_elements();

    // 1. branch_lengths
    auto branch_lengths = context_ptr(C, Args.reg_for_slot(1)).list_elements();

    vector<int> r_scales;
    for(auto scale: scales)
    {
        if (auto m = scale.modifiable())
            r_scales.push_back(m->get_reg());
        else
            return closure(R::ConstructorApp("()", 0, {}));
    }

    vector<int> r_branch_lengths;
    for(auto branch_length: branch_lengths)
    {
        if (auto m = branch_length.modifiable())
            r_branch_lengths.push_back(m->get_reg());
        else
            return closure(R::ConstructorApp("()", 0, {}));
    }


    scale_groups_slice_function logp(C, r_scales, r_branch_lengths);

    // Tuning this would be better.
    // However, we now find slice boundaries by doubling instead of stepping out.
    // Therefore the cost of not being tuned is more limited.
    double w = 0.6;

    // NOTE: Although this function returns a value, we are expecting the
    //       slice_sample routine to set the variables to the final value.
    slice_sample(logp, w, 50);

    if (log_verbose >= 3) std::cerr<<"   - Posterior evaluated "<<logp.count<<" times.\n";

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_scaleGroupsProposalRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    if (log_verbose >= 3) std::cerr<<"\n\n[scaleGroupsProposalRaw]\n";

    auto& M = Args.memory();

    // 2. context index = int
    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();
    context_ref C(M,context_index);

    // 0. scales
    auto scales = context_ptr(C, Args.reg_for_slot(0)).list_elements();

    // 1. branch_lengths
    auto branch_lengths = context_ptr(C, Args.reg_for_slot(1)).list_elements();

    bool ok = true;
    for(auto& scale: scales)
    {
        if (not scale.move_to_modifiable())
            ok = false;
    }

    for(auto branch_length: branch_lengths)
    {
        if (not branch_length.move_to_modifiable())
            ok = false;
    }

    log_double_t ratio = 1;

    if (ok)
    {
        // Could we parameterize by the proposal distribution on factor?
        // What should we do if this is asymmetric?  How does that modify the ratio?
        double sigma = 0.5;
        double factor = gaussian(0,sigma);
        factor = exp(factor);
        if (log_verbose >= 3) std::cerr<<"\n\n  factor = "<<log(factor)<<"\n";

        for(auto& scale: scales)
            scale.set_value( scale.value().as_double() * factor );

        for(auto& branch_length: branch_lengths)
            branch_length.set_value( branch_length.value().as_double() / factor );

        ratio = pow(log_double_t(factor), (int)scales.size() - (int)branch_lengths.size() );
    }

    if (log_verbose >= 3) std::cerr<<"\n\n  ratio = "<<log(ratio)<<"\n";

    return { ratio };
}




void sample_tri_one(context_ref& /*C1*/, TreeInterface& /*t*/, int /*b*/)
{
}

void sample_alignments_one(context_ref& C, TreeInterface& t, int b)
{
    //select_root(b)

    if (t.is_leaf_node(t.target(b)))
	b = t.reverse(b);

#if !defined(NDEBUG_DP) || !defined(NDEBUG)
    const context C0 = C;
#endif
    vector<context> c;
    c.push_back(C);

    vector< vector< shared_ptr<DPmatrixSimple> > > Matrices(1);
    std::abort();
    // log_double_t total_ratio = 1.0;
    for(int i=0;i<c.size();i++)
    {

/*
	for(int j=0;j<c[i].n_data_partitions();j++)
	    if (c[i][j].variable_alignment())
	    {
                auto [M, ratio] = sample_alignment_base(c[i][j], b);
                total_ratio *= ratio;
		Matrices[i].push_back(M);
		// If Pr_sum_all_paths() == 0, then the alignment for this partition will be unchanged.
#ifndef NDEBUG
		c[i][j].likelihood();  // check the likelihood calculation
#endif
	    }
	    else
		Matrices[i].push_back(shared_ptr<DPmatrixSimple>());
*/

    }
}

/*
  So, we have

      a --x-> b ---> c --w-> d
        <-y--   <---   <-z--

And we want to change to

      d --z-> b ---> c --y-> a
        <-w--   <---   <-x--

So, target(z) changes from c to b
    source(w) changes from c to b
    target(x) changes from b to c
    source(y) changes from b to c

    out(b,i) changes from y to w
    out(c,j) changes from w to y

    we need to find out the i and j.
 */


void NNI(context_ref& c, int tree_reg, int b1, int b2)
{
    ModifiablesTreeInterface T(c,tree_reg);

    tryNNI(T, b1, b2);
}

void NNI_move(context_ref& C1, int tree_reg, int b)
{
    ModifiablesTreeInterface T(C1,tree_reg);

    if (T.is_leaf_branch(b)) return;

    // set subst_root(s)

    // get the name of neighboring branches.
    vector<int> branches;
    T.append_branches_after(T.reverse(b), branches);
    T.append_branches_after(b, branches);

    vector<context> c(3,C1);

    NNI(c[1], tree_reg, branches[0], branches[2]);
    NNI(c[2], tree_reg, branches[0], branches[3]);

    //------------ Select the topology --------------//
    vector<log_double_t> pr(3);
    for(int i=0;i<3;i++)
        pr[i] = c[i].heated_probability();

    int j = choose_MH(0,pr);

    //---------- Set the selected topology ----------//
    C1 = c[j];
}


/* Like NNI, except
 * + we can only swap branches pointing away from the root
 * + we need to avoid children being older than their parents.
 * + there is a degree 2 node.
 *
 * Specificially, we need u to be younger than y.
 *
 *
 *                       |
 *                    ---x---
 *                    |     |
 *                  --y--   |
 *                  |   |   |
 *                  z   w   u
 *
 *
 * Here, branches[0] = (y,z)
 *       branches[1] = (y,w)
 *       branches[2] = (x,u)
 *       b           = (x,y)
 */


void TT_NNI_move(context_ref& C1, int tree_reg, int b)
{
    ModifiablesTreeInterface T(C1,tree_reg);

    //------------ Skip if invalid branch -------------//

    if (T.is_leaf_branch(b)) return;

    if (not T.away_from_root(b)) return;

    //-------------- Set subst_root(s)----------------//

    // * FIXME! set subst root!

    //--  get neighboring branches pointing TIPWARD --//
    vector<int> branches;
    T.append_branches_after(b, branches);
    assert(T.away_from_root(branches[0]));
    assert(T.away_from_root(branches[1]));

    T.append_branches_after(T.reverse(b), branches);
    if (branches.size() == 4)
    {
        if (not T.away_from_root(branches[2]))
            branches.erase(branches.begin()+2);
        else
            branches.erase(branches.begin()+3);
    }
    assert(T.away_from_root(branches[2]));

    //----------- Check node u < node y -------------//
    int y = T.target(b);
    double t_y = T.node_time(y);

    int u = T.target(branches[2]);
    double t_u = T.node_time(u);

    if (t_u > t_y) return;

    //------------ Perform the NNIs -----------------//
    vector<context> c(3,C1);

    NNI(c[1], tree_reg, branches[0], branches[2]);
    NNI(c[2], tree_reg, branches[1], branches[2]);

    //------------ Select the topology --------------//
    vector<log_double_t> pr(3);
    for(int i=0;i<3;i++)
        pr[i] = c[i].heated_probability();

    int j = choose_MH(0,pr);

    //---------- Set the selected topology ----------//
    C1 = c[j];
}


/*
 *        gp
 *        |           np
 *        |           |
 *        p . . . . . |
 *        |\          |
 *        | \         n2
 *        n  s
 */


void FNPR_move(context_ref& c, int tree_reg, int n)
{
    ModifiablesTreeInterface T(c, tree_reg);

    // Return if n is the root.
    int p;
    if (auto pp = T.parent_of_node(n))
        p = *pp;
    else
        return;

    // Return if parent(n) is the root.
    int gp;
    if (auto gpp = T.parent_of_node(p))
        gp = *gpp;
    else
        return;

    int sibling;
    {
        auto cs = T.children_of_node(p);
        assert(n == cs[0] or n == cs[1]);
        sibling = (n == cs[1]) ? cs[0] : cs[1];
        assert(sibling != n);
    }

    double p_t = T.node_time(p);

    vector<int> branch_targets;
    for(int n2: T.nodes())
    {
        auto b = T.parent_branch_for_node(n2);
        if (not b) continue;

        int p2 = T.source(*b);

        // We're looking for branches other than
        // (p,n), (p,s) and (gp,p)
        if (n2 == n or n2 == p or n2 == sibling) continue;

        auto n2_t = T.node_time(n2);
        auto p2_t = T.node_time(p2);

        if (n2_t < p_t and p_t < p2_t)
            branch_targets.push_back(*b);
    }

    if (not branch_targets.empty())
    {
        int i = uniform_int(0, branch_targets.size()-1);
        int b = branch_targets[i];
        int n2 = T.target(b);
        int p2 = T.source(b);

        T.reconnect_branch(gp, p, n);
        T.reconnect_branch(p, n, n2);
        T.reconnect_branch(p2, n2, p);
    }
}


extern "C" closure builtin_function_walkTreePathRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.evaluate_slot_unchangeable(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);
    ModifiablesTreeInterface T(C1,tree_reg);

    //------------ 3. Get the substitution root --------//

    // FIXME: encode the subst_root in the tree somehow?
    int subst_root = T.n_nodes()-1;

    //------------ 4. Walk the tree and realign --------//
    auto branches = walk_tree_path(T, subst_root);

    if (branches.size() > static_cast<std::size_t>(std::numeric_limits<int>::max()))
        throw myexception()<<"walkTreePathRaw: branch count exceeds the native indexing limit";

    int count = static_cast<int>(branches.size());
    object_ptr<Box<DenseVector<haskell_int>>> path(new Box<DenseVector<haskell_int>>(count));
    std::copy(branches.begin(), branches.end(), path->data());
    return path;
}

extern "C" closure builtin_function_fnprUnsafeProposalRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.evaluate_slot_unchangeable(0);

    int n = Args.evaluate_slot_to_value(1).as_cpp_int();

    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C(M, context_index);

    FNPR_move(C, tree_reg, n);

    return {log_double_t(1.0)};
}

extern "C" closure builtin_function_walkTreeSampleAlignmentsRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int as_reg  = Args.reg_for_slot(1);

    int c1 = Args.evaluate_slot_to_value(2).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg, {as_reg})));
    walk_tree_sample_alignments(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_realignFromTipsRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int as_reg  = Args.reg_for_slot(1);

    int c1 = Args.evaluate_slot_to_value(2).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg, {as_reg})));
    realign_from_tips(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

/// sample_node

/// sample_two_nodes

extern "C" closure builtin_function_sampleSPRFlatRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    sample_SPR_flat(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}


extern "C" closure builtin_function_sampleSPRNodesRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    sample_SPR_nodes(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_sampleSPRAllRaw(OperationArgs& Args)
{
    if (log_verbose >= 3) std::cerr<<"\n\n[sample_SPR_all]\n";

    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    sample_SPR_all(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}


extern "C" closure builtin_function_walkTreeSampleBranchLengthsRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    walk_tree_sample_branch_lengths(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}


extern "C" closure builtin_function_walkTreeSampleNNIandBranchLengthsRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    walk_tree_sample_NNI_and_branch_lengths(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_walkTimeTreeSampleNNIandNodeTimesRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    walk_time_tree_sample_NNI_and_node_times(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_walkTreeSampleNNIRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    walk_tree_sample_NNI(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_walkTreeSampleNNIandARaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1a. Get argument X -----------------//
    int tree_reg = Args.reg_for_slot(0);

    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    //------------ 2. Make a TreeInterface -------------//
    context_ref C1(M, c1);

    MCMC::MoveStats Stats;
    owned_ptr<context> P(claim(new Parameters(C1, tree_reg)));
    walk_tree_sample_NNI_and_A(P,Stats);
    C1 = *P;

    return closure(R::ConstructorApp("()", 0, {}));
}

/// scale_scales_only (MH)

/// scale_scales_only (slice)


// gibbs_sample_categorical x n pr

extern "C" closure builtin_function_getAtomicModifiableValueInContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    auto& M = Args.memory();

    int x_reg = Args.evaluate_slot_unchangeable(0);

    int context_index = Args.evaluate_slot_to_value(1).as_cpp_int();

    context_ref C(M, context_index);

    auto x_mod_reg = C.find_modifiable_reg(x_reg);
    if (not x_mod_reg)
	throw myexception()<<"getValueInContext: reg "<<x_reg<<" not modifiable!";

    const auto& x_value = C.get_reg_value(*x_mod_reg);
    if (not x_value.is_atomic_value())
	throw myexception()<<"getValueInContext got non-atomic value '"<<x_value.print()<<"'";

    return x_value;
}

extern "C" closure builtin_function_setAtomicModifiableValueInContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    auto& M = Args.memory();

    int x_reg = Args.evaluate_slot_unchangeable(0);

    auto value = Args.evaluate_slot_to_value(1);

    int context_index = Args.evaluate_slot_to_value(2).as_cpp_int();

    context_ref C(M, context_index);

    auto x_mod_reg = C.find_modifiable_reg(x_reg);
    if (not x_mod_reg)
	throw myexception()<<"getValueInContext: reg "<<x_reg<<" not modifiable!";

    if (not value.is_atomic_value())
	throw myexception()<<"getValueInContext got non-atomic value '"<<value.print()<<"'";

    C.set_reg_value(*x_mod_reg, closure(std::move(value)));

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_copyContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    reg_heap& M = Args.memory();

    int c1 = Args.evaluate_slot_to_value(0).as_cpp_int();

    int c2 = M.copy_context(c1);

    return {c2};
}


extern "C" closure builtin_function_releaseContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    reg_heap& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();

    M.release_context(c);

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_switchToContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    reg_heap& M = Args.memory();

    int c1 = Args.evaluate_slot_to_value(0).as_cpp_int();

    int c2 = Args.evaluate_slot_to_value(1).as_cpp_int();

    M.switch_to_context(c1,c2);

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_acceptMH(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    reg_heap& M = Args.memory();

    int c1 = Args.evaluate_slot_to_value(0).as_cpp_int();

    int c2 = Args.evaluate_slot_to_value(1).as_cpp_int();

    log_double_t ratio = Args.evaluate_slot_to_value(2).as_log_double();

    context_ref C1(M,c1);

    context_ref C2(M,c2);

    bool accept = accept_MH(C1, C2, ratio);

    return {accept};
}

extern "C" closure builtin_function_getInterchangeableId(OperationArgs& Args)
{
    reg_heap& M = Args.memory();

    int id = M.next_interchangeable_id++;

    return {id};
}


extern "C" closure builtin_function_registerInterchangeable(OperationArgs& Args)
{
    // 1. Get the interchangeable id.
    int id = Args.evaluate_slot_to_value(0).as_cpp_int();

    // 2. Force the interchangeable and get its address
    Args.evaluate_slot_to_value_(1);

    int r_ix = Args.reg_for_slot(1);

    auto& M = Args.memory();

    r_ix = M.follow_reg_ref_no_force(r_ix);

    assert(is_interchangeable(M.closure_at(r_ix).get_code()));

    // 3. Create the effect
    object_ptr<RegisterInterchangeable> e(new RegisterInterchangeable{id, r_ix, M.next_interchangeable_serial++});

    int r_effect = Args.allocate(closure(e));

    Args.set_effect(r_effect);

    return {R::IndexVar(0), {r_effect}};
}

Proposal interchange_regs_proposal(int r1, int r2)
{
    return [=](context_ref& C)
           {
               // 1. Interchange the regs
               C.interchange_regs(r1, r2);

               // 2. Return the proposal ratio
               return 1.0;
           };
}

pair<int,int> random_different_int_pair(int n)
{
    assert(n > 1);
    int i1 = uniform_int(0,n-1);
    int i2 = uniform_int(0,n-2);
    if (i2 >= i1)
        i2++;
    return {i1,i2};
}


pair<int,int> random_different_element_pair(const vector<int>& v)
{
    auto [i1,i2] = random_different_int_pair(v.size());

    return {v[i1],v[i2]};
}


extern "C" closure builtin_function_interchangeEntriesRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    //------------- 1. Get list arguments --------------//
    int c1 = Args.evaluate_slot_to_value(1).as_cpp_int();

    context_ref C1(M, c1);

    // int id = Args.evaluate_slot_to_value(0).as_int();
    int id = C1.get_reg_value(Args.reg_for_slot(0)).as_cpp_int();

    //------------ 2. Find interchangeable regs ----------//
    auto group = M.interchangeables.find(id);
    if (group != M.interchangeables.end())
    {
        // Snapshot the members in effect creation order so seeded draws are independent of register
        // numbers. A restored effect has its original serial and thus keeps its relative order.
        vector<int> interchange_regs;
        interchange_regs.reserve(group->second.size());
        for(const auto& [serial, r]: group->second)
            interchange_regs.push_back(r);
        assert(std::unordered_set<int>(interchange_regs.begin(), interchange_regs.end()).size() == interchange_regs.size());

        if (log_verbose >= 3)
        {
            std::cerr<<"\n\n[interchange_list_entries] id = <"<<id<<">    interchangeable entries = ";
            for(auto& r: interchange_regs)
                std::cerr<<"<"<<r<<"> ";
            std::cerr<<"\n";
        }

        int n = 0;
        if (interchange_regs.size() >= 2)
            n = sqrt( interchange_regs.size() );

        for(int i=0;i<n;i++)
        {
            auto [r1, r2] = random_different_element_pair(interchange_regs);
            if (log_verbose >= 3) std::cerr<<"\n\n[interchange_list_entries] interchanging = <"<<r1<<"> and <"<<r2<<">\n";
            perform_MH_(M, c1, interchange_regs_proposal(r1, r2));
        }
    }

    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure builtin_function_createContext(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int r_prog = Args.reg_for_slot(0);

    int r_log = Args.reg_for_slot(1);

    int c = M.get_first_context(r_prog, r_log);

    return {c};
}

// Log the current state before each iteration and the final state when requested.
static void run_iterations(context_ref& C, int first, int end, bool log_final)
{
    for (int iteration = first; iteration < end; ++iteration)
    {
        if (log_verbose >= 1)
            std::cerr << "iterations = " << iteration << "\n";
        C.run_loggers(iteration);
        C.run_transition_kernels();
    }
    if (log_final)
        C.run_loggers(end);
}

// Run a complete ordinary chain, including its final log entry.
extern "C" closure builtin_function_runMCMC(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    int end = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(Args.memory(), Args.evaluate_slot_to_value(1).as_cpp_int());
    run_iterations(C, 0, end, true);
    return closure(R::ConstructorApp("()", 0, {}));
}

// Split a generated run at a training boundary while continuing its logger indices.
extern "C" closure builtin_function_runIterationRange(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    int first = Args.evaluate_slot_to_value(0).as_cpp_int();
    int end = Args.evaluate_slot_to_value(1).as_cpp_int();
    bool log_final = R::has_constructor(Args.evaluate_slot_to_value(2), bool_true_name);
    context_ref C(Args.memory(), Args.evaluate_slot_to_value(3).as_cpp_int());
    run_iterations(C, first, end, log_final);
    return closure(R::ConstructorApp("()", 0, {}));
}

// Really this should return a Text
extern "C" closure builtin_function_writeTraceGraph(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(M, c);

    C.evaluate_program();
    C.show_graph_for_root_token();

    return closure(R::ConstructorApp("()", 0, {}));
}

// These are defined in models/model.cc
void simplify(json::object& j);
json::object flatten_me(const json::object& j);

// Probably we should put this whole thing into the machine.
extern "C" closure builtin_function_logJSONRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(M, c);

    auto t = Args.evaluate_slot_to_value(1).as_int();

    json::object j;

    j["iter"] = t;
    j["prior"] = (double)log(C.prior());
    j["likelihood"] = (double)log(C.likelihood());
    j["posterior"] = (double)log(C.probability());
    // Probably we should put this into the machine.
    j["parameters/"] = C.get_logged_parameters();

    object_ptr<Box<json::value>> result(new Box<json::value>(j));

    return result;
}

extern "C" closure builtin_function_jsonToTableLineRaw(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());

    auto j = Args.evaluate_slot_to_value(0).as_<Box<json::value>>().as_object();

    simplify(j);
    j = flatten_me(j);

    std::ostringstream line;
    line.precision(17);
    for(auto& [key,j2]: j)
        line<<"   "<<key<<" = "<<j2;

    return line.str();
}

extern "C" closure builtin_function_prior(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(M, c);

    return {(log_double_t)C.prior()};
}

extern "C" closure builtin_function_likelihood(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(M, c);

    return {(log_double_t)C.likelihood()};
}

extern "C" closure builtin_function_posterior(OperationArgs& Args)
{
    assert(not Args.evaluate_changeables());
    auto& M = Args.memory();

    int c = Args.evaluate_slot_to_value(0).as_cpp_int();
    context_ref C(M, c);

    return {(log_double_t)C.probability()};
}
