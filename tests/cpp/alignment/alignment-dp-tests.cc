#include "dp/dp-array.hh"
#include "dp/dp-cube.hh"
#include "dp/dp_hmm.hh"
#include "math/pow2.hh"
#include "test-util.hh"

#include <vector>

// A gap-free branch can leave an acyclic silent run that positive-rate tests miss.
// Its first-exit weight must equal the sum over its expansions. An enumeration checking both
// that sum and the conditional expansion probabilities would subsume this case.
static void check_silent_run_probabilities()
{
    Matrix transitions(4, 4, 0.0);
    transitions(0, 2) = 0.5;
    transitions(0, 3) = 0.5;
    transitions(2, 1) = 0.75;
    transitions(2, 3) = 0.25;
    transitions(1, 3) = 1.0;
    dp_HMM table(HMM({1,0,0,0}, {1,0,0,0}, transitions, 1.0));

    // The concrete paths 2->1->end and 2->end share the same first silent state.
    const std::vector<int> long_path{2,1,3}, short_path{2,3};
    BALI_PHY_TEST_CHECK(table.generalize(long_path) == short_path);
    BALI_PHY_TEST_CHECK(close_in_log_space(table.path_GQ_path(short_path), 0.5, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(table.generalize_P(long_path), 0.75, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(table.generalize_P(short_path), 0.25, 1e-12));
}

// Give each column unit emission likelihood so only transition weights distinguish paths.
static Likelihood_Cache_Branch unit_profile(int length)
{
    Likelihood_Cache_Branch profile(length + 2, 1, 1);
    for (int i = 0; i < profile.n_columns(); ++i)
        profile.set(i, 1.0);
    return profile;
}

// Emit one joint column, or split it into two columns with disjoint masks.
static HMM two_routes(HMM::bitmask_t axes, HMM::bitmask_t first, double joint, double split)
{
    Matrix q(4, 4, 0.0);
    q(0,0) = joint;
    q(0,1) = split;
    q(1,2) = 1;
    q(0,3) = q(2,3) = 0.25;
    return HMM({axes, first, axes & ~first, 0}, {1,0,0,0}, q, 1);
}

// Both routes exit with weight 1/4, so their entry weights determine their relative
// probabilities and one quarter of their sum is the total forward weight.
static void check_routes(const DPengine& table, double joint, double split)
{
    const log_double_t total = (log_double_t(joint) + log_double_t(split)) * 0.25;
    BALI_PHY_TEST_CHECK(close_in_log_space(table.Pr_sum_all_paths(), total, 1e-12));
    if (joint)
        BALI_PHY_TEST_CHECK(close_in_log_space(table.path_P({0,3}), log_double_t(joint)*0.25/total, 1e-12));
    if (split)
        BALI_PHY_TEST_CHECK(close_in_log_space(table.path_P({1,2,3}), log_double_t(split)*0.25/total, 1e-12));
}

// The 1D cutoff must retain a normal start weight even with a subnormal silent arrival.
// Ordinary inputs rarely combine the two at the origin. A general cutoff test covering
// both seeded and subsequently filled columns would subsume this case.
static void check_array_origin()
{
    Matrix q(3, 3, 0.0);
    q(0,1) = q(0,0) = 0x1p-1030;
    q(0,2) = 0.5;
    q(1,2) = 1;
    HMM hmm({1,0,0}, {1,0,0}, q, 1);
    auto table = make_constrained_array(hmm, {1});
    table->forward();
    BALI_PHY_TEST_CHECK(table->Pr_sum_all_paths_to_column(0) == 0.5);
    BALI_PHY_TEST_CHECK(table->Pr_sum_all_paths() == 0.0);
}

// The rare XY column is rescaled before the Z step. Using the destination plane's
// scale for that predecessor changes both the total and the split path probability.
static void check_forward_scaling()
{
    DenseMatrix<double> frequencies(1,1);
    frequencies(0,0) = 1;

    auto hmm = two_routes(7, 3, 0.25, 0x1p-600);
    DPcubeSimple cube(hmm, unit_profile(1), unit_profile(1), unit_profile(1), frequencies);
    cube.forward_cube();
    check_routes(cube, 0.25, 0x1p-600);
}

// Initialize the power-of-two table before checking forward and traceback probabilities.
int main()
{
    fp_scale::initialize();
    check_silent_run_probabilities();
    check_array_origin();
    check_forward_scaling();
}
