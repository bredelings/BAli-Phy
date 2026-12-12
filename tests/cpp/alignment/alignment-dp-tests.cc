#include "dp/dp-array.hh"
#include "dp/dp-cube.hh"
#include "dp/dp-matrix.hh"
#include "dp/dp_hmm.hh"
#include "math/pow2.hh"
#include "test-util.hh"

#include <utility>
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
    if (split == 0) {
        if (joint == 0)
            BALI_PHY_TEST_CHECK(!table.sample_path());
        else
            BALI_PHY_TEST_CHECK(table.sample_path() == std::vector<int>({0,3}));
    }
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

// Ordinary weights rarely expose a wrong predecessor scale or an overflowing shared multiplier.
// Compare forward and traceback weights with exact two-route sums. A reference DP checked
// across the same exponent boundaries in both two and three dimensions could replace this test.
static void check_forward_scaling()
{
    DenseMatrix<double> frequencies(1,1);
    frequencies(0,0) = 1;

    for (auto [joint, split] : {std::pair{0.25, 0x1p-600}, {0x1p-1023, 0.0}, {0x1p-1024, 0.0},
                                {0x1p-1030, 0.0}, {0x1p-1020, 0x1p-1030}, {0x1p-1030, 0x1p-1030}, {0.0, 0.0}})
    {
        auto cube_hmm = two_routes(7, 3, joint, split);
        DPcubeSimple cube(cube_hmm, unit_profile(1), unit_profile(1), unit_profile(1), frequencies);
        cube.forward_cube();
        check_routes(cube, joint, split);

        auto pair_hmm = two_routes(3, 1, joint, split);
        DPmatrixSimple matrix(MatrixShape({3,3}, yboundaries_everything(1,1)), pair_hmm,
                              unit_profile(1), unit_profile(1), frequencies);
        matrix.forward_band();
        check_routes(matrix, joint, split);

        auto constrained = make_constrained_matrix(pair_hmm, unit_profile(1), unit_profile(1),
                                                   frequencies, 1, {}, 2, {}, {});
        constrained->forward_band();
        check_routes(*constrained, joint, split);
    }
}

// Reversing column order on either axis changes which paths are possible. A wrong predecessor
// list can lose a path even when every sample satisfies both constraints. Exhaustive forward
// and traceback checks under independent column reversals would subsume this test.
static void check_independent_column_orders()
{
    constexpr int A = 1, B = 2, C = 4, D = 8;
    enum { start, ac, bd, b, d, ad_first, bc_last, bc_first, ad_last, end };
    Matrix q(end+1, end+1, 0.0);
    // AC BD and AC B D have weights 3/8 and 1/8. AD BC and BC AD each have weight 1/4.
    q(start,ac) = 0.5;
    q(ac,bd) = 0.75;
    q(ac,b) = 0.25;
    q(b,d) = q(d,end) = q(bd,end) = 1;
    q(start,ad_first) = q(start,bc_first) = 0.25;
    q(ad_first,bc_last) = q(bc_last,end) = 1;
    q(bc_first,ad_last) = q(ad_last,end) = 1;
    HMM hmm({A|B|C|D, A|C, B|D, B, D, A|D, B|C, B|C, A|D, 0},
            {1,0,0,0,0,0,0,0,0,0}, q, 1);
    DenseMatrix<double> frequencies(1,1);
    frequencies(0,0) = 1;

    // Keep the HMM and unit emission weights fixed while varying the two column orders.
    auto fill = [&](const std::vector<HMM::bitmask_t>& ab, const std::vector<HMM::bitmask_t>& cd)
    {
        auto table = make_constrained_matrix(hmm, unit_profile(2), unit_profile(2), frequencies,
                                             A|B, ab, C|D, cd, {});
        table->forward_band();
        return table;
    };

    auto ordered = fill({A,B}, {C,D});
    BALI_PHY_TEST_CHECK(close_in_log_space(ordered->Pr_sum_all_paths(), 0.5, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(ordered->path_P({ac,bd,end}), 0.75, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(ordered->path_P({ac,b,d,end}), 0.25, 1e-12));

    auto reverse_ab = fill({B,A}, {C,D});
    BALI_PHY_TEST_CHECK(close_in_log_space(reverse_ab->Pr_sum_all_paths(), 0.25, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(reverse_ab->path_P({bc_first,ad_last,end}), 1, 1e-12));

    auto reverse_cd = fill({A,B}, {D,C});
    BALI_PHY_TEST_CHECK(close_in_log_space(reverse_cd->Pr_sum_all_paths(), 0.25, 1e-12));
    BALI_PHY_TEST_CHECK(close_in_log_space(reverse_cd->path_P({ad_first,bc_last,end}), 1, 1e-12));
}

// Initialize the power-of-two table before checking forward and traceback probabilities.
int main()
{
    fp_scale::initialize();
    check_silent_run_probabilities();
    check_array_origin();
    check_forward_scaling();
    check_independent_column_orders();
}
