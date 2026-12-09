#include "dp/dp_hmm.hh"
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

int main()
{
    check_silent_run_probabilities();
}
