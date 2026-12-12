#include "mcmc/sample.hh"
#include "test-util.hh"
#include <sstream>

using namespace MCMC;

// Compare completed windows independently of column widths.
static std::string report(const MoveStats& stats)
{
    std::stringstream stream;
    stream << stats;
    std::string text, word;
    while (stream >> word) text += word + " ";
    return text;
}

// Confusing target ranks with weights or counting only successful draws biases NNI reports.
// Random runs cannot force exact ties, failures or extreme ratios. Keep these checks until
// the sampler tests can supply prescribed scores.
static void check_NNI_diagnostics()
{
    // Hold the target ratios equal while varying the proposal weights and their ties.
    auto check = [](double a, double b, double c, double credit, double fraction, double ess)
    {
        Result result(12, 0);
        record_A5_NNI_statistics(result, 0, 3, ChoiceWeight(a + b + c),
                                 {ChoiceWeight(a), ChoiceWeight(b), ChoiceWeight(c)},
                                 {ChoiceWeight(1), ChoiceWeight(1), ChoiceWeight(1)});
        BALI_PHY_TEST_CHECK(result.totals[3] == 1.0 / 3);
        BALI_PHY_TEST_CHECK(result.totals[4] == credit);
        BALI_PHY_TEST_CHECK(std::abs(result.totals[5] - fraction) < 1e-12);
        BALI_PHY_TEST_CHECK(std::abs(result.totals[6] - ess) < 1e-12);
        BALI_PHY_TEST_CHECK(result.totals[9] == (b == 0) + (c == 0));
    };
    check(1, 1, 1, 1.0 / 3, 1.0 / 3, 3);
    check(2, 1, 1, 1, 0.5, 8.0 / 3);
    check(1, 2, 1, 0, 0.25, 8.0 / 3);
    check(2, 2, 0, 0.5, 0.5, 2);
    check(1, 0, 0, 1, 1, 1);

    // The other alignment has higher posterior density but lower importance weight.
    Result ranked(12, 0);
    record_A5_NNI_statistics(ranked, 0, 2, ChoiceWeight(7), {ChoiceWeight(4), ChoiceWeight(3)},
                             {ChoiceWeight(1), ChoiceWeight(2)});
    BALI_PHY_TEST_CHECK(ranked.totals[3] == 0 and ranked.totals[4] == 1);

    // One failed current draw leaves the weight rank defined and the target rank missing.
    Result result(12, 0);
    ChoiceWeight one(1), huge(exp_to_log_space(1000.0));
    record_A5_NNI_statistics(result, 0, 3, ChoiceWeight(2), {one, one}, {one, one});
    record_A5_NNI_statistics(result, 1, 3, std::nullopt, {});
    record_A5_NNI_statistics(result, 2, 3, huge, {huge, ChoiceWeight(0)});
    BALI_PHY_TEST_CHECK(result.counts[3] == 0 and result.counts[4] == 1 and result.totals[4] == 0.5);
    BALI_PHY_TEST_CHECK(result.counts[7] == 0 and result.totals[8] == 1);
    BALI_PHY_TEST_CHECK(result.counts[9] == 8 and result.totals[9] == 6);
    BALI_PHY_TEST_CHECK(result.counts[10] == 8 and result.totals[10] == 5);
    BALI_PHY_TEST_CHECK(result.counts[11] == 2 and result.totals[11] == 1);
}

// A random run cannot guarantee gaps and wraparound at known iteration boundaries.
// Keep this until an end-to-end test controls the exact sequence of recorded attempts.
int main()
{
    check_NNI_diagnostics();
    MoveStats stats(2, 3);
    stats.finish_iteration();
    stats.inc("move", false);
    stats.finish_iteration();
    BALI_PHY_TEST_CHECK(report(stats).contains("Attempts 1 1 1 X0 0 [1] 0 [1] 0 [1]"));
    stats.inc("move", false);
    stats.inc("move", true);
    stats.inc("move", true);
    stats.finish_iteration();
    stats.finish_iteration();
    BALI_PHY_TEST_CHECK(report(stats).contains("Attempts 4 3 3 X0 0.5 [4] 0.6667 [3] 0.6667 [3]"));
    stats.finish_iteration();
    BALI_PHY_TEST_CHECK(report(stats).contains("Attempts 4 0 3 X0 0.5 [4] ? [0] 0.6667 [3]"));

    Result batch(2, 0);
    batch.counts[0] = 8;
    batch.totals[0] = 2;
    stats.inc("batch", batch);
    stats.finish_iteration();
    BALI_PHY_TEST_CHECK(report(stats).contains("Attempts 1 1 1 X0 0.25 [8] 0.25 [8] 0.25 [8] X1 ? [0]"));
    for (int i = 0; i < 30; ++i) batch.inc(batch);
    BALI_PHY_TEST_CHECK(batch.counts[0] == 8589934592LL);
}
