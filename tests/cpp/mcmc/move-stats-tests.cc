#include "mcmc/result.hh"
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

// A random run cannot guarantee gaps and wraparound at known iteration boundaries.
// Keep this until an end-to-end test controls the exact sequence of recorded attempts.
int main()
{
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
