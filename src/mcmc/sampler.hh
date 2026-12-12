#ifndef BALIPHY_MCMC_SAMPLER_H
#define BALIPHY_MCMC_SAMPLER_H

#include "result.hh"
#include <fstream>

namespace MCMC
{
    // One owner for observations across all transitions and training phases of a run.
    class Sampler
    {
        MoveStats stats_;
        std::string filename;
        std::ofstream output;
        int interval;
        std::int64_t iteration = 0;

        void report();
    public:
        explicit Sampler(const std::string& destination);
        void finish_iteration();
        void finish_run();
        MoveStats& move_stats() { return stats_; }
    };
}

#endif
