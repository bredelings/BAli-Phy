#ifndef BALIPHY_MCMC_SAMPLER_H
#define BALIPHY_MCMC_SAMPLER_H

#include "result.hh"

namespace MCMC
{
    // One owner for observations across all transitions and training phases of a run.
    class Sampler
    {
        MoveStats stats_;
    public:
        MoveStats& move_stats() { return stats_; }
    };
}

#endif
