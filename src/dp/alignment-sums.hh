/*
  Copyright (C) 2004-2005,2007,2009 Benjamin Redelings

  This file is part of BAli-Phy.

  BAli-Phy is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 2, or (at your option) any later
  version.

  BAli-Phy is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or
  FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
  for more details.

  You should have received a copy of the GNU General Public License
  along with BAli-Phy; see the file COPYING.  If not see
  <http://www.gnu.org/licenses/>.  */

///
/// \file alignment-sums.hh
///
/// \brief Defines functions for sampling from and summing over parts of the alignment.
///

#ifndef ALIGNMENTSUMS_H
#define ALIGNMENTSUMS_H

#include <vector>
#include <memory>

#include <memory>                  // for std::shared_ptr
#include <vector>                  // for std::vector
#include <optional>                // for std::optional
#include "dp-engine.hh"             // for DPengine
#include "probability/choice-weight.hh" // for ChoiceWeight
#include "probability/availability.hh"  // for Availability
#include "util/math/ProbDensity.hh" // for ProbDensity
#ifndef NDEBUG_DP
#include "models/parameters.hh"
#endif
class Parameters;
class data_partition;
namespace A4 { struct hmm_order; }
namespace A5 { struct hmm_order; }

/// Sum of likelihoods for columns which don't contain any characters in sequences mentioned in 'nodes'
ProbDensity other_subst(const data_partition& P, const std::vector<int>& nodes);

/// Sum of branch priors for branches not connected to no
log_double_t other_prior(const data_partition& P, const std::vector<int>& nodes);


// Product of the middle-node length factors omitted from a star DP proposal.
log_double_t node_length_correction(const data_partition& P, int node);
log_double_t node_length_correction(const Parameters& P, int node);

/// Routine for simultaneously sampling between several Parameter choices, and summing out some nodes
std::optional<int> sample_A4_multi(std::vector<Parameters>& p,const std::vector< A4::hmm_order >& orders,
                                   const std::vector<log_double_t>& rho);

Availability<log_double_t> sample_A4_ratio(std::vector<Parameters>& p,
                                           const std::vector<A4::hmm_order>& order,
                                           const std::vector<log_double_t>& rho);

/// Routine for simultaneously sampling between several Parameter choices, and summing out some nodes
std::optional<int> sample_A5_multi(std::vector<Parameters>& p,const std::vector< A5::hmm_order >& orders,
                                   const std::vector<log_double_t>& rho);

Availability<log_double_t> sample_A5_ratio(std::vector<Parameters>& p,
                                           const std::vector<A5::hmm_order>& order,
                                           const std::vector<log_double_t>& rho);

std::vector<std::optional<std::vector<HMM::bitmask_t>>> A23_constraints(const Parameters&, const std::vector<int>& nodes,
                                                                        bool consistent_with_original);
Availability<ChoiceWeight> sample_tri_alignment_and_weight(Parameters&,
                        const std::vector<std::optional<std::vector<HMM::bitmask_t>>>& a23, const std::vector<int>& nodes);

/// Constrain each attachment to its ordered two-neighbor projection.
std::optional<int> sample_tri_2D_multi(std::vector<Parameters>& p, const std::vector<std::vector<int>>& nodes,
                                       const std::vector<log_double_t>& rho, std::optional<int> bandwidth);

/// Routine for simultaneously sampling between several Parameter choices, and summing out some nodes
std::optional<int> sample_tri_multi(std::vector<Parameters>& p,const std::vector< std::vector<int> >& nodes,
                                    const std::vector<log_double_t>& rho);


/// Routine for simultaneously sampling between several Parameter choices, and summing out some nodes
std::optional<int> sample_tri_multi(std::vector<Parameters>& p,const std::vector< std::vector<int> >& nodes,
                                    const std::vector<log_double_t>& rho, int bandwidth);

/// Routine for simultaneously sampling between several Parameter choices, and summing out some nodes
std::optional<int> sample_cube_multi(std::vector<Parameters>& p,const std::vector< std::vector<int> >& nodes,
                                     const std::vector<log_double_t>& rho);

Availability<log_double_t> sample_A5_2D_ratio(std::vector<Parameters>& p, const std::vector<A5::hmm_order>& order,
                                              const std::vector<log_double_t>& rho, std::optional<int> bandwidth);

std::optional<int> sample_A5_2D_multi(std::vector<Parameters>& p, const std::vector<A5::hmm_order>& order_,
                                      const std::vector<log_double_t>& rho_, std::optional<int> bandwidth);

Availability<log_double_t> tri_sample_alignment_ratio(Parameters& P, int node1, int node2,
                                                      std::optional<int> bandwidth = {});

struct sample_star_multi_calculation
{
    std::vector<Parameters>& p;
#ifndef NDEBUG_DP
    const Parameters P0;
#endif
    std::vector<std::vector<int> > nodes;
    std::vector<log_double_t> rho;
    std::vector<std::vector<std::shared_ptr<DPengine> > > Matrices;
    std::vector<std::vector<bool>> sampled;
    std::vector<Availability<ChoiceWeight>> Pr;
    log_double_t C1;
    std::optional<int> bandwidth;

    virtual std::pair<std::shared_ptr<DPengine>,Availability<log_double_t>> compute_matrix(int,int) = 0;

    void run_dp();

    sample_star_multi_calculation(std::vector<Parameters>&,const std::vector< std::vector<int> >& nodes_,
                                std::optional<int> b);

    void set_proposal_probabilities(const std::vector<log_double_t>&);

    std::optional<int> choose(bool=true);
    virtual ~sample_star_multi_calculation() {};
};

struct sample_tri_multi_calculation: public sample_star_multi_calculation
{
    virtual std::pair<std::shared_ptr<DPengine>,Availability<log_double_t>> compute_matrix(int,int);

    sample_tri_multi_calculation(std::vector<Parameters>&,const std::vector< std::vector<int> >& nodes_,
				 std::optional<int> b);
};

struct sample_cube_multi_calculation: public sample_star_multi_calculation
{
    virtual std::pair<std::shared_ptr<DPengine>,Availability<log_double_t>> compute_matrix(int,int);

    sample_cube_multi_calculation(std::vector<Parameters>&,const std::vector< std::vector<int> >& nodes_,
                                  std::optional<int> b);
};

//------------------- Checking Routines ------------------------//

void check_match_P(const data_partition& P, ProbDensity OS, log_double_t OP, const std::vector<int>& path, const DPengine& Matrices);


std::vector<log_double_t> sample_P(const data_partition& P, log_double_t P_choice, log_double_t rho,
				   const std::vector<int>& path, const DPengine& Matrices);

void check_sampling_probabilities(const std::vector< std::vector<log_double_t> >& PR);

#endif
