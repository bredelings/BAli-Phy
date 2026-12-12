/*
   Copyright (C) 2004-2010 Benjamin Redelings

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

#ifndef SAMPLE_H
#define SAMPLE_H

#include "tree/tree.hh"
#include "models/parameters.hh"
#include "result.hh"
#include "probability/choice-weight.hh"
#include <optional>
#include "sample-alignment.hh"

void slide_node(owned_ptr<context>& P, MCMC::MoveStats& Stats, int);
void change_branch_length_or_duration(owned_ptr<context>&, MCMC::MoveStats&, int);
void slice_sample_branch_length_or_duration(owned_ptr<context>&, MCMC::MoveStats&, int);
void slice_sample_node_time(owned_ptr<context>&, MCMC::MoveStats&, int);
void alignment_slice_sample_branch_length_or_duration(owned_ptr<context>&, MCMC::MoveStats&, int);
void change_branch_length_or_duration_multi(owned_ptr<context>&, MCMC::MoveStats&, int);

// Whether an unobserved degree-two node supports joint resampling with the current roots.
bool can_sample_A2(const Parameters& P, int middle);

// Resample both incident alignments and the middle length, holding neighboring sequences fixed.
void sample_A2(Parameters& P, int middle, int left);

/// Resample the 3-star alignment, holding the n2/n3 order constant.
void tri_sample_alignment(Parameters& P,int node1,int node2);

/// Resample the 3-star alignment and branch length, holding the n2/n3 order constant.
bool tri_sample_alignment_branch(Parameters&,
				 int node1,int node2,int b,double rho,double length2);

/// Resample the 3-star alignment and branch length, holding the n2/n3 order constant.
bool tri_sample_alignment_and_parameter(Parameters&, int node1,int node2, const Proposal&);

/// Resample the 3-star alignment and branch TYPE, holding the n2/n3 order constant.
bool tri_sample_alignment_branch_model(Parameters&,
				       int node1,int node2);

/// Resample the 3-star alignment, holding the n2/n3 order constant.
void cube_sample_alignment(Parameters& P,int node1,int node2);

/// Resample the 3-star alignment and branch length, holding the n2/n3 order constant.
bool cube_sample_alignment_branch(Parameters&,
				 int node1,int node2,int b,double rho,double length2);

/// Resample the 3-star alignment and branch length, holding the n2/n3 order constant.
bool cube_sample_alignment_and_parameter(Parameters&,
					int node1,int node2,int p,double rho,double v2);

/// Resample the 3-star alignment and branch TYPE, holding the n2/n3 order constant.
bool cube_sample_alignment_branch_model(Parameters&,
				       int node1,int node2);

/// Resample gap/non-gap for internal nodes, where not already determined
void sample_node(Parameters&,int node);

/// Resample gap/non-gap at adjacent degree-two and degree-three nodes.
void sample_A4(Parameters& P,int b);

/// Resample gap/non-gap for 2 adjacent internal nodes, where not already determined
void sample_A5(Parameters& P,int b);

// Propose both ordered boundary pairs and their five-branch alignment on a binary quartet.
bool sample_A5_pair_and_merge(Parameters&, int b);

// Both centers must be unobserved in every partition whose alignment will be redrawn.
bool can_redraw_centers(const Parameters&, int u, int v);

// Compare the three partners of the anchor across b, leaving the anchor and b in place.
// The caller must select this same family with equal probability from each resolution.
MCMC::Result NNI_A5_pair_and_merge(Parameters&, int b, int sibling, int child1, int child2, int alignments_per_tree);

// Record alignment statistics for one tree. Only the current tree (0) needs target ratios.
void record_A5_NNI_statistics(MCMC::Result&, int topology, int alignments_per_tree,
                              const std::optional<ChoiceWeight>& sum,
                              const std::vector<ChoiceWeight>& alignment_weights,
                              const std::vector<ChoiceWeight>& target_ratios = {});

/// Resample between 3 NNI topologies around branch b
bool three_way_topology_sample(Parameters& P1,const Parameters& P2,const Parameters& P3,int b);

/// Resample between 2 NNI topologies around branch b
std::optional<int> two_way_topology_sample(std::vector<Parameters>& p,
                                           const std::vector<log_double_t>& rho, int b);


/*-------------- Top Level Sampling Routines -----------*/
std::vector<int> walk_tree_path_toward(const TreeInterface& t, int node);
std::vector<int> walk_tree_path_away(const TreeInterface& t, int node);
std::vector<int> walk_tree_path_toward_and_away(const TreeInterface& t, int node);

void walk_tree_sample_alignments(owned_ptr<context>&, MCMC::MoveStats&);
void walk_tree_sample_branch_lengths(owned_ptr<context>&, MCMC::MoveStats&);
void walk_tree_sample_NNI_and_branch_lengths(owned_ptr<context>&, MCMC::MoveStats&);
void walk_time_tree_sample_NNI_and_node_times(owned_ptr<context>&, MCMC::MoveStats&);
void walk_tree_sample_NNI(owned_ptr<context>&, MCMC::MoveStats&);
void walk_tree_sample_NNI_and_A(owned_ptr<context>&, MCMC::MoveStats&);
void realign_from_tips(owned_ptr<context>&, MCMC::MoveStats&);

void sample_alignments_one(owned_ptr<context>&, MCMC::MoveStats&, int);
void sample_tri_branch_one(owned_ptr<context>&, MCMC::MoveStats&, int);
void sample_cube_branch_one(owned_ptr<context>&, MCMC::MoveStats&, int);
void sample_parameter_and_alignment_on_branch(owned_ptr<context>&, MCMC::MoveStats&, int, const Proposal&);
void sample_tri_branch_type_one(owned_ptr<context>&, MCMC::MoveStats&, int);

void sample_node_move(owned_ptr<context>&, MCMC::MoveStats&, int);
void sample_A5_move(owned_ptr<context>&, MCMC::MoveStats&, int);

void three_way_topology_sample(owned_ptr<context>&, MCMC::MoveStats&, int);
void three_way_time_tree_NNI_sample(owned_ptr<context>&, MCMC::MoveStats&, int);
void three_way_NNI_sample(Parameters&, MCMC::MoveStats&, int b, int sibling, int child1, int child2);
void two_way_NNI_sample(owned_ptr<context>&, MCMC::MoveStats&, int);
void two_way_NNI_sample(Parameters&, MCMC::MoveStats&, int b, int left, int right);
void three_way_topology_and_alignment_sample(owned_ptr<context>&, MCMC::MoveStats&, int, std::optional<int> bandwidth = {});
// On a degree-three/degree-three edge, keep the focal boundary node attached to its current endpoint.
void three_way_topology_and_alignment_sample_at_node(owned_ptr<context>&, MCMC::MoveStats&, int b,
                                                     int focal_node, std::optional<int> bandwidth = {});

void sample_SPR_all(owned_ptr<context>&, MCMC::MoveStats&);
void sample_SPR_search_all(owned_ptr<context>&, MCMC::MoveStats&);
void sample_SPR_A_search_all(owned_ptr<context>&, MCMC::MoveStats&);
void sample_SPR_flat(owned_ptr<context>&, MCMC::MoveStats&);
void sample_SPR_nodes(owned_ptr<context>&, MCMC::MoveStats&);
void slide_node_move(owned_ptr<context>&, MCMC::MoveStats&, int);
void change_branch_length_or_duration_move(owned_ptr<context>&, MCMC::MoveStats&, int);
void change_branch_length_or_duration_multi_move(owned_ptr<context>&, MCMC::MoveStats&, int);
void change_branch_length_and_T(owned_ptr<context>&, MCMC::MoveStats&, int);
double branch_length_at_fixed_pair_sum(double a, double b, double u);
void slice_sample_3_branch_lengths(owned_ptr<context>& P, MCMC::MoveStats& Stats, int n);
void change_3_branch_lengths(owned_ptr<context>& P, MCMC::MoveStats& Stats,int); 



#endif
