/*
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

#include <cmath>
#include <iostream>
#include "sample.hh"
#include "dp/1way.hh"
#include "dp/2way.hh"
#include "dp/5way.hh"
#include "dp/dp-array.hh"
#include "substitution/likelihood.hh"
#include "util/log-level.hh"

using std::vector;

namespace {

// Compute the marginal probability of the ordered boundary alignment B under A2.
// All paths projecting to B share the same substitution likelihood. The restricted
// 1D forward sum includes the indel weights of all compatible paths, including silent runs.
log_double_t boundary_alignment_probability(const DPmatrixConstrained& table, const vector<int>& path,
                                            const vector<HMM::bitmask_t>& B)
{
    auto restricted = make_constrained_array(table, B);
    restricted->forward();
    auto restricted_mass = restricted->Pr_sum_all_paths();
    // If B has zero probability, the conditional distribution of A2 paths given B is undefined.
    if (not std::isfinite(restricted_mass.log())) return restricted_mass;
    auto probability = restricted_mass * table.path_Q_subst(path) / table.Pr_sum_all_paths();
#ifndef NDEBUG_DP
    if (not std::isfinite(probability.log())) return probability;
    // For an A2 path pi projecting to B, P(pi) = P(B) P(pi | B).
    // The restricted forward table supplies the conditional probability.
    // A history from the current alignment can have a traceback weight that underflows.
    // In that case path_P can assert here even when the marginal probability of B is positive.
    auto g = table.generalize(path);
    auto r = restricted->generalize(path);
    auto joint = table.path_P(g) * table.generalize_P(path);
    auto conditional = restricted->path_P(r) * restricted->generalize_P(path);
    assert(close_in_log_space(probability * conditional, joint, 1e-9));
#endif
    return probability;
}

// Draw an A2 path using the two boundary subtrees on this side. Project out the center
// row, retaining the order of the boundary columns. Score the old and new boundary
// alignments by summing over their compatible A2 paths.
std::optional<vector<HMM::bitmask_t>> draw_boundary_alignment(const data_partition& P, int center, int left, int right,
                                                             log_double_t& reverse_over_forward)
{
    auto table = sample_A2_forward(P, center, left, right);
    auto sampled = table->sample_path();
    if (not sampled) return {};
    auto path = table->ungeneralize(*sampled);
    auto B = remove_silent(get_bits_from_path(path, *table), 3);

    auto old = A2::get_bitpath(P, {center,left,right});
    auto old_B = remove_silent(old, 3);
    if (B == old_B) return B;
    auto old_path = get_path_unique(old, *table);
    auto old_pr = boundary_alignment_probability(*table, old_path, old_B);
    if (not std::isfinite(old_pr.log())) return {};
    auto new_pr = boundary_alignment_probability(*table, path, B);
    if (not std::isfinite(new_pr.log())) return {};
    reverse_over_forward *= old_pr / new_pr;
    return B;
}

// The first two boundary bits lie at u and the next two at v. Peel AB at u; to propagate
// CD across the middle edge, temporarily extend each CD column to v in the candidate context.
// Adding an unobserved v to a column leaves its marginal substitution likelihood unchanged.
std::shared_ptr<DPmatrixConstrained> quartet_table(mutable_data_partition P, const A5::hmm_order& order,
                                                  const vector<HMM::bitmask_t>& ab,
                                                  const vector<HMM::bitmask_t>& cd)
{
    const auto& n = order.nodes;
    auto t = P.t();
    int u = n[4], v = n[5];
    auto F = P.WeightedFrequencyMatrix(u);
    auto left = substitution::get_column_likelihoods(
        {P.cache(t.find_branch(n[0],u)), P.cache(t.find_branch(n[1],u))},
        get_indices_from_bitpath_w(ab, {0,1}, 3), *F, 2);
    auto extended = cd;
    for (auto& column: extended) column.set(5);
    for (int i: {2,3})
        P.set_pairwise_alignment(t.find_branch(n[i],v), get_pairwise_alignment_from_bits(extended,i,5));
    auto right = substitution::shift(*P.cache(t.find_branch(v,u)), 2);
    auto table = make_constrained_matrix(A5::get_HMM(P,order), std::move(left), std::move(right),
                                         *F, 3, ab, 12, cd, {});
    table->forward_band();
    return table;
}

// For a fixed quartet order, canonical gluing recovers the ordered boundary alignments
// AB and CD from the five branch alignments. The proposal probability is the product of
// their marginal A2 probabilities and the conditional A5 path probability.
bool propose_quartet(mutable_data_partition P, const A5::hmm_order& order,
                     log_double_t& reverse_over_forward)
{
    const auto& n = order.nodes;
    // Read the original five branches before quartet_table changes the two far-side alignments.
    auto old = A5::get_bitpath(P, order);
    auto ab = draw_boundary_alignment(P, n[4], n[0], n[1], reverse_over_forward);
    if (not ab) return false;
    auto cd = draw_boundary_alignment(P, n[5], n[2], n[3], reverse_over_forward);
    if (not cd) return false;
    for (auto& column: *cd) column = column.raw() << 2;
    if (not std::isfinite(reverse_over_forward.log())) return false;

    auto old_ab = remove_silent(old, 3);
    auto old_cd = remove_silent(old, 12);
    auto table = quartet_table(P, order, old_ab, old_cd);
    if (not std::isfinite(table->Pr_sum_all_paths().log())) return false;
    auto old_path = get_path_unique(old, *table);
    auto old_pr = table->path_P(table->generalize(old_path)) * table->generalize_P(old_path);
    // Score each alignment under its own boundary projections. The old and new alignments
    // can use the same A5 table when both projections agree.
    if (*ab != old_ab or *cd != old_cd)
    {
        table.reset();
        table = quartet_table(P, order, *ab, *cd);
    }
    auto sampled = table->sample_path();
    if (not sampled) return false;
    auto path = table->ungeneralize(*sampled);
    auto new_pr = table->path_P(*sampled) * table->generalize_P(path);
    reverse_over_forward *= old_pr / new_pr;
    if (not std::isfinite(reverse_over_forward.log())) return false;

    // Projection onto the five edges discards interleavings. Canonical A5 gluing recovers
    // the same path, including the order of disjoint insertions at either center.
    for (auto [i,j]: {std::pair{0,4}, {1,4}, {2,5}, {3,5}, {4,5}})
        P.set_pairwise_alignment(P.t().find_branch(n[i],n[j]), get_pairwise_alignment_from_path(path,*table,i,j));
#ifndef NDEBUG_DP
    auto stored = A5::get_bitpath(P, order);
    assert(remove_silent(stored, 3) == *ab and remove_silent(stored, 12) == *cd);
    assert(get_path_unique(stored, *table) == path);
#endif
    return true;
}

}

// Each attempt has three draws per variable partition and one MH decision. Only the candidate
// contains temporary profiles or proposed branch alignments, so every failure is a self-transition.
bool sample_A5_pair_and_merge(Parameters& P, int b)
try
{
    auto order = A5::get_nodes_random(P.t(), b);
    Parameters candidate(P);
    log_double_t ratio = 1;
    for (int j = 0; j < P.n_data_partitions(); ++j)
        if (candidate[j].variable_alignment() and not propose_quartet(candidate[j], order, ratio))
            return false;
    return perform_MH(P, candidate, ratio);
}
catch (const dp_table_allocation_failure& e)
{
    if (log_verbose >= 1) std::cerr << "Skipping A5-pair-and-merge alignment proposal: " << e.what() << '\n';
    return false;
}
