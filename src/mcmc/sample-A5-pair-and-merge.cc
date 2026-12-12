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

#include <array>
#include <cmath>
#include <iostream>
#include "sample.hh"
#include "dp/1way.hh"
#include "dp/2way.hh"
#include "dp/5way.hh"
#include "dp/dp-array.hh"
#include "probability/choose.hh"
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

using A2Tables = std::array<std::shared_ptr<DPmatrixConstrained>, 2>;

// A2 depends only on the two exterior subtrees on this side. Repeated alignment draws
// on the same tree can reuse one forward table. For a single draw we can release the table
// as soon as we have scored the boundary alignment.
std::shared_ptr<DPmatrixConstrained> boundary_table(const data_partition& P, const A5::hmm_order& order,
                                                    int side, A2Tables* tables)
{
    if (tables and (*tables)[side]) return (*tables)[side];
    const auto& n = order.nodes;
    auto table = sample_A2_forward(P, n[4+side], n[2*side], n[2*side+1]);
    if (tables) (*tables)[side] = table;
    return table;
}

// Draw an A2 path and retain its ordered boundary alignment B. Scoring uses the full
// path, but only B constrains A5. On a fixed tree, equal boundary alignments give
// identical factors that cancel in the proposal ratio.
std::optional<vector<HMM::bitmask_t>> draw_boundary_alignment(const data_partition& P, const A5::hmm_order& order,
                                                              int side, A2Tables* tables, log_double_t& forward,
                                                              log_double_t* reverse)
{
    auto table = boundary_table(P, order, side, tables);
    auto sampled = table->sample_path();
    if (not sampled) return {};
    auto path = table->ungeneralize(*sampled);
    auto B = remove_silent(get_bits_from_path(path, *table), 3);

    if (reverse)
    {
        const auto& n = order.nodes;
        auto old = A2::get_bitpath(P, {n[4+side], n[2*side], n[2*side+1]});
        auto old_B = remove_silent(old, 3);
        if (B == old_B) return B;
        *reverse *= boundary_alignment_probability(*table, get_path_unique(old, *table), old_B);
        if (not std::isfinite(reverse->log())) return {};
    }
    forward *= boundary_alignment_probability(*table, path, B);
    if (not std::isfinite(forward.log())) return {};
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

// Score the concrete path recovered from the stored five branches, including silent runs.
// Even when the forward sum is positive, underflow in one traceback step can trip the
// positivity assertion in path_P before we can check the reconstructed probability.
log_double_t completion_probability(const DPmatrixConstrained& table, const vector<HMM::bitmask_t>& stored)
{
    if (not std::isfinite(table.Pr_sum_all_paths().log())) return 0;
    auto path = get_path_unique(stored, table);
    return table.path_P(table.generalize(path)) * table.generalize_P(path);
}

// For a fixed quartet order, canonical gluing recovers both ordered boundary alignments
// AB and CD from the five branch paths A. Only these two projections can have produced A,
// so q(A) = q_AB(AB) q_CD(CD) q_A5(A | AB, CD). The A2 factors sum over the hidden centers.
//
// With no reverse score we need the absolute mass and never read the incoming alignments.
// On a fixed tree accumulate the reverse mass alongside it, cancelling equal A2 factors.
std::optional<log_double_t> draw_quartet(mutable_data_partition P, const A5::hmm_order& order,
                                         log_double_t* reverse = nullptr, A2Tables* tables = nullptr)
{
    const auto& n = order.nodes;
    log_double_t forward = 1;
    auto ab = draw_boundary_alignment(P, order, 0, tables, forward, reverse);
    if (not ab) return {};
    auto cd = draw_boundary_alignment(P, order, 1, tables, forward, reverse);
    if (not cd) return {};
    for (auto& column: *cd) column = column.raw() << 2;

    std::shared_ptr<DPmatrixConstrained> table;
    if (reverse)
    {
        // Capture the stored path before peeling the far side changes two branch alignments.
        auto old = A5::get_bitpath(P, order);
        auto old_ab = remove_silent(old, 3);
        auto old_cd = remove_silent(old, 12);
        table = quartet_table(P, order, old_ab, old_cd);
        *reverse *= completion_probability(*table, old);
        if (not std::isfinite(reverse->log())) return {};
        // The old and new completions share a conditional distribution only if both
        // projections agree. Otherwise release this table before filling the next one.
        if (*ab != old_ab or *cd != old_cd) table.reset();
    }
    if (not table) table = quartet_table(P, order, *ab, *cd);
    auto sampled = table->sample_path();
    if (not sampled) return {};
    auto path = table->ungeneralize(*sampled);
    forward *= table->path_P(*sampled) * table->generalize_P(path);
    if (not std::isfinite(forward.log())) return {};

    // Projection onto the five edges discards interleavings. Canonical A5 gluing recovers
    // the same path, including the order of disjoint insertions at either center.
    for (auto [i,j]: {std::pair{0,4}, {1,4}, {2,5}, {3,5}, {4,5}})
        P.set_pairwise_alignment(P.t().find_branch(n[i],n[j]), get_pairwise_alignment_from_path(path,*table,i,j));
#ifndef NDEBUG_DP
    auto stored = A5::get_bitpath(P, order);
    assert(remove_silent(stored, 3) == *ab and remove_silent(stored, 12) == *cd);
    assert(get_path_unique(stored, *table) == path);
#endif
    return forward;
}

// Reconstruct both A2 projections and score the stored A5 path in their constrained table.
// Work in a disposable context: peeling the second pair temporarily replaces its two paths.
log_double_t score_quartet(mutable_data_partition P, const A5::hmm_order& order, A2Tables* tables = nullptr)
{
    const auto& n = order.nodes;
    log_double_t probability = 1;
    for (int side: {0,1})
    {
        auto bits = A2::get_bitpath(P, {n[4+side], n[2*side], n[2*side+1]});
        auto table = boundary_table(P, order, side, tables);
        probability *= boundary_alignment_probability(
            *table, get_path_unique(bits, *table), remove_silent(bits, 3));
        if (not std::isfinite(probability.log())) return probability;
    }
    auto old = A5::get_bitpath(P, order);
    auto table = quartet_table(P, order, remove_silent(old, 3), remove_silent(old, 12));
    return probability * completion_probability(*table, old);
}

// Redraw the five branch alignments in partition j on the specified tree and return their
// joint proposal probability. Only incoming subtree likelihoods are needed until all five
// paths are installed. In DP debug builds, check the probability using a copy of the result.
std::optional<log_double_t> draw_partition_alignment(Parameters& proposed_state, int j, const A5::hmm_order& order,
                                                     A2Tables* tables = nullptr)
{
#ifndef NDEBUG_DP
    A2Tables local;
    if (not tables) tables = &local;
#endif
    auto forward = draw_quartet(proposed_state[j], order, nullptr, tables);
#ifndef NDEBUG_DP
    if (forward)
    {
        Parameters check(proposed_state);
        assert(close_in_log_space(*forward, score_quartet(check[j], order, tables), 1e-9));
    }
#endif
    return forward;
}

// Each multiple-try Metropolis proposal pairs a tree T with an alignment A. The caller
// specifies T. Draw A in proposed_state by realigning all variable partitions independently.
// Dividing by the stored target density gives weight [p(T,A)/p(current)] / product_j q_j(A_j|T).
std::optional<ChoiceWeight> draw_and_score_alignment(const Parameters& current, Parameters& proposed_state,
                                                     const A5::hmm_order& order, vector<A2Tables>& tables)
{
    log_double_t proposal = 1;
    for (int j = 0; j < proposed_state.n_data_partitions(); ++j)
        if (proposed_state[j].variable_alignment())
        {
            auto mass = draw_partition_alignment(proposed_state, j, order, &tables[j]);
            if (not mass) return {};
            proposal *= *mass;
        }
    auto weight = ChoiceWeight(proposed_state.heated_probability_ratio(current) / ProbDensity(proposal));
    // The stored alignment has neutral density rank. Lower-ranked alignments contribute
    // zero weight. An alternative tree with only such alignments cannot be accepted.
    if (dominated_by(weight, ChoiceWeight(1))) return {};
    return weight;
}

// Draw N alignments on the alternative tree, select one in proportion to its importance
// weight and return the sum of weights. Each copy of a duplicate contributes separately.
// Failed draws count towards N and have zero weight.
//
// After each draw with positive weight, draw i is selected with probability w_i / S,
// where S is the sum so far. Replacing the selected alignment with probability w_new / (S + w_new)
// multiplies each earlier probability by S / (S + w_new), giving w_i / (S + w_new).
std::optional<ChoiceWeight> select_alignment_on_alternative_tree(
    const Parameters& current, Parameters& alternative_state, const A5::hmm_order& order, int alignments_per_tree)
{
    vector<A2Tables> tables(current.n_data_partitions());
    Parameters selected_state(alternative_state);
    std::optional<ChoiceWeight> sum;
    for (int i = 0; i < alignments_per_tree; ++i)
    {
        Parameters proposed_state(alternative_state);
        auto weight = draw_and_score_alignment(current, proposed_state, order, tables);
        if (not weight) continue;
        bool first = not sum;
        sum = first ? *weight : *sum + *weight;
        if (first or uniform() < *weight / *sum) selected_state = proposed_state;
    }
    if (sum) alternative_state = selected_state;
    return sum;
}

// The return list contains the current alignment once, with relative weight 1/q(current),
// and N-1 fresh draws. For a symmetric exchange the acceptance ratio is the ratio of sums.
bool multiple_try_nni(Parameters& current, Parameters& proposed, const A5::hmm_order& old_order,
                      const A5::hmm_order& new_order, int alignments_per_tree)
{
    auto proposed_sum = select_alignment_on_alternative_tree(current, proposed, new_order, alignments_per_tree);
    if (not proposed_sum) return false;

    vector<A2Tables> tables(current.n_data_partitions());
    log_double_t proposal = 1;
    {
        Parameters scoring(current);
        for (int j = 0; j < scoring.n_data_partitions(); ++j)
            if (scoring[j].variable_alignment())
            {
                auto mass = score_quartet(scoring[j], old_order, &tables[j]);
                if (not std::isfinite(mass.log())) return false;
                proposal *= mass;
            }
    }
    ChoiceWeight current_sum(1 / proposal);
    for (int i = 1; i < alignments_per_tree; ++i)
    {
        Parameters proposed_state(current);
        if (auto weight = draw_and_score_alignment(current, proposed_state, old_order, tables))
            current_sum = current_sum + *weight;
    }
    // Both sums already contain the target density. Applying perform_MH here would count it twice.
    if (uniform() < *proposed_sum / current_sum)
    {
        current = proposed;
        return true;
    }
    return false;
}

// Canonical gluing depends on the order of the four boundary rows. Sorting by node ID
// makes each topology use the same order when it is proposed and when it is scored in reverse.
A5::hmm_order ordered_quartet(const TreeInterface& tree, int b)
{
    auto order = A5::get_nodes(tree, b);
    auto& n = order.nodes;
    if (n[1] < n[0]) std::swap(n[0], n[1]);
    if (n[3] < n[2]) std::swap(n[2], n[3]);
    if (n[2] < n[0])
    {
        std::swap(n[0], n[2]);
        std::swap(n[1], n[3]);
        std::swap(n[4], n[5]);
    }
    return order;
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
        if (candidate[j].variable_alignment())
        {
            log_double_t reverse = 1;
            auto forward = draw_quartet(candidate[j], order, &reverse);
            if (not forward) return false;
            ratio *= reverse / *forward;
        }
    if (not std::isfinite(ratio.log())) return false;
    return perform_MH(P, candidate, ratio);
}
catch (const dp_table_allocation_failure& e)
{
    if (log_verbose >= 1) std::cerr << "Skipping A5-pair-and-merge alignment proposal: " << e.what() << '\n';
    return false;
}

// Exchange the caller's two subtrees at fixed branch lengths. Its inverse has the same
// selection probability. With one alignment per tree, use the old/new proposal ratio
// directly. For N > 1 compare the sums of importance weights on the two trees.
bool NNI_A5_pair_and_merge(Parameters& P, int b, int b1, int b2, int alignments_per_tree)
try
{
    P.select_root(b);
    P.cache_likelihood_branches();
    Parameters candidate(P);
    auto old_order = ordered_quartet(P.t(), b);
    candidate.NNI_discard_alignment(b1, b2);
    auto new_order = ordered_quartet(candidate.t(), b);
    if (alignments_per_tree > 1) return multiple_try_nni(P, candidate, old_order, new_order, alignments_per_tree);

    Parameters scoring(P);

    log_double_t ratio = 1;
    for (int j = 0; j < P.n_data_partitions(); ++j)
        if (P[j].variable_alignment())
        {
            auto reverse = score_quartet(scoring[j], old_order);
            if (not std::isfinite(reverse.log())) return false;
            auto forward = draw_partition_alignment(candidate, j, new_order);
            if (not forward) return false;
            ratio *= reverse / *forward;
        }
    if (not std::isfinite(ratio.log())) return false;
    return perform_MH(P, candidate, ratio);
}
catch (const dp_table_allocation_failure& e)
{
    if (log_verbose >= 1) std::cerr << "Skipping NNI A5-pair-and-merge proposal: " << e.what() << '\n';
    return false;
}
