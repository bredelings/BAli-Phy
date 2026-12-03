/*
  Copyright (C) 2004-2009 Benjamin Redelings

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

#include "sample-alignment.hh"

#include <new>
#include <valarray>
#include <iostream>
#include <cmath>
#include "sample.hh"
#include "dp/1way.hh"
#include "dp/alignment-sums.hh"
#include "alignment/alignment-constraint.hh"
#include "alignment/alignment-util.hh"
#include "alignment/alignment-util2.hh"
#include "substitution/likelihood.hh"
#include "dp/dp-matrix.hh"
#include "util/log-level.hh"                         // for log_verbose
#include "util/settings.hh"                          // for get_setting_or( )

// SYMMETRY: Because we are only sampling from alignments with the same fixed length
// for both sequences, this process is symmetric

using std::abs;
using std::pair;
using std::vector;
using std::shared_ptr;
using std::optional;
using boost::dynamic_bitset;
using namespace A1;

/*
 * So we are are doing calc_prob_at_root( ) or calc_prob_not_at_root( ).
 *
 * We only include F in dist1*dist2*F (for match states) if we are at_root.
 *
 * When we divide out by the I and D probabilities, we multiply by F only if the root
 * frequencies are NOT included.
 *
 * When merging columns in get_column_likelihoods( ), we apply root frequecies whenever the
 * branch leading to the root is a "-".  If the root isn't behind either of the branches, then
 * we don't apply any frequencies.
 *
 * We need to copy the away_from_root_frequencies in the shift( ) function.
 *
 * We need to handle the case where n2 has observed sequences in sample_alignment.
 * So perhaps we should allow passing in node_CLVs.
 * This would remove the special case for the tree having 2 nodes.
 * 
 * But if there is an observed sequence at n0 in sample_tri, then we need to complain.
 */


shared_ptr<DPmatrixSimple> sample_alignment_forward(data_partition P, const TreeInterface& t, const indel::PairHMM& hmm, int b, optional<int> bandwidth)
{
    assert(P.variable_alignment());

    int bb = t.reverse(b);

    int n2 = t.target(b);

    auto F = P.WeightedFrequencyMatrix(n2);

    auto dists1 = substitution::shift(*P.cache(b), 2);

    R::RVector LCN;
    if (auto lcn = P.get_node_CLV(n2))
    {
	if (auto sparse = lcn.to<SparseLikelihoods>())
	    LCN.push_back(sparse->DenseLikelihoods());
	else
	    LCN.push_back(lcn);
    }

    R::RVector LCB;
    R::RVector A;
    for(int b: t.branches_before(bb))
    {
	LCB.push_back(P.cache(b));
	A.push_back(P.get_pairwise_alignment_(b));
    }

    // Unlike with sample-tri, the order of characters at n2 is determined by the pairwise alignments.
    auto dists2 = substitution::shift(*substitution::merge_branches(LCN, LCB, A), 2);
    
    vector<HMM::bitmask_t> state_emit(4,0);
    state_emit[0] |= (1<<1)|(1<<0);
    state_emit[1] |= (1<<1);
    state_emit[2] |= (1<<0);
    state_emit[3] |= 0;

    //------------------ Compute the DP matrix ---------------------//
    HMM model(state_emit, hmm.start_pi(), hmm, P.get_beta());
    shared_ptr<DPmatrixSimple> Matrices;
    try
    {
        // The matrix includes two columns of padding on each axis.
        MatrixSize size{dists1.n_columns(), dists2.n_columns()};
        auto boundaries = bandwidth ? yboundaries_simple_band(size.size1-2, size.size2-2, *bandwidth)
                                    : yboundaries_everything(size.size1-2, size.size2-2);
        Matrices = std::make_shared<DPmatrixSimple>(MatrixShape(size, std::move(boundaries)), model,
                                                    std::move(dists1), std::move(dists2), *F);
    }
    catch (const dp_table_allocation_failure&)
    {
        throw;
    }
    catch (const std::bad_alloc&)
    {
        throw dp_table_allocation_failure{};
    }

    Matrices->forward_band();

    return Matrices;
}


pair<shared_ptr<DPmatrixSimple>,Availability<log_double_t>>
sample_alignment_base(mutable_data_partition P, const indel::PairHMM& hmm, int b, optional<int> bandwidth)
{
    auto Matrices = sample_alignment_forward(P, P.t(), hmm, b, bandwidth);

    auto path = Matrices->sample_path();
    if (not path)
    {
	if (log_verbose > 0) std::cerr<<"sample_alignment_base( ): path probabilities sum to "<<Matrices->Pr_sum_all_paths()<<"!"<<std::endl;
	return {Matrices, unavailable};
    }

    // sample_path chooses with probability path_Q(path) divided by the DP total;
    // callers take its reciprocal when constructing the proposal correction.
    auto sampling_pr = Matrices->path_Q(*path) / Matrices->Pr_sum_all_paths();
    if (not std::isfinite(sampling_pr.log()))
    {
        if (log_verbose > 0)
            std::cerr<<"sample_alignment_base( ): sampling probability is "<<sampling_pr<<"!"<<std::endl;
        return {Matrices, unavailable};
    }

    P.set_pairwise_alignment(b, A1::get_pairwise_alignment_from_path(*path));

    return {Matrices, available(sampling_pr)};
}

pair<shared_ptr<DPmatrixSimple>,Availability<log_double_t>>
sample_alignment_base(mutable_data_partition P, int b, optional<int> bandwidth)
{
    return sample_alignment_base(P, P.get_branch_HMM(b), b, bandwidth);
}

// Resample the partitions in a working context. A joint length update needs every table
// to evaluate its marginal density. An alignment-only update can leave an oversized one alone.
static Availability<ProbDensity> sample_alignment_partitions(Parameters& P, int b, [[maybe_unused]] bool check_initial,
                                                             bool require_all_tables)
{
    if (log_verbose >= 3)
        std::cerr<<"[sample_alignment]: start: Pr = "<<P.probability()<<"\n";

    //  if (any_branches_constrained(vector<int>(1,b), P.t(), P.PC->TC, P.PC->AC))
    //    return;

    P.select_root(b);

    auto t = P.t();

    if (t.is_leaf_node(t.target(b)))
	b = t.reverse(b);
  
    optional<int> bandwidth;
    if (setting_exists("simple_bandwidth"))
        bandwidth  = get_setting("simple_bandwidth").as_int64();

#ifndef NDEBUG_DP
    const Parameters P0 = P;
    vector<vector<shared_ptr<DPmatrixSimple>>> Matrices(1, vector<shared_ptr<DPmatrixSimple>>(P.n_data_partitions()));
    vector<vector<bool>> sampled(1, vector<bool>(P.n_data_partitions(), false));
#endif
    auto total_sampling_pr = available(log_double_t(1.0));
    for (int j = 0; j < P.n_data_partitions(); ++j)
    {
        if (not P[j].variable_alignment()) continue;
        try
        {
            auto [M, sampling_pr] = sample_alignment_base(P[j], b, bandwidth);
            if (require_all_tables and not sampling_pr)
                return unavailable;
            total_sampling_pr *= sampling_pr;
#ifndef NDEBUG_DP
            Matrices[0][j] = std::move(M);
            sampled[0][j] = sampling_pr.has_value();
#endif
        }
        catch (const dp_matrix_too_large& e)
        {
            if (require_all_tables) throw;
            // Both endpoint sequences and the band are fixed. This partition also skips in reverse.
            if (log_verbose >= 1)
                std::cerr << "Skipping A1 alignment for partition " << j+1 << ": " << e.what() << '\n';
        }
#ifndef NDEBUG
        P[j].likelihood();  // check the likelihood calculation
#endif
    }

    Availability<ProbDensity> total_ratio;
    if (total_sampling_pr and std::isfinite(total_sampling_pr->log()))
        total_ratio = available(ProbDensity(log_double_t(1.0) / *total_sampling_pr));
    else if (require_all_tables)
        return unavailable;

#ifndef NDEBUG_DP
    if (log_verbose >=4) std::cerr<<"\n\n----------------------------------------------\n";

    int node1 = P.t().source(b);
    int node2 = P.t().target(b);

    vector<int> nodes;
    nodes.push_back(node1);
    nodes.push_back(node2);

    // Diagnostics compare the sampled state in p[0] with the state on entry in p[1].
    vector<Parameters> p{P, P0};
    Matrices.push_back(Matrices[0]);
    sampled.push_back(sampled[0]);

    vector< vector< ProbDensity > > OS(p.size());
    vector< vector< log_double_t > > OP(p.size());
    vector< vector< vector<int> > > paths(p.size());

    //------------------- Check offsets from path_Q -> P -----------------//
    for(int i=0;i<p.size();i++) 
    {
        // Compare at the DP combination node so numerical rerooting error does not
        // obscure this check. The copy leaves the candidate's computational roots unchanged.
        auto diagnostic = p[i];
        diagnostic.set_root(node2);
	for(int j=0;j<p[i].n_data_partitions();j++) 
	    if (p[i][j].variable_alignment() and sampled[i][j])
	    {
		auto a = p[i][j].get_pairwise_alignment(p[i].t().find_branch(node1,node2));
		paths[i].push_back( get_path_from_pairwise_alignment(a) );
    
		OS[i].push_back( other_subst(diagnostic[j],nodes) );
		OP[i].push_back( other_prior(diagnostic[j],nodes) );
	
		check_match_P(diagnostic[j], OS[i][j], OP[i][j], paths[i][j], *Matrices[i][j]);
	    }
	    else {
		paths[i].push_back( vector<int>() );
		OS[i].push_back( 1 );
		OP[i].push_back( 1 );
	    }
    }

    //--------- Compute path probabilities and sampling probabilities ---------//
    if (check_initial)
    {
        vector< vector<log_double_t> > PR(p.size());

        for(int i=0;i<p.size();i++)
        {
            // sample_P(p[i][j], 1, 1, paths[i][j], *Matrices[j]);
            PR[i] = vector<log_double_t>(4,1);
            PR[i][0] = p[i].heated_probability();
            for(int j=0;j<p[i].n_data_partitions();j++) 
                if (p[i][j].variable_alignment() and sampled[i][j])
                {
                    vector<int> path_g = Matrices[i][j]->generalize(paths[i][j]);
                    PR[i][1] *= Matrices[i][j]->path_P(path_g)* Matrices[i][j]->generalize_P(paths[i][j]);
                }
        }

        if (log_verbose >= 4)
        {
            for(int i=0;i<p[1].n_data_partitions();i++) 
            {
                if (paths[0][i].size() > paths[1][i].size() and log_verbose > 0)
                    std::cerr<<"path "<<i+1<<" got longer by "<<paths[0][0].size() - paths[1][0].size()<<"!\n";
                if (paths[0][i].size() < paths[1][i].size() and log_verbose > 0)
                    std::cerr<<"path "<<i+1<<" got shorter by "<<paths[1][0].size() - paths[0][0].size()<<"!\n";
            }
        }

        //--------- Check that each choice is sampled w/ the correct Probability ---------//
        check_sampling_probabilities(PR);

        //--------- Check construction of A  ---------//
        if (log_verbose >= 4)
        {
            for(int j=0;j<P.n_data_partitions();j++) 
            {
                double diff = log(PR[0][0]) - log(PR[1][0]);
                std::cerr<<"before = "<<PR[1][0]<<"       after = "<<PR[0][0]<<
                    " diff = "<<diff<<std::endl;

                if (diff < -10) {
                    log_double_t L1 = p[1].likelihood();
                    log_double_t L2 = p[0].likelihood();
      
                    log_double_t prior1 = p[1].prior();
                    log_double_t prior2 = p[0].prior();
      
                    std::cerr<<"Yelp!\n";
      
                    std::cerr<<std::endl;
                    std::cerr<<"DELTA Likelihood = "<<L2/L1<<std::endl;
                    std::cerr<<"DELTA prior = "<<prior2/prior1<<std::endl;
                    std::cerr<<std::endl;
      
                    std::cerr<<"Sampling probability of good path is: "<<PR[1][1]<<std::endl;
                }
            }
        }
    }
#endif

    // ensure that the program is executed.
    P.evaluate_program();

    if (log_verbose >= 3)
        std::cerr<<"[sample_alignment]: end: Pr = "<<P.probability()<<"\n";

    return total_ratio;
}

// The slice evaluator supplies a disposable context and needs the joint sampling correction.
Availability<ProbDensity> sample_alignment_with_ratio(Parameters& P, int b, bool check_initial)
{
    return sample_alignment_partitions(P, b, check_initial, true);
}

// Install the completed alignment-only update. A transient table failure discards all its draws.
void sample_alignment(Parameters& P, int b)
{
    try
    {
        Parameters candidate = P;
        sample_alignment_partitions(candidate, b, true, false);
        P = candidate;
    }
    catch (const dp_table_allocation_failure& e)
    {
        if (log_verbose >= 1)
            std::cerr << "Skipping A1 alignment update: " << e.what() << '\n';
        P.evaluate_program();
    }
}
