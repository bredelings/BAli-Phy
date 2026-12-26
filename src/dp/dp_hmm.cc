#include "dp_hmm.hh"

/*
   Copyright (C) 2004-2007 Benjamin Redelings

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
/// \file dp_hmm.C
///
/// \brief This file implements the generic Dynamic Programin specific HMM class.
///

#include "probability/choose.hh"
#include "util/assert.hh"

using std::vector;

// Is this an internal silent state included in the first-exit calculation?
bool dp_HMM::is_internal_silent(int S) const {
  assert(S <= n_states());
  return (internal_silent_index[S] != -1);
}

/// Keep the first state of each maximal run of internal silent states.
vector<int> dp_HMM::generalize(const vector<int>& path) const {
  vector<int> g_path = path;
  for(int i=g_path.size()-1;i>0;i--) {
    int S1 = g_path[i-1];
    int S2 = g_path[i];
    if (is_internal_silent(S1) and is_internal_silent(S2))
      g_path.erase(g_path.begin()+i);
  }
  return g_path;
}

/// Sample the remaining visits in each internal silent run conditional on its first state
/// and the exit recorded in the generalized path.
vector<int> dp_HMM::ungeneralize(const vector<int>& g_path) const {
  vector<int> path = g_path;

  // Go backwards along the path, expanding silent states
  for(int i=path.size()-1;i>=0;i--) {
    int S1 = path[i];

    if (is_internal_silent(S1)) {
      int S_end = path[i+1];
      vector<int> extra_states;

      // Choose the extra states... S1->S2->.....>S_end
      do {
	vector<double> P(internal_silent_states.size()+1);
	for(int s2=0;s2<internal_silent_states.size();s2++) {
	  int S2 = internal_silent_states[s2];
	  P[s2] = Q(S1,S2) * GQ(S2,S_end);
	}
	P[internal_silent_states.size()] = Q(S1,S_end);

	int next = choose(P);

	if (next == internal_silent_states.size()) {
	  //	  std::cerr<<S1<<"  -> "<<S_end<<"(last)"<<endl<<endl;
	  break;
	}
	else {
	  assert(connected_Q(S1,internal_silent_states[next]));
	  extra_states.push_back(internal_silent_states[next]);
	  //	  std::cerr<<S1<<"  -> "<<internal_silent_states[next]<<endl;
	}
	S1 = extra_states.back();
      } while (1);

      // Insert the extra states after the current position
      path.insert(path.begin()+i+1,extra_states.begin(),extra_states.end());
    }
  }

  return path;
}

log_double_t dp_HMM::generalize_P_one(vector<int>::const_iterator s1,int n) const 
{
  log_double_t Pr = 1;

  int S_end = *(s1 + n);
  assert(not is_internal_silent(S_end));

  for(int i=0;i<n;i++) {
    int S1 = *(s1 + i);

    vector<double> P(internal_silent_states.size()+1);
    for(int s2=0;s2<internal_silent_states.size();s2++) {
      int S2 = internal_silent_states[s2];
      P[s2] = Q(S1,S2) * GQ(S2,S_end);
    }
    P[internal_silent_states.size()] = Q(S1,S_end);
    int choice = internal_silent_states.size();
    if (i+1 != n)
      choice = internal_silent_index[ *(s1+i+1) ];
    Pr *= choose_P(choice,P);
   }
  assert(Pr > 0.0);

  return Pr;
}

/// What is the probability that the generalized path corresponding to this
/// path would emit this ungeneralized path?
log_double_t dp_HMM::generalize_P(const vector<int>& path) const {
  log_double_t Pr = 1;
  for(int i=0; i<path.size()-1; i++) {
    if (is_internal_silent(path[i])) {
      int start = i;
      // Find the emitting state or END that follows this internal silent run.
      while(is_internal_silent(path[i]))
	i++;
      Pr *= generalize_P_one(path.begin()+start,i-start);
    }
  }
  assert(Pr > 0.0);
  return Pr;
}

log_double_t dp_HMM::path_GQ_path(const vector<int>& g_path) const {

  log_double_t Pr = 0.0;
  for(int S=0;S<n_states()-1;S++)
    if (not silent(S))
      Pr += start_P[S] * GQ(S,g_path[0]);

  for(int l=1;l<g_path.size();l++)
    Pr *= GQ(g_path[l-1],g_path[l]);

  return Pr;
}


// Index the silent states that can occur inside a run. START and END delimit the path
// and must remain explicit even though they emit nothing.
void dp_HMM::index_internal_silent_states()
{
  for (int state = 0; state < n_states(); ++state) {
    internal_silent_index[state] = -1;
    if (state == startstate() or state == endstate() or not silent(state)) continue;
    internal_silent_index[state] = internal_silent_states.size();
    internal_silent_states.push_back(state);
  }
}

// A generalized path records the first silent state of a run. From that state, sum the
// weights of all continuations up to each first exit. Eliminate silent states in order,
// summing repeated visits with 1/(1-G(a,a)); the same sum covers acyclic runs.
void GQ_exit(Matrix& G,const vector<int>& internal_silent_states,
             const vector<int>& emitting_or_endpoint_states)
{
  vector<int> all = internal_silent_states;
  all.insert(all.end(), emitting_or_endpoint_states.begin(), emitting_or_endpoint_states.end());

  //------------ Compute first hitting probabilities -------------//
  for(int i=0; i < internal_silent_states.size(); i++) {
    int a = internal_silent_states[i];

    double factor = 1.0/(1.0-G(a,a));

    // consider b->x [ for x not yet eliminated ]
    for(int j=i+1; j < all.size(); j++) {
      int x = all[j];

      // eliminate a->a
      G(a,x) *= factor;   // calculate G_(k+1)[z,j]

      // eliminate b->a->x
      for(int k=0; k < internal_silent_states.size(); k++) {
	int b = internal_silent_states[k];
	if (b != a)
	  G(b,x) += G(b,a) * G(a,x); // calculate G_(k+1)[i,j]
      }
    }
  }

  for(int i=0;i<internal_silent_states.size();i++)
    for(int j=0;j<internal_silent_states.size();j++)
      G(internal_silent_states[i],internal_silent_states[j]) = 0;
}


void dp_HMM::update_GQ()
{
  GQ = Q;

  if (not internal_silent_states.size()) return;

  GQ_exit(GQ, internal_silent_states, emitting_or_endpoint_states);
}


// Don't scale Q and GQ until the end???
dp_HMM::dp_HMM(const HMM& H)
  :HMM(H),
   internal_silent_index(n_states()),
   GQ(n_states(),n_states())
{
  index_internal_silent_states();

  //----------------------  Compute the state order for DP-----------------------//
  // FIXME - I think that perhaps the endstate must be last?  If so, why?
  vector<int> temp;
  temp.reserve(n_states()-1);
  dp_order_.reserve(n_states());
  for(int S1=0;S1<n_states();S1++) 
  {
    if (S1 == startstate())
      ;
    else if (S1 == endstate())
      ;
    else if (silent(S1))
      temp.push_back(S1);
    else
      dp_order_.push_back(S1);
  }
  dp_order_.insert(dp_order_.end(),temp.begin(),temp.end());

  // Collect the destination columns for the first-exit calculation.
  emitting_or_endpoint_states.reserve(n_states());
  for(int S=0;S<n_states();S++)
    if (not is_internal_silent(S))
      emitting_or_endpoint_states.push_back(S);

  update_GQ();

#ifndef NDEBUG
  //---------------------------- Check GQ --------------------------//
  for(int i=0;i<internal_silent_states.size();i++) {
    int S1 = internal_silent_states[i];
    for(int ns=0;ns<emitting_or_endpoint_states.size();ns++) {
      int NS = emitting_or_endpoint_states[ns];

      assert(GQ(S1,NS) >= Q(S1,NS));

      for(int s2 =0;s2<internal_silent_states.size();s2++) {
	int S2 = internal_silent_states[s2];
	assert(GQ(S1,NS) +1.0e-10 >= Q(S1,NS) + Q(S1,S2)*GQ(S2,NS));
      }
    }
  }
#endif

#ifndef NDEBUG
  for(int s1=0;s1<n_dp_states();s1++) {
    int S1 = dp_order(s1);
    if (not silent(S1)) continue;

    for(int s2=s1;s2<n_dp_states();s2++) {
      int S2 = dp_order(s2);
      assert(not connected(S1,S2));
    }
  }
#endif

  // At the moment, the DP table state (in dp_order) are not allowed to contain the start or end state.
  for(int i: dp_order_)
  {
    assert(i != startstate());
    assert(i != endstate());
  }
}

