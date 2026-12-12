/*
  Copyright (C) 2004-2011 Benjamin Redelings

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

#ifndef RESULT_H
#define RESULT_H

#include <cstdint>
#include <initializer_list>
#include <iosfwd>
#include <map>
#include <string>
#include <valarray>
#include <vector>

namespace MCMC {

    //---------------------- Move Stats ---------------------//
    /// \brief Stores counts, totals, and averages for an MCMC transition kernel
    /// 
    /// The averages for the i-th statistic are totals[i]/counts[i]. For 
    /// example, the success rate for an MH transition kernel would have a
    /// count (the number of moves run) and a total (the number of successes)
    /// resulting in an average (the fraction of successes).
    struct Result 
    {
	/// The number of trials for each statistic
	std::valarray<std::int64_t> counts;

	/// The sum of values over the trials
	std::valarray<double> totals;

	/// The number of statistics we are calculating
	int size() const {return counts.size();}

	/// Increment counts and totals by the counts and totals given.
	void inc(const Result&);
        void clear();

        // One recorded call can contribute different denominators to different statistics.
        std::int64_t instances = 0;

	Result() {}
	Result(bool);
	Result(int,int=1);
    };

    class MoveStats
    {
        class ResultHistory
        {
            std::vector<Result> slots;
            std::size_t next = 0;
        public:
            ResultHistory(int capacity, int dimension);
            void push(const Result&);
            Result sum() const;
        };

        struct MoveHistory
        {
            Result cumulative;
            Result current;
            ResultHistory iterations;
            ResultHistory instances;
            std::vector<std::string> labels;

            MoveHistory(int dimension, int n, int m, std::initializer_list<const char*> names);
            void finish_iteration();
        };

        int n_iterations;
        int n_instances;
        std::map<std::string,MoveHistory> moves;

    public:
        MoveStats(int iterations = 100, int instances = 100);
        void inc(const std::string&, const Result&, std::initializer_list<const char*> labels = {});
        void finish_iteration();
        friend std::ostream& operator<<(std::ostream&, const MoveStats&);
    };
}
#endif
