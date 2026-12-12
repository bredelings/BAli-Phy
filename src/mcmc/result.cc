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

#include "result.hh"
#include "util/myexception.hh"

#include <iomanip>
#include <sstream>

namespace MCMC
{
    // Keep the numerator and denominator separate until a report is requested.
    void Result::inc(const Result& other)
    {
        if (not size())
        {
            counts.resize(other.size());
            totals.resize(other.size());
        }
        if (size() != other.size())
            throw myexception() << "Inconsistent number of move statistics";
        counts += other.counts;
        totals += other.totals;
        instances += other.instances;
    }

    // Reuse both arrays when starting a new iteration.
    void Result::clear()
    {
        counts = std::int64_t{0};
        totals = 0.0;
        instances = 0;
    }

    Result::Result(int dimension, int count)
        :counts(count, dimension), totals(0.0, dimension), instances(1)
    {}

    Result::Result(bool accepted)
        :counts(1, 1), totals(double(accepted), 1), instances(1)
    {}

    // Empty slots contribute zero to both sums, even for a move first seen late in a run.
    MoveStats::ResultHistory::ResultHistory(int capacity, int dimension)
        :slots(capacity, Result(dimension, 0))
    {
        for (auto& slot: slots) slot.instances = 0;
    }

    // Equal-sized valarrays reuse their storage. The next write replaces the oldest entry.
    void MoveStats::ResultHistory::push(const Result& result)
    {
        slots[next] = result;
        if (++next == slots.size()) next = 0;
    }

    // Sum on demand to avoid roundoff from repeatedly subtracting expired observations.
    Result MoveStats::ResultHistory::sum() const
    {
        Result total;
        for (const auto& slot: slots) total.inc(slot);
        return total;
    }

    MoveStats::MoveHistory::MoveHistory(int dimension, int n, int m, std::initializer_list<const char*> names)
        :iterations(n, dimension), instances(m, dimension), labels(names.begin(), names.end())
    {}

    // Empty iterations still displace old observations in the iteration window.
    void MoveStats::MoveHistory::finish_iteration()
    {
        cumulative.inc(current);
        iterations.push(current);
        current.clear();
    }

    // Every history needs a slot for the next observation.
    MoveStats::MoveStats(int iterations, int instances)
        :n_iterations(iterations), n_instances(instances)
    {
        if (iterations <= 0 or instances <= 0)
            throw myexception() << "Move statistics window sizes must be positive";
    }

    // Each call records one instance, including calls to a branch-length stratum.
    void MoveStats::inc(const std::string& name, const Result& result, std::initializer_list<const char*> labels)
    {
        if (labels.size() and int(labels.size()) != result.size())
            throw myexception() << "Incorrect number of labels for " << name;
        auto& history = moves.try_emplace(name, result.size(), n_iterations, n_instances, labels).first->second;
        history.current.inc(result);
        history.instances.push(result);
    }

    void MoveStats::finish_iteration()
    {
        for (auto& [name, history]: moves) history.finish_iteration();
    }

    // Some quantities, such as the length of a branch on a successful NNI, are conditional.
    // Show each denominator alongside the average, independently of the number of attempts.
    static std::string average(const Result& result, int i)
    {
        std::ostringstream out;
        if (result.counts[i])
            out << std::setprecision(4) << result.totals[i] / result.counts[i];
        else
            out << "?";
        out << " [" << result.counts[i] << "]";
        return out.str();
    }

    // Report only at completed iteration boundaries, when the three windows agree on the endpoint.
    std::ostream& operator<<(std::ostream& out, const MoveStats& stats)
    {
        auto flags = out.flags();
        for (const auto& [name, history]: stats.moves)
        {
            const auto& all = history.cumulative;
            auto recent = history.iterations.sum();
            auto last = history.instances.sum();
            out << "\nMove: " << name << '\n';
            auto row = [&](const auto& label, const auto& a, const auto& b, const auto& c)
            {
                out << std::left << std::setw(34) << label << std::right
                    << "  " << std::setw(22) << a << "  " << std::setw(22) << b << "  " << std::setw(22) << c << '\n';
            };
            row("Statistic", "Entire run", "Last " + std::to_string(stats.n_iterations) + " iter",
                "Last " + std::to_string(stats.n_instances) + " moves");
            row("Attempts", all.instances, recent.instances, last.instances);
            for (int i = 0; i < all.size(); ++i)
            {
                auto label = history.labels.empty() ? "X" + std::to_string(i) : history.labels[i];
                row(label, average(all, i), average(recent, i), average(last, i));
            }
        }
        out.flags(flags);
        return out;
    }
}
