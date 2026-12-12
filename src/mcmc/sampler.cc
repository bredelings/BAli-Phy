#include "sampler.hh"
#include <iostream>
#include "util/myexception.hh"
#include "util/settings.hh"

namespace MCMC
{
    // Validate the three settings before opening the report or executing any transitions.
    static int setting(const char* name, int minimum)
    {
        if (not setting_exists(name)) return 100;
        std::error_code error;
        auto value = get_setting(name).to_number<int>(error);
        if (error or value < minimum)
            throw myexception() << name << " must be an integer >= " << minimum;
        return value;
    }

    // A custom model can run without an output directory. Generated analyses supply the
    // full path so the statistics follow the other logs even with --output-dir.
    Sampler::Sampler(const std::string& destination)
        :stats_(setting("move_stats_iterations", 1), setting("move_stats_instances", 1)),
         filename(destination), interval(setting("move_stats_every", 0))
    {
        if (filename.empty() or interval == 0) return;
        output.open(filename);
        if (not output) throw myexception() << "Could not open '" << filename << "'";
        std::cout << "   - Move statistics logged to \"" << filename << "\"\n";
    }

    // A completed report must be readable while the chain is still running.
    void Sampler::report()
    {
        output << "Iteration " << iteration << '\n' << stats_ << '\n' << std::flush;
        if (not output) throw myexception() << "Could not write '" << filename << "'";
    }

    // Advance only after all scheduled kernels have run, including iterations without attempts.
    void Sampler::finish_iteration()
    {
        stats_.finish_iteration();
        ++iteration;
        if (output.is_open() and iteration % interval == 0) report();
    }

    // Only the last range closes the file. Avoid duplicating a report at an exact multiple.
    void Sampler::finish_run()
    {
        if (not output.is_open()) return;
        if (iteration % interval) report();
        output.close();
        if (not output) throw myexception() << "Could not close '" << filename << "'";
    }
}
