#include "command_line_help.hh"

#include <algorithm>
#include <sstream>

#include "help.hh"
#include "paths.hh"
#include "util/text.hh"

using std::string;
using std::vector;

/// Return the command word accepted by `bali-phy help LEVEL`.
string to_string(CommandHelpLevel level)
{
    switch(level)
    {
        case CommandHelpLevel::basic: return "basic";
        case CommandHelpLevel::advanced: return "advanced";
        case CommandHelpLevel::developer: return "developer";
    }
    std::terminate();
}

/// An unclassified option remains available to parsing but is shown only at developer level.
bool CommandLineHelpFormatter::visible(const CLI::Option* option) const
{
    auto found = option_levels.find(option);
    auto minimum_level = found == option_levels.end() ? CommandHelpLevel::developer : found->second;
    return minimum_level <= level;
}

/// An unclassified command remains available directly but is shown only at developer level.
bool CommandLineHelpFormatter::visible(const CLI::App* command) const
{
    auto found = command_levels.find(command);
    auto minimum_level = found == command_levels.end() ? CommandHelpLevel::developer : found->second;
    return minimum_level <= level;
}

void CommandLineHelpFormatter::show_at(const CLI::Option* option, CommandHelpLevel minimum_level)
{
    option_levels[option] = minimum_level;
}

void CommandLineHelpFormatter::show_at(const CLI::App* command, CommandHelpLevel minimum_level)
{
    command_levels[command] = minimum_level;
}

/// Register the unnamed CLI11 option group that represents BAli-Phy's default operation.
void CommandLineHelpFormatter::set_default_command(const CLI::App* command, string synopsis)
{
    default_command = command;
    default_synopsis = std::move(synopsis);
}

void CommandLineHelpFormatter::set_synopsis(const CLI::App* command, string synopsis)
{
    command_synopses[command] = std::move(synopsis);
}

void CommandLineHelpFormatter::set_displayed_global_options(const CLI::App* command, vector<const CLI::Option*> options)
{
    displayed_global_options[command] = std::move(options);
}

/// Present an internally root-owned option as part of one command's interface.
void CommandLineHelpFormatter::show_with(const CLI::App* command, const CLI::Option* option,
                                         CommandHelpLevel minimum_level)
{
    show_at(option, minimum_level);
    option_commands[option] = command;
    extra_command_options[command].push_back(option);
}

/// Collect the command's named options. Its synopsis already identifies its positional arguments.
vector<const CLI::Option*>
CommandLineHelpFormatter::command_options(const CLI::App* command) const
{
    auto local_options = command->get_options();
    if (auto* parent = command->get_parent())
    {
        // CLI11 2.7 includes parent options here for fallthrough commands.  They remain accepted by the
        // parser; the command page adds its selected global options separately.
        auto parent_options = parent->get_options();
        std::erase_if(local_options, [&parent_options](const auto* option) {
            return std::find(parent_options.begin(), parent_options.end(), option) != parent_options.end();
        });
    }

    vector<const CLI::Option*> options;
    const auto add = [this, &options](const CLI::Option* option)
    {
        if (not filtering or visible(option)) options.push_back(option);
    };

    if (auto extras = extra_command_options.find(command); extras != extra_command_options.end())
        for(auto* option: extras->second) add(option);

    for(auto* option: local_options)
        if (not option->get_positional() and option != command->get_help_ptr() and
            not option_commands.contains(option))
            add(option);

    return options;
}

/// Render a mixed list while retaining CLI11's established option-line layout.
string CommandLineHelpFormatter::make_option_section(const string& title,
                                                     const vector<const CLI::Option*>& options) const
{
    if (options.empty()) return {};

    std::ostringstream output;
    output<<"\n"<<title<<":\n";
    for(auto* option: options)
        output<<make_option(option, option->get_positional());
    return output.str();
}

/// Show the topic guide for the help command and apply cumulative filtering to root help.
string CommandLineHelpFormatter::make_help(const CLI::App* app, string name, CLI::AppFormatMode mode) const
{
    if (app->get_name() == "help")
        return make_usage(app, name)+"  "+root->get_name()+" [OPTIONS] help --search TERM\n\nRun `bali-phy help` without a topic to see basic inference help.\n\n"+
               make_topic_guidance();

    bool was_filtering = filtering;
    auto* previous_app = current_app;
    filtering = app == root;
    current_app = app;
    auto output = CLI::Formatter::make_help(app, std::move(name), mode);
    if (filtering)
        output += make_post_options_help();
    else if (command_synopses.contains(app))
        output += command_help_text(app->get_name(), active_package_paths());
    current_app = previous_app;
    filtering = was_filtering;
    return output;
}

/// List concrete command forms instead of CLI11's generic SUBCOMMAND placeholder.
string CommandLineHelpFormatter::make_usage(const CLI::App* app, string name) const
{
    if (app != root)
    {
        if (auto synopsis = command_synopses.find(app); synopsis != command_synopses.end())
            return "Usage:\n  "+root->get_name()+" [OPTIONS] "+synopsis->second+"\n";
        return CLI::Formatter::make_usage(app, std::move(name));
    }

    std::ostringstream output;
    output<<"Usage:\n";
    if (default_command)
        output<<"  "<<name<<" [OPTIONS] "<<default_synopsis<<"\n";
    for(auto* command: app->get_subcommands({}))
        if (not command->get_name().empty() and visible(command))
            output<<"  "<<name<<" [OPTIONS] "<<command_synopses.at(command)<<"\n";
    return output.str();
}

/// Each registered command's usage line already describes its positional arguments.
string CommandLineHelpFormatter::make_positionals(const CLI::App* app) const
{
    if (command_synopses.contains(app)) return {};
    return CLI::Formatter::make_positionals(app);
}

/// Positionals already have semantic names, so show only their repetition rather than type or REQUIRED labels.
string CommandLineHelpFormatter::make_option_opts(const CLI::Option* option) const
{
    if (option->get_positional())
        return option->get_expected_max() == CLI::detail::expected_max_vector_size ? " ..." : "";
    return CLI::Formatter::make_option_opts(option);
}

/// Remove options above the selected level before delegating their layout to CLI11.
string CommandLineHelpFormatter::make_group(string group, bool positional,
                                            vector<const CLI::Option*> options) const
{
    if (current_app != root and command_synopses.contains(current_app) and group == "OPTIONS")
    {
        auto selected = command_options(current_app);
        if (auto globals = displayed_global_options.find(current_app); globals != displayed_global_options.end())
            selected.insert(selected.end(), globals->second.begin(), globals->second.end());
        return make_option_section("Options", selected);
    }

    if (filtering)
        std::erase_if(options, [this](const auto* option) {
            return not visible(option) or option_commands.contains(option);
        });
    if (options.empty()) return {};
    if (current_app == root and group == "OPTIONS") group = "Global options";
    return CLI::Formatter::make_group(std::move(group), positional, std::move(options));
}

/// Follow the usage synopses with the options belonging to each visible command.
string CommandLineHelpFormatter::make_subcommands(const CLI::App* app, CLI::AppFormatMode mode) const
{
    if (not filtering or app != root)
        return CLI::Formatter::make_subcommands(app, mode);

    std::ostringstream output;
    if (default_command)
        output<<make_option_section("Infer options", command_options(default_command));
    for(auto* command: app->get_subcommands({}))
        if (not command->get_name().empty() and command->get_name() != "help" and visible(command))
        {
            string title = command->get_name();
            title[0] = std::toupper(static_cast<unsigned char>(title[0]));
            output<<make_option_section(title+" options", command_options(command));
        }
    return output.str();
}

// The help command generates its own guide; other registered commands append package prose.
bool CommandLineHelpFormatter::uses_command_help_file(const string& name) const
{
    return name != "help" and command_synopses.contains(root->get_subcommand_no_throw(name));
}

// Associate CLI descriptions with a page that presents the option. Prefer a dedicated
// package topic, then the owning command, then the earliest overview that displays it.
std::map<string, vector<string>> CommandLineHelpFormatter::searchable_help(const std::set<string>& option_topics) const
{
    std::map<string, vector<string>> pages;
    for (auto level: {CommandHelpLevel::basic, CommandHelpLevel::advanced, CommandHelpLevel::developer})
        pages[to_string(level)].push_back(to_string(level) + " command line options");

    // Several options are accepted by multiple commands. Send their spellings and description
    // to the dedicated topic when one is installed with the current packages.
    auto add_option = [&](string target, const CLI::Option* option)
    {
        for (const auto& name: option->get_lnames())
            if (option_topics.contains(name))
            {
                target = name;
                break;
            }
        pages[target].push_back(option->get_name(false, true) + "  " + option->get_description());
    };
    for (auto* command: root->get_subcommands({}))
    {
        const auto& name = command->get_name();
        if (name.empty()) continue;
        pages[name].push_back(command->get_description());
        pages[name].push_back(command_synopses.at(command));
        for (auto* option: command_options(command)) add_option(name, option);
    }
    for (auto* owner: {root, default_command})
        for (auto* option: owner->get_options())
        {
            if (option->get_group().empty() or option->get_positional()) continue;
            const auto level = option_levels.find(option);
            add_option(to_string(level == option_levels.end() ? CommandHelpLevel::developer : level->second), option);
        }
    return pages;
}

/// Explain how to move between cumulative levels without duplicating option declarations.
string CommandLineHelpFormatter::make_level_guidance() const
{
    std::ostringstream output;
    output<<"\nShowing "<<bold(to_string(level))<<" command line options.";
    if (level != CommandHelpLevel::developer)
    {
        auto next = static_cast<CommandHelpLevel>(static_cast<int>(level) + 1);
        output<<"  Not all options are shown!\n"
              <<"  * See `bali-phy help "<<bold(to_string(next))<<"` to see more options.\n";
    }
    else
        output<<"\n";

    if (level != CommandHelpLevel::basic)
    {
        auto previous = static_cast<CommandHelpLevel>(static_cast<int>(level) - 1);
        if (previous == CommandHelpLevel::basic)
            output<<"  * See `bali-phy help` to see fewer options.\n";
        else
            output<<"  * See `bali-phy help "<<bold(to_string(previous))<<"` to see fewer options.\n";
    }
    return output.str();
}

/// Read -P from CLI11's parsed results, including when --help exits before option callbacks run.
vector<std::filesystem::path> CommandLineHelpFormatter::active_package_paths() const
{
    vector<string> path_arguments;
    if (package_paths and package_paths->count())
        path_arguments = package_paths->as<vector<string>>();
    return get_package_paths(path_arguments);
}

/// Show example topic lookups followed by the categories available from the active packages.
string CommandLineHelpFormatter::make_topic_guidance() const
{
    std::ostringstream output;
    output<<"Examples:\n"
          <<"  Help on an option:        bali-phy help "<<bold("smodel")<<"\n"
          <<"  Help on a model:          bali-phy help "<<bold("TN93")<<"\n"
          <<"  Help on a distribution:   bali-phy help "<<bold("Normal")<<"\n"
          <<"  Help on a function:       bali-phy help "<<bold("log")<<"\n"
          <<"  Search topic text:        bali-phy help --search "<<bold("CodonFreq=7")<<"\n\n";
    help_topics(output, active_package_paths());
    return output.str();
}

/// Add BAli-Phy's preformatted guidance after CLI11 has rendered its own help.
string CommandLineHelpFormatter::make_post_options_help() const
{
    string output = make_level_guidance()+
        "\nLook up options, models, distributions, and functions with bali-phy help TOPIC.\n"
        "Try bali-phy help smodel, or use bali-phy help help to browse topics.\n";
    if (level == CommandHelpLevel::basic)
        output += "\nExamples:\n"
                  "  Estimate the alignment and tree:        bali-phy sequences.fasta\n"
                  "  Infer a tree from a fixed alignment:    bali-phy aligned.fasta -I none\n"
                  "  Use the codon alphabet:                 bali-phy coding.fasta -A Codons\n"
                  "  Read settings from a config file:       bali-phy --config analysis.config\n"
                  "  Use a different model per partition:    bali-phy gene1.fasta gene2.fasta -S 1:HKY85 -S 2:GTR\n"
                  "  Share substitution-model parameters:    bali-phy gene1.fasta gene2.fasta -L 1,2:smodel\n"
                  "  Rooted tree for a nonreversible model:  bali-phy dna.fasta -S nonRev -T \"~UniformRootedTree(taxa)\"\n";
    return output;
}
