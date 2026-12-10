#ifndef HELP_H
#define HELP_H

#include <string>
#include <vector>
#include <filesystem>

class CommandLineHelpFormatter;

void show_help(const std::string& topic, const std::vector<std::filesystem::path>& package_paths,
               const CommandLineHelpFormatter& formatter, bool search = false);
void help_topics(std::ostream& o, const std::vector<std::filesystem::path>& package_paths);
std::string command_help_text(const std::string& command, const std::vector<std::filesystem::path>& package_paths);

#endif
