#include "help.hh"
#include "command_line_help.hh"

#include <algorithm>
#include <set>
#include <regex>
#include <list>
#include <numeric>
#include <string_view>
#include <filesystem>
#include <boost/algorithm/string/replace.hpp>
#include <boost/algorithm/string.hpp>
#include "cmd_line.hh"
#include "paths.hh"
#include "util/string/join.hh"
#include "util/string/split.hh"
#include "util/string/pred.hh"
#include "util/io.hh"
#include "util/file-paths.hh"
#include "util/io/optional.hh"
#include "version.hh"
#include "models/rules.hh"
#include "models/parse.hh"
#include "computation/haskell/ids.hh"
#include "util/text.hh"
#include "util/utf8.hh"
#include "util/unicode.hh"
#include "util/ptree.hh"

using std::string;
using std::list;
using std::map;
using std::vector;
using std::cout;
using std::optional;

namespace fs = std::filesystem;

string do_quotes(const string& line)
{
    return std::regex_replace(line,std::regex("([^\\\\]|^)`([^`]*)`"),string("$1")+black(highlight_bg("$2")).c_str());
}

string do_double_emph(string line)
{
    line = std::regex_replace(line,std::regex("([^\\\\]|^)__([^_ ][^_]*)__"),string("$1")+bold("$2").c_str());
    return std::regex_replace(line,std::regex("([^\\\\]|^)\\*\\*([^* ][^*]*)\\*\\*"),string("$1")+bold("$2").c_str());
}

string do_single_emph(string line)
{
    line = std::regex_replace(line,std::regex("([^\\\\]|^)\\*([^* ][^*]*)\\*"),string("$1")+underline("$2").c_str());
    return std::regex_replace(line,std::regex("([^\\\\]|^)_([^_ ][^_]*)_"),string("$1")+underline("$2").c_str());
}

string do_unescape(const string& line)
{
    return std::regex_replace(line,std::regex("\\\\([`_*])"),"$1");
}

string get_topic_from_string(const string& s)
{
    string s2 = s;
    int index = s2.find_first_of("\r\n");
    if (index != string::npos)
	s2 = s2.substr(0,index);
    if (s2.empty() or s2[s2.size()-1] == '.')
	;
    else if (s2[s2.size()-1] == ':')
	s2[s2.size()-1] = '.';
    else
	s2.push_back('.');
    return s2;
}

vector<string> get_path(fs::path p)
{
    vector<string> v;
    assert(p.is_relative());
    for(const auto& pentry: p)
	v.push_back(pentry.string());
    if (v.size() and v.back().find('.') != string::npos)
	v.back() = v.back().substr(0,v.back().rfind('.'));
    return v;
}

string indent_and_wrap_citation(int indent, int extra_indent, int width, const string& text)
{
    if (text.empty()) return text;

    list<string> wrapped_lines;

    auto lines = get_lines(text);
    assert(not lines.empty());

    for(auto& line: lines)
	wrapped_lines.push_back(indent_and_wrap(indent, indent+extra_indent, width, line));

    return join(wrapped_lines, '\n');
}


string header(const string& text)
{
    return underline(text) + ":\n\n";
}

optional<string> get_authors(const Rule& rule)
{
    if (not rule.docs.citation)
	return {};
    const auto& citation = *rule.docs.citation;

    vector<string> authors;
    for(auto& author: citation.authors)
    {
        auto names = split(author.name,", ");
        if (names.size() == 2)
        {
            string ref = names[0];
            if (not names[1].empty())
            {
                names[1] = string(1,names[1][0]) + '.';
                if (authors.empty())
                    ref = names[0] + ", " + names[1];
                else
                    ref = names[1] + " " +names[0];
            }
            authors.push_back(ref);
        }
        else
        {
            authors.push_back(author.name);
        }
    }

    if (authors.size())
    {
	if (authors.size() <= 2)
	    return join(authors," and ");
	else
	    return authors[0]+" et al";
    }
    return {};
}


optional<string> get_citation(const Rule& rule, bool show_title)
{
    if (not rule.docs.citation)
	return {};
    const auto& citation = *rule.docs.citation;

    if (citation.text)
	return *citation.text;

    vector<string> cite;
    auto authors = get_authors(rule);

    if (authors)
	cite.push_back(*authors);
    if (citation.year)
	cite.push_back("("+*citation.year+")");

    if (authors or citation.year)
    {
	string x = join(cite, " ");
	cite.clear();
	cite.push_back(x);
    }
    if (citation.title and show_title)
	cite.push_back(*citation.title);

    return join(cite,"\n");
}



optional<string> get_citation_id(const Rule& rule, const string& idtype)
{
    // 1. Check if there is a citation field.
    if (not rule.docs.citation) return {};
    const auto& citation = *rule.docs.citation;

    // 2. Try to get the DOI
    for(auto& identifier: citation.identifiers)
    {
        if (identifier.type != idtype) continue;

        return identifier.id;
    }
    return {};
}

optional<string> get_citation_url(const Rule& rule)
{
    // 1. Check if there is a citation field.
    if (not rule.docs.citation) return {};
    const auto& citation = *rule.docs.citation;

    // 2. Try to get the URL from the "link" field.
    for(auto& link: citation.links)
    {
        if (link.anchor)
            return link.url + "/#" + *link.anchor;
        else
            return link.url;
    }

    if (auto doi = get_citation_id(rule,"doi"))
    {
	return "https://doi.org/"+*doi;
    }
    else if (auto pmcid = get_citation_id(rule,"pmcid"))
    {
	return "https://www.ncbi.nlm.nih.gov/pmc/articles/"+*pmcid;
    }
    else if (auto pmid = get_citation_id(rule,"pmid"))
    {
	return "https://www.ncbi.nlm.nih.gov/pubmed/"+*pmid;
    }

    return {};
}

string get_help_for_rule(const Rule& rule)
{
    std::ostringstream help;
    if (auto title = rule.docs.title)
	help<<bold(*title)<<std::endl<<std::endl;

    string name = rule.name;
    string result_type = unparse_type(rule.result_type);
    vector<string> args_names_types;
    // Actually, we may have a problem here...
    if (not rule.constraints.empty())
    {
	vector<string> cs;
	for(auto& x: rule.constraints)
	    cs.push_back(unparse_type(x));
//		help<<join(cs,", ")<<" => ";
    }
    for(auto& arg: rule.args)
    {
	string arg_name = arg.name;
	string arg_type = unparse_type(arg.type);
	args_names_types.push_back(blue(arg_name) + bold(": ") + red(arg_type));
    }
    help<<header("Usage");
    help<<"   ";
    // Show symbolic operators infix; named functions such as pow retain function-call syntax.
    if (is_haskell_sym(name) and args_names_types.size() == 2)
        help<<bold("(")<<args_names_types[0]<<bold(")")<<" "<<bold(name)<<" "
            <<bold("(")<<args_names_types[1]<<bold(")");
    else
    {
        help<<bold(name);
        if (args_names_types.size()) help<<bold("(")<<join(args_names_types,bold(", "))<<bold(")");
    }
    help<<" "<<bold("->")<<" "<<red(result_type);
    help<<"\n\n";

    if (not rule.synonyms.empty())
    {
	vector<string> syn;
	for(auto& x: rule.synonyms)
	    syn.push_back(x);
	help<<header("Synonyms");
	help<<indent_and_wrap(3, terminal_width(),join(syn,", "))<<"\n\n";
    }

    bool arguments_heading = false;
    for(auto& arg: rule.args)
    {
        auto description = boost::trim_copy(arg.description.value_or(""));
        if (description.empty() and not arg.default_value)
            continue;

        // Defaults remain useful even when an argument needs no explanatory prose.
        if (not arguments_heading)
        {
            help<<header("Arguments");
            arguments_heading = true;
        }
        help<<"   "<<blue(arg.name);
        if (not description.empty())
        {
            help<<": "<<description;
            if (description.find_last_of(".!?:;") != description.size() - 1)
                help<<".";
        }
        help<<"\n";
        if (arg.default_value)
            help<<"       default "<<show_model(*arg.default_value)<<"\n";
        help<<std::endl;
    }

    if (auto description = rule.docs.description)
    {
	help<<header("Description");
        auto text = indent_and_wrap_pars(3, terminal_width(), *description);
//        text = do_quotes(text);
//        text = do_double_emph(text);
//        text = do_single_emph(text);
//        text = do_unescape(text);
	help<<text<<std::endl<<std::endl;
    }

    if (not rule.docs.examples.empty())
    {
	help<<header("Examples");
	for(auto& x: rule.docs.examples)
	{
	    help<<indent(3, x)<<"\n\n";
	}
    }

    if (auto citation = get_citation(rule,true))
    {
	help<<header("Citation");
	help<<indent_and_wrap_citation(3,3,terminal_width(),*citation)<<std::endl;
	if (auto url = get_citation_url(rule))
	    help<<indent(3,*url)<<std::endl;
	help<<std::endl;
    }
    
    if (not rule.docs.see.empty())
    {
	vector<string> see;
	for(auto& x: rule.docs.see)
	    see.push_back(bold(x));
	help<<header("See also");
	help<<indent_and_wrap(3, terminal_width(),join(see,", "))<<"\n\n";
    }

    return help.str();
}

string pseudo_markdown(const string& text)
{
    std::ostringstream marked;
    auto lines = split(text,'\n');

    // If the text ends with a '\n', we shouldn't add an extra line.
    if (lines.size() and lines.back().empty())
	lines.pop_back();

    for(auto& line: lines)
    {
	bool header = false;
	if (starts_with(line,"# "))
	{
	    header = true;
	    line = line.substr(2);
	}
	line = do_quotes(line);
	line = do_double_emph(line);
	line = do_single_emph(line);
	line = do_unescape(line);
	if (header)
	    line = bold(line);
	marked<<line<<"\n";
    }

    return marked.str();
}

/// Read just the requested command's prose so built-in CLI help also works without package files.
string command_help_text(const string& command, const vector<fs::path>& package_paths)
{
    auto file = check_file_in_path(package_paths, fs::path("help") / "commands" / (command+".txt"));
    if (not file) return {};
    return "\n"+pseudo_markdown(boost::trim_copy(read_file(*file, "help file")));
}

const ptree* find(const string& key0, const ptree& p)
{
    for(auto& [key,value]: p.children())
    {
	if (key == key0) return &value;
	if (auto found = find(key0, value))
	    return found;
    }
    return {};
}

vector<string> get_subtopics(const ptree& p)
{
    vector<string> subtopics;
    for(const auto& child: p.children())
	if (child.second.children().empty())
	    subtopics.push_back(child.first);
	else
	    subtopics.push_back(child.first + "/");
    return subtopics;
}

// Show a topic list and explain the suffix when the list contains nested topics.
void show_topic_list(std::ostream& o, const vector<string>& topics)
{
    o<<show_options(topics);
    if (std::any_of(topics.begin(), topics.end(),
		    [](const auto& topic) { return topic.ends_with('/'); }))
	o<<"\nA trailing / marks a topic with subtopics; it may be included or omitted.\n";
}

// Keep package prose in source form until either displaying it or searching its contents.
static map<vector<string>,string> read_help_files(const vector<fs::path>& package_paths,
                                                const CommandLineHelpFormatter* formatter = nullptr)
{
    map<vector<string>,string> files;

    // 1. Load help from Markdown files in the help/ directory
    for(auto& package_path: package_paths)
    {
	auto path = package_path / "help";

	if (fs::exists(path))
	    for(auto& dir_entry: fs::recursive_directory_iterator(path))
	    {
		auto abs_path = fs::canonical(dir_entry.path());
		if (not fs::is_directory(abs_path) and abs_path.extension() == ".txt")
		{
		    auto rel_path = dir_entry.path().lexically_relative(path);
		    if (formatter and rel_path.parent_path() == "commands" and
		        formatter->uses_command_help_file(rel_path.stem().string()))
		    {
		        // Use the same package file as direct command help. Other topics allow later
		        // packages to replace earlier pages. The topic listing only uses the keys.
		        if (dir_entry.path() != check_file_in_path(package_paths, "help" / rel_path))
		            continue;
		    }
		    else
		        rel_path = fs::relative(dir_entry.path(), path);
		    files[get_path(rel_path)] = boost::trim_copy(read_file(abs_path, "help file"));
		}
	    }
    }

    return files;
}

// Build all paths for browsing and exact lookup. Only the requested page needs terminal
// formatting; a trailing slash can request subtopics unless the full name is itself a topic.
static ptree make_help_tree(const map<vector<string>,string>& files, const Rules& rules, std::string_view requested = {})
{
    auto wants_text = [requested](const string& name)
    {
        return name == requested or (requested.ends_with('/') and name == requested.substr(0, requested.size()-1));
    };
    ptree help;
    for (const auto& [path, text]: files)
    {
        auto& page = help.make_path(path);
        if (wants_text(path.back())) page.put_value(pseudo_markdown(text)+"\n");
    }
    for (const auto& [_, rule]: rules.get_rules())
    {
        auto path = rule.docs.category;
        path.push_back(rule.name);
        // Ordinary synonyms share the canonical help; actual binding names take precedence.
        auto add_page = [&](const string& name)
        {
            path.back() = name;
            auto& page = help.make_path(path);
            if (wants_text(name)) page.put_value(get_help_for_rule(rule));
        };
        add_page(rule.name);
        for (const auto& synonym: rule.synonyms)
            if (rules.get_rule_for_func(synonym)->name == rule.name)
                add_page(synonym);
    }
    return help;
}

void help_topics(std::ostream& o, const ptree& help)
{
    auto subtopics = get_subtopics(help);
    
    o<<"To see help on one of the following topics, run `bali-phy help "<<underline("TOPIC")<<"`:\n\n";
    show_topic_list(o, subtopics);
    o<<"\n";
}

void help_topics(std::ostream& o, const std::vector<fs::path>& package_paths)
{
    help_topics(o, make_help_tree(read_help_files(package_paths), Rules(package_paths)));
}

namespace
{
// Search and clip in characters so multibyte names count like ASCII names. Collapse
// whitespace to let a phrase span source lines without depending on the terminal width.
std::u32string search_line(const string& text)
{
    std::u32string line;
    bool space = false;
    for (size_t i = 0; i < text.size();)
    {
        const auto decoded = utf8::decode_next(text, i);
        char32_t ch = decoded ? decoded->code_point : U'\ufffd';
        i = decoded ? decoded->next_byte : i+1;
        if (ch == U' ' or (ch >= U'\t' and ch <= U'\r') or unicode::is_separator(unicode::category(ch)))
            space = true;
        else
        {
            if (space and not line.empty()) line += U' ';
            space = false;
            line += ch;
        }
    }
    return line;
}

std::u32string lowercase(std::u32string text)
{
    std::transform(text.begin(), text.end(), text.begin(), unicode::to_lower);
    return text;
}

bool word_char(char32_t ch)
{
    auto category = unicode::category(ch);
    return unicode::is_letter(category) or unicode::is_number(category) or unicode::is_mark(category) or ch == U'_';
}

// Measure the unstyled text in terminal cells, including wide and combining characters.
int columns(std::u32string_view text)
{
    int width = 0;
    for (char32_t ch: text) width += unicode::column_width(ch);
    return width;
}

// Work in original character offsets so that clipping or a case-insensitive match never
// changes the spelling. A match may extend beyond the visible slice on very narrow terminals.
string highlighted(const std::u32string& text, const std::u32string& query, size_t begin, size_t end, bool name = false)
{
    auto folded = lowercase(text);
    string result;
    size_t match = folded.find(query, begin);
    while (begin < end)
    {
        bool selected = begin == match;
        size_t stop = selected ? std::min(end, match + query.size()) : std::min(end, match);
        string run;
        while (begin < stop) run += utf8::encode(text[begin++]);
        if (selected)
        {
            result += bold_red(run);
            match = folded.find(query, begin);
        }
        else
            result += name ? bold(run) : run;
    }
    return result;
}

constexpr int context_width = 8;

// Print the winning passage using only this row's remaining columns. Preserve eight cells
// of context on either side where available. Give the match priority if even a fresh line is narrow.
void print_excerpt(const std::u32string& text, const std::u32string& query, size_t pos, bool prose,
                   int prefix, int gap, int width)
{
    // Cell offsets let us clip at character boundaries without counting UTF-8 bytes or ANSI escapes.
    vector<int> offsets{0};
    for (char32_t ch: text) offsets.push_back(offsets.back() + unicode::column_width(ch));
    size_t match_end = pos == string::npos ? 0 : pos + query.size();
    if (pos == string::npos) pos = 0;  // The name matched; display its title from the beginning.
    int left = offsets[pos], right = offsets.back() - offsets[match_end];
    int match = offsets[match_end] - left;
    // Round each context boundary out to a whole character and budget a cell for each
    // omission mark. Otherwise clipping a wide character can silently lose a context cell.
    auto left_edge = std::upper_bound(offsets.begin(), offsets.begin()+pos+1, std::max(0,left-context_width)) - 1;
    auto right_edge = std::lower_bound(offsets.begin()+match_end, offsets.end(),
                                       offsets[match_end] + std::min(right,context_width));
    int need_left = left - *left_edge + (*left_edge > 0);
    int need_right = *right_edge - offsets[match_end] + (*right_edge < offsets.back());
    int needed = match + need_left + need_right;
    if (width - prefix < needed)
    {
        int indent = std::min(4, width-1);
        cout<<"\n"<<string(indent,' ');
        prefix = indent;
    }
    else cout<<string(gap,' ');
    int room = std::max(1, width-prefix);
    size_t begin = 0, end = text.size();
    bool leading_mark = false, trailing_mark = false;
    if (offsets.back() > room)
    {
        // Spend the spare cells evenly, borrowing unused context from either end. Prefer
        // the beginning of the matching sentence if it still leaves the desired right context.
        int spare = std::max(0, room-match);
        int left_room = std::min(left, std::max(spare/2, spare-right));
        if (spare >= need_left + need_right)
            left_room = std::clamp(left_room, need_left, spare - need_right);
        size_t sentence = 0;
        if (prose)
            for (size_t i = pos; i > 1; --i)
                if (text[i-1] == U' ' and std::u32string_view(U".!?").find(text[i-2]) != string::npos)
                {
                    sentence = i;
                    break;
                }
        int sentence_left = left-offsets[sentence];
        if (sentence_left >= std::min(context_width, left) and sentence_left + need_right <= spare)
            begin = sentence;
        else if (left > left_room)
        {
            leading_mark = left_room > 0;
            int first_col = left - left_room + int(leading_mark);
            begin = std::lower_bound(offsets.begin(), offsets.begin()+pos+1, first_col) - offsets.begin();
            auto space = text.find(U' ', begin);
            if (begin and text[begin-1] != U' ' and space < pos and left-offsets[space+1] >= context_width)
                begin = space+1;
        }
        int last_col = offsets[begin] + room - int(leading_mark);
        if (last_col < offsets.back())
        {
            // When the match itself fills the row, keep its last character ahead of an omission mark.
            trailing_mark = last_col != offsets[match_end];
            end = std::upper_bound(offsets.begin(), offsets.end(), last_col-int(trailing_mark)) - offsets.begin()-1;
            if (end > match_end and text[end] != U' ')
            {
                auto space = text.rfind(U' ', end);
                if (space != string::npos and space >= match_end and offsets[space]-offsets[match_end] >= context_width)
                    end = space;
            }
        }
    }
    if (leading_mark) cout<<"…";
    cout<<highlighted(text, query, begin, end);
    if (trailing_mark) cout<<"…";
}

// Optimal string alignment distance between prefixes. The last edit is an insertion,
// deletion, substitution, or one swap of the last two characters. A swap uses the row
// from two steps back so overlapping transpositions cannot reuse a character.
optional<size_t> spelling_distance(const std::u32string& a, const std::u32string& b)
{
    if (a.empty()) return {};
    if (a == b) return 0;
    size_t shorter = std::min(a.size(), b.size());
    if (shorter < 3) return {};
    size_t limit = shorter < 6 ? 1 : 2;
    if (std::max(a.size(), b.size()) - shorter > limit) return {};

    vector<size_t> previous(b.size()+1), older(b.size()+1), row(b.size()+1);
    std::iota(previous.begin(), previous.end(), size_t{0});
    for (size_t i = 1; i <= a.size(); ++i)
    {
        row[0] = i;
        for (size_t j = 1; j <= b.size(); ++j)
        {
            row[j] = std::min({previous[j]+1, row[j-1]+1, previous[j-1]+(a[i-1] != b[j-1])});
            if (i >= 2 and j >= 2 and a[i-1] == b[j-2] and a[i-2] == b[j-1])
                row[j] = std::min(row[j], older[j-2]+1);
        }
        older.swap(previous);
        previous.swap(row);
    }
    if (previous.back() > limit) return {};
    return previous.back();
}

enum Field {name_field, title_field, body_field, detail_field};

struct HelpSearch
{
    std::u32string query;
    // (match quality, field) orders exact names, whole terms, then substrings.
    // Retain one excerpt per canonical topic even when several fields or aliases match.
    using Rank = std::pair<int,Field>;
    struct Match
    {
        Rank rank;
        std::u32string text;
        size_t position;
        bool prose;
    };
    map<string,Match> matches;
    map<string,size_t> spellings;

    // A later whole-term occurrence outranks an earlier substring in the same field.
    void consider(const string& topic, Field field, const string& text, const string& title = {}, bool prose = false)
    {
        if (query.empty()) return;
        auto line = search_line(text);
        auto lower = lowercase(line);
        if (field == name_field)
            if (auto distance = spelling_distance(query, lower))
            {
                auto [it, inserted] = spellings.emplace(topic, *distance);
                if (not inserted) it->second = std::min(it->second, *distance);
            }
        size_t best = lower.find(query);
        if (best == string::npos) return;
        int quality = 2;
        for (size_t pos = best; pos != string::npos; pos = lower.find(query, pos+1))
        {
            auto end = pos + query.size();
            if ((pos == 0 or not word_char(lower[pos-1])) and (end == lower.size() or not word_char(lower[end])))
            {
                best = pos;
                quality = 1;
                break;
            }
        }
        if (field == name_field and lower == query) quality = 0;
        Rank rank{quality, field};
        auto entry = matches.find(topic);
        if (entry == matches.end() or rank < entry->second.rank)
        {
            if (not title.empty())
            {
                // An alias may be the only place the term appears. Show that spelling alongside the title.
                if (text != topic) line += U" — " + search_line(title);
                else
                {
                    line = search_line(title);
                    best = lowercase(line).find(query);
                }
            }
            matches[topic] = {rank, std::move(line), best, prose};
        }
    }

    // Match the same user-visible rule fields as terminal help, before wrapping and styling.
    void rule_fields(const Rule& rule, const Rules& rules)
    {
        const auto& topic = rule.name;
        auto title = rule.docs.title.value_or("");
        consider(topic, name_field, topic, title);
        for (const auto& alias: rule.synonyms)
            if (rules.get_rule_for_func(alias)->name == topic)
                consider(topic, name_field, alias, title);
        consider(topic, title_field, title);
        for (const auto& example: rule.docs.examples)
            consider(topic, body_field, example);
        if (rule.docs.description) consider(topic, body_field, *rule.docs.description, {}, true);
        for (const auto& arg: rule.args)
        {
            consider(topic, detail_field, arg.name + ": " + unparse_type(arg.type));
            if (arg.description) consider(topic, detail_field, arg.name + ": " + *arg.description);
            if (arg.default_value) consider(topic, detail_field, arg.name + " default " + show_model(*arg.default_value));
        }
        consider(topic, detail_field, unparse_type(rule.result_type));
        if (auto citation = get_citation(rule, true)) consider(topic, detail_field, *citation);
        if (auto url = get_citation_url(rule)) consider(topic, detail_field, *url);
        for (const auto& related: rule.docs.see)
            consider(topic, detail_field, "See also: " + related);
    }

    // Sort by match quality and use the topic name as a stable tie-breaker.
    void print(bool explicit_search) const
    {
        vector<std::pair<Rank,string>> ordered;
        for (const auto& [topic, hit]: matches)
            ordered.emplace_back(hit.rank, topic);
        std::sort(ordered.begin(), ordered.end());
        // A direct lookup can offer both kinds of help. Leave room for a literal hit
        // when there is one and show each destination once across the two lists.
        std::set<string> shown;
        if (not explicit_search or ordered.empty())
        {
            vector<std::pair<size_t,string>> nearest;
            for (const auto& [topic, distance]: spellings)
                nearest.emplace_back(distance, topic);
            std::sort(nearest.begin(), nearest.end());
            size_t limit = ordered.empty() ? 5 : 4;
            if (nearest.size() > limit) nearest.resize(limit);
            if (not nearest.empty()) cout<<"Did you mean?\n";
            for (const auto& [distance, topic]: nearest)
            {
                cout<<"  "<<topic<<"\n";
                shown.insert(topic);
            }
        }
        std::erase_if(ordered, [&](const auto& item) { return shown.contains(item.second); });
        size_t count = explicit_search ? ordered.size() : std::min(ordered.size(), 5-shown.size());
        size_t omitted = ordered.size()-count;
        ordered.resize(count);
        int width = std::max(1, terminal_columns());
        int name_width = 0;
        for (const auto& [rank, topic]: ordered)
            name_width = std::max(name_width, std::min(18, columns(search_line(topic))));
        if (not ordered.empty())
        {
            if (not shown.empty()) cout<<"\n";
            cout<<"Matching help topics:\n\n";
        }
        for (const auto& [rank, topic]: ordered)
        {
            auto name = search_line(topic);
            int used = columns(name);
            int gap = std::max(0, name_width-used) + 2;
            const auto& hit = matches.at(topic);
            cout<<"  "<<highlighted(name, query, 0, name.size(), true);
            print_excerpt(hit.text, query, hit.position, hit.prose, 2+used+gap, gap, width);
            cout<<"\n";
        }
        if (omitted)
            cout<<"\n"<<omitted<<" more matches. Run `bali-phy help --search TERM` to see them all.\n";
        if (shown.empty() and ordered.empty())
            cout<<"No matching help topics. Run `bali-phy help topics` to browse.\n";
    }
};

// Search the active packages once per query. CLI descriptions contribute to their existing help topics.
void search_help(const string& term, const map<vector<string>,string>& files, const Rules& rules,
                 const CommandLineHelpFormatter& formatter, bool explicit_search)
{
    HelpSearch search{lowercase(search_line(term)), {}, {}};
    std::set<string> option_topics;
    for (const auto& [path, text]: files)
    {
        for (const auto& part: path) search.consider(part, name_field, part);
        for (const auto& line: get_lines(text)) search.consider(path.back(), body_field, line);
        search.consider(path.back(), body_field, text, {}, true);
        if (path.front() == "commands") option_topics.insert(path.back());
    }
    for (const auto& [name, rule]: rules.get_rules())
    {
        for (const auto& category: rule.docs.category) search.consider(category, name_field, category);
        search.rule_fields(rule, rules);
    }
    search.consider("topics", name_field, "topics");
    for (const auto& [name, lines]: formatter.searchable_help(option_topics))
    {
        search.consider(name, name_field, name);
        for (const auto& line: lines) search.consider(name, body_field, line);
    }
    search.print(explicit_search);
}
}

void show_help(const string& topic, const vector<fs::path>& package_paths,
               const CommandLineHelpFormatter& formatter, bool search)
{
    // 1. Load help from Markdown files (in help/) and JSON files (in bindings/)
    auto files = read_help_files(package_paths, &formatter);
    Rules rules(package_paths);
    if (search)
    {
        search_help(topic, files, rules, formatter, true);
        return;
    }
    auto help = make_help_tree(files, rules, topic);

    // 3. Show a top-level overview of categories
    if (topic == "topics")
    {
	help_topics(std::cout, help);
	return;
    }

    // Prefer an exact topic such as the division operator before treating / as a subtopic marker.
    auto found = find(topic, help);
    bool requested_subtopics = false;
    string lookup_topic = topic;
    if (not found and topic.ends_with('/'))
    {
	requested_subtopics = true;
	lookup_topic.pop_back();
	found = find(lookup_topic, help);
    }

    if (not found)
    {
	cout<<"Help topic '"<<topic<<"' not found.\n\n";
	search_help(lookup_topic, files, rules, formatter, false);
	return;
    }

    if (requested_subtopics and found->children().empty())
    {
	cout<<"Help topic '"<<lookup_topic<<"' has no subtopics.\n"
	    <<"Run `bali-phy help "<<lookup_topic<<"` instead.\n";
	return;
    }

    auto subtopics = get_subtopics(*found);
    if (not found->value_is_empty())
    {
	std::cout<<found->get_value<string>();
	if (subtopics.size())
	    std::cout<<"\n";
    }
    if (subtopics.size())
    {
	std::cout<<bold("Subtopics")<<":\n\n";
	show_topic_list(std::cout, subtopics);
    }
}
