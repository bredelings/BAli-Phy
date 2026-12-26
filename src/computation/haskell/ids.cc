#include "ids.hh"

#include <algorithm>
#include <optional>
#include <string_view>
#include "util/myexception.hh"
#include "util/string/join.hh"
#include "util/unicode.hh"
#include "util/utf8.hh"
#include "util/assert.hh"

using std::string;
using std::string_view;
using std::vector;

std::string bool_true_name  = "Data.Bool.True";
std::string bool_false_name = "Data.Bool.False";
std::string bool_and_name = "Data.Bool.&&";
std::string bool_type_name = "Data.Bool.Bool";
std::string error_name = "Compiler.Error.error";
std::string num_negate_name = "Compiler.Num.negate";
std::string eq_class_name = "Data.Eq.Eq";
std::string eq_method_name = "Data.Eq.==";
std::string ord_class_name = "Data.Ord.Ord";
std::string ord_compare_name = "Data.Ord.compare";
std::string ord_greater_than_name = "Data.Ord.>";
std::string ordering_lt_name = "Data.Ord.LT";
std::string ordering_eq_name = "Data.Ord.EQ";
std::string ordering_gt_name = "Data.Ord.GT";
std::string bounded_class_name = "Compiler.Enum.Bounded";
std::string bounded_min_bound_name = "Compiler.Enum.minBound";
std::string bounded_max_bound_name = "Compiler.Enum.maxBound";
std::string enum_class_name = "Compiler.Enum.Enum";
std::string enum_to_enum_name = "Compiler.Enum.toEnum";
std::string enum_from_enum_name = "Compiler.Enum.fromEnum";
std::string enum_from_name = "Compiler.Enum.enumFrom";
std::string enum_from_to_name = "Compiler.Enum.enumFromTo";
std::string enum_from_then_name = "Compiler.Enum.enumFromThen";
std::string enum_from_then_to_name = "Compiler.Enum.enumFromThenTo";
std::string function_compose_name = "Data.Function..";
std::string ix_class_name = "Data.Ix.Ix";
std::string ix_range_name = "Data.Ix.range";
std::string ix_index_name = "Data.Ix.index";
std::string ix_in_range_name = "Data.Ix.inRange";
std::string ix_range_size_name = "Data.Ix.rangeSize";
std::string list_append_name = "Data.OldList.++";
std::string list_filter_name = "Data.OldList.filter";
std::string list_map_name = "Data.OldList.map";
std::string control_monad_fix_module_name = "Control.Monad.Fix";
std::string mfix_name = "Control.Monad.Fix.mfix";
std::string show_class_name = "Text.Show.Show";
std::string show_shows_prec_name = "Text.Show.showsPrec";
std::string show_show_paren_name = "Text.Show.showParen";
std::string show_show_string_name = "Text.Show.showString";
std::string read_class_name = "Text.Read.Read";
std::string read_reads_prec_name = "Text.Read.readsPrec";
std::string read_read_paren_name = "Text.Read.readParen";
std::string read_read_constructor_name = "Text.Read.readConstructor";
std::string read_read_field_name = "Text.Read.readFieldName";
std::string read_read_infix_constructor_name = "Text.Read.readInfixConstructor";
std::string read_read_punctuation_name = "Text.Read.readPunctuation";
std::string coercible_class_name = "Compiler.Prim.Coercible";
std::string coerce_name = "Compiler.Prim.coerce";

// Recognize tuple constructors directly without allocating a comparison string for each name.
bool is_tuple_name(const string& s)
{
    return s.size() >= 3 and s.front() == '(' and s.back() == ')' and
           std::all_of(s.begin() + 1, s.end() - 1, [](char c) { return c == ','; });
}

int tuple_arity(const string& s)
{
    if (s == "()") return 0;
    assert(is_tuple_name(s));
    int n = s.size()-1;
    assert(s == tuple_name(n));
    return n;
}

string tuple_name(int n)
{
    if (n == 0)
	return "()";

    if (n == 1)
	std::abort();

    string s;
    s.resize(n+1);
    s[0] = '(';
    for(int i=1;i<n;i++)
	s[i] = ',';
    s[n] = ')';
    return s;
}

const string symbol_chars = "!#$%&*+./<=>?@\\^|-~:";

bool is_haskell_id_char(char32_t c);

// Haskell varids start with lower-case letters, other letters, or underscore.
// Modifier letters and marks are allowed only after the first character.
static bool is_haskell_varid_start(char32_t c)
{
    // ASCII categories are fixed, so these characters need no Unicode table lookup.
    if (c <= 0x7F)
        return (c >= U'a' and c <= U'z') or c == U'_';

    auto category = unicode::category(c);
    return category == unicode::Category::lowercase_letter or
           category == unicode::Category::other_letter;
}

// Haskell conids start with upper-case and title-case letters.  The lexer still
// controls which source text reaches this validator.
static bool is_haskell_conid_start(char32_t c)
{
    // ASCII constructor identifiers start only with upper-case letters.
    if (c <= 0x7F)
        return c >= U'A' and c <= U'Z';

    auto category = unicode::category(c);
    return category == unicode::Category::uppercase_letter or
           category == unicode::Category::titlecase_letter;
}

// Decode the first code point of a UTF-8 string.  Invalid or empty strings have
// no first code point for identifier classification.
static std::optional<utf8::decoded_char> first_code_point(string_view s)
{
    if (s.empty())
        return {};

    return utf8::decode_next(s, 0);
}

// Check every remaining code point in an identifier.  Malformed UTF-8 rejects
// the identifier instead of validating individual bytes.
static bool all_haskell_id_chars(string_view s, std::size_t i)
{
    while(i < s.size())
    {
        auto decoded = utf8::decode_next(s, i);
        if (not decoded or not is_haskell_id_char(decoded->code_point))
            return false;
        i = decoded->next_byte;
    }
    return true;
}

// Parse one qualified module component and return the following dot.  This
// mirrors the lexer shape while decoding UTF-8 safely by code point.
std::optional<std::size_t> skip_conid_dot(string_view s, std::size_t i)
{
    auto first = utf8::decode_next(s, i);
    if (not first or not is_haskell_conid_start(first->code_point))
        return {};

    i = first->next_byte;
    while(i < s.size())
    {
        auto byte = static_cast<unsigned char>(s[i]);
        if (byte == '.')
            return i;

        // ASCII bytes are complete scalar values; keep the decoder for non-ASCII sequences.
        if (byte <= 0x7F)
        {
            if (not is_haskell_id_char(static_cast<char32_t>(byte)))
                return {};
            ++i;
            continue;
        }

        auto decoded = utf8::decode_next(s, i);
        if (not decoded or not is_haskell_id_char(decoded->code_point))
            return {};
        i = decoded->next_byte;
    }

    return {};
}

std::optional<std::size_t> find_module_separator(string_view s)
{
    std::size_t i=0;
    while(auto i2 = skip_conid_dot(s,i))
    {
        i=*i2+1;
    }
    if (i > 0)
        return i-1;
    else
        return {};
}

vector<string> haskell_name_path(const std::string& s)
{
    vector<string> path;
    std::size_t i=0;
    while(auto i2 = skip_conid_dot(s,i))
    {
        path.push_back(s.substr(i,*i2-i));
        i=*i2+1;
    }
    // FIXME if the rest looks like (for example) BAli-Phy.name, but not if it looks like (for example) .|.
    // FIXME move splitting paths into components into the lexer.  That is, split there and store them already split.
    path.push_back(s.substr(i));
    return path;
}

bool is_valid_identifier(const string& s)
{
    if (is_haskell_varid(s)) return true;

    if (is_haskell_conid(s)) return true;

    if (is_haskell_varsym(s)) return true;

    if (is_haskell_consym(s)) return true;

    if (is_haskell_builtin_con_name(s)) return true;

    return false;
}

vector<string> get_haskell_identifier_path(const std::string& s)
{
    if (not s.size())
        throw myexception()<<"Empty string is not a legal Haskell identifier!";

    vector<string> path = haskell_name_path(s);

    for(int i=0;i<path.size()-1;i++)
        if (not is_haskell_conid(path[i]))
            throw myexception()<<"Module id component '"<<path[i]<<"' in identifier '"<<s<<"' is not legal!";

    return path;
}

bool is_haskell_id(const std::string& s)
{
    auto first = first_code_point(s);
    if (not first) return false;

    if (not (is_haskell_varid_start(first->code_point) or is_haskell_conid_start(first->code_point)))
        return false;

    return all_haskell_id_chars(s, first->next_byte);
}

bool is_haskell_varid(const std::string& s)
{
    if (not is_haskell_id(s)) return false;

    auto first = first_code_point(s);
    return first and is_haskell_varid_start(first->code_point);
}

bool is_haskell_conid(const std::string& s)
{
    if (not is_haskell_id(s)) return false;

    auto first = first_code_point(s);
    return first and is_haskell_conid_start(first->code_point);
}

// Recognize ASCII continuations directly and classify other characters with one Unicode lookup.
bool is_haskell_id_char(char32_t c)
{
    if (c <= 0x7F)
        return (c >= U'a' and c <= U'z') or (c >= U'A' and c <= U'Z') or
               (c >= U'0' and c <= U'9') or c == U'_' or c == U'\'';

    auto category = unicode::category(c);
    return unicode::is_letter(category) or
           category == unicode::Category::non_spacing_mark or
           unicode::is_number(category);
}

bool is_haskell_symbol_char(char32_t c)
{
    if (c <= 0x7F)
        return symbol_chars.find(static_cast<char>(c)) != string::npos;

    auto category = unicode::category(c);
    return category == unicode::Category::connector_punctuation or
           category == unicode::Category::dash_punctuation or
           category == unicode::Category::other_punctuation or
           unicode::is_symbol(category);
}

// Validate an unqualified symbolic name by code point.  Invalid UTF-8 rejects
// the symbol instead of treating continuation bytes as operators.
bool is_haskell_uqsym(const string& s)
{
    if (not s.size()) return false;

    for(std::size_t i=0; i<s.size();)
    {
        auto decoded = utf8::decode_next(s, i);
        if (not decoded or not is_haskell_symbol_char(decoded->code_point))
            return false;
        i = decoded->next_byte;
    }

    return true;
}

bool is_haskell_varsym(const string& s)
{
    if (not is_haskell_uqsym(s)) return false;

    return (s[0] != ':');
}

bool is_haskell_consym(const string& s)
{
    if (not is_haskell_uqsym(s)) return false;

    if (s[0] != ':') return false;
    if (s == ":") return false;

    return true;
}

bool is_haskell_var_name(const std::string& s)
{
    auto uqname = get_unqualified_name(s);

    return is_haskell_varid(uqname) or is_haskell_varsym(uqname);
}

bool is_haskell_builtin_con_name(const std::string& s)
{
    if (s == "()" or s == "[]" or s == ":" or is_tuple_name(s))
        return true;
    else
        return false;
}

bool is_haskell_builtin_type_name(const std::string& s)
{
    if (s == "()" or s == "[]" or s == "->" or s == "~" or s == "~#" or s == "~R#" or s == "~P#" or is_tuple_name(s))
        return true;
    else if (s == "Double" or s == "Int" or s == "Char" or s == "Integer")
        return true;
    else
        return false;
}

bool is_haskell_qsym(const std::string& s)
{
    return is_haskell_uqsym( get_unqualified_name(s) );
}

bool is_haskell_sym(const std::string& s)
{
    return is_haskell_uqsym(s) or is_haskell_qsym(s);
}

bool is_haskell_qid(const std::string& s)
{
    return is_haskell_id( get_unqualified_name(s) );
}

bool is_haskell_normal_con_name(const std::string& s)
{
    auto uqname = get_unqualified_name(s);

    return is_haskell_conid(uqname) or is_haskell_consym(uqname);
}

bool is_haskell_con_name(const std::string& s)
{
    return (is_haskell_builtin_con_name(s) or is_haskell_normal_con_name(s));
}

bool is_haskell_module_name(const std::string& s)
{
    return is_haskell_normal_con_name(s);
}

bool is_qualified_symbol(const string& s)
{
    return skip_conid_dot(s,0).has_value();
//    return find_module_separator(s).has_value();
//    return (not s.empty() and get_haskell_identifier_path(s).size() >= 2);
}

bool is_qualified_by_module(const std::string& s, const std::string& modid)
{
    if (not s.starts_with(modid)) return false;

    if (not is_qualified_symbol(s)) return false;

    return get_module_name(s) == modid;
}

bool is_local_symbol(const std::string& s, const std::string& modid)
{
    if (is_haskell_builtin_con_name(s)) return false;

    if (is_haskell_builtin_type_name(s)) return false;

    if (not is_qualified_symbol(s)) return true;

    return is_qualified_by_module(s, modid);
}

string get_module_name(const std::string& s)
{
    if (auto m = find_module_separator(s))
        return s.substr(0, *m);
    else
        return {};
}

string get_unqualified_name(const std::string& s)
{
    if (auto m = find_module_separator(s))
        return s.substr(*m + 1);
    else
        return s;
}
