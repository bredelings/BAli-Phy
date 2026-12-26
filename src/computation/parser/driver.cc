#include "driver.hh"
#include "parser.hh"
#include "util/myexception.hh"
#include "util/io.hh"
#include "util/assert.hh"

using std::string;
using std::set;

// Convert every Haskell newline form to the LF representation understood by RE/flex.
string normalize_haskell_newlines(std::string_view content)
{
    string normalized;
    normalized.reserve(content.size());

    for(std::size_t i = 0; i < content.size(); i++)
    {
        if (content[i] == '\r')
        {
            if (i + 1 < content.size() and content[i + 1] == '\n')
                i++;
            normalized += '\n';
        }
        else if (content[i] == '\f')
            normalized += '\n';
        else
            normalized += content[i];
    }

    return normalized;
}

void driver::pop_context()
{
    if (contexts.empty())
	throw myexception()<<"Trying to pop empty context!";
    contexts.pop_back();
}

std::optional<LayoutContext> driver::get_context()
{
    if (contexts.empty())
	return {};
    return contexts.back();
}

void driver::push_context(const std::optional<LayoutContext>& lc)
{
    contexts.push_back(lc);
}

void driver::push_context(const LayoutContext& lc)
{
    contexts.push_back(lc);
}

void driver::push_module_context()
{
//    std::cerr<<"running push_module_context\n";
    contexts.push_back(LayoutContext{1,true});
}

void driver::push_context()
{
    contexts.push_back({});
}

LayoutContext driver::get_offside(const yy::parser::location_type& loc)
{
    int offset = loc.end.column;
    if (auto layout_context = get_context())
	return {offset - layout_context->offset, layout_context->gen_semis};
    else
	return {1,false};
}

void driver::push_warning_message(const location_type& loc, const Note& w)
{
//    std::cerr<<"Pushing warning message '"<<e.second<<"' at "<<e.first<<"\n";
    messages.push_back(Message{WarningMsg, loc, {w}});
}

void driver::push_error_message(const location_type& loc, const Note& e)
{
//    std::cerr<<"Pushing error message '"<<e.second<<"' at "<<e.first<<"\n";
    messages.push_back(Message{ErrorMsg, loc, {e}});
}

// Accept an implicit close only when Bison's recovery range did not expand past the reported error.
bool driver::accept_layout_parse_error(const location_type& recovered_location)
{
    if (messages.empty() or not messages.back().is_error() or not messages.back().loc)
        return false;

    const auto& error_location = *messages.back().loc;
    const bool same_location =
        error_location.begin.filename == recovered_location.begin.filename and
        error_location.begin.line == recovered_location.begin.line and
        error_location.begin.column == recovered_location.begin.column and
        error_location.end.filename == recovered_location.end.filename and
        error_location.end.line == recovered_location.end.line and
        error_location.end.column == recovered_location.end.column;
    if (not same_location)
        return false;

    messages.pop_back();
    pop_context();
    return true;
}

// Drive the raw scanner and virtual-token insertion to produce the parser's
// next token.
yy::parser::symbol_type driver::next_parser_token()
{
    if (auto token = take_pending_virtual_token())
        return std::move(*token);

    if (not pending_real_token)
    {
        auto token = raw_yylex(*this);
        token.starts_line = take_next_real_token_starts_line();
        pending_real_token.emplace(std::move(token));
    }

    if (auto virtual_token = next_virtual_token())
        return std::move(*virtual_token);

    auto token = take_pending_real_token();
    commit_token(token);
    return std::move(token.symbol);
}

yy::parser::symbol_type yylex(driver& drv)
{
    return drv.next_parser_token();
}

// Apply effects for a real token at the point where the wrapper actually
// returns it to the parser.
void driver::commit_token(const LexedToken& token)
{
    assert(not (token.effects.push_no_layout_context and token.effects.pop_context));
    assert(token.effects.layout_after == LayoutIntent::None or
           (not token.effects.push_no_layout_context and not token.effects.pop_context));

    previous_committed_token_closes_atom = token.effects.closes_atom;
    previous_committed_token_end = token.symbol.location.end;

    if (token.effects.push_no_layout_context)
        push_context();

    if (token.effects.pop_context)
        pop_context();

    if (token.effects.layout_after != LayoutIntent::None)
        pending_layout_intent = token.effects.layout_after;
}

// Check whether the previous committed source token closed an atom and ended
// exactly where the current token begins.
bool driver::left_adjacent_closes_atom(const location_type& loc) const
{
    if (not previous_committed_token_closes_atom)
        return false;

    assert(previous_committed_token_end.filename == loc.begin.filename);

    return previous_committed_token_end.line == loc.begin.line and
           previous_committed_token_end.column == loc.begin.column;
}

// Return and clear the line-start marker accumulated while raw scanning
// trivia before the next parser-visible source token.
bool driver::take_next_real_token_starts_line()
{
    bool starts_line = next_real_token_starts_line;
    next_real_token_starts_line = false;
    return starts_line;
}

// Return queued virtual layout tokens that do not require recomputing layout
// against the pending real token.
std::optional<driver::symbol_type> driver::take_pending_virtual_token()
{
    if (pending_virtual_tokens.empty())
        return {};

    auto token = std::move(pending_virtual_tokens.front());
    pending_virtual_tokens.pop_front();
    return token;
}

// Handle layout triggered by a committed keyword, such as let/where/do/if,
// using the pending real token as the first token after the keyword.
std::optional<driver::symbol_type> driver::virtual_after_keyword(const location_type& loc)
{
    auto layout_intent = pending_layout_intent;
    pending_layout_intent = LayoutIntent::None;

    if (layout_intent == LayoutIntent::LayoutIf)
    {
        virtual_after_if(loc);
        return {};
    }

    auto kind = pending_real_token->symbol.kind();
    if (kind == yy::parser::symbol_kind::S_OCURLY)
    {
        pending_real_token->starts_line = false;
        if (auto layout_context = get_context())
        {
            if (layout_context->offset >= loc.end.column)
                throw yy::parser::syntax_error(loc, "Missing block");
        }
        return {};
    }

    if (auto layout_context = get_context())
    {
        if (layout_context->offset >= loc.end.column)
        {
            pending_real_token->starts_line = true;
            pending_virtual_tokens.push_back(yy::parser::make_VCCURLY(loc));
            return yy::parser::make_VOCURLY(loc);
        }
    }

    pending_real_token->starts_line = false;
    push_context({loc.end.column, true});
    return yy::parser::make_VOCURLY(loc);
}

// Handle the special post-if layout decision: either explicit braces,
// MultiWayIf's real '|' opener, or ordinary if without additional layout.
void driver::virtual_after_if(const location_type& loc)
{
    // GHC consumes newlines while deciding whether this is MultiWayIf, so the
    // following real token must not also trigger BOL layout.
    pending_real_token->starts_line = false;

    auto kind = pending_real_token->symbol.kind();
    if (kind == yy::parser::symbol_kind::S_OCURLY)
    {
        if (auto layout_context = get_context())
        {
            if (layout_context->offset >= loc.end.column)
                throw yy::parser::syntax_error(loc, "Missing block");
        }
        return;
    }

    if (kind == yy::parser::symbol_kind::S_VBAR)
    {
        // MultiWayIf uses the real '|' token as the layout opener. Empty
        // layout therefore queues a close after that token.
        if (auto layout_context = get_context())
        {
            if (layout_context->offset >= loc.end.column)
            {
                pending_virtual_tokens.push_back(yy::parser::make_VCCURLY(loc));
                mark_next_real_token_starts_line();
                return;
            }
        }

        push_context({loc.end.column, false});
        return;
    }

    return;
}

// Insert ordinary beginning-of-line layout before the pending real token.
// Rechecking the same token handles multiple closes at one source location.
std::optional<driver::symbol_type> driver::virtual_at_bol(const location_type& loc)
{
    auto kind = pending_real_token->symbol.kind();
    if (kind == yy::parser::symbol_kind::S_OCURLY or kind == yy::parser::symbol_kind::S_CCURLY)
    {
        pending_real_token->starts_line = false;
        return {};
    }

    auto x = get_offside(loc);
    int delta_offset = x.offset;
    bool gen_semis = x.gen_semis;

    if (delta_offset < 0)
    {
        pop_context();
        return yy::parser::make_VCCURLY(loc);
    }
    else
    {
        pending_real_token->starts_line = false;
        if (delta_offset == 0 and gen_semis)
            return yy::parser::make_SEMI(loc);
        else
            return {};
    }
}

// Return the next virtual layout token that must precede or follow the pending
// real token; otherwise leave the pending real token ready to commit.
std::optional<driver::symbol_type> driver::next_virtual_token()
{
    if (not pending_real_token)
        return {};

    if (not pending_real_token->starts_line and pending_layout_intent == LayoutIntent::None)
        return {};

    auto loc = pending_real_token->symbol.location;
    loc.end = loc.begin;

    if (pending_layout_intent != LayoutIntent::None)
        return virtual_after_keyword(loc);

    return virtual_at_bol(loc);
}

// Remove the stashed real token once all preceding virtual layout tokens have
// been emitted and the token is ready to commit.
LexedToken driver::take_pending_real_token()
{
    if (not pending_real_token)
        throw myexception()<<"No pending real token!";

    auto token = std::move(*pending_real_token);
    pending_real_token.reset();
    return token;
}

driver::driver (const LanguageExtensions& exts)
    : lang_exts(exts), trace_parsing (false), trace_scanning (false)
{
    using namespace yy;

    reserved_words = {
        {"_", parser::token::TOK_UNDERSCORE},
        {"as", parser::token::TOK_AS},
        {"anyclass", parser::token::TOK_ANYCLASS},
        {"bpcall", parser::token::TOK_BPCALL},
        {"case", parser::token::TOK_CASE},
        {"class", parser::token::TOK_CLASS},
        {"data", parser::token::TOK_DATA},
        {"default", parser::token::TOK_DEFAULT},
        {"deriving", parser::token::TOK_DERIVING},
        {"do", parser::token::TOK_DO},
        {"ecall", parser::token::TOK_ECALL},
        {"else", parser::token::TOK_ELSE},
        {"family", parser::token::TOK_FAMILY},
        {"forall", parser::token::TOK_FORALL},
        {"foreign", parser::token::TOK_FOREIGN},
        {"hiding", parser::token::TOK_HIDING},
        {"if", parser::token::TOK_IF},
        {"import", parser::token::TOK_IMPORT},
        {"in", parser::token::TOK_IN},
        {"infix", parser::token::TOK_INFIX},
        {"infixl", parser::token::TOK_INFIXL},
        {"infixr", parser::token::TOK_INFIXR},
        {"instance", parser::token::TOK_INSTANCE},
        {"let", parser::token::TOK_LET},
        {"module", parser::token::TOK_MODULE},
        {"newtype", parser::token::TOK_NEWTYPE},
        {"of", parser::token::TOK_OF},
        {"qualified", parser::token::TOK_QUALIFIED},
        {"then", parser::token::TOK_THEN},
        {"trcall", parser::token::TOK_TRCALL},
        {"type", parser::token::TOK_TYPE},
        {"mdo", parser::token::TOK_MDO},
        {"rec", parser::token::TOK_REC},
        {"role", parser::token::TOK_ROLE},
        {"stock", parser::token::TOK_STOCK},
        {"via", parser::token::TOK_VIA},
        {"where", parser::token::TOK_WHERE}
    };

    tight_infix_reserved_symbols = {
        {"@", parser::token::TOK_TIGHT_INFIX_AT},
        {"-", parser::token::TOK_MINUS}
    };

    prefix_reserved_symbols = {
        {"~", parser::token::TOK_PREFIX_TILDE},
        {"!", parser::token::TOK_PREFIX_BANG},
        {"@", parser::token::TOK_PREFIX_AT},
        {"-", parser::token::TOK_PREFIX_MINUS}
    };

    if (lang_exts.has_extension(LangExt::OverloadedRecordDot))
    {
        tight_infix_reserved_symbols.insert({".", parser::token::TOK_TIGHT_INFIX_DOT});
        prefix_reserved_symbols.insert({".", parser::token::TOK_PREFIX_DOT});
    }

    reserved_symbols = {
        {"..", parser::token::TOK_DOTDOT},
        {":", parser::token::TOK_COLON},
        {"::", parser::token::TOK_DCOLON},
        {"=", parser::token::TOK_EQUAL},
        {"\\", parser::token::TOK_LAM},
        {"|", parser::token::TOK_VBAR},
        {"<-", parser::token::TOK_LARROW},
        {"->", parser::token::TOK_RARROW},
        {"=>", parser::token::TOK_DARROW},
        {".", parser::token::TOK_DOT} /* remove this */
    };

    if (not lang_exts.has_extension(LangExt::LexicalNegation))
    {
        reserved_symbols.insert({"-", parser::token::TOK_MINUS});
    }

    if (lang_exts.has_extension(LangExt::UnicodeSyntax))
    {
        reserved_symbols.insert({"∷", parser::token::TOK_DCOLON});
        reserved_symbols.insert({"⇒", parser::token::TOK_DARROW});
        reserved_symbols.insert({"∀", parser::token::TOK_FORALL});
        reserved_symbols.insert({"→", parser::token::TOK_RARROW});
        reserved_symbols.insert({"←", parser::token::TOK_LARROW});
        // Unicode arrow-tail syntax is deferred until the ASCII Arrows syntax
        // is implemented and reserved here too.
    }

    if (lang_exts.has_extension(LangExt::StarIsType))
    {
        reserved_symbols.insert({"*", parser::token::TOK_STAR});
        if (lang_exts.has_extension(LangExt::UnicodeSyntax))
            reserved_symbols.insert({"★", parser::token::TOK_STAR});
    }
}

// Classify an identifier as a reserved word or ordinary variable, and record
// the layout state that reserved layout keywords should start after commit.
ClassifiedVarId driver::classify_varid(std::string_view text) const
{
    std::string token(text);
    auto it = reserved_words.find(token);
    if (it == reserved_words.end())
        return {token, {}, LayoutIntent::None};
    else
    {
        auto tok = it->second;
        LayoutIntent layout_after = LayoutIntent::None;
        switch(tok)
        {
        case yy::parser::token::TOK_DO:
        case yy::parser::token::TOK_MDO:
            layout_after = LayoutIntent::LayoutDo;
            break;
        case yy::parser::token::TOK_OF:
        case yy::parser::token::TOK_LCASE:
        case yy::parser::token::TOK_LET:
        case yy::parser::token::TOK_WHERE:
        case yy::parser::token::TOK_REC:
            layout_after = LayoutIntent::Layout;
            break;
        case yy::parser::token::TOK_IF:
            layout_after = LayoutIntent::LayoutIf;
            break;
        default:
            break;
        }
        return {token, tok, layout_after};
    }
}

// Classify a symbolic identifier using its occurrence position, without
// inspecting mutable lexer state or constructing a parser symbol.
ClassifiedVarSym driver::classify_varsym(std::string_view text, SymbolOccurrence occurrence) const
{
    std::string token(text);

    // if loose infix occurrences are always operators, then:
    // if we handle type operators, then we should be able to parse (a ~ b) with ~ being a type operator.

    // tight infix reserved symbols
    if (occurrence == SymbolOccurrence::TightInfix)
    {
        auto it = tight_infix_reserved_symbols.find(token);
        if (it != tight_infix_reserved_symbols.end())
            return {token, it->second};
    }

    // prefix reserved symbols
    if (occurrence == SymbolOccurrence::Prefix)
    {
        auto it = prefix_reserved_symbols.find(token);
        if (it != prefix_reserved_symbols.end())
            return {token, it->second};
    }

    // other reserved symbols
    auto it = reserved_symbols.find(token);
    if (it == reserved_symbols.end())
        return {token, {}};

    // general varsyms
    return {token, it->second};
}

/*
   map (\ (x,y,z) -> (mkFastString x,(y,z)))
      [ ("..",  ITdotdot,              always)
        -- (:) is a reserved op, meaning only list cons
       ,(":",   ITcolon,               always)
       ,("::",  ITdcolon NormalSyntax, always)
       ,("=",   ITequal,               always)
       ,("\\",  ITlam,                 always)
       ,("|",   ITvbar,                always)
       ,("<-",  ITlarrow NormalSyntax, always)
       ,("->",  ITrarrow NormalSyntax, always)
       ,("@",   ITat,                  always)
       ,("~",   ITtilde,               always)
       ,("=>",  ITdarrow NormalSyntax, always)
       ,("-",   ITminus,               always)
       ,("!",   ITbang,                always)
       ,("*", ITstar NormalSyntax, starIsTypeEnabled)
        -- For 'forall a . t'
       ,(".", ITdot,  always) -- \i -> explicitForallEnabled i || inRulePrag i)
       ,("-<",  ITlarrowtail NormalSyntax, arrowsEnabled)
       ,(">-",  ITrarrowtail NormalSyntax, arrowsEnabled)
       ,("-<<", ITLarrowtail NormalSyntax, arrowsEnabled)
       ,(">>-", ITRarrowtail NormalSyntax, arrowsEnabled)
       ,("∷",   ITdcolon UnicodeSyntax, unicodeSyntaxEnabled)
       ,("⇒",   ITdarrow UnicodeSyntax, unicodeSyntaxEnabled)
       ,("∀",   ITforall UnicodeSyntax, unicodeSyntaxEnabled)
       ,("→",   ITrarrow UnicodeSyntax, unicodeSyntaxEnabled)
       ,("←",   ITlarrow UnicodeSyntax, unicodeSyntaxEnabled)
       ,("⤙",   ITlarrowtail UnicodeSyntax,
                                \i -> unicodeSyntaxEnabled i && arrowsEnabled i)
       ,("⤚",   ITrarrowtail UnicodeSyntax,
                                \i -> unicodeSyntaxEnabled i && arrowsEnabled i)
       ,("⤛",   ITLarrowtail UnicodeSyntax,
                                \i -> unicodeSyntaxEnabled i && arrowsEnabled i)
       ,("⤜",   ITRarrowtail UnicodeSyntax,
                                \i -> unicodeSyntaxEnabled i && arrowsEnabled i)
       ,("★",   ITstar UnicodeSyntax,
                  \i -> unicodeSyntaxEnabled i && starIsTypeEnabled i)
        -- ToDo: ideally, → and ∷ should be "specials", so that they cannot
        -- form part of a large operator.  This would let us have a better
        -- syntax for kinds: ɑ∷*→* would be a legal kind signature. (maybe).
       ]

*/

int
driver::parse_file (const std::string &filename)
{
  string file_contents = read_file(filename,"module");
  return parse_string(file_contents, filename);
}

int
driver::parse_string (const string& file_contents, const std::string &input_name, bool show_warnings)
{
  source = normalize_haskell_newlines(file_contents);
  file = input_name;
  location.initialize (&input_name);
  scan_begin (source);
  yy::parser parser (*this);
  parser.set_debug_level (trace_parsing);
  int res = parser.parse ();
  scan_end ();

  if (show_warnings)
      show_messages({input_name, source}, std::cerr, messages);
  else
      for (const auto& message: messages)
          if (message.is_error()) show_messages({input_name, source}, std::cerr, {message});
  exit_on_error(messages);

  return res;
}

ParsedModule parse_module_file(const string& content, const std::string& input_name,
                               const LanguageExtensions& lang_exts, bool show_warnings)
{
    driver D(lang_exts);
    D.parse_string(content, input_name, show_warnings);
    return {std::move(D.result), std::move(D.source), D.take_messages()};
}
