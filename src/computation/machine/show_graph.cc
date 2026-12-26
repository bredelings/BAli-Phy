#include <algorithm>
#include <fstream>
#include <span>
#include <unordered_set>
#include "graph_register.hh"
#include "computation/operations.hh"
#include "computation/preprocess.hh"
#include "computation/core/subst.hh"
#include "computation/runtime/modifiable.hh"
#include "computation/context.hh"
#include "haskell/ids.hh"
#include "computation/machine/gcobject.hh"
#include "immer/set.hpp"

typedef Box<immer::set<haskell_int>> IntSet;

using std::string;
using std::vector;
using std::map;
using std::set;
using std::ofstream;

map<int,string> get_register_names(const map<string, int>& ids, bool allow_compiler_vars);
vector<int> record_targets(const closure& C);
std::optional<int> closure_ref_target(const closure& C);

Core::Exp<> map_symbol_names(const Core::Exp<>& E, const std::map<string,string>& simplify)
{
    if (auto V = E.to_var())
    {
        auto loc = simplify.find(V->name);
        if (loc != simplify.end())
        {
            auto V2 = *V;
            V2.name = loc->second;
            return V2;
        }

        return E;
    }
    else if (auto L = E.to_lambda())
        return Core::Lambda<>{L->x, map_symbol_names(L->body, simplify)};
    else if (auto A = E.to_apply())
        return Core::Apply<>{map_symbol_names(A->head, simplify), map_symbol_names(A->arg, simplify)};
    else if (auto L = E.to_let())
    {
        auto body = map_symbol_names(L->body, simplify);
        if (auto nonrec = L->to_nonrec())
        {
            auto decl = nonrec->decl;
            decl.body = map_symbol_names(decl.body, simplify);
            return Core::Let<>{Core::NonRec<>{std::move(decl)}, std::move(body)};
        }

        auto decls = L->to_rec()->decls;
        for(auto& [_, rhs]: decls)
            rhs = map_symbol_names(rhs, simplify);
        return Core::Let<>{Core::Rec<>{std::move(decls)}, std::move(body)};
    }
    else if (auto C = E.to_case())
    {
        auto alts = C->alts;
        for(auto& alt: alts)
            alt.body = map_symbol_names(alt.body, simplify);

        return Core::Case<>{map_symbol_names(C->object, simplify), alts};
    }
    else if (auto C = E.to_conApp())
    {
        auto C2 = *C;
        for(auto& arg: C2.args)
            arg = map_symbol_names(arg, simplify);
        return C2;
    }
    else if (auto block = E.to_use_force_block())
    {
        auto result = *block;
        for (auto& [_, input]: result.inputs)
            input = map_symbol_names(input, simplify);
        result.continuation = map_symbol_names(result.continuation, simplify);
        return result;
    }
    else if (auto B = E.to_builtinOp())
    {
        auto B2 = *B;
        for(auto& arg: B2.args)
            arg = map_symbol_names(arg, simplify);
        return B2;
    }

    return E;
}

bool pattern_binds(const Core::Pattern<>& pattern, const Core::Var<>& x)
{
    for(const auto& arg: pattern.args)
        if (arg == x)
            return true;

    return false;
}

int n_free_occurrences(const Core::Exp<>& E, const Core::Var<>& x)
{
    if (auto V = E.to_var())
        return (*V == x);
    else if (auto L = E.to_lambda())
        return (L->x == x) ? 0 : n_free_occurrences(L->body, x);
    else if (auto A = E.to_apply())
        return n_free_occurrences(A->head, x) + n_free_occurrences(A->arg, x);
    else if (auto L = E.to_let())
    {
        if (auto nonrec = L->to_nonrec())
        {
            int rhs_count = n_free_occurrences(nonrec->decl.body, x);
            if (nonrec->decl.x == x) return rhs_count;
            return rhs_count + n_free_occurrences(L->body, x);
        }

        for(const auto& [y, _]: L->to_rec()->decls)
            if (y == x) return 0;

        int count = n_free_occurrences(L->body, x);
        for(const auto& [_, body]: L->to_rec()->decls)
            count += n_free_occurrences(body, x);

        return count;
    }
    else if (auto C = E.to_case())
    {
        int count = n_free_occurrences(C->object, x);
        for(const auto& alt: C->alts)
            if (not pattern_binds(alt.pat, x))
                count += n_free_occurrences(alt.body, x);

        return count;
    }
    else if (auto C = E.to_conApp())
    {
        int count = 0;
        for(const auto& arg: C->args)
            count += n_free_occurrences(arg, x);

        return count;
    }
    else if (auto block = E.to_use_force_block())
    {
        int count = n_free_occurrences(block->continuation, x);
        for (const auto& [_, input]: block->inputs)
            count += n_free_occurrences(input, x);
        return count;
    }
    else if (auto B = E.to_builtinOp())
    {
        int count = 0;
        for(const auto& arg: B->args)
            count += n_free_occurrences(arg, x);

        return count;
    }

    return 0;
}

Core::Exp<> subst_var(const Core::Exp<>& E, const Core::Var<>& x, const Core::Exp<>& replacement)
{
    Core::subst_t<> subst;
    subst = subst.insert({x, replacement});
    return Core::subst(subst, E);
}

Core::Exp<> unlet(const Core::Exp<>& E)
{
    if (auto L = E.to_lambda())
        return Core::Lambda<>{L->x, unlet(L->body)};
    else if (auto C = E.to_case())
    {
        auto alts = C->alts;
        for(auto& alt: alts)
            alt.body = unlet(alt.body);

        return Core::Case<>{unlet(C->object), alts};
    }
    else if (auto L = E.to_let())
    {
        if (auto nonrec = L->to_nonrec())
        {
            auto decl = nonrec->decl;
            decl.body = unlet(decl.body);
            auto body = unlet(L->body);
            if (not decl.body.to_case() and n_free_occurrences(body, decl.x) == 1)
                return subst_var(body, decl.x, decl.body);
            return Core::Let<>{Core::NonRec<>{std::move(decl)}, std::move(body)};
        }

        auto L2 = *L;
        L2.body = unlet(L2.body);
        auto& decls = std::get<Core::Rec<>>(L2.bind).decls;
        for(auto& [_, body]: decls)
            body = unlet(body);

        bool changed = true;
        while(changed)
        {
            changed = false;
            for(int i = decls.size() - 1; i >= 0; i--)
            {
                const auto x = decls[i].x;
                const auto rhs = decls[i].body;

                if (rhs.to_case()) continue;
                if (n_free_occurrences(rhs, x)) continue;

                int count = n_free_occurrences(L2.body, x);
                for(const auto& [_, body]: decls)
                    count += n_free_occurrences(body, x);

                if (count != 1) continue;

                changed = true;
                decls.erase(decls.begin() + i);

                for(auto& [_, body]: decls)
                    body = subst_var(body, x, rhs);
                L2.body = subst_var(L2.body, x, rhs);
            }
        }

        if (decls.empty())
            return L2.body;
        else
            return L2;
    }
    else if (auto A = E.to_apply())
        return Core::Apply<>{unlet(A->head), unlet(A->arg)};
    else if (auto C = E.to_conApp())
    {
        auto C2 = *C;
        for(auto& arg: C2.args)
            arg = unlet(arg);
        return C2;
    }
    else if (auto block = E.to_use_force_block())
    {
        auto result = *block;
        for (auto& [_, input]: result.inputs)
            input = unlet(input);
        result.continuation = unlet(result.continuation);
        return result;
    }
    else if (auto B = E.to_builtinOp())
    {
        auto B2 = *B;
        for(auto& arg: B2.args)
            arg = unlet(arg);
        return B2;
    }

    return E;
}

// Build the substitution that gives diagnostic register references readable names.
Core::subst_t<> make_diagnostic_substitution(const map<int,Core::Exp<>>& replace)
{
    Core::subst_t<> subst;
    for(const auto& [r, E]: replace)
    {
        subst = subst.insert({Core::Var<>("<" + convertToString(r) + ">"), E});
        subst = subst.insert({Core::Var<>("[" + convertToString(r) + "]"), E});
    }

    return subst;
}

Core::Exp<> untranslate_vars(const Core::Exp<>& E, const map<int,string>& ids)
{
    map<int,Core::Exp<>> replace;
    for(const auto& [r, name]: ids)
        replace[r] = Core::Var<>(name);

    return Core::subst(make_diagnostic_substitution(replace), E);
}

Core::Exp<> untranslate_vars(const Core::Exp<>& E, const map<string, int>& ids)
{
    return untranslate_vars(E, get_register_names(ids, true));
}

vector<int> reg_heap::find_all_regs_in_context_no_check(int t, bool keep_identifiers) const
{
    vector<int> unique;
    find_all_regs_in_context_no_check(t, keep_identifiers, unique);
    return unique;
}

vector<int> reg_heap::find_all_regs_in_context(int t, bool keep_identifiers) const
{
    vector<int> unique;
    find_all_regs_in_context(t, keep_identifiers, unique);
    return unique;
}

vector<int> reg_heap::find_all_used_regs_in_context(int t, bool keep_identifiers) const
{
    vector<int> unique;
    find_all_used_regs_in_context(t, keep_identifiers, unique);
    return unique;
}

void reg_heap::find_all_regs_in_context_no_check(int t, bool keep_identifiers, vector<int>& unique) const
{
    vector<int>& scan = get_scratch_list();

    get_roots(scan, keep_identifiers);

    find_all_regs_in_context_no_check(t,scan,unique);
}

void reg_heap::find_all_used_regs_in_context(int t, bool keep_identifiers, vector<int>& unique) const
{
    vector<int>& scan = get_scratch_list();

    get_roots(scan, keep_identifiers);

    find_all_regs_in_context_no_check(t,scan,unique);

#ifndef NDEBUG
    if (t >= 0) check_used_regs_in_token(t);
#endif
}

// Show a primitive's input registers in argument order, even when the block demands
// them in a different order. Only flat primitives have blocks in the compiler.
static Runtime::Exp graph_expression(const Runtime::Exp& code)
{
    auto block = code.to<Runtime::UseForceBlock>();
    if (not block) return code;

    int n = block->inputs.size();
    auto body = Runtime::peel_lambdas(block->continuation, n);
    auto op = body.to<Runtime::OperationApp>();
    if (not op) return code;

    // Undo the n lambda bindings. Index zero names the last input. Larger indices
    // can refer to outer variables, e.g. the lazy default in findWithDefault.
    auto app = *op;
    for (auto& arg: app.args)
        if (auto v = arg.to<Runtime::IndexVar>())
        {
            int i = v->index;
            arg = i < n ? block->inputs[n-1-i].second : Runtime::Exp(Runtime::IndexVar{i-n});
        }
    return app;
}

// Nested e-ops share the enclosing environment. Visit their operands in argument order,
// keeping repeated occurrences so each can be associated with its enclosing table cell.
static void visit_eop_inputs(const Runtime::Exp& E, const auto& visit)
{
    for(const auto& arg: E.operation_args())
        if (is_eop_exp(arg))
            visit_eop_inputs(arg, visit);
        else
            visit(arg);
}

void reg_heap::find_all_regs_in_context_no_check(int, vector<int>& scan, vector<int>& unique) const
{
    auto visit_reg = [&](int r) {
        if (regs.is_used(r) and not regs.is_marked(r))
        {
            regs.set_mark(r);
            unique.push_back(r);
        }
    };
    
    for(int r: scan)
        visit_reg(r);

    vector<int> tmp;
    for(int i=0;i<unique.size();i++)
    {
	int r = unique[i];
	assert(regs.is_marked(r));

	const reg& R = regs.access(r);
        if (auto obj = R.C.get_code().to<Runtime::ObjectValue>(); obj and is_gcable_type(obj->value->type()))
        {
            auto gco = convert<GCObject>(obj->value);
            gco->get_regs(tmp);
            for(int j: tmp)
                visit_reg(j);
        }

	for(int j:R.C.Env)
            visit_reg(j);

        // The environment covers IndexVars, but direct references can also occur inside
        // arithmetic expressions and case scrutinees, even before they are evaluated.
        auto code = graph_expression(R.C.get_code());
        auto visit_direct = [&](const Runtime::Exp& arg) {
            if (auto ref = arg.to<Runtime::RegRef>()) visit_reg(ref->target);
        };
        if (auto block = code.to<Runtime::UseForceBlock>())
        {
            for (const auto& [_, input]: block->inputs)
                visit_direct(input);
        }
        else if (is_eop_exp(code))
            visit_eop_inputs(code, visit_direct);
        else if (auto c = code.to<Runtime::Case>(); c and is_eop_exp(c->object))
            visit_eop_inputs(c->object, visit_direct);
        else
            for(int j: record_targets(R.C))
                visit_reg(j);

        if (auto j = closure_ref_target(R.C))
            visit_reg(*j);

	// We can get dependencies on used regs that are not in the environment if we
	// have merged steps.
	for(int j: used_regs_for_reg(r))
            visit_reg(j);

	// We can get dependencies on forced regs since we no merge operations that only force things.
	for(int j: forced_regs_for_reg(r))
            visit_reg(j);

	// Count also the references from the call
	if (reg_has_call(r))
	{
	    int called_reg = call_for_reg(r);
            visit_reg(called_reg);
	}
    }

#ifndef NDEBUG
    std::unordered_set<int> unique_set;
    for(int r: unique)
    {
        assert(not unique_set.count(r));
        unique_set.insert(r);
    }
#endif

    for(int i=0;i<unique.size();i++)
	regs.unmark(unique[i]);

    release_scratch_list();
}

// This routine is separate from the *_no_check variant because the
// checks don't hold in all cases.
void reg_heap::find_all_regs_in_context(int t, bool keep_identifiers, vector<int>& unique) const
{
    find_all_regs_in_context_no_check(t, keep_identifiers, unique);

#ifdef DEBUG_MACHINE
    check_used_regs_in_token(t);
#endif
}

string escape(const string& s)
{
    string s2;
    s2.resize(s.size()*5);
    int l=0;
    for(int i=0;i<s.size();i++)
    {
	if (s[i] == '\n')
	{
	    s2[l++] = '<';
	    s2[l++] = 'b';
	    s2[l++] = 'r';
	    s2[l++] = '/';
	    s2[l++] = '>';
	}
	else if (s[i] == '<')
	{
	    s2[l++] = '&';
	    s2[l++] = 'l';
	    s2[l++] = 't';
	    s2[l++] = ';';
	}
	else if (s[i] == '>')
	{
	    s2[l++] = '&';
	    s2[l++] = 'g';
	    s2[l++] = 't';
	    s2[l++] = ';';
	}
	else if (s[i] == '&')
	{
	    s2[l++] = '&';
	    s2[l++] = 'a';
	    s2[l++] = 'm';
	    s2[l++] = 'p';
	    s2[l++] = ';';
	}
	else if (s[i] == '"')
	{
	    s2[l++] = '&';
	    s2[l++] = 'q';
	    s2[l++] = 'u';
	    s2[l++] = 'o';
	    s2[l++] = 't';
	    s2[l++] = ';';
	}
	else
	    s2[l++] = s[i];
    }
    s2.resize(l);
    return s2;
}

string wrap(const string& s, int w)
{
    string s2 = s;
    string result;
    while (s2.size())
    {
	int pos = -1;
	if (s2.size() > w)
	    pos = s2.find(' ',w);

	if (result.size())
	    result += "\n";

	if (pos == -1)
	{
	    result += s2;
	    s2 = "";
	}
	else
	{
	    result += s2.substr(0,pos);
	    s2 = s2.substr(pos+1);
	}
    }
    return result;
}

map<int,string> get_register_names(const map<string, int>& ids, bool allow_compiler_vars=true)
{
    map<int,string> ids2;
    for(const auto& [name, r]:ids)
    {
        if (not allow_compiler_vars)
        {
            auto uname = get_unqualified_name(name);
            if (uname.size() > 1 and (uname[0] == '$' or uname[0] == '#'))
                continue;
        }
	ids2[r] = name;
    }
    return ids2;
}

set<string> get_names(const map<string, int>& ids)
{
    set<string> names;
    for(const auto& [name,_]:ids)
	names.insert( name );
    return names;
}

map<int,string> get_constants(const reg_heap& C, int t)
{
    map<int,string> reg_names = get_register_names(C.get_identifiers());

    map<int,string> constants;

    vector<int> regs = C.find_all_used_regs_in_context(t,true);

    // Record some regs as being constants worthy of substituting into regs that reference them.
    for(int R: regs)
    {
	if (reg_names.count(R))
	{
	    auto rname = reg_names.at(R);
	    rname = get_unqualified_name(rname);
	    if (rname.size() and rname[0] != '#') continue;
	}

	if (C[R].is_reg_ref()) continue;

        const auto& code = C[R].get_code();
	if (is_modifiable(code)) continue;

	if (code.is_atomic_value())
	{
	    string name = code.print();
	    if (code.is_double())
	    {
		if (name.find('.') != string::npos)
		{
		    int len = name.find_last_not_of('0');
		    if (name[len] == '.') len++;
		    name = name.substr(0,len+1);
		}
	    }
	    if (name.size() < 20)
		constants[R] = name;
	}
    }
    return constants;
}

Core::Exp<> compact_graph_expression(const reg_heap& C, int R, const map<string, int>& ids)
{
    return unlet(untranslate_vars(deindexify(C[R]), ids));
}

void write_dot_graph(const reg_heap& C)
{
    int t = C.get_root_token();
    string filename = "token" + convertToString(t)+".dot";
    std::ofstream file(filename);
    write_dot_graph(C,file);
    file.close();
}

/* TODO - to make graph more readable:

   1. Handle indirection nodes, somehow.
   (a) First, check WHY we are getting indirection nodes.
   (b) Then Consider eliminating them somehow during garbage collection.

   2. Allow reduction value (call value) on the same level as redex.

*/

bool print_as_record(const Runtime::Exp& code)
{
    auto E = graph_expression(code);
    if (E.to<IntMap>())
        return true;

    if (E.to<Runtime::OperationApp>() or E.to<Runtime::ConstructorApp>())
        return true;

    return false;
}

bool print_as_record(const closure& c)
{
    return print_as_record(c.get_code());
}

const vector<Runtime::Exp>* record_app_args(const Runtime::Exp& E)
{
    if (auto app = E.to<Runtime::ConstructorApp>())
        return &app->args;
    else if (auto app = E.to<Runtime::OperationApp>())
        return &app->args;
    else
        return nullptr;
}

string record_app_head_name(const Runtime::Exp& E)
{
    if (auto app = E.to<Runtime::ConstructorApp>())
        return app->head.print();
    else if (auto app = E.to<Runtime::OperationApp>())
        return app->head->print();
    else
        return E.print();
}

vector<int> record_targets(const closure& C)
{
    vector<int> targets;

    auto code = graph_expression(C.get_code());
    if (auto args = record_app_args(code))
    {
        for(const auto& arg: *args)
        {
            if (auto R2 = closure(arg, C.Env).reg_for_ref_maybe())
                targets.push_back(*R2);
            else if (arg.to<Runtime::IndexVar>())
                std::clog<<"closure has bad index in "<<C.get_code()<<std::endl;
        }
    }
    else if (auto im = C.get_code().to<IntMap>())
    {
        for(auto& [_, R]: *im)
            targets.push_back(R);
    }

    return targets;
}

std::optional<int> closure_ref_target(const closure& C)
{
    return C.reg_for_ref_maybe();
}

bool contains(const string& s1, const string& s2)
{
    for(int i=0;i+s2.size()<s1.size();i++)
	if (s1.substr(i,s2.size()) == s2)
	    return true;

    return false;
}

string reg_name(int R, const map<int,Core::Exp<>>& replace)
{
    string name = "<" + convertToString(R) + ">";
    // We could add <R2> after the name for non-var objects.
    if (replace.count(R))
    {
	auto E = replace.at(R);
	if (auto V = E.to_var())
	    name = V->name;
	else
	    name = E.print() + " " + name;;
    }
    return name;
}

string direct_ref_name(int R)
{
    return "<" + convertToString(R) + ">";
}

string env_ref_name(int R)
{
    return "[" + convertToString(R) + "]";
}

enum class GraphRefKind { direct, env };

struct GraphRef
{
    int reg;
    GraphRefKind kind;
};

string ref_name(const GraphRef& ref)
{
    return ref.kind == GraphRefKind::direct ? direct_ref_name(ref.reg) : env_ref_name(ref.reg);
}

std::optional<GraphRef> graph_ref_for_arg(const Runtime::Exp& E, const closure& CR)
{
    if (auto index_var = E.to<Runtime::IndexVar>())
    {
        if (index_var->index >= CR.Env.size())
            return {};

        return GraphRef{CR.lookup_in_env(index_var->index), GraphRefKind::env};
    }
    else if (auto reg_ref = E.to<Runtime::RegRef>())
        return GraphRef{reg_ref->target, GraphRefKind::direct};
    else
        return {};
}

string register_graph_ref_name(const GraphRef& ref, const map<int,Core::Exp<>>& replace)
{
    auto name = ref_name(ref);
    auto loc = replace.find(ref.reg);
    if (loc == replace.end())
        return name;

    return loc->second.print() + " " + name;
}

map<int,Core::Exp<>> make_factor_graph_replacements(const map<int,string>& reg_names, const map<int,string>& constants)
{
    map<int,Core::Exp<>> replace;
    for(const auto& [r, name]: reg_names)
        replace[r] = Core::Var<>(name);
    for(const auto& [r, name]: constants)
        replace[r] = Core::Var<>(name);

    return replace;
}

std::optional<string> factor_graph_target_name(int R, const map<int,string>& reg_names,
                                               const map<int,string>& constants,
                                               const map<string,string>& simplify)
{
    if (constants.count(R))
        return constants.at(R);
    else if (reg_names.count(R))
    {
        string name = reg_names.at(R);
        auto loc = simplify.find(name);
        if (loc != simplify.end())
            name = loc->second;
        return name;
    }
    else
        return {};
}

string factor_graph_ref_name(const GraphRef& ref, const map<int,string>& reg_names,
                             const map<int,string>& constants,
                             const map<string,string>& simplify)
{
    auto name = ref_name(ref);
    if (auto target_name = factor_graph_target_name(ref.reg, reg_names, constants, simplify))
        return *target_name + " " + name;
    else
        return name;
}

string render_factor_graph_table_arg_cell(const Runtime::Exp& E, const closure& CR,
                                          const map<int,string>& reg_names,
                                          const map<int,string>& constants,
                                          const map<string,string>& simplify,
                                          const Core::subst_t<>& diagnostic_subst)
{
    closure arg(E, CR.Env);
    if (auto ref = graph_ref_for_arg(E, CR))
    {
        auto name = factor_graph_ref_name(*ref, reg_names, constants, simplify);
        return "<td port=\"r" + convertToString(ref->reg) + "\">" + escape(name) + "</td>";
    }

    auto E2 = deindexify(arg);
    E2 = Core::subst(diagnostic_subst, E2);
    E2 = map_symbol_names(E2, simplify);

    return "<td>" + escape(E2.print()) + "</td>";
}

closure follow_reg_ref(const reg_heap& M, closure C)
{
    for(int& r: C.Env)
	r = M.follow_reg_ref(r);
    return C;
}

// Record the position of each reference while building the label. Two arguments can
// point to the same register, so the register number cannot identify a table cell.
string label_for_reg(int R, const reg_heap& C, const map<int,Core::Exp<>>& replace,
                     const Core::subst_t<>& diagnostic_subst, vector<std::pair<int,std::optional<int>>>& refs,
                     bool skip_ref = false)
{
    auto CR = C[R];
    CR.set_code(graph_expression(CR.get_code()));
    if (skip_ref)
	CR = follow_reg_ref(C, CR);

    // node label = R/name: expression
    string label = convertToString(R);
    if (replace.count(R))
    {
	auto E = replace.at(R);
	if (auto V = E.to_var())
	    label += "/" + V->name;
    }
    label += ":";

    if (print_as_record(CR.get_code()))
    {
        label = "<table border='0' cellborder='1' cellspacing='0'><tr><td>"+escape(label) + "</td>";

        if (CR.get_code().to<IntMap>())
            label += "<td>IntMap</td>";
        else if (record_app_args(CR.get_code()))
            label += "<td>"+escape(record_app_head_name(CR.get_code()))+"</td>";
        else
            label += "<td>"+escape(CR.get_code().print())+"</td>";
        int position = 0;
        if (auto args = record_app_args(CR.get_code()))
        {
            for(const auto& E: *args)
            {
                label += "<td port=\"arg" + std::to_string(position) + "\">";
                if (auto ref = graph_ref_for_arg(E, CR))
                {
                    refs.emplace_back(ref->reg, position);
                    label += escape(register_graph_ref_name(*ref, replace));
                }
                else
                {
                    if (is_eop_exp(E))
                        visit_eop_inputs(E, [&](const Runtime::Exp& arg) {
                            if (auto ref = graph_ref_for_arg(arg, CR)) refs.emplace_back(ref->reg, position);
                        });
                    label += escape(Core::subst(diagnostic_subst, deindexify(closure(E, CR.Env))).print());
                }
                label += "</td>";
                ++position;
            }
        }
        else if (auto im = CR.get_code().to<IntMap>())
        {
            for(auto& [key, R2]: *im)
            {
                refs.emplace_back(R2, position);
                label += "<td port=\"arg" + std::to_string(position) + "\">" + std::to_string(key) + "&rarr;";
                label += escape(register_graph_ref_name({R2, GraphRefKind::direct}, replace)) + "</td>";
                ++position;
            }
        }
        label += "</tr></table>";
    }
    else if (CR.is_reg_ref())
    {
        if (auto ref = graph_ref_for_arg(CR.get_code(), CR))
            label += register_graph_ref_name(*ref, replace);
        else
            label += CR.get_code().print();

        label = escape(wrap(label,40));
    }
    else if (auto is = CR.get_code().to<IntSet>())
    {
	std::ostringstream o;
	o<<"IntSet{";
	bool first = true;
	for(auto& x: *is)
	{
	    if (first)
		first = false;
	    else
		o<<",";

	    o<<x;
	}
	o<<"}";
	label += o.str();
    }
    else
    {
        auto E = unlet(Core::subst(diagnostic_subst, deindexify(C[R])));

        label += E.print();
        label = escape(wrap(label,40));
    }
    return label;
}

string label_for_reg2(int R, const reg_heap& C, const map<int,string>& reg_names,
                      const map<int,string>& constants, const map<string,string>& simplify,
                      const Core::subst_t<>& diagnostic_subst)
{
    auto CR = C[R];
    CR.set_code(graph_expression(CR.get_code()));
    for(int& r: CR.Env)
        r = C.follow_reg_ref(r);

    // node label = R/name: expression
    string label;
    if (reg_names.count(R))
        label = "/" + reg_names.at(R) + ":";

    if (print_as_record(CR.get_code()))
    {
        label = "<table border='0' cellborder='1' cellspacing='0'><tr>";

        string head_name = record_app_head_name(CR.get_code());

        // Chop for module prefix in module:builtin
        int where = head_name.find(':');
        if (where != string::npos and where+1 < head_name.size())
            head_name = head_name.substr(where+1);

        label += "<td>"+escape(head_name)+"</td>";
        if (auto args = record_app_args(CR.get_code()))
	{
            for(const auto& E: *args)
                label += render_factor_graph_table_arg_cell(E, CR, reg_names, constants, simplify,
                                                            diagnostic_subst);
	}
        label += "</tr></table>";
    }
    else if (CR.is_reg_ref())
    {
        if (auto ref = graph_ref_for_arg(CR.get_code(), CR))
            label += factor_graph_ref_name(*ref, reg_names, constants, simplify);
        else
            label += CR.get_code().print();

        label = escape(wrap(label,40));
    }
    else if (is_modifiable(CR.get_code()))
        label="mod";
    else
    {
        auto E = unlet(Core::subst(diagnostic_subst, deindexify(CR)));
        E = map_symbol_names(E, simplify);

        label += E.print();
        label = escape(wrap(label,40));
    }
    return label;
}

map<int,Core::Exp<>> get_names_for_regs(const reg_heap& M)
{
    // Get mapping from long names to simplified names
    map<string,string> simplify = get_simplified_names(get_names(M.get_identifiers()));

    // Get mapping from regs to vars with simplified names.
    map<int,Core::Var<>> reg_to_var;
    for(auto& [name, reg]: M.get_identifiers())
    {
        auto sname = name;
	if (simplify.contains(name))
	    sname = simplify.at(name);
	reg_to_var.insert({reg, Core::Var<>(sname)});
    }

    map<int,Core::Exp<>> reg_to_expression;

    int t = M.get_root_token();

    vector<int> regs = M.find_all_used_regs_in_context(t,false);

    for(int r: regs)
    {
	if (auto E = M.closure_at(r).get_code(); E.is_atomic_value() and not E.to<GCObject>() and E.print().size() < 25)
	{
	    reg_to_expression.insert({r,deindexify(E)});
	}
	else if (reg_to_var.contains(r))
	{
	    reg_to_expression.insert({r,reg_to_var.at(r)});
	}
    }
    return reg_to_expression;
}

// A demand records a destination, not an argument number. If several cells refer to it,
// distribute identical demands in argument order only when the multiplicities agree.
// Otherwise draw from the node so we don't attribute a particular demand to the wrong cell.
static std::optional<int> demand_port(const reg_heap& C, const vector<std::pair<int,std::optional<int>>>& refs,
                                      std::span<const use_force_edge> edges, size_t i,
                                      std::span<const use_force_edge> other_edges)
{
    const auto& edge = edges[i];
    boost::container::small_vector<int,2> positions;
    for(auto [r, position]: refs)
    {
        if (not position or not C.reg_is_used(r)) continue;
        // Match the register observed after evaluation skipped no-force aliases.
        // Unlike follow_reg_ref_no_force(), stop safely at an unevaluated operand.
        while(C.unevaluated_reg_is_ref_no_force(r))
            r = C[r].reg_for_ref();
        if (r == edge.reg) positions.push_back(*position);
    }

    // References are collected in table order, including any repeats within one cell.
    if (positions.empty()) return {};
    if (positions.front() == positions.back()) return positions.front();

    for(const auto& other: other_edges)
        if (other.reg == edge.reg) return {};

    size_t count = 0, index = 0;
    for(size_t j = 0; j < edges.size(); ++j)
        if (edges[j].reg == edge.reg)
        {
            if (edges[j].mode != edge.mode) return {};
            if (j == i) index = count;
            ++count;
        }

    if (count != positions.size()) return {};
    return positions[index];
}

// Draw the current root token's register graph, including its fixed and dependent demands.
void write_dot_graph(const reg_heap& C, std::ostream& o)
{
    int t = C.get_root_token();

    map<int,Core::Exp<>> replace = get_names_for_regs(C);
    auto diagnostic_subst = make_diagnostic_substitution(replace);

    vector<int> regs = C.find_all_used_regs_in_context(t,false);
    std::unordered_set<int> regs_set;
#ifndef NDEBUG
    for(int r: regs)
        regs_set.insert(r);
#endif

    o<<"digraph \"token"<<t<<"\" {\n";
    o<<"graph [ranksep=0.25, fontname=Arial,  nodesep=0.25, ranksep=0.5];\n";
    o<<"node [fontname=Arial, style=filled, height=0, width=0, shape=box];\n";
    o<<"edge [style=\"setlinewidth(2)\"];\n";
    for(int R:regs)
    {
	string name = "n" + convertToString(R);
	// node name
	o<<name<<" ";
	o<<"[";

	bool print_record = print_as_record(C[R].get_code());
        if (print_record)
            o<<"shape = plain, ";

        // node label = R/name: expression
        vector<std::pair<int,std::optional<int>>> refs;
        string label = label_for_reg(R, C, replace, diagnostic_subst, refs);
	o<<"label = <"<<label<<">";
//	if (this is a gc root) // maybe call get_roots, and then make a set<int> of all the roots?
//	    o<<",style=\"dashed,filled\",color=orange";
	if (C.reg_is_changeable(R))
	    o<<",style=\"dashed,filled\",color=red";

	if (C.reg_is_changeable(R) and C.has_result1(R))
	    o<<",fillcolor=\"#007700\",fontcolor=white";
	else if (C.reg_is_changeable(R))
	    o<<",fillcolor=\"#770000\",fontcolor=white";
	else if (C[R].is_reg_ref())
	    o<<",fillcolor=\"#77bbbb\"";
	else if (C.reg_is_constant(R))
	    o<<",fillcolor=\"#bbbb77\"";
	o<<"];\n";

        if (auto target = closure_ref_target(C[R]))
            refs.emplace_back(*target, std::nullopt);
        else if (not print_record)
        {
            for(int target: C[R].Env)
                refs.emplace_back(target, std::nullopt);
            if (auto block = C[R].get_code().to<Runtime::UseForceBlock>())
                for (const auto& [_, input]: block->inputs)
                    if (auto ref = input.to<Runtime::RegRef>())
                        refs.emplace_back(ref->target, std::nullopt);
            if (auto c = C[R].get_code().to<Runtime::Case>(); c and is_eop_exp(c->object))
                visit_eop_inputs(c->object, [&](const Runtime::Exp& arg) {
                    if (auto ref = arg.to<Runtime::RegRef>()) refs.emplace_back(ref->target, std::nullopt);
                });
        }

        const auto& reg_edges = C.regs[R].used_forced_regs;
        std::span<const use_force_edge> fixed{reg_edges.data(), reg_edges.size()};
        std::span<const use_force_edge> dependent;
        if (C.has_step1(R))
        {
            const auto& edges = C.step_for_reg(R).used_forced_regs;
            dependent = {edges.data(), edges.size()};
        }

        // An argument arrow leaves the bottom of its cell, clear of the CALL on the right.
        auto draw_edge = [&](int target, std::optional<int> position, const char* color = nullptr, bool dashed = false)
        {
            o<<name;
            if (position) o<<":arg"<<*position<<":s";
            o<<" -> n"<<target;
            if (color) o<<" [color=\""<<color<<"\""<<(dashed ? ",style=dashed" : "")<<"]";
            o<<";\n";
        };

        // Color distinguishes USE from FORCE. Dashed edges belong to the current step
        // and can change when we repeat the reduction.
        auto draw_demands = [&](std::span<const use_force_edge> edges, std::span<const use_force_edge> others,
                                bool is_dependent)
        {
            for(size_t i = 0; i < edges.size(); ++i)
            {
                const auto& edge = edges[i];
                const char* color = edge.mode == use_force_mode::use ? "#007777" : "#770077";
                draw_edge(edge.reg, demand_port(C, refs, edges, i, others), color, is_dependent);
            }
        };
        draw_demands(fixed, dependent, false);
        draw_demands(dependent, fixed, true);

        // A colored arrow also represents the reference. Omit ordinary references to
        // names like fmap and small constants already substituted into the label.
        for(auto [target, position]: refs)
        {
            if (not C.reg_is_used(target)) continue;
            if (replace.count(target) and not C.reg_is_changeable(target)) continue;
            if (std::ranges::contains(fixed, target, &use_force_edge::reg)) continue;
            if (std::ranges::contains(dependent, target, &use_force_edge::reg)) continue;
            draw_edge(target, position);
        }

	// call-edges
	// FIXME:Drawing - how can allow these to go to the right, but not above, if no ref edges?
	if (C.reg_has_call(R))
	{
	    int R2 = C.call_for_reg(R);
	    assert(regs_set.count(R2));

	    bool created_call = false;
	    for(int r: C.step_for_reg(R).created_regs)
		if (r == R2)
		    created_call = true;

	    string name2 = "n" + convertToString(R2);
	    o<<name<<":e -> "<<name2<<":w ";
	    o<<"[color=\"#007700\"]";
	    o<<"\n";
	    if (created_call)
		o<<"{rank = same; "<<name<<"; "<<name2<<";}"<<std::endl;
	}
    }
    o<<"}"<<std::endl;
}

struct dist_group
{
    string dist_type;
    std::map<std::string,int> inputs;
};

bool operator==(const dist_group& d1, const dist_group& d2)
{
    return d1.dist_type == d2.dist_type and d1.inputs == d2.inputs;
}

bool operator<(const dist_group& d1, const dist_group& d2)
{
    if (d1.dist_type < d2.dist_type) return true;
    if (d1.dist_type > d2.dist_type) return false;

    return (d1.inputs < d2.inputs);
}

void context_ref::write_factor_graph(std::ostream& o) const
{
    evaluate_program();
    collect_garbage();

    auto& M = *memory();

    int t = M.token_for_context(context_index);

    const auto& ids = M.get_identifiers();

    map<int,string> reg_names = get_register_names(ids, false);

    map<string,string> simplify = get_simplified_names(get_names(ids));

    map<int,string> constants = get_constants(M, t);
    auto replace = make_factor_graph_replacements(reg_names, constants);
    auto diagnostic_subst = make_diagnostic_substitution(replace);

    vector<int> regs = M.find_all_used_regs_in_context(t,false);

    std::unordered_set<int> regs2_set;
    vector<int> regs2;
    std::map<dist_group,int> distributions;

    o<<"digraph \"token"<<t<<"\" {\n";
    o<<"graph [ranksep=0.25, fontname=Arial,  nodesep=0.25, ranksep=0.5];\n";
    o<<"node [fontname=Arial, style=filled, height=0, width=0, shape=box];\n";
    o<<"edge [style=\"setlinewidth(2)\"];\n";

    // We need to group sampling events with the same:
    // (a) name
    // (b) map: string -> r

    for(auto& [s,name]: M.dist_type)
    {
        // Characterize the distribution here.
        dist_group D;
        D.dist_type = name;
        if (auto in_edges = in_edges_to_dist(s))
            for(auto& arg_name: in_edges->arg_names())
            {
                int r = *in_edges->get(arg_name);
                int r2 = M.follow_reg_ref(r);
                D.inputs.insert({arg_name,r2});
                regs2_set.insert(r2);
            }

        // Characterize the out-edge here.
        int r_out = *out_edges_from_dist(s);
        r_out = M.follow_reg_ref(r_out);

        // Get a node number for the distribution.
        int S = s;
        auto it = distributions.find(D);
        if (it == distributions.end())
            distributions[D] = S;
        else
            S = it->second;

        // Draw the out-edge
        o<<"s"<<S<<" -> r"<<r_out<<"\n";

        // Is `s` an observation or not?
        o<<"r"<<r_out<<"   [color=\"#cc9999\"]\n";
        regs2_set.insert(r_out);
    }

    // Draw edges for the distributions.
    for(auto& [D,s]: distributions)
    {
        o<<"s"<<s<<"   [label=\" \",xlabel=\""<<D.dist_type<<"\",color=\"black\"]\n";
        for(auto& [arg_name, r]: D.inputs)
            o<<"r"<<r<<" -> s"<<s<<"  [label=\""<<arg_name<<"\"]\n";
    }

    std::unordered_set<int> direct_regs = regs2_set;
    for(auto r: regs2_set)
        regs2.push_back(r);
    
    for(int i=0;i<regs2.size();i++)
    {
        int r = regs2[i];
        if (is_modifiable(M[r].get_code())) continue;

        if (print_as_record(M[r].get_code()))
            for(auto r2: record_targets(M[r]))
            {
                r2 = M.follow_reg_ref(r2);
                if (not regs2_set.count(r2))
                {
                    regs2_set.insert(r2);
                    regs2.push_back(r2);
                }
            }

        if (auto r2 = closure_ref_target(M[r]))
        {
            *r2 = M.follow_reg_ref(*r2);
            if (not regs2_set.count(*r2))
            {
                regs2_set.insert(*r2);
                regs2.push_back(*r2);
            }
        }

        for(auto r2: M[r].Env)
        {
            r2 = M.follow_reg_ref(r2);
            if (not regs2_set.count(r2))
            {
                regs2_set.insert(r2);
                regs2.push_back(r2);
            }
        }
    }

    for(int r: regs2)
    {
        // This isn't quite good enough -- are there any in-edges to this node?
        if (not M.reg_is_changeable(r) and not direct_regs.count(r))
        {
            if (reg_names.count(r) or constants.count(r)) continue;
        }

        // node label = R/name: expression
	string name = "r" + convertToString(r);

        bool print_record = print_as_record(M[r].get_code());
        if (print_record)
            o<<"r"<<r<<"  [label=<"<<label_for_reg2(r,M,reg_names,constants,simplify,diagnostic_subst)<<">,shape=plain]\n";
        else
            o<<"r"<<r<<"  [label=<"<<label_for_reg2(r,M,reg_names,constants,simplify,diagnostic_subst)<<">]\n";

        // out-edges
	if (print_record)
	{
            vector<int> targets = record_targets(M[r]);
            for(int& r2: targets)
                r2 = M.follow_reg_ref(r2);

	    for(int r2: targets)
	    {
		if (not M.reg_is_used(r2)) continue;

		string name2 = "r" + convertToString(r2);

		// Don't draw ref edges to things like fmap.
		if (reg_names.count(r2) and not M.reg_is_changeable(r2)) continue;

		// Don't draw ref edges to things like fmap.
		if (constants.count(r2) and not M.reg_is_changeable(r2)) continue;

                o<<name2<<":s -> "<<name<<":r"<<r2<<";\n";
	    }
	}
	else if (auto r2 = closure_ref_target(M[r]))
	{
	    *r2 = M.follow_reg_ref(*r2);
	    if (M.reg_is_used(*r2) and not reg_names.count(*r2) and not constants.count(*r2))
	    {
		string name2 = "r" + convertToString(*r2);
                o<<name2<<":s -> "<<name<<";\n";
	    }
	}
	else
	{
            if (is_modifiable(M[r].get_code())) continue;

	    for(int r2: M[r].Env)
	    {
		if (not M.reg_is_used(r2)) continue;

                r2 = M.follow_reg_ref(r2);
		string name2 = "r" + convertToString(r2);

		// Don't draw ref edges to things like fmap.
		if (reg_names.count(r2) and not M.reg_is_changeable(r2)) continue;
	
		// Don't draw ref edges to things like fmap.
		if (constants.count(r2) and not M.reg_is_changeable(r2)) continue;

                o<<name2<<":s -> "<<name<<";\n";
	    }
	}
    }
    o<<"}"<<std::endl;
}

void context_ref::write_factor_graph() const
{
    int t = memory()->token_for_context(context_index);
    string filename = "factor-" + convertToString(t)+".dot";
    std::ofstream file(filename);
    write_factor_graph(file);
    file.close();
}

void write_token_graph(const reg_heap& C, std::ostream& o)
{
    o<<"digraph \"tokens\" {\n";
    o<<"graph [ranksep=0.25, fontname=Arial,  nodesep=0.25, ranksep=0.5];\n";
    o<<"node [fontname=Arial, style=filled, height=0, width=0, shape=box];\n";
    o<<"edge [style=\"setlinewidth(2)\"];\n";
    for(int t=0;t<C.get_n_tokens();t++)
    {
	if (not C.token_is_used(t)) continue;
	for(int c: C.children_of_token(t))
	    o<<"t"<<t<<" -> t"<<c<<" [label=\""<<C.directed_token_type(c)<<"\"]\n";
	int n_steps = C.get_token(t).vm_step.delta().size();
	int n_results = C.get_token(t).vm_result.delta().size();
	o<<"t"<<t<<" [label=\"t="<<t
	 <<"  age="<<C.get_token(t).creation_time
//	 <<"\\ntype="<<C.directed_token_type(t)
	 <<"\\nutype="<<C.undirected_token_type(t)
	 <<"\\nsteps="<<n_steps<<"  results = "<<n_results<<"\"]\n";
    }
    for(int c=0;c<C.get_n_contexts();c++)
    {
	int t = C.token_for_context(c);
	if (t == -1) continue;
	o<<"t"<<t<<" [color=\"green\"]\n";
	o<<"c"<<c<<" -> t"<<t<<"\n";
	o<<"c"<<c<<" [color=\"purple\"]\n";
    }

    o<<"}"<<std::endl;
}

void write_token_graph(const reg_heap& C)
{
    string filename = "tokens.dot";
    std::ofstream file(filename);
    write_token_graph(C, file);
    file.close();
}
