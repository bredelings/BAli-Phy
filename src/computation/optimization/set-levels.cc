#include <vector>
#include <set>
#include "set-levels.hh"
#include "computation/fresh_vars.hh"
#include "computation/module.hh"
#include "util/set.hh"
#include "core/func.hh" // for lambda_quantify( )

#include "free-vars.hh"
#include "immer/map.hpp" // for immer::map

#include <ranges>
namespace views = std::views;

using std::vector;
using std::set;
using std::pair;
using std::string;

// This maps the in-name to (i) the out-name and (ii) the level, which is stored on the out-name.
typedef immer::map<FV::Var,Levels::Var> level_env_t;

int max_level(const level_env_t& env, const FreeVars& free_vars)
{
    // Global variables that are free will not be in the env, so just ignore them.
    int level = 0;
    for(auto& x: free_vars)
        if (auto x_out = env.find(x))
        {
            level = std::max(level, x_out->info);
        }
    return level;
}

struct let_floater_state: public FreshVarSource
{
    Levels::Var new_unique_var(const FV::Var& x, int level);
    Levels::Var new_unique_var(const string& name, int level);

    Levels::Exp set_level(const FV::Exp& AE, int level, const level_env_t& env);
    Levels::Exp set_level_maybe_MFE(const FV::Exp& AE, int level, const level_env_t& env, bool function_position = false);
    bool is_partial_application(const FV::Exp&, const level_env_t&) const;

    pair<Levels::Decls,level_env_t> set_level_decl_group(const FV::Decls& decls, const level_env_t& env);
    pair<Levels::NonRec,level_env_t> set_level_nonrec(const FV::NonRec& nonrec, const level_env_t& env);

    const Module& module;
    let_floater_state(const Module& m, FreshVarState& s):FreshVarSource(s), module(m) {}
};

Levels::Var let_floater_state::new_unique_var(const FV::Var& x, int level)
{
    auto x2 = new_unique_var(x.name, level);
    x2.id = x.id;
    return x2;
}


Levels::Var let_floater_state::new_unique_var(const string& name, int level)
{
    auto x = get_fresh_levels_var(name);
    x.info = level;
    return x;
}

Core::Var<> strip_level(const Levels::Var& x)
{
    return Core::Var<>(x.name, x.index, {}, x.id, x.is_exported);
}

vector<Core::Var<>> strip_levels(const vector<Levels::Var>& xs)
{
    return xs | std::views::transform( [&](auto& x) {return strip_level(x);} ) | std::ranges::to<vector>();
}

Core::Pattern<> strip_levels_from_pattern(const Levels::Pattern& pattern)
{
    return {pattern.head, strip_levels(pattern.args)};
}

Levels::Var add_level(const FV::Var& x, const level_env_t& env)
{
    // Imported symbols do not have a local binding in the environment.
    if (auto x_out = env.find(x))
        return *x_out;
    else
        return Levels::Var(x.name, x.index, 0, x.id, x.is_exported);
}

vector<Levels::Var> add_levels_no_missing(const Vector<FV::Var>& xs, const level_env_t& env)
{
    return xs | std::views::transform( [&](auto& x) {return env.at(x);} ) | std::ranges::to<vector>();
}

vector<Levels::Var> add_levels(const Vector<FV::Var>& xs, const level_env_t& env)
{
    return xs | std::views::transform( [&](auto& x) {return add_level(x, env);} ) | std::ranges::to<vector>();
}

Levels::Pattern subst_pattern(const FV::Pattern& pattern, const level_env_t& env)
{
    return {pattern.head, add_levels_no_missing(pattern.args, env)};
}

pair<Levels::Decls,level_env_t> let_floater_state::set_level_decl_group(const FV::Decls& decls_in, const level_env_t& env)
{
    // 1. Get the free variables in the decl group
    FreeVars free_vars;
    vector<FV::Var> binders;
    for(auto& [x,rhs]: decls_in)
    {
        free_vars = get_union(free_vars, get_free_vars(rhs));
        binders.push_back(x);
    }
    free_vars = erase(free_vars, binders);

    // 2. Compute the level of the decl group
    int level2 = max_level(env, free_vars);

    // 3. Keep the arity of each recursive binder available inside the group.
    // Exported names remain unchanged at top level.
    auto env2 = env;
    for (const auto& [x, rhs]: decls_in)
    {
        auto x2 = x.is_exported ? Levels::Var(x.name, x.index, 0, x.id, true)
                                : new_unique_var(x, level2);
        env2 = env2.insert({x, x2});
    }

    // 4. Set the level on the let-binders and recurse into the bodies.
    Levels::Decls decls_out;
    for (const auto& [x, rhs]: decls_in)
    {
        auto x2 = env2.at(x);
        auto rhs2 = set_level(rhs, level2, env2);
        decls_out.push_back({x2, rhs2});
    }

    return {decls_out, env2};
}

// Set a NonRec RHS at its outer level, then extend the environment for later code.
pair<Levels::NonRec,level_env_t>
let_floater_state::set_level_nonrec(const FV::NonRec& nonrec, const level_env_t& env)
{
    const auto& [x, rhs] = nonrec.decl;
    int level = max_level(env, get_free_vars(rhs));
    auto x2 = x.is_exported ? Levels::Var(x.name, x.index, 0, x.id, true)
                            : new_unique_var(x, level);
    auto rhs2 = set_level(rhs, level, env);
    auto env2 = env.insert({x, x2});
    return {Levels::NonRec{{x2, std::move(rhs2)}}, std::move(env2)};
}

Levels::Exp let_floater_state::set_level(const FV::Exp& E, int level, const level_env_t& env)
{
    // 1. Var
    if (auto V = E.to_var())
        return add_level(*V, env);

    // 3. Lambda
    else if (E.to_lambda())
    {
        int level2 = level + 1;
        auto env2 = env;

        vector<Levels::Var> args;
        auto AE2 = E;
        while(auto L2 = AE2.to_lambda())
        {
            auto x = L2->x;

            // assert that none of the other args have the same name!
            // we should check this in the renamer, I think.

            auto x2 = new_unique_var(x, level2);
            env2 = env2.insert({x,x2});

            args.push_back(x2);
            AE2 = L2->body;
        }

        auto E2 = set_level_maybe_MFE(AE2, level2, env2);

        return lambda_quantify(args, E2);
    }
    // 3. Apply
    else if (auto A = E.to_apply())
    {
        auto head2 = set_level_maybe_MFE(A->head, level, env, true);

        auto arg2 = set_level_maybe_MFE(A->arg, level, env);

        return Levels::Apply{head2, arg2};
    }
    // 4. Case
    else if (auto C = E.to_case())
    {
        auto object2 = set_level_maybe_MFE(C->object, level, env);

        int level2 = level+1; // Increment level, since we're going to float out of case alternatives.

        // Is it possible that we could choose a different alternative later?
        // If so, don't float out the entire case alternative if this isn't changeable.
        bool non_changeable = C->alts.size() == 1 and C->alts[0].pat.is_wildcard_pat();

        vector<Levels::Alt> alts2;
        for(auto& [pattern, body]: C->alts)
        {
            // Extend environment with pattern vars at level2
            auto env2 = env;
            for(auto binder: pattern.args)
            {
                auto binder2 = new_unique_var(binder, level2);
                env2 = env2.insert({binder,binder2});
            }

            auto pattern2 = subst_pattern(pattern, env2);

            /* We want to lift constant results out of case-alternatives so that our machinery
               can recognize that we got the "same result" when re-evaluating the case and taking
               the same branch */
            auto body2 = non_changeable?
                set_level(body, level2, env2):
                set_level_maybe_MFE(body, level2, env2);

            alts2.push_back({pattern2, body2});
        }

        return Levels::Case{object2, alts2};
    }

    // 5. Let
    else if (auto L = E.to_let())
    {
        if (auto nonrec = L->to_nonrec())
        {
            auto [bind, env2] = set_level_nonrec(*nonrec, env);
            auto body2 = set_level_maybe_MFE(L->body, level, env2);
            return Levels::Let{std::move(bind), std::move(body2)};
        }

        auto [binds2, env2] = set_level_decl_group(L->to_rec()->decls, env);

        auto body2 = set_level_maybe_MFE(L->body, level, env2);

        return Levels::Let{Levels::Rec{std::move(binds2)}, std::move(body2)};
    }

    // 2. Constant
    else if (auto C = E.to_constant())
        return *C;
    else if (auto C = E.to_conApp())
    {
        vector<Levels::Exp> lv_args = C->args
            | views::transform([&](const auto& arg) {return set_level_maybe_MFE(arg, level, env);})
            | std::ranges::to<vector>();

        return Levels::ConApp{C->head, lv_args};
    }
    else if (auto B = E.to_builtinOp())
    {
        bool allow_constant_args = B->call_conv == "ecall";

        vector<Levels::Exp> lv_args = B->args
            | views::transform([&](const auto& arg) {
                // This matches the condition in process.cc for NOT replacing constants with a variable.
                if (allow_constant_args and arg.to_constant())
                    return set_level(arg, level, env);
                else
                    return set_level_maybe_MFE(arg, level, env);
            })
            | std::ranges::to<vector>();

        return Levels::BuiltinOp(*B, std::move(lv_args));
    }

    std::abort();
}

// Use arity information to recognize applications that only bind arguments.
// Resolve local arities at the binder and imported arities in the defining module.
bool let_floater_state::is_partial_application(const FV::Exp& E, const level_env_t& env) const
{
    auto head = &E;
    int n = 0;
    while (auto app = head->to_apply())
    {
        ++n;
        head = &app->head;
    }
    auto f = head->to_var();
    if (not f) return false;
    if (auto local = env.find(*f)) return local->id.arity > n;
    auto symbol = module.lookup_resolved_symbol(f->name);
    return symbol and symbol->id_arity > n;
}

Levels::Exp let_floater_state::set_level_maybe_MFE(const FV::Exp& E, int level, const level_env_t& env,
                                                  bool function_position)
{
    int level2 = max_level(env, get_free_vars(E));
    if (level2 < level and not E.to_var())
    {
        // Keep (f x) y together when f x only binds an argument. Its operands can still
        // float independently, and an entire case result can still be shared.
        if (function_position and is_partial_application(E, env))
            return set_level(E, level, env);

        // See note in set_level on why we want to lift constants out of case alternatives.
        // Nullary constructor wrappers are kept alive so they can serve as canonical values.
        if (auto con = E.to_conApp(); con and con->args.empty())
        {
            assert(level2 == 0);
            return Levels::Var(con->head, /*index*/ 0, /*level*/ 0);
        }

        auto E2 = set_level(E, level2, env);
        Levels::Var v = new_unique_var("$v", level2);
        return Levels::Let(Levels::NonRec{{v,E2}}, v);
    }
    else
        return set_level(E, level, env);
}

Levels::Binds set_level_for_module(const Module& module, FreshVarState& fresh_var_state, const Core::Binds<>& binds)
{
    let_floater_state state(module, fresh_var_state);
    level_env_t env;

    Levels::Binds binds_out;
    for(const auto& bind: binds)
    {
        if (auto nonrec = std::get_if<Core::NonRec<>>(&bind))
        {
            FV::NonRec fv_nonrec{{nonrec->decl.x, add_free_variable_annotations(nonrec->decl.body)}};
            auto [level_nonrec, env2] = state.set_level_nonrec(fv_nonrec, env);
            binds_out.push_back(std::move(level_nonrec));
            env = std::move(env2);
            continue;
        }

        FV::Decls fv_decls;
        for(const auto& [x,rhs]: std::get<Core::Rec<>>(bind).decls)
            fv_decls.push_back({x, add_free_variable_annotations(rhs)});

        auto [level_decls, env2] = state.set_level_decl_group(fv_decls, env);
        binds_out.push_back(Levels::Rec{std::move(level_decls)});
        env = std::move(env2);
    }

    return binds_out;
}
