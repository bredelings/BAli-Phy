#include <algorithm>
#include <iostream>
#include <type_traits>
#include "computation/preprocess.hh"
#include "computation/machine/graph_register.hh"
#include "computation/module.hh"
#include "computation/runtime/ast.hh"
#include "computation/runtime/trim.hh"
#include "computation/fresh_vars.hh"
#include "computation/runtime/indexify.hh"
#include "computation/core/convert.hh"
#include "computation/core/func.hh"
#include "haskell/ids.hh"
#include "util/variant.hh"

using std::optional;
using std::string;
using std::vector;
using std::pair;
using std::set;
using std::map;

using std::cerr;
using std::endl;

namespace Runtime
{
    Exp untranslate_vars(const Exp&, const map<int, string>&);

    // Replaces known register references in the body and leaves the saved indices unchanged.
    TrimmedExp untranslate_vars(const TrimmedExp& E, const map<int, string>& ids)
    {
        return {E.indices, untranslate_vars(E.body, ids)};
    }

    Exp untranslate_vars(const Exp& E, const map<int, string>& ids)
    {
        return E.visit([&](const auto& e) -> Exp
        {
            using T = std::decay_t<decltype(e)>;

            if constexpr (std::is_same_v<T, RegRef>)
            {
                auto loc = ids.find(e.target);
                if (loc != ids.end())
                    return GlobalVar(loc->second);
                else
                    return E;
            }
            else if constexpr (std::is_same_v<T, Lambda>)
            {
                return Lambda(untranslate_vars(e.body, ids));
            }
            else if constexpr (std::is_same_v<T, Let>)
            {
                vector<Bind> binds;
                for(const auto& bind: e.binds)
                {
                    if (auto nonrec = std::get_if<NonRec>(&bind))
                        binds.push_back(NonRec{untranslate_vars(nonrec->rhs, ids)});
                    else
                    {
                        vector<TrimmedExp> rhss;
                        for(const auto& rhs: std::get<Rec>(bind).rhss)
                            rhss.push_back(untranslate_vars(rhs, ids));
                        binds.push_back(Rec(std::move(rhss)));
                    }
                }
                return Let(std::move(binds), untranslate_vars(e.body, ids));
            }
            else if constexpr (std::is_same_v<T, Case>)
            {
                vector<Alt> alts;
                alts.reserve(e.alts.size());
                for(const auto& alt: e.alts)
                    alts.push_back(Alt(alt.pattern, untranslate_vars(alt.body, ids)));

                return Case(untranslate_vars(e.object, ids), std::move(alts));
            }
            else if constexpr (std::is_same_v<T, UseForceBlock>)
            {
                auto block = e;
                for (auto& [_, input]: block.inputs)
                    input = untranslate_vars(input, ids);
                block.continuation = untranslate_vars(e.continuation, ids);
                return block;
            }
            else if constexpr (std::is_same_v<T, FunctionApp>)
            {
                auto head = untranslate_vars(e.head, ids);

                vector<Exp> args;
                args.reserve(e.args.size());
                for(const auto& arg: e.args)
                    args.push_back(untranslate_vars(arg, ids));

                return FunctionApp(std::move(head), std::move(args));
            }
            else if constexpr (std::is_same_v<T, ConstructorApp>)
            {
                vector<Exp> args;
                args.reserve(e.args.size());
                for(const auto& arg: e.args)
                    args.push_back(untranslate_vars(arg, ids));

                return ConstructorApp(e.head, std::move(args));
            }
            else if constexpr (std::is_same_v<T, OperationApp>)
            {
                vector<Exp> args;
                args.reserve(e.args.size());
                for(const auto& arg: e.args)
                    args.push_back(untranslate_vars(arg, ids));

                return OperationApp(e.head, e.lib_name, e.func_name, e.call_conv, std::move(args));
            }
            else
                return E;
        });
    }

    Exp untranslate_vars(const Exp& E, const map<string, int>& ids)
    {
        map<int, string> reg_to_name;
        for(const auto& [name, reg]: ids)
            reg_to_name[reg] = name;

        return untranslate_vars(E, reg_to_name);
    }
}

Core::Exp<> unprepare_for_translation(const Runtime::Exp& E, const map<int, string>& ids)
{
    auto E2 = Runtime::untranslate_vars(E, ids);
    return deindexify(E2);
}

Core::Exp<> unprepare_for_translation(const Runtime::Exp& E, const map<string, int>& ids)
{
    map<int, string> reg_to_name;
    for(const auto& [name, reg]: ids)
        reg_to_name[reg] = name;

    return unprepare_for_translation(E, reg_to_name);
}


Core::Decls<> graph_normalize(FreshVarSource& source, Core::Decls<> decls);
Core::Exp<> graph_normalize(FreshVarSource& source, const Core::Exp<>& E);

bool is_simple_core_arg(const Core::Exp<>& E, bool sub_exp_ok)
{
    if (E.to_var())
        return true;

    if (sub_exp_ok)
    {
        if (E.to_constant())
            return true;

        if (auto B = E.to_builtinOp(); B and B->call_conv == "ecall")
            return true;
    }

    return false;
}

// Normalize an expression and lift a non-simple result into an ordered NonRec.
std::tuple<Core::Binds<>, Core::Exp<>>
graph_normalize_lift(FreshVarSource& source, const Core::Exp<>& E, bool sub_exp_ok)
{
    Core::Binds<> binds;

    if (sub_exp_ok)
    {
        if (auto B = E.to_builtinOp(); B and B->call_conv == "ecall")
        {
            auto E2 = *B;

            for(auto& arg: E2.args)
            {
                auto [binds2, arg2] = graph_normalize_lift(source, arg, true);
                arg = arg2;
                std::ranges::move(binds2, std::back_inserter(binds));
            }

            return {binds, E2};
        }
    }

    auto E2 = graph_normalize(source, E);

    if (not is_simple_core_arg(E2, sub_exp_ok))
    {
        auto x = source.get_fresh_core_var("gn");
        binds.push_back(Core::NonRec<>{Core::Decl<>{x, std::move(E2)}});
        E2 = x;
    }

    return {binds, E2};
}

Core::Decls<> graph_normalize(FreshVarSource& source, Core::Decls<> decls)
{
    for(auto& [_, e]: decls)
        e = graph_normalize(source, e);

    return decls;
}

// Both normalization and block insertion distinguish sequencing from a match on the value.
static bool is_seq(const Core::Case<>& c)
{
    return c.alts.size() == 1 and c.alts.front().pat.is_wildcard_pat();
}

Core::Exp<> graph_normalize(FreshVarSource& source, const Core::Exp<>& E)
{
    if (E.empty())
        return E;
    // Inverse translation can return a block. Its body is already normalized and its
    // first operation already has its demands, so preparation leaves the whole block intact.
    else if (E.to_use_force_block())
        return E;
    else if (E.to_var() or E.to_constant() or E.to_runtimeOnly())
        return E;
    else if (auto L = E.to_lambda())
        return Core::Lambda<>{L->x, graph_normalize(source, L->body)};
    else if (E.to_apply())
    {
        // Normalize f and its operands in source order. Binding (f x) in (f x) y would
        // allocate an intermediate register and prevent APPLY from consuming both arguments.
        vector<Core::Exp<>> args;
        auto function = &E;
        while (auto app = function->to_apply())
        {
            args.push_back(app->arg);
            function = &app->head;
        }
        std::ranges::reverse(args);

        auto [binds, head] = graph_normalize_lift(source, *function, false);
        for (auto& arg: args)
        {
            auto [arg_binds, ref] = graph_normalize_lift(source, arg, false);
            std::ranges::move(arg_binds, std::back_inserter(binds));
            arg = std::move(ref);
        }
        return make_lets(std::move(binds), make_apply(head, args));
    }
    else if (auto L = E.to_let())
    {
        if (auto nonrec = L->to_nonrec())
        {
            auto decl = nonrec->decl;
            decl.body = graph_normalize(source, decl.body);
            auto body = graph_normalize(source, L->body);
            return Core::Let<>{Core::NonRec<>{std::move(decl)}, std::move(body)};
        }

        auto decls = graph_normalize(source, L->to_rec()->decls);
        auto body = graph_normalize(source, L->body);
        return Core::Let<>{Core::Rec<>{std::move(decls)}, std::move(body)};
    }
    else if (auto C = E.to_case())
    {
        // A single wildcard forces its scrutinee without inspecting the value. FORCE needs
        // a register for an e-op, or the operation and its demands would be skipped entirely.
        // A literal is already in WHNF.
        bool allow_inline = not is_seq(*C) or C->object.to_constant();
        auto [binds, object] = graph_normalize_lift(source, C->object, allow_inline);
        auto alts = C->alts;
        for(auto& [_, body]: alts)
            body = graph_normalize(source, body);

        return make_lets(std::move(binds), Core::Exp<>{Core::Case<>{object, alts}});
    }
    else if (auto C = E.to_conApp())
    {
        Core::Binds<> binds;
        auto args = C->args;
        for(auto& arg: args)
        {
            auto [binds2, arg2] = graph_normalize_lift(source, arg, false);
            arg = arg2;
            std::ranges::move(binds2, std::back_inserter(binds));
        }

        return make_lets(std::move(binds), Core::Exp<>{Core::ConApp<>{C->head, args}});
    }
    else if (auto B = E.to_builtinOp())
    {
        Core::Binds<> binds;
        auto args = B->args;
        bool sub_exp_ok = B->call_conv == "ecall";
        for(auto& arg: args)
        {
            auto [binds2, arg2] = graph_normalize_lift(source, arg, sub_exp_ok);
            arg = arg2;
            std::ranges::move(binds2, std::back_inserter(binds));
        }

        return make_lets(std::move(binds), Core::Exp<>{Core::BuiltinOp<>{*B, std::move(args)}});
    }
    else
        std::abort();
}

// Visit the slots from left to right. Only the U and F arguments receive
// new binders. Lazy arguments and the implicit IO world argument keep their original refs.
static Core::Exp<> insert_builtin_block(FreshVarSource& source, const Core::BuiltinOp<>& op)
{
    Core::UseForceBlock<> block;
    vector<Core::Var<>> binders;
    auto body = op;

    // Each occurrence gets its own binder even if two slots refer to the same register.
    auto demand = [&](int slot, use_force_mode mode)
    {
        block.inputs.emplace_back(mode, op.args[slot]);
        binders.push_back(source.get_fresh_core_var("value"));
        body.args[slot] = binders.back();
    };

    using enum use_force_mode;
    int n = op.args.size();
    if (op.call_conv == "ecall")
    {
        // Lifting all demands out of a nested e-op could reorder arithmetic and exceptions.
        for (const auto& arg: op.args)
            if (not arg.to_var() and not arg.to_constant()) return op;

        for (int i = 0; i < n; i++)
            if (op.args[i].to_var()) demand(i, use);
    }
    else if (op.call_conv == "vcall")
    {
        // The implicit world argument, if present, follows the declared slots.
        for (int i = 0; i < op.argument_modes.size(); i++)
        {
            char mode = op.argument_modes[i];
            if (mode == 'U') demand(i, use);
            if (mode == 'F') demand(i, force);
        }
        body.argument_modes.clear();
    }
    else if (op.call_conv == "bpcall" and op.lib_name == "IntMap" and op.func_name == "forceAll" and n == 1)
    {
        // USE observes the map. The wildcard match returns the traversal unevaluated,
        // so a changeable map puts it in a child with a fixed set of entry registers.
        // Running the primitive here would incorrectly record those FORCEs on the parent.
        demand(0, use);
        Core::Case<> match{body.args[0], {Core::Alt<>{{}, body}}};
        block.continuation = Core::Lambda<>{binders.front(), match};
        return block;
    }

    if (binders.empty()) return body;
    block.continuation = lambda_quantify(binders, Core::Exp<>(body));
    return block;
}

// Graph normalization has already lifted the operands of APPLY and constructor fields
// into variables. Only expressions at reduction boundaries receive blocks. In particular,
// an e-op inside a scrutinee or another e-op still belongs to the enclosing reduction.
static void insert_use_force_blocks(FreshVarSource& source, Core::Exp<>& E)
{
    if (auto lambda = E.to_lambda_modify())
        insert_use_force_blocks(source, lambda->body);
    else if (auto let = E.to_let_modify())
    {
        if (auto nonrec = std::get_if<Core::NonRec<>>(&let->bind))
            insert_use_force_blocks(source, nonrec->decl.body);
        else
            for (auto& [_, rhs]: std::get<Core::Rec<>>(let->bind).decls)
                insert_use_force_blocks(source, rhs);
        insert_use_force_blocks(source, let->body);
    }
    else if (auto op = E.to_builtinOp())
        E = insert_builtin_block(source, *op);
    else if (auto app = E.to_apply_modify())
    {
        // The whole application observes just the function. All arguments stay lazy.
        while (auto inner = app->head.to_apply_modify())
            app = inner;
        auto f = source.get_fresh_core_var("function");
        auto input = app->head;
        app->head = f;
        E = Core::UseForceBlock<>{{{use_force_mode::use, input}}, Core::Lambda<>{f, E}};
    }
    else if (auto c = E.to_case_modify())
    {
        for (auto& alt: c->alts)
            insert_use_force_blocks(source, alt.body);
        if (not c->object.to_var()) return;

        // A wildcard sequences the scrutinee without depending on its value. Keeping the
        // CASE returns the trimmed alternative before any operation in it can run.
        auto mode = is_seq(*c) ? use_force_mode::force : use_force_mode::use;
        auto v = source.get_fresh_core_var("scrutinee");
        auto input = c->object;
        c->object = v;
        E = Core::UseForceBlock<>{{{mode, input}}, Core::Lambda<>{v, E}};
    }
}

// Deleted: Fun_normalize( ).  Perhaps reintroduce later.
// Translate from language Basic to language Fun by introducing letrec expressions.  (arguments are already vars)
// See "From Natural Semantics to C: A Formal Derivation of two STG machines."
//      by Alberto de la Encina and Ricardo Pena.

Runtime::Exp prepare_for_translation(FreshVarSource& source, const Core::Exp<>& E)
{
    auto E2 = graph_normalize(source, E);
    insert_use_force_blocks(source, E2);
    auto R = indexify(E2);
    Runtime::check_invariants(R);
    return R;
}

Runtime::Exp prepare_for_translation(FreshVarState& state, const Core::Exp<>& E)
{
    FreshVarSource source(state);
    return prepare_for_translation(source, E);
}

closure reg_heap::preprocess(Runtime::Exp E, closure::Env_t Env)
{
    Runtime::check_invariants(E);
#ifndef NDEBUG
    // Direct refs bypass the closure environment and are stable only when pinned.
    check_reg_vars_are_pinned(E);
#endif
    E = translate_refs(E);
    Runtime::check_translated(E);
    closure C(std::move(E));
    C.Env = std::move(Env);
    return C;
}

closure reg_heap::preprocess(const Core::Exp<>& E)
{
    return preprocess(prepare_for_translation(fresh_var_state, E));
}

int reg_heap::reg_for_id(const Runtime::GlobalVar& x)
{
    auto& name = x.name;
    assert(is_qualified_symbol(name) or is_haskell_builtin_con_name(name));
    auto loc = identifiers.find( x.name );
    if (loc == identifiers.end())
    {
	if (is_haskell_builtin_con_name(name))
	{
            assert(x.index == 0);

            auto sym = lookup_builtin_symbol(name);
            auto code = to_core_exp(to<CoreUnfolding>(sym->unfolding)->expression());
            add_identifier(x.name);

	    // get the root for each identifier
	    loc = identifiers.find(x.name);
	    assert(loc != identifiers.end());

	    int R = loc->second;

	    assert(R != -1);
	    set_C(R, preprocess(code) );
	}
	else
	{
            auto name = x.name;
            if (x.index != 0)
                name += "#" + std::to_string(x.index);
	    throw myexception()<<"Can't translate undefined identifier '"<<name<<"' in expression!";
	}
    }

    return loc->second;
}
