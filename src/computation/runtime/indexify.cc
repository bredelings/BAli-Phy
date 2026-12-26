#include "computation/runtime/indexify.hh"
#include "computation/closure.hh"
#include "computation/operation.hh"
#include "util/variant.hh"
#include "computation/haskell/Integer.hh" // for Integer
#include "computation/haskell/ids.hh"
#include "computation/runtime/ast.hh"
#include "computation/runtime/trim.hh"

#include <algorithm>
#include <ranges>
#include <stdexcept>

namespace views = std::views;

using std::vector;
using std::string;

template <typename T>
std::optional<int> find_index_backward(const vector<T>& v,const T& t)
{
    int L = v.size();
    for(int i=0;i<L;i++)
	if (v[L-i-1] == t)
	    return i;
    return {};
}

bool is_global_var(const Core::Var<>& x)
{
    return is_qualified_symbol(x.name) or is_haskell_builtin_con_name(x.name);
}

Runtime::Exp atom_from_constant(const Core::Constant& C)
{
    if (auto c = to<char32_t>(C.value))
        return Runtime::Char(*c);
    else if (auto i = to<haskell_int>(C.value))
        return Runtime::Int(*i);
    else if (auto i = to<integer_container>(C.value))
        return Runtime::Integer(i->i);
    else if (auto d = to<double>(C.value))
        return Runtime::Double(*d);
    else if (auto s = to<std::string>(C.value))
        return Runtime::String(*s);
    else
        std::abort();
}

Runtime::Exp indexify(const Core::Exp<>& E, vector<Core::Var<>>& variables)
{
    // Variable
    if (auto V = E.to_var())
    {
        auto index = find_index_backward(variables, *V);
        if (not index)
        {
            if (is_global_var(*V))
                return Runtime::GlobalVar(V->name);
            else
                throw myexception()<<"Variable '"<<E<<"' is apparently not a bound variable in '"<<E<<"'?";
        }
        else
            return Runtime::IndexVar(*index);
    }
    // Lambda expression - /\x.e
    else if (auto L = E.to_lambda())
    {
        variables.push_back(L->x);

        auto E2 = Runtime::Lambda(indexify(L->body, variables));

        variables.pop_back();

        return E2;
    }
    // Apply expression
    else if (E.to_apply())
    {
        // Core nests applications to the left. The outermost argument comes last at runtime.
        vector<Runtime::Exp> args;
        auto function = &E;
        while (auto app = function->to_apply())
        {
            args.push_back(indexify(app->arg, variables));
            function = &app->head;
        }
        std::ranges::reverse(args);
        return Runtime::FunctionApp(indexify(*function, variables), std::move(args));
    }
    // Let expression
    else if (E.to_let())
    {
        vector<Runtime::Bind> binds;
        int old_variable_count = variables.size();
        const Core::Exp<>* current = &E;

        while(auto current_let = current->to_let())
        {
            if (auto nonrec = current_let->to_nonrec())
            {
                auto rhs = indexify(nonrec->decl.body, variables);
                binds.push_back(Runtime::NonRec{Runtime::trim(rhs)});
                variables.push_back(nonrec->decl.x);
            }
            else
            {
                const auto& decls = current_let->to_rec()->decls;
                for(const auto& [x,_]: decls)
                    variables.push_back(x);

                vector<Runtime::TrimmedExp> rhss;
                for(const auto& [_,rhs]: decls)
                    rhss.push_back(Runtime::trim(indexify(rhs, variables)));
                binds.push_back(Runtime::Rec(std::move(rhss)));
            }

            current = &current_let->body;
        }

        auto body = Runtime::trim(indexify(*current, variables));
        variables.resize(old_variable_count);

        return Runtime::Let(std::move(binds), std::move(body));
    }

    // case expression
    else if (auto C = E.to_case())
    {
        auto object2 = indexify(C->object, variables);

        vector<Runtime::Alt> alts2;
        for(auto& [pattern, body]: C->alts)
        {
            Runtime::Pattern pattern2;
            Runtime::TrimmedExp body2;

            if (pattern.is_wildcard_pat())
            {
                pattern2 = Runtime::WildcardPattern{};
                body2 = Runtime::trim(indexify(body, variables));
            }
            else
            {
                pattern2 = Runtime::ConstructorPattern(*pattern.head, pattern.args.size());

                for(auto& arg: pattern.args)
                    variables.push_back(arg);

                body2 = Runtime::trim(indexify(body, variables));

                for(auto& _: pattern.args)
                    variables.pop_back();
            }

            alts2.push_back(Runtime::Alt(pattern2, body2));
        }

        return Runtime::Case(object2, alts2);
    }
    else if (auto C = E.to_conApp())
    {
        vector<Runtime::Exp> args;
        for(auto& arg: C->args)
            args.push_back(indexify(arg, variables));

        return Runtime::ConstructorApp(C->head, C->args.size(), args);
    }
    else if (auto block = E.to_use_force_block())
    {
        Runtime::UseForceBlock result;
        result.inputs.reserve(block->inputs.size());
        for (const auto& [mode, input]: block->inputs)
            result.inputs.emplace_back(mode, indexify(input, variables));

        // The block binds one result per input. Any further lambdas belong to the result.
        auto outer_size = variables.size();
        const auto* body = &block->continuation;
        for (int i = 0; i < block->inputs.size(); i++)
        {
            auto lambda = body->to_lambda();
            assert(lambda);
            variables.push_back(lambda->x);
            body = &lambda->body;
        }
        result.body = indexify(*body, variables);
        variables.resize(outer_size);
        return result;
    }
    else if (auto B = E.to_builtinOp())
    {
        vector<Runtime::Exp> args;
        for(auto& arg: B->args)
            args.push_back(indexify(arg, variables));

        return Runtime::OperationApp(Runtime::builtin_operation_app(B->op, B->lib_name, B->func_name, B->call_conv), args);
    }
    else if (auto C = E.to_constant())
        return atom_from_constant(*C);
    else if (E.to_runtimeOnly())
        throw myexception()<<"indexify: expression '"<<E<<"' is not representable as Runtime code.";

    std::abort();
}

Runtime::Exp indexify(const Core::Exp<>& E)
{
    vector<Core::Var<>> variables;
    return indexify(E, variables);
}

namespace
{

// Trimming can leave gaps in the names of outer binders. For example, with a, b and d
// still in scope, the name for depth three is d and would capture references to the outer d.
Core::Var<> fresh_core_binder(const vector<Core::Var<>>& variables)
{
    for (int n = variables.size(); ; n++)
    {
        Core::Var<> x(n < 26 ? string{char('a' + n)} : "v" + std::to_string(n - 26));
        if (not find_index_backward(variables, x)) return x;
    }
}

Core::Var<> direct_reg_core_var(int r)
{
    return Core::Var<>("<" + std::to_string(r) + ">");
}

Core::Var<> env_reg_core_var(int r)
{
    return Core::Var<>("[" + std::to_string(r) + "]");
}

Core::Exp<> runtime_only_core_exp(const string& text)
{
    return Core::RuntimeOnly{text};
}

Core::Constant runtime_constant_to_core(const Runtime::Exp& E)
{
    Core::Constant C;

    if (auto x = E.to<Runtime::Int>())
        C.value = x->value;
    else if (auto x = E.to<Runtime::Double>())
        C.value = double(x->value);
    else if (auto x = E.to<Runtime::Char>())
        C.value = x->value;
    else if (auto x = E.to<Runtime::String>())
        C.value = x->value;
    else if (auto x = E.to<Runtime::Integer>())
        C.value = integer_container(x->value);
    else
        throw std::runtime_error("Runtime expression is not a Core constant");

    return C;
}

Core::Pattern<> deindexify_pattern(const Runtime::Pattern& pattern, vector<Core::Var<>>& variables)
{
    return std::visit([&](const auto& p) -> Core::Pattern<>
    {
        using T = std::decay_t<decltype(p)>;

        if constexpr (std::is_same_v<T, Runtime::WildcardPattern>)
            return {};
        else if constexpr (std::is_same_v<T, Runtime::ConstructorPattern>)
        {
            Core::Pattern<> pattern2;
            pattern2.head = p.head.name();

            for(int i = 0; i < p.head.n_args(); i++)
            {
                auto x = fresh_core_binder(variables);
                pattern2.args.push_back(x);
                variables.push_back(x);
            }

            return pattern2;
        }
        else
            std::abort();
    }, pattern);
}

Core::Exp<> deindexify(const Runtime::Exp&, vector<Core::Var<>>&);

// Converts the body back to Core using only the outer variables selected by E.indices.
Core::Exp<> deindexify(const Runtime::TrimmedExp& E, vector<Core::Var<>>& variables)
{
    vector<Core::Var<>> projected;
    projected.reserve(E.indices.size());
    for(int index: E.indices | views::reverse)
    {
        assert(index < variables.size());
        projected.push_back(variables[variables.size() - 1 - index]);
    }
    return deindexify(E.body, projected);
}

Core::Exp<> deindexify(const Runtime::Exp& E, vector<Core::Var<>>& variables)
{
    if (E.to<Runtime::Int>() or E.to<Runtime::Double>() or E.to<Runtime::Char>() or
        E.to<Runtime::String>() or E.to<Runtime::Integer>())
    {
        return runtime_constant_to_core(E);
    }
    else if (auto e = E.to<Runtime::ObjectValue>())
        return runtime_only_core_exp(e->value ? e->value->print() : string{"null"});
    else if (auto e = E.to<Runtime::IndexVar>())
    {
        if (e->index >= variables.size())
            return Core::Var<>("[?" + std::to_string(e->index) + "]");

        return Core::Exp<>(variables[variables.size() - 1 - e->index]);
    }
    else if (auto e = E.to<Runtime::GlobalVar>())
    {
        return Core::Var<>(e->name, e->index);
    }
    else if (auto e = E.to<Runtime::RegRef>())
        return direct_reg_core_var(e->target);
    else if (auto e = E.to<Runtime::Lambda>())
    {
        auto x = fresh_core_binder(variables);
        variables.push_back(x);
        auto body = deindexify(e->body, variables);
        variables.pop_back();

        return Core::Lambda<>{x, body};
    }
    else if (auto e = E.to<Runtime::Let>())
    {
        vector<Core::Bind<>> binds;
        int old_variable_count = variables.size();

        for(const auto& bind: e->binds)
        {
            if (auto nonrec = std::get_if<Runtime::NonRec>(&bind))
            {
                auto rhs = deindexify(nonrec->rhs, variables);
                auto x = fresh_core_binder(variables);
                binds.push_back(Core::NonRec<>{{x, std::move(rhs)}});
                variables.push_back(x);
            }
            else
            {
                const auto& rhss = std::get<Runtime::Rec>(bind).rhss;
                Core::Decls<> decls;
                decls.resize(rhss.size());

                for(auto& decl: decls)
                {
                    decl.x = fresh_core_binder(variables);
                    variables.push_back(decl.x);
                }

                for(int i = 0; i < rhss.size(); i++)
                    decls[i].body = deindexify(rhss[i], variables);
                binds.push_back(Core::Rec<>{std::move(decls)});
            }
        }

        auto body = deindexify(e->body, variables);
        variables.resize(old_variable_count);

        for(auto& bind: binds | views::reverse)
            body = Core::Let<>{std::move(bind), std::move(body)};

        return body;
    }
    else if (auto e = E.to<Runtime::Case>())
    {
        auto object = deindexify(e->object, variables);
        vector<Core::Alt<>> alts;
        alts.reserve(e->alts.size());

        for(const auto& alt: e->alts)
        {
            auto old_size = variables.size();
            auto pattern = deindexify_pattern(alt.pattern, variables);
            auto body = deindexify(alt.body, variables);
            variables.resize(old_size);
            alts.push_back({pattern, body});
        }

        return Core::Case<>{object, std::move(alts)};
    }
    else if (auto e = E.to<Runtime::FunctionApp>())
    {
        Core::Exp<> result = deindexify(e->head, variables);

        vector<Core::Exp<>> args;
        args.reserve(e->args.size());
        for(const auto& arg: e->args)
            args.push_back(deindexify(arg, variables));

        if (not e->head)
        {
            result = runtime_only_core_exp("apply");
            for(const auto& arg: args)
                result = Core::Apply<>{result, arg};
            return result;
        }

        for(const auto& arg: args)
            result = Core::Apply<>{result, arg};
        return result;
    }
    else if (auto e = E.to<Runtime::ConstructorApp>())
    {
        vector<Core::Exp<>> args;
        args.reserve(e->args.size());
        for(const auto& arg: e->args)
            args.push_back(deindexify(arg, variables));

        return Core::ConApp<>{e->head.name(), args};
    }
    else if (auto block = E.to<Runtime::UseForceBlock>())
    {
        Core::UseForceBlock<> result;
        for (const auto& [mode, input]: block->inputs)
            result.inputs.emplace_back(mode, deindexify(input, variables));

        // Restore the implicit binders as Core lambdas, innermost first.
        auto outer_size = variables.size();
        for (int i = 0; i < block->inputs.size(); i++)
            variables.push_back(fresh_core_binder(variables));
        result.continuation = deindexify(block->body, variables);
        while (variables.size() > outer_size)
        {
            result.continuation = Core::Lambda<>{variables.back(), std::move(result.continuation)};
            variables.pop_back();
        }
        return result;
    }
    else if (auto e = E.to<Runtime::OperationApp>())
    {
        vector<Core::Exp<>> args;
        args.reserve(e->args.size());
        for(const auto& arg: e->args)
            args.push_back(deindexify(arg, variables));

        if (not e->head or e->lib_name.empty() or e->func_name.empty() or e->call_conv.empty())
        {
            Core::Exp<> result = runtime_only_core_exp(e->head ? e->head->print() : string{"op"});
            for(const auto& arg: args)
                result = Core::Apply<>{result, arg};
            return result;
        }

        void* op = nullptr;
        if (e->call_conv == "ecall")
            op = reinterpret_cast<void*>(e->head->e_op);
        else if (e->call_conv == "vcall")
            op = reinterpret_cast<void*>(e->head->v_op);
        else
            op = reinterpret_cast<void*>(e->head->op);

        if (not op)
        {
            Core::Exp<> result = runtime_only_core_exp(e->head->print());
            for(const auto& arg: args)
                result = Core::Apply<>{result, arg};
            return result;
        }

        return Core::BuiltinOp<>{e->lib_name, e->func_name, e->call_conv, args, op};
    }
    else
        std::abort();
}

}

Core::Exp<> deindexify(const Runtime::Exp& E, const vector<Core::Var<>>& variables)
{
    auto variables2 = variables;
    return deindexify(E, variables2);
}

Core::Exp<> deindexify(const Runtime::Exp& E)
{
    return deindexify(E, vector<Core::Var<>>{});
}

Core::Exp<> deindexify(const closure& C)
{
    vector<Core::Var<>> variables;
    variables.reserve(C.Env.size());
    for(int r: C.Env)
        variables.push_back(env_reg_core_var(r));

    return deindexify(C.get_code(), variables);
}
