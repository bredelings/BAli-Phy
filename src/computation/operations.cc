#include "operations.hh"
#include "computation/machine/args.hh"
#include "computation/machine/graph_register.hh"
#include "computation/runtime/ast.hh"
#include "math/exponential.hh"
#include "util/myexception.hh"
#include <type_traits>

using std::vector;
using std::string;

// Q: When is there a benefit to preserving the seq operation, instead of just
//    returning a reference to arg #2?
// A: Firstly, the benefit we are talking about is entirely a space benefit.
//    This only occurs when pre-evaluating arg#1 decreases the size of the
//    expression tree stored in memory.
//
//    Now, if we are re-running the computation because arg#2 is changeable,
//    then we might simplify some subtree of arg#1 that was an unevaluated
//    branch the first time around, *if* arg#1 is changeable and arg#2 is
//    changeable.
//
//    However, in order to allow chains of seq to be eliminated, lets make
//    seq x y just evaluate to y, instead of copying y's result.  (The cost
//    of this is that any additional space cost that could be eliminated
//    during a *second* evaluate of x (from a second evaluation of seq x y)
//    will not be eliminated through a seq.
//
//    So, basically, seqs will always be unchangeable, and therefore will
//    always be eliminated in favor of index_var references to y.
//

// NOTE: (a) Both seq and $ need to look up the memory location of one of their arguments.
//       (b) Both seq and $ avoid evaluating the reg at this location.
// Thus: seq and $ look up the relevant regs, while case examines Runtime::Case
//       alternatives directly.

using boost::dynamic_pointer_cast;

// Multi-argument lambda-calculus reduction rules.
//
// 1.   /\x[1]...x[n].A             =>   /\x[1]...x[n].A
// 2. @ /\x[1]...x[n].A p[1]...p[m] => @ /\x[1]...x[2].A p[1]...p[m]            if 1<=m<n
// 3. @ /\x[1]...x[n].A p[1]...p[m] => A{x[i]->p[i]}                            if 1<=m=n
// 4. @ /\x[1]...x[n].A p[1]...p[m] => let y=A{x[i]->p[i]} in y p[n+1] ... p[m] if 1<=n<m
//
// 5. @ (@ /\x[1]...x[n].A p[1]...p[m]) q[1]...q[o] => @ /\x[1]...x[n].A p[1]...p[m] ++ q[1]...q[o]
//
// 6. @ B p[1]...p[m] => B' [1]...p[m]  (if B => B').
//
// Note that the @ in rules #2 and #5 is a PAP (partial application).

/* To perform a multi-argument apply in the current framework, we
   don't need to worry about adding PAP nodes, since partially applied functions
   are fine.  We just need to remove n levels of lambdas if there are n levels to remove.

   We could in theory recognize when a function is an apply.  If it doesn't have enough arguments
   we could then add some.  However, the simplest thing to do would just be to evaluate it,
   thus applying any arguments that it has.  We can then add ours to the list.

   @ x y1 y2 y3 ... yn
*/

// Peel as many lambdas as the application supplies arguments for. The arguments stay lazy.
closure apply_op(OperationArgs& args, const closure& function, const Runtime::Exp& app, const auto& env)
{
    closure C = function;
    int n_args_given = app.num_function_args();
    assert(C.has_code());
    assert(n_args_given >= 1);

    const auto* body = &C.get_code();
    int n_args_applied = 0;
    while (n_args_applied < n_args_given)
    {
        auto lambda = body->to<Runtime::Lambda>();
        if (not lambda) break;
        C.Env.push_back(reg_for_ref(env, app.function_arg(n_args_applied)));
        body = &lambda->body;
        n_args_applied++;
    }
    if (not n_args_applied)
        throw myexception()<<"Trying to apply non-lambda '"<<C.get_code()<<"'";

    C.set_code(*body);
    if (n_args_applied == n_args_given)
        return C;

    // Finish reading the borrowed environment before allocation can move it. The new
    // APPLY will observe the intermediate function when the interpreter enters it.
    int remaining = n_args_given - n_args_applied;
    closure::Env_t refs = {0};
    vector<Runtime::Exp> arguments;
    for (int i = n_args_applied; i < n_args_given; ++i)
    {
        refs.push_back(reg_for_ref(env, app.function_arg(i)));
        arguments.push_back(Runtime::IndexVar(n_args_given - i - 1));
    }
    refs[0] = args.allocate(std::move(C));
    return {Runtime::apply(Runtime::IndexVar(remaining), std::move(arguments)), std::move(refs)};
}

// Evaluate the function first, then borrow the application from the current register.
closure apply_op(OperationArgs& Args)
{
    auto head = Args.reg_for_code(Args.current_expression().function_head());
    assert(head);
    const auto& function = Args.evaluate_reg_to_closure(*head);
    return apply_op(Args, function, Args.current_expression(), Args.current_environment());
}

static const Runtime::ConstructorTag* constructor_value(const Runtime::Exp& E)
{
    if (auto app = E.to<Runtime::ConstructorApp>())
        return &app->head;

    return nullptr;
}

static bool matches_pattern(const closure& object, const Runtime::Pattern& pattern)
{
    return std::visit([&](const auto& p) -> bool
    {
        using T = std::decay_t<decltype(p)>;

        if constexpr (std::is_same_v<T, Runtime::WildcardPattern>)
            return true;
        else if constexpr (std::is_same_v<T, Runtime::ConstructorPattern>)
        {
            const Runtime::ConstructorTag* c = constructor_value(object.get_code());
            return c and c->name() == p.head.name() and c->n_args() == p.head.n_args();
        }
    }, pattern);
}

namespace
{
    // A wildcard binds no fields, even when the object has constructor arguments.
    struct ConstructorFields
    {
        const closure& object;
        int arity;

        int size() const {return arity;}
        int operator[](int i) const {return object.reg_for_constructor_slot(i);}
    };
}

bool is_seq(const Runtime::Case& C)
{
    return C.alts.size() == 1 and std::holds_alternative<Runtime::WildcardPattern>(C.alts[0].pattern);
}

// Pattern-matchable constructor fields already refer to registers. Matching therefore
// allocates no machine registers and can borrow the evaluated scrutinee throughout.
closure alts_op(const auto& env, const closure& object, const Runtime::Case& runtime_case)
{
    // A wildcard also accepts functions. A block has already performed the FORCE.
    if (is_seq(runtime_case))
        return get_trimmed(runtime_case.alts[0].body, env);

#ifndef NDEBUG
    if (object.get_code().to<Runtime::Lambda>())
	throw myexception()<<"Case argument is a lambda in '"<<Runtime::print(Runtime::Exp(runtime_case))<<"'";
#endif

    for(const auto& alt: runtime_case.alts)
    {
        if (not matches_pattern(object, alt.pattern)) continue;

#ifndef NDEBUG
        if (auto object_constructor = constructor_value(object.get_code()))
            assert(object.n_constructor_slots() == object_constructor->n_args());
#endif
        // Only resolve the fields selected by this alternative's trim.
        ConstructorFields fields{object, Runtime::pattern_arity(alt.pattern)};
        return get_trimmed(alt.body, extend(env, fields));
    }

#ifdef NDEBUG
    throw myexception()<<"Case: object '"<<object.get_code()<<"' doesn't match any alternative";
#else
    throw myexception()<<"Case: object '"<<object.get_code()<<"' doesn't match any alternative in '"
                       <<Runtime::print(Runtime::Exp(runtime_case))<<"'";
#endif
}

// The block interpreter borrows the original environment and the results on the root stack.
// Ordinary CASE and APPLY instantiate the same functions here with closure::Env_t.
using BlockEnvironment = ExtendedEnvironment<std::span<const int>, std::span<const int>>;
template closure apply_op(OperationArgs&, const closure&, const Runtime::Exp&, const BlockEnvironment&);
template closure alts_op(const BlockEnvironment&, const closure&, const Runtime::Case&);

// Should we do this transformation before runtime?
closure seq_op(OperationArgs& Args, const Runtime::ExpPtr<Runtime::Case>& runtime_case)
{
    assert(runtime_case);
    assert(is_seq(*runtime_case));

    // Force x
    Args.evaluate_code_force(runtime_case->object);

    // Get the current Env after forcing x, so GC cannot invalidate it.
    return get_trimmed(runtime_case->alts[0].body, Args.current_environment());
}

closure case_op(OperationArgs& Args)
{
    extern long total_case_op;
    total_case_op++;

    auto runtime_case = Args.current_expression().ptr_to<Runtime::Case>();
    assert(runtime_case);

    // Handle case x of _ -> E = x `seq` E
    {
        if (is_seq(*runtime_case))
            return seq_op(Args, runtime_case);
    }

    const auto& in_object = runtime_case->object;
    if (auto r = Args.reg_for_code(in_object))
    {
        const auto& object = Args.evaluate_reg_to_closure(*r);
        return alts_op(Args.current_environment(), object, *runtime_case);
    }

    const closure object = is_eop_exp(in_object) ? evaluate_e_op(Args, in_object) : in_object;
    return alts_op(Args.current_environment(), object, *runtime_case);
}

/*
 * Let's are not really 'changeable', but we'd like to stop replacing (contingent) let's with their call.
 * - instead create a 'step' for them, and record created regs.
 * - we'd also like to avoid creating a new reg for the let body.
 *
 * Hmm... suppose we have let x=1;y=2 in x+y
 * - this does perform allocation.
 * - however, it is not 'changeable', so it shouldn't make the input to anything else changeable.
 * - although there will be a 'step', that step can never be invalidated by changed inputs.  So it would be valid in all contexts. 
 * - however, ultimately the step should be present in a context precisely if the reg is executed in that context.
 * - furthermore, we'd like to update the reg with the value '3', as we do currently... what else would we do?
 * - it seems that we would need to AVOID this for contingent regs.
 * - if we garbage-collect both x and y, then we could actually replace the reg by its value.
 *
 * Part of the goal here is to handle infinite lists, where the amount we examine depends on a variable.
 * - we want to deallocate parts of the list that are no longer accessed.
 *
 * Then there is optimization, we do not want to allocate a new reg for the 'call' when executing a let:
 * - perform the let's and then continue executing the let body 
 *
 * Then there is the issue of contingent execution.
 * - If the execution is non-contingent, then we would actually like to update the reg 
 *
 * Update: 8/26/2017 - So, currently when we have E=let DECLS in changeable, we perform the let, and then 
 *                     update E to E=changeable.  Then if changeable changes, we do not need to re-perform the let.
 *                     If we merge the let and the changeable, then we are basically keepint E=let Decls in changeable,
 *                     but not creating a call from E=let Decls in changeable to F=changeable.  However, this merger is still
 *                     bad, because it means that if F changes, then we re-allocate the Decls, which unshares them, and also
 *                     re-allocates them.
 */

closure let_op(OperationArgs& Args)
{
    extern long total_let_op;
    total_let_op++;

    reg_heap& M = Args.memory();

    auto runtime_let = Args.current_expression().ptr_to<Runtime::Let>();
    assert(runtime_let);

    // Args keeps the new registers alive as temporary heads. Allocation can trigger GC
    // and remap the outer environment, so read it from the current register after allocation.
    closure::Env_t bindings;

    for(const auto& bind: runtime_let->binds)
    {
        if (auto nonrec = std::get_if<Runtime::NonRec>(&bind))
        {
            auto reg = Args.allocate_reg();
            M.set_C(reg, get_trimmed(nonrec->rhs, extend(Args.current_environment(), bindings)));
            bindings.push_back(reg);
        }
        else
        {
            int start = bindings.size();
            const auto& rhss = std::get<Runtime::Rec>(bind).rhss;
            int n_binds = rhss.size();

            // Allocate the recursive group before closing any of its RHSs.
            for(int i = 0; i < n_binds; i++)
                bindings.push_back(Args.allocate_reg());

            for(int i = 0; i < n_binds; i++)
                M.set_C(bindings[start+i], get_trimmed(rhss[i], extend(Args.current_environment(), bindings)));
        }
    }

    return get_trimmed(runtime_let->body, extend(Args.current_environment(), bindings));
}
