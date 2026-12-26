//#ifdef NDEBUG
//#undef NDEBUG
//#endif

#include <filesystem>
#include "util/log-level.hh"
#include "graph_register.hh"
#include "effect.hh"
#include "error_exception.hh"
#include "computation/preprocess.hh"
#include "computation/operations.hh"

using std::string;
using std::vector;
using std::map;
using std::set;
using std::pair;

#include "stacked-register-roots.hh"
#include "value-args.hh"
#include "args.hh"

long total_reductions = 0;
long total_changeable_reductions = 0;
long total_changeable_eval = 0;
long total_changeable_eval_with_result = 0;
long total_changeable_eval_with_call = 0;

long total_reductions2 = 0;
long total_changeable_reductions2 = 0;
long total_changeable_eval2 = 0;
long total_changeable_eval_with_result2 = 0;
long total_changeable_eval_with_call2 = 0;

long total_case_op = 0;
long total_let_op = 0;
long total_index_op = 0;

Core::Exp<> compact_graph_expression(const reg_heap& C, int R, const map<string, int>&);
Core::Exp<> unlet(const Core::Exp<>& E);
Core::Exp<> untranslate_vars(const Core::Exp<>& E, const map<std::string, int>& ids);
Core::Exp<> untranslate_vars(const Core::Exp<>& E, const map<int,string>& ids);
map<int,string> get_constants(const reg_heap& C, int t);

// Add the expression being evaluated to an exception without changing its dynamic type.
void annotate_reg_exception(reg_heap& M, int t, const closure& C, myexception& e)
{
    string SSS = unlet(untranslate_vars(
                           untranslate_vars(deindexify(C), M.get_identifiers()),
                           get_constants(M,t)
                           )
        ).print();
    std::ostringstream o;
    o<<"evaluating: "<<SSS<<"\n\n";
    e.prepend(o.str());
}

// Add the register being evaluated to an exception without changing its dynamic type.
void annotate_reg_exception(reg_heap& M, int t, int R, myexception& e, bool changeable)
{
    string SSS = unlet(untranslate_vars(
                           untranslate_vars(deindexify(M[R]), M.get_identifiers()),
                           get_constants(M,t)
                           )
        ).print();
    std::ostringstream o;
    o<<"evaluating reg # "<<R;
    if (not changeable)
        o<<" (unchangeable)";
    o<<": "<<SSS<<"\n\n";
    e.prepend(o.str());
}

class reg_heap::evaluation_stack_guard
{
    reg_heap& M;
    int r;

public:
    // Mark a register as active and retain it on the evaluator's root stack.
    evaluation_stack_guard(reg_heap& M_, int r_): M(M_), r(r_)
    {
#ifndef NDEBUG
        if (M.reg_is_on_stack(r))
            throw myexception()<<"Evaluating reg "<<r<<" that is already on the stack!";
#endif
        M.stack.push_back(r);
        M.regs[r].flags.set(reg_is_on_stack_bit);
    }

    evaluation_stack_guard(const evaluation_stack_guard&) = delete;
    evaluation_stack_guard& operator=(const evaluation_stack_guard&) = delete;

    // Remove the exact entry installed by this guard during normal return or unwinding.
    ~evaluation_stack_guard() noexcept
    {
        assert(M.reg_is_on_stack(r));
        assert(not M.stack.empty());
        assert(M.stack.back() == r);
        M.stack.pop_back();
        M.regs[r].flags.reset(reg_is_on_stack_bit);
    }
};

/// Evaluate r and look through register-reference chains to return the first reg that is NOT a reg reference.
/// The returned reg is guaranteed to be (a) in WHNF (a lambda or constructor) and (b) not a reg reference.
EvalResult reg_heap::incremental_evaluate1(int r)
{
    assert(execution_allowed_at_root());

    EvalResult result;
    {
        evaluation_stack_guard stack_entry(*this, r);
        result = incremental_evaluate1_(r);
        assert(not reg_is_ref_no_force(result.dep_reg));
        assert(not reg_is_unevaluated(result.dep_reg));
        assert(not reg_is_unevaluated(r));
    }

    return result;
}

vector<R::Exp> e_value_stack;

namespace
{
    bool is_index_var_code(const closure& C)
    {
        return C.get_code().to<R::IndexVar>();
    }

    // Both nested e-ops and blocks use the same value stack. Only the former recurse
    // into their operands. The last value pushed supplies the first primitive argument.
    R::Exp invoke_e_op(const R::OperationApp& app, const auto& read_arg)
    {
        const auto initial_size = e_value_stack.size();
        const auto end = initial_size + app.args.size();
        e_value_stack.resize(end);
        try
        {
            // Resolve operands left to right, placing the first at the top. Nested evaluation
            // can move the stack and GC can redirect an input, so look up each operand in turn
            // and index the stack only after read_arg has returned.
            auto slot = end;
            for (const auto& arg: app.args)
            {
                // Assignment evaluates its right-hand side before its left-hand side.
                e_value_stack[--slot] = read_arg(arg);
                assert(e_value_stack.size() == end);
                assert(e_value_stack[slot].is_value());
            }

            R::Exp result = app.head->e_op(e_value_stack);
            assert(result.is_value());

            // The primitive consumes exactly its own arguments.
            assert(e_value_stack.size() == initial_size);

            return result;
        }
        catch (...)
        {
            e_value_stack.resize(initial_size);
            throw;
        }
    }

    // Reduce the body once with the block's WHNF registers appended in input order.
    closure reduce_block_body(OperationArgs& args, const R::Exp& code, std::span<const int> bindings)
    {
        const auto& M = args.memory();
        const auto& outer = args.current_environment();
        const auto env = extend(outer, bindings);

        if (auto c = code.to<R::Case>())
        {
            total_case_op++;
            return alts_op(env, M[reg_for_ref(env, c->object)], *c);
        }
        if (auto app = code.to<R::FunctionApp>())
            return apply_op(args, M[reg_for_ref(env, app->head)], code, env);

        auto op = code.to<R::OperationApp>();
        if (op and op->head->e_op)
        {
            // Flat e-ops in blocks have only literals and references to observed values.
            return closure(invoke_e_op(*op, [&](const R::Exp& arg) -> const R::Exp& {
                if (auto r = reg_for_code(env, arg)) return M[*r].get_code();
                return arg;
            }));
        }

        if (op and op->head->v_op)
            return op->head->v_op(ValueArgs(args, *op, bindings.size()));

        // Bodies returned as closures need a combined environment.
        closure result(code, outer);
        for (int r: bindings)
            result.Env.push_back(r);

        // A second block starts a new reduction, even when the first one stays in this cell.
        if (result.is_reg_ref() or code.is_whnf() or code.to<R::UseForceBlock>())
            return result;
        throw myexception()<<"Unexpected body of USE/FORCE block: "<<code;
    }

    // TODO: An exception escaping a changeable update can leave force counts and
    // graph state incomplete. This handles ordinary IO, without providing rollback
    // of an interrupted incremental evaluation.
    closure catch_exception(OperationArgs& args, const auto& read_input)
    {
        try
        {
            // Enter the action inside the handler's scope, then return the original
            // reference. Reacquire it because evaluation can redirect the environment.
            read_input(use_force_mode::use, args.reg_for_slot(0));
            return {R::IndexVar(0), {args.reg_for_slot(0)}};
        }
        catch (const HaskellException& exception)
        {
            // Evaluating the handler itself is outside the catch.
            return {R::apply(R::IndexVar(1), {R::IndexVar(0)}), {args.reg_for_slot(1), exception.r}};
        }
    }

    // The IO action returns a pair with a lazy result. Restore the directory after
    // reaching the pair, including on native unwinding, before the caller resumes.
    closure with_current_directory(OperationArgs& args, const auto& read_input)
    {
        namespace fs = std::filesystem;
        auto previous = fs::current_path();
        fs::current_path(args.memory()[args.reg_for_slot(0)].get_code().as_string());
        closure result;
        try
        {
            int r = read_input(use_force_mode::use, args.reg_for_slot(1));
            result = args.memory()[r];
        }
        catch (...)
        {
            std::error_code ignored;
            fs::current_path(previous, ignored);
            throw;
        }
        fs::current_path(previous);
        return result;
    }

    // Nested e-ops share a reduction. Their variables demand registers through the
    // same interpreter as a USE block, while literals require no evaluation.
    R::Exp evaluate_e_op(OperationArgs& args, const R::Exp& code, const auto& read_input)
    {
        const auto& app = code.as<R::OperationApp>();
        // Get a fresh environment after any preceding demand or nested e-op.
        return invoke_e_op(app, [&](const R::Exp& arg) -> R::Exp {
            if (auto r = reg_for_code(args.current_environment(), arg))
                return args.memory()[read_input(use_force_mode::use, *r)].get_code();
            if (is_eop_exp(arg)) return evaluate_e_op(args, arg, read_input);
            return arg;
        });
    }

    // CASE without a block can scrutinize a register, a literal or a nested e-op.
    // Keep the case expression alive but reacquire its environment after the demand.
    closure case_op(OperationArgs& args, const auto& read_input)
    {
        total_case_op++;
        auto c = args.current_expression().ptr_to<R::Case>();
        if (auto r = reg_for_code(args.current_environment(), c->object))
        {
            auto mode = is_seq(*c) ? use_force_mode::force : use_force_mode::use;
            int value = read_input(mode, *r);
            return alts_op(args.current_environment(), args.memory()[value], *c);
        }
        closure object = is_eop_exp(c->object) ? evaluate_e_op(args, c->object, read_input) : c->object;
        return alts_op(args.current_environment(), object, *c);
    }

    // A control operation must enter the action here, before evaluating any result.
    closure reduce_operation(OperationArgs& Args, const auto& read_input)
    {
        const auto& code = Args.current_expression();
        if (auto op = code.to<R::OperationApp>())
        {
            if (op->head->e_op)
            {
                // Keep the expression alive if an operand moves the register pool.
                auto expression = code;
                return evaluate_e_op(Args, expression, read_input);
            }
            if (op->head->op) return op->head->op(Args);

            // A vcall with only references (or no operands) has no demand block.
            if (op->head->v_op) return op->head->v_op(ValueArgs(Args, *op));

            if (op->head->control == Operation::Control::catch_exception)
                return catch_exception(Args, read_input);
            if (op->head->control == Operation::Control::with_current_directory)
                return with_current_directory(Args, read_input);
            std::abort();
        }
        if (code.is<R::Let>()) return let_op(Args);
        if (code.is<R::Case>()) return case_op(Args, read_input);
        if (auto app = code.to<R::FunctionApp>())
        {
            int head = reg_for_ref(Args.current_environment(), app->head);
            int function = read_input(use_force_mode::use, head);
            return apply_op(Args, Args.memory()[function], Args.current_expression(), Args.current_environment());
        }
        std::abort();
    }

    // Only the way we obtain fixed inputs varies between interpreters. The evaluator
    // still decides whether to install the resulting closure here or call it.
    closure reduce_once(OperationArgs& Args, stacked_register_roots& roots, const auto& read_input)
    {
        // Keep the block alive across nested evaluation, which can move the register pool.
        auto block = Args.current_expression().ptr_to<R::UseForceBlock>();
        if (not block) return reduce_operation(Args, read_input);

        // GC may redirect entries in the outer environment at each demand. Only retain
        // rooted WHNF registers between demands, and borrow the stack after the last push.
        for (const auto& [mode, input]: block->inputs)
        {
            int r = reg_for_ref(Args.current_environment(), input);
            roots.add(read_input(mode, r));
        }
        return reduce_block_body(Args, block->body, roots.registers());
    }

    // First evaluation installs the fixed edges. A USE of a constant reached
    // through a forcing reference still needs the FORCE, but no value dependency.
    // Only evaluate2 maintains counts, including counts transferred through wrappers.
    template<bool counted>
    int record_input(OperationArgs& args, use_force_mode mode, EvalResult input)
    {
        auto& M = args.memory();
        int r = input.dep_reg;
        if (mode == use_force_mode::use and M.reg_is_to_changeable(r))
        {
            args.make_changeable();
            if constexpr (counted) M.inc_count(r);
            M.set_used_reg(args.current_reg(), r);
        }
        else if (M.reg_is_changeable_or_forcing(r))
        {
            int target = M.set_forced_reg(args.current_reg(), r);
            if constexpr (counted) M.count_new_force_edge(r, target, false);
        }
        return input.value_reg;
    }

    // After force_regs_check_same_inputs, every fixed input already has a current value.
    int replayed_input_value(const reg_heap& M, int r)
    {
        r = M.follow_reg_ref_no_force(r);
        assert(M.reg_is_constant(M.follow_reg_ref_target(r)) or M.has_result2(M.follow_reg_ref_target(r)));
        return M.value_for_reg(r);
    }

    // A changeable reduction calls an existing reference directly. Any other result
    // needs a register owned by this step before the interpreter can call it.
    int call_target(OperationArgs& args, [[maybe_unused]] int step, closure&& value)
    {
        if (value.is_reg_ref()) return value.reg_for_ref();

        int r = args.allocate(std::move(value));
        assert(args.memory().creator_step_for_reg(r) == step);
        assert(not args.memory().has_step1(r));
        return r;
    }

}

/// Evaluate a ref-with-force in evaluate1 without forcing its attached regs.
/// This preserves evaluate1's current treatment of forced references.
EvalResult reg_heap::incremental_evaluate1_ref_with_force_(int r)
{
    assert(reg_is_ref_with_force(r));

    // We don't have to force force-edge children in evaluate1.
    int r2 = closure_at(r).reg_for_ref();
    auto [r3, result3] = incremental_evaluate1(r2);

    assert(not reg_is_unevaluated(r));
    return {r, result3};
}

/// Handle evaluate1 for a changeable reg, including a reduction with no cached result.
/// The no-result/no-step path must install changeable bookkeeping before returning.
EvalResult reg_heap::incremental_evaluate1_changeable_(int r)
{
    assert(reg_is_changeable(r));

    total_changeable_eval++;
    int result = result_for_reg(r);

    if (result > 0)
    {
        total_changeable_eval_with_result++;

        return {r, result};
    }

    // If we know what to call, then call it and use it to set the value
    if (int s = step_index_for_reg(r); s > 0)
    {
        // Evaluate S, looking through unchangeable redirections
        auto [call, result] = incremental_evaluate1(steps[s].call);

        // If the back-edge has not been set, then we need to update the call to look through
        // ref_no_force and set the back-edge on the first non-reference if it is changeable.
        if (not steps[s].call_edge)
        {
            // This should only ever happen for modifiable values set with set_reg_value( ).
            // In such cases, we need this, because the value we set could evaluate to a register reference.
            // Otherwise, we set the call AFTER we have evaluated to a changeable or a constant.
            clear_call_for_reg(r);
            set_call(s, call);
        }
        else
            assert(call == call_for_reg(r));

        // r gets its value from S.
        set_result_for_reg( r );
        if (not tokens[root_token].children.empty())
        {
            int t = tokens[root_token].children[0];
            tokens[t].vm_result.add_value(r, non_computed_index);
        }

        total_changeable_eval_with_call++;
        assert(not reg_is_unevaluated(r));
        return {r, result};
    }

    assert(not has_result1(r));
    assert(not has_step1(r));
    assert(closure_at(r).has_code());

    assert(not closure_at(r).is_reg_ref());
    assert(not closure_at(r).get_code().is_whnf());

    // 3. Reduction: Operation (includes @, case, +, etc.)

    // The only we reason we are getting this here is to store created_regs on it,
    // if we perform allocations AFTER using/forcing something changeable.
    int s = get_shared_step(r);

    try
    {
        OperationArgs Args(*this, r, true, s);
        stacked_register_roots roots(*this);
        // Both kinds of fixed edge are already recorded. Only their values are needed.
        closure value = reduce_once(Args, roots, [this](use_force_mode, int input) {
            return incremental_evaluate1(input).value_reg;
        });
        total_reductions++;

        total_changeable_reductions++;
        mark_reg_changeable(r);

        int r2 = call_target(Args, s, std::move(value));

        roots.clear();
        auto [call,result] = incremental_evaluate1(r2);

        set_call(s, call);

        prog_steps[r] = s;
        set_result_for_reg(r);

        if (not tokens[root_token].children.empty())
        {
            int t = tokens[root_token].children[0];
            tokens[t].vm_result.add_value(r, non_computed_index);
            tokens[t].vm_step.add_value(r, non_computed_index);
        }

        assert(not reg_is_unevaluated(r));
        return {r, result};
    }
    catch (error_exception& e)
    {
        // Evaluation exceptions are fatal; annotate the original failure without attempting to
        // reclaim a partially constructed changeable step from an interpreter that cannot resume.
        if (log_verbose)
            annotate_reg_exception(*this, root_token, r, e, true);
        throw;
    }
    catch (myexception& e)
    {
        annotate_reg_exception(*this, root_token, r, e, true);
        throw;
    }
    catch (const std::exception& ee)
    {
        myexception e;
        e<<ee.what();
        annotate_reg_exception(*this, root_token, r, e, true);
        throw e;
    }

    std::cerr<<"incremental_evaluate1_changeable_: unreachable?";
    std::abort();
}

/// Evaluate an unevaluated register in evaluate1 through refs, WHNF, and reductions.
/// Changeable registers are handled by incremental_evaluate1_changeable_ instead.
EvalResult reg_heap::incremental_evaluate1_unevaluated_(int r)
{
    assert(reg_is_unevaluated(r));

    while (1)
    {
        assert(closure_at(r).has_code());

#ifndef NDEBUG
        //    std::cerr<<"   statement: "<<r<<":   "<<regs[r].E.print()<<std::endl;
#endif

        /*---------- Below here, there is no call, and no value. ------------*/
        if (closure_at(r).is_reg_ref())
        {
            assert( not reg_is_changeable(r) );

            assert( not has_result1(r) );

            assert( not has_step1(r) );

            int r2 = closure_at(r).reg_for_ref();

            auto [r3, result] = incremental_evaluate1(r2);

            // Bypass no-force aliases for either reference representation.
            if (r2 != r3) retarget_reg_ref(r, r3);

            if (regs[r].used_forced_regs.empty())
            {
                mark_reg_ref_no_force(r);
                return {r3,result};
            }

            for(const auto& edge: regs[r].used_forced_regs)
                assert(edge.mode == use_force_mode::force);

            int r4 = follow_reg_ref(r3);
            if (r3 != r4) retarget_reg_ref(r, r4);

            assert(closure_at(r).reg_for_ref() == r4);
            assert(not closure_at(r4).is_reg_ref());
            mark_reg_ref_with_force(r);

            if (not reg_is_constant(r3))
                set_forced_reg(r,r3);

            assert(not has_result1(r));

            assert(not prog_unshare[r].test(unshare_result_bit));
            assert(not reg_is_unevaluated(r));
            return {r, result};
        }

        // Check for WHNF *OR* heap variables
        else if (closure_at(r).get_code().is_whnf())
        {
            assert(not closure_at(r).get_code().to<Operation>());
            if (regs[r].used_forced_regs.empty())
            {
                mark_reg_constant(r);

                assert( not has_step1(r) );
                assert( not has_result1(r) );
                assert( not reg_is_unevaluated(r) );

                return {r,r};
            }
            else
            {
                for(const auto& edge: regs[r].used_forced_regs)
                    assert(edge.mode == use_force_mode::force);

                // Allocate a new reg
                int r2 = allocate();
                auto creator_step = creator_step_for_reg(r);
                if (creator_step)
                    mark_reg_created_by_step(r2, *creator_step);

                // Copy the constant from r -> r2
                closure C2 = closure_at(r);  // do this after allocation - allocation could modify the environment of C2!
                set_C(r2, std::move(C2));

                // Make the current reg into an index-var that points to it.
                closure C1(Runtime::IndexVar(0),{r2});
                set_C(r, std::move(C1));
            }

        }

        // 3. Reduction: Operation (includes @, case, +, etc.)
        else
        {
            assert( not has_step1(r) );

            try
            {
                assert(reg_is_unevaluated(r));
                OperationArgs Args(*this, r, true);
                stacked_register_roots roots(*this);
                closure value = reduce_once(Args, roots, [&](use_force_mode mode, int input) {
                    return record_input<false>(Args, mode, incremental_evaluate1(input));
                });
                total_reductions++;

                int s = Args.current_step();
                // If the reduction is unchangeable, replace E with the value.
                if (not s)
                {
                    assert( not reg_has_call(r) );
                    assert( not has_result1(r) );
                    assert( used_regs_for_reg(r).empty() );
                    set_C( r, std::move(value) );
                }
                else
                {
                    total_changeable_reductions++;
                    mark_reg_changeable(r);

                    int r2 = call_target(Args, s, std::move(value));

                    roots.clear();
                    auto [call,result] = incremental_evaluate1(r2);

                    set_call(s, call);

                    prog_steps[r] = s;
                    set_result_for_reg(r);

                    if (not tokens[root_token].children.empty())
                    {
                        int t = tokens[root_token].children[0];
                        tokens[t].vm_result.add_value(r, non_computed_index);
                        tokens[t].vm_step.add_value(r, non_computed_index);
                    }

                    assert(not reg_is_unevaluated(r));
                    return {r, result};
                }
            }
            catch (error_exception& e)
            {
                // Evaluation exceptions are fatal; preserve diagnostics without attempting to
                // reclaim the partially constructed step or resume this interpreter.
                if (log_verbose)
                    annotate_reg_exception(*this, root_token, r, e, true);
                throw;
            }
            catch (myexception& e)
            {
                annotate_reg_exception(*this, root_token, r, e, true);
                throw;
            }
            catch (const std::exception& ee)
            {
                myexception e;
                e<<ee.what();
                annotate_reg_exception(*this, root_token, r, e, true);
                throw e;
            }
        }
    }

    std::cerr<<"incremental_evaluate: unreachable?";
    std::abort();
}

EvalResult reg_heap::incremental_evaluate1_(int r)
{
    assert(regs.is_valid_address(r));
    assert(regs.is_used(r));

#ifndef NDEBUG
    if (reg_has_value(r))
    {
        assert(access_value_for_reg(r).get_code().is_whnf());
        assert(not reg_is_ref_no_force(r));
        assert(not reg_is_unevaluated(r));
    }
    if (unevaluated_reg_is_ref_no_force(r))
        assert(not has_result1(r));
#endif

    if (reg_is_constant(r)) return {r,r};

    else if (reg_is_changeable(r))
        return incremental_evaluate1_changeable_(r);
    else if (unevaluated_reg_is_ref_no_force(r))
    {
        int r2 = closure_at(r).reg_for_ref();
        return incremental_evaluate1(r2);
    }
    else if (reg_is_ref_with_force(r))
        return incremental_evaluate1_ref_with_force_(r);
    else
        return incremental_evaluate1_unevaluated_(r);
}

int reg_heap::inc_count(int r)
{
    assert(reg_is_changeable_or_forcing(r));
    assert(tokens[root_token].children.size() == 1);

    if (not prog_unshare[r].test(unshare_count_bit))
    {
        prog_unshare[r].set(unshare_count_bit);
        int t = tokens[root_token].children[0];
        tokens[t].vm_force_count.add_value(r, prog_force_counts[r]);
    }

    int before = prog_force_counts[r];
    assert(before >= 0);
    prog_force_counts[r]++;
    return before;
}

int reg_heap::dec_count(int r)
{
    assert(reg_is_changeable_or_forcing(r));
    assert(tokens[root_token].children.size() == 1);

    if (not prog_unshare[r].test(unshare_count_bit))
    {
        prog_unshare[r].set(unshare_count_bit);
        int t = tokens[root_token].children[0];
        tokens[t].vm_force_count.add_value(r, prog_force_counts[r]);
    }

    prog_force_counts[r]--;
    int end = prog_force_counts[r];
    assert(end >= 0);
    return end;
}

/// Evaluate r and look through register-reference chains to return the first reg that is NOT a reg reference.
/// The returned reg is guaranteed to be (a) in WHNF (a lambda or constructor) and (b) not a reg reference.
EvalResult reg_heap::incremental_evaluate2(int r, bool do_count)
{
    assert(execution_allowed_at_root());

    EvalResult result;
    {
        evaluation_stack_guard stack_entry(*this, r);
        result = incremental_evaluate2_(r);
        assert(not reg_is_ref_no_force(result.dep_reg));
        assert(not reg_is_unevaluated(result.dep_reg));
        assert(not reg_is_unevaluated(r));
    }

    int r2 = result.dep_reg;
    if (do_count and reg_is_changeable_or_forcing(r2))
        inc_count(r2);
    return result;
}

EvalResult reg_heap::incremental_evaluate2_(int r)
{
    assert(regs.is_valid_address(r));
    assert(regs.is_used(r));

#ifndef NDEBUG
    if (reg_has_value(r))
    {
        assert(access_value_for_reg(r).get_code().is_whnf());
        assert(not reg_is_ref_no_force(r));
        assert(not reg_is_unevaluated(r));
    }
    if (unevaluated_reg_is_ref_no_force(r))
        assert(not has_result1(r));
#endif

    if (reg_is_constant(r))
	return {r,r};
    else if (reg_is_changeable(r))
        return incremental_evaluate2_changeable_(r);
    else if (unevaluated_reg_is_ref_no_force(r))
    {
        int r2 = closure_at(r).reg_for_ref();
        return incremental_evaluate2(r2, false);
    }
    else if (reg_is_ref_with_force(r))
        return incremental_evaluate2_ref_with_force_(r);
    else
        return incremental_evaluate2_unevaluated_(r);

    std::cerr<<"incremental_evaluate2: unreachable?";
    std::abort();
}

EvalResult reg_heap::incremental_evaluate2_unevaluated_(int r)
{
    assert(regs.is_valid_address(r));
    assert(regs.is_used(r));
    assert(reg_is_unevaluated(r));

#ifndef NDEBUG
    if (reg_has_value(r))
    {
        assert(access_value_for_reg(r).get_code().is_whnf());
        assert(not reg_is_ref_no_force(r));
        assert(not reg_is_unevaluated(r));
    }
    if (unevaluated_reg_is_ref_no_force(r))
        assert(not has_result1(r));
#endif

    while (1)
    {
        assert(closure_at(r).has_code());

        /*---------- Below here, there is no call, and no value. ------------*/
        if (closure_at(r).is_reg_ref())
        {
            assert( not reg_is_changeable(r) );

            assert( not has_result1(r) );

            assert( not has_step1(r) );

            int r2 = closure_at(r).reg_for_ref();
            auto [r3, result] = incremental_evaluate2(r2, false);

            // Bypass no-force aliases for either reference representation.
            if (r2 != r3) retarget_reg_ref(r, r3);

            if (regs[r].used_forced_regs.empty())
            {
                mark_reg_ref_no_force(r);
                return {r3,result};
            }

            for(const auto& edge: regs[r].used_forced_regs)
                assert(edge.mode == use_force_mode::force);

	    int r4 = follow_reg_ref(r3);
	    if (r3 != r4) retarget_reg_ref(r, r4);

            assert(closure_at(r).reg_for_ref() == r4);
            assert(not closure_at(r4).is_reg_ref());
	    mark_reg_ref_with_force(r);

            if (not reg_is_constant(r3))
	    {
		int r5 = set_forced_reg(r,r3);

                count_new_force_edge(r3, r5, false);
	    }

            assert(not has_result1(r));
            assert(not prog_unshare[r].test(unshare_result_bit));
            assert(reg_is_evaluated(r));
            return {r, result};
        }

        // Check for WHNF *OR* heap variables
        else if (closure_at(r).get_code().is_whnf())
        {
            if (regs[r].used_forced_regs.empty())
	    {
                mark_reg_constant(r);

		assert( not has_step1(r) );
		assert( not has_result1(r) );
		assert( not reg_is_unevaluated(r) );

		return {r,r};
	    }
	    else
	    {
                for(const auto& edge: regs[r].used_forced_regs)
                    assert(edge.mode == use_force_mode::force);

		// Allocate a new reg
		int r2 = allocate();
		auto creator_step = creator_step_for_reg(r);
		if (creator_step)
		    mark_reg_created_by_step(r2, *creator_step);

		// Copy the constant from r -> r2
		closure C2 = closure_at(r);  // do this after allocation - allocation could modify the environment of C2!
		set_C(r2, std::move(C2));

		// Make the current reg into an index-var that points to it.
		closure C1(Runtime::IndexVar(0),{r2});
		set_C(r, std::move(C1));
	    }
        }

        // 3. Reduction: Operation (includes @, case, +, etc.)
        else
        {
            assert( not has_step2(r) );

            try
            {
                assert(not reg_is_forced(r));
                OperationArgs Args(*this, r, true);
                stacked_register_roots roots(*this);
                closure value = reduce_once(Args, roots, [&](use_force_mode mode, int input) {
                    return record_input<true>(Args, mode, incremental_evaluate2(input, false));
                });
                total_reductions2++;

                int s = Args.current_step();
                // If the reduction is unchangeable, replace E with the value.
                if (not s)
                {
                    assert( not reg_has_call(r) );
                    assert( not has_result1(r) );
                    assert( used_regs_for_reg(r).empty() );
                    set_C( r, std::move(value) );
                }
                else
                {
                    total_changeable_reductions2++;
                    mark_reg_changeable(r);

                    int r2 = call_target(Args, s, std::move(value));

                    roots.clear();
                    auto [call,result] = incremental_evaluate2(r2, true);

                    int t = tokens[root_token].children[0];
                    set_call(s, call);

                    int s_bumped = prog_steps[r];
                    tokens[t].vm_step.add_value(r, s_bumped);
                    if (s_bumped > 0) note_step_not_in_root(s_bumped);
                    prog_steps[r] = s;

                    tokens[t].vm_result.add_value(r, prog_results[r]);
                    set_result_for_reg(r);

                    return {r, result};
                }
            }
            catch (error_exception& e)
            {
                // Evaluation exceptions are fatal; preserve diagnostics without attempting to
                // reclaim the partially constructed step or resume this interpreter.
                if (log_verbose)
                    annotate_reg_exception(*this, root_token, r, e, true);
                throw;
            }
            catch (myexception& e)
            {
                annotate_reg_exception(*this, root_token, r, e, true);
                throw;
            }
            catch (const std::exception& ee)
            {
                myexception e;
                e<<ee.what();
                annotate_reg_exception(*this, root_token, r, e, true);
                throw e;
            }
        }
    }

}

EvalResult reg_heap::incremental_evaluate2_ref_with_force_(int r)
{
    if (not reg_is_forced(r))
	force_reg_no_call(r);

    assert(not has_result1(r));
    assert(not has_result2(r));

    int r2 = closure_at(r).reg_for_ref();

    /*
     * NOTE: If we are going to evaluate the same reg twice, once do_count=true
     *       and once with do_count=false, then we have to do the do_count=true one first.
     *
     *       If we don't, the children will get their counts incremented twice.
     *       This is because incrementing of child counts is done whenever the parent starts
     *         out unforced.
     */

    auto [r3, result3] = incremental_evaluate2(r2, false);

    assert(not reg_is_unevaluated(r));

    return {r, result3};
}

EvalResult reg_heap::incremental_evaluate2_changeable_(int r)
{
    total_changeable_eval2++;

    if (has_result2(r))
    {
        total_changeable_eval_with_result2++;

        if (not reg_is_forced(r))
            force_reg_with_call(r);

        int result = result_for_reg(r);
        return {r, result};
    }

    // If we know what to call, then call it and use it to set the value
    if (has_step2(r))
    {
        int s = step_index_for_reg(r);
        // Even a forced source can have a deferred call. Count its target on demand,
        // after looking through unchangeable redirections.
        bool deferred = prog_unshare[r].test(step_edges_uncounted_bit);
        auto [call, result] = incremental_evaluate2(steps[s].call, deferred or not reg_is_forced(r));
        if (deferred) prog_unshare[r].reset(step_edges_uncounted_bit);

	// If the back-edge has not been set, then we need to update the call to look through
	// ref_no_force and set the back-edge on the first non-reference if it is changeable.
        if (not steps[s].call_edge)
        {
            // This should only ever happen for modifiable values set with set_reg_value( ).
            // In such cases, we need this, because the value we set could evaluate to a register reference.
            // Otherwise, we set the call AFTER we have evaluated to a changeable or a constant.
            clear_call_for_reg(r);
            set_call(s, call);
        }
	else
	    assert(call == call_for_reg(r));

        // I think we can only get get here if
        // (i) the step is valid, but the result is invalid.
        // (ii) there was never a value result here to begin with because the unforgettable step was
        //      backward-shared, but the result was not.
        assert(prog_unshare[r].test(unshare_result_bit) or reg_is_unforgettable(r));

        // If the result has changed, mark it with a bit.
        if (prog_unshare[r].test(unshare_result_bit) and regs_maybe_different_value(prog_results[r],result))
            prog_unshare[r].set(different_result_bit);

        // FIXME: How to avoid resharing results of changed modifiables?  Since the step is not shared, we should not reshare.
        //        Perhaps we could mark modifiables with the different_result bit.
        bool reshare_result = prog_results[r] == result;
        if (not reshare_result)
        {
            int t = tokens[root_token].children[0];
            tokens[t].vm_result.add_value(r, prog_results[r]);
            set_result_for_reg( r );
        }
        prog_unshare[r].reset(unshare_result_bit);

        if (not reg_is_forced(r))
            force_reg_no_call(r);

        total_changeable_eval_with_call2++;
        return {r, result};
    }

    assert( not has_step2(r) );

    // Evaluate the regs from non-changeable reduction steps leading to this changeable step.
    int replayed_prefix = 0;
    bool same_inputs = force_regs_check_same_inputs(r, replayed_prefix);
    if (same_inputs)
    {
        // FIXME -- merge with has_step2( )?

        assert(prog_unshare[r].test(unshare_step_bit));
        assert(prog_unshare[r].test(unshare_result_bit));
        assert(has_step1(r));
        int s = prog_steps[r];
        int r2 = steps[s].call;

        // Validation already restored any removed dependent counts before retaining this step.
        assert(replayed_prefix == steps[s].used_forced_regs.size());

        // Since the call is unchanged, we only need to increment the call count if its been decremented
        auto [call,result] = incremental_evaluate2(r2, prog_unshare[r].test(step_edges_uncounted_bit));

        if (prog_unshare[r].test(unshare_result_bit) and regs_maybe_different_value(prog_results[r],result))
            prog_unshare[r].set(different_result_bit);

        bool reshare_result = prog_results[r] == result;
        if (not reshare_result)
        {
            int t = tokens[root_token].children[0];
            tokens[t].vm_result.add_value(r, prog_results[r]);
            set_result_for_reg(r);
        }

        prog_unshare[r].reset(unshare_result_bit);
        prog_unshare[r].reset(unshare_step_bit);
        prog_unshare[r].reset(step_edges_uncounted_bit);

        return {r, result};
    }

    int s = get_shared_step(r);
    try
    {
        OperationArgs Args(*this, r, true, s);
        stacked_register_roots roots(*this);
        // The fixed edges were evaluated above, even when a USE changed its result.
        closure value = reduce_once(Args, roots, [this](use_force_mode, int input) {
            return replayed_input_value(*this, input);
        });
        total_reductions2++;
        total_changeable_reductions2++;

        int r2 = call_target(Args, s, std::move(value));

        roots.clear();
        auto [call,result] = incremental_evaluate2(r2, true);

        int t = tokens[root_token].children[0];
        set_call(s, call);

        int s_bumped = prog_steps[r];
        tokens[t].vm_step.add_value(r, s_bumped);
        if (s_bumped > 0) note_step_not_in_root(s_bumped);
        prog_steps[r] = s;

        if (prog_unshare[r].test(unshare_result_bit) and regs_maybe_different_value(prog_results[r], result))
            prog_unshare[r].set(different_result_bit);

        tokens[t].vm_result.add_value(r, prog_results[r]);
        set_result_for_reg(r);

        prog_unshare[r].reset(unshare_result_bit);
        prog_unshare[r].reset(unshare_step_bit);
        prog_unshare[r].reset(step_edges_uncounted_bit);

        return {r, result};
    }
    catch (error_exception& e)
    {
        // Evaluation exceptions are fatal; annotate the original failure without attempting to
        // reclaim a partially constructed changeable step from an interpreter that cannot resume.
        if (log_verbose)
            annotate_reg_exception(*this, root_token, r, e, true);
        throw;
    }
    catch (myexception& e)
    {
        annotate_reg_exception(*this, root_token, r, e, true);
        throw;
    }
    catch (const std::exception& ee)
    {
        myexception e;
        e<<ee.what();
        annotate_reg_exception(*this, root_token, r, e, true);
        throw e;
    }

    std::abort();
}

int reg_heap::incremental_evaluate_unchangeable(int r)
{
    int result;
    {
        evaluation_stack_guard stack_entry(*this, r);
        result = incremental_evaluate_unchangeable_(r);
    }

    return result;
}

int reg_heap::incremental_evaluate_unchangeable_(int r)
{
    assert(regs.is_valid_address(r));
    assert(regs.is_used(r));

#ifndef NDEBUG
    assert(closure_at(r).has_code());
#endif

    while (1)
    {
        assert(closure_at(r).has_code());

        if (reg_is_constant(r) or reg_is_changeable_or_forcing(r))
            break;

        else if (unevaluated_reg_is_ref_no_force(r))
        {
            int r2 = closure_at(r).reg_for_ref();
            return incremental_evaluate_unchangeable(r2);
        }
        else
            assert(reg_is_unevaluated(r));

        /*---------- Below here, there is no call, and no value. ------------*/
        if (closure_at(r).is_reg_ref())
        {
            mark_reg_ref_no_force(r);

            bool was_index_var = is_index_var_code(closure_at(r));
            int r2 = closure_at(r).reg_for_ref();

            int r3 = incremental_evaluate_unchangeable( r2 );

            // If we point to r3 through an intermediate index_var chain, then change us to point to the end.
            if (was_index_var and r3 != r2)
                set_C(r, closure(Runtime::IndexVar(0),{r3}));

            return r3;
        }

        // Check for WHNF *OR* heap variables
        else if (closure_at(r).get_code().is_whnf())
            mark_reg_constant(r);

        // 3. Reduction: Operation (includes @, case, +, etc.)
        else
        {
            // Although the reg itself is not a modifiable, it will stay changeable if it ever computes a changeable value.
            // Therefore, we cannot do "assert(not result_for_reg(t,r).changeable);" here.

#if defined(DEBUG_MACHINE) && DEBUG_MACHINE>2
            string SS = "";
            SS = compact_graph_expression(*this, r, get_identifiers()).print();
            string SSS = untranslate_vars(deindexify(closure_at(r)),
                                          get_identifiers()).print();
            if (log_verbose >= 3)
                write_dot_graph(*this);
#endif

            try
            {
                OperationArgs Args(*this, r, false);
                stacked_register_roots roots(*this);
                // Partial evaluation stops at the first input that needs a context.
                closure value = reduce_once(Args, roots, [this](use_force_mode, int input) {
                    int result = incremental_evaluate_unchangeable(input);
                    if (reg_is_changeable_or_forcing(result) or reg_is_unevaluated(result))
                        throw no_context();
                    return result;
                });
                total_reductions++;
        
                set_C(r, std::move(value) );
            }
            catch (no_context&)
            {
                return r;
            }
            catch (error_exception& e)
            {
                throw;
            }
            catch (myexception& e)
            {
                annotate_reg_exception(*this, root_token, r, e, false);
                throw;
            }
            catch (const std::exception& ee)
            {
                myexception e;
                e<<ee.what();
                annotate_reg_exception(*this, root_token, r, e, false);
                throw e;
            }

#if defined(DEBUG_MACHINE) && DEBUG_MACHINE > 2
            //      std::cerr<<"   + recomputing "<<SS<<"\n\n";
            std::cerr<<"   + Executing statement: "<<SS<<"\n\n";
#endif
        }
    }

    return r;
}
