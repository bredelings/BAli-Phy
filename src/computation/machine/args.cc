#include "args.hh"
#include "graph_register.hh"
#include "effect.hh"

using std::optional;

#ifdef DEBUG_DEPENDENT_REPLAY
// Save a position rather than a reference: nested evaluation can move the step pool.
int OperationArgs::begin_dependent_demand() const
{
    assert(creator_step);
    return M.steps[*creator_step].used_forced_regs.size();
}

// Record which requests produced edges, including constant requests and USEs recorded as FORCEs.
void OperationArgs::end_dependent_demand(use_force_mode mode, int begin)
{
    auto& step = M.steps[*creator_step];
    int end = step.used_forced_regs.size();
    if (end != begin and end != begin + 1)
        throw myexception() << "dependent request created multiple edges: source=" << r
                            << " begin=" << begin << " end=" << end;
    step.dependent_observations.push_back({mode, end == begin ? -1 : begin});
}
#endif

int OperationArgs::reg_for_slot(int slot) const
{
    return reg_for_ref(current_environment(), slot_ref(slot));
}

const Runtime::Exp& OperationArgs::slot_ref(int slot_index) const
{
    return current_expression().operation_arg(slot_index);
}

const closure& OperationArgs::evaluate_reg_to_closure(int r2)
{
    int r3 = evaluate_reg_use(r2);
    assert(evaluate_changeables() or M.reg_is_constant(r3));
    return M[r3];
}

const closure& OperationArgs::evaluate_reg_to_closure_(int r2)
{
    int r3 = evaluate_reg_force(r2);
    assert(evaluate_changeables() or M.reg_is_constant(r3));
    return M[r3];
}

closure OperationArgs::evaluate_code_to_closure(const Runtime::Exp& E)
{
    if (auto r = reg_for_code(E))
        return evaluate_reg_to_closure(*r);
    else
        return E;
}

optional<int> OperationArgs::evaluate_code_force(const Runtime::Exp& E)
{
    if (auto r = reg_for_code(E))
        return evaluate_reg_force(*r);
    else
        return {};
}

int OperationArgs::evaluate_slot_force(int slot)
{
    return evaluate_reg_force(reg_for_slot(slot));
}

int OperationArgs::evaluate_slot_use(int slot)
{
    return evaluate_reg_use(reg_for_slot(slot));
}

// Evaluate a fixed slot USE and retain whether its resolved dependency can change.
UseWithContingency OperationArgs::evaluate_slot_use_with_contingency(int slot)
{
    return evaluate_reg_use_with_contingency(reg_for_slot(slot));
}

Runtime::Exp OperationArgs::evaluate_slot_to_value(int slot)
{
    const auto& E = slot_ref(slot);
    if (auto r = reg_for_code(E))
    {
        const closure& result = evaluate_reg_to_closure(*r);
#ifndef NDEBUG
        if (result.get_code().to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<result.get_code().print();
#endif
        return result.get_code();
    }
    else
    {
#ifndef NDEBUG
        if (E.to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<E.print();
#endif
        return E;
    }
}

// Evaluate a slot once and return its value with the fixed USE's output contingency.
ValueWithContingency OperationArgs::evaluate_slot_to_value_with_contingency(int slot)
{
    const auto& E = slot_ref(slot);
    if (auto r1 = reg_for_code(E))
    {
        auto [r2, contingency] = evaluate_reg_use_with_contingency(*r1);
        assert(evaluate_changeables() or M.reg_is_constant(r2));
        const closure& result = M[r2];
#ifndef NDEBUG
        if (result.get_code().to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<result.get_code().print();
#endif
        return {result.get_code(), contingency};
    }
    else
    {
#ifndef NDEBUG
        if (E.to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<E.print();
#endif
        return {E, EdgeContingency::fixed};
    }
}

Runtime::Exp OperationArgs::evaluate_slot_to_value_(int slot)
{
    const auto& E = slot_ref(slot);
    if (auto r = reg_for_code(E))
    {
        const closure& result = evaluate_reg_to_closure_(*r);
#ifndef NDEBUG
        if (result.get_code().to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<result.get_code().print();
#endif
        return result.get_code();
    }
    else
    {
#ifndef NDEBUG
        if (E.to<Runtime::Lambda>())
            throw myexception()<<"Evaluating lambda as object: "<<E.print();
#endif
        return E;
    }
}

int OperationArgs::evaluate_reg_unchangeable(int r)
{
    return M.incremental_evaluate_unchangeable(r);
}

int OperationArgs::evaluate_slot_unchangeable(int slot)
{
    return evaluate_reg_unchangeable(reg_for_slot(slot));
}

int OperationArgs::allocate(closure&& C)
{
    int r = allocate_reg();
    M.set_C(r, std::move(C));
    return r;
}

int OperationArgs::allocate_reg()
{
    n_allocated++;
    int r = M.push_temp_head();
    if (creator_step)
	M.mark_reg_created_by_step(r, *creator_step);
    return r;
}

int OperationArgs::allocate_non_contingent(closure&& C)
{
    int r = allocate_non_contingent_reg();
    M.set_C(r, std::move(C));
    return r;
}

int OperationArgs::allocate_non_contingent_reg()
{
    n_allocated++;
    return M.push_temp_head();
}

// A re-execution starts with its own step. Earlier allocations on first entry
// keep their inherited owner when the reduction becomes changeable.
OperationArgs::OperationArgs(reg_heap& m, int r_, int s)
    :M(m), r(r_), creator_step(s ? optional<int>(s) : m.creator_step_for_reg(r)), step(s)
{ }

// The first demand or effect that makes the reduction changeable creates its step.
void OperationArgs::make_changeable()
{
    if (step) return;
    if (not evaluate_changeables()) throw no_context();
    step = M.get_shared_step(r);
    creator_step = step;
}

// The effect is the step's call target. Register it before continuing with the call.
closure OperationArgs::register_effect(int r_effect)
{
    // If we unreference regs that evaluate to a variable, then we unreference p->let q=2 in q
    // and point references to q instead of p.  But then it would not be true that a variable can
    // only be referenced if the slot that created it is still referenced.
    make_changeable();
    M.mark_step_with_effect(step);
    M.set_call(step, r_effect, true);
    M._register_effect_at_reg(r_effect, step);
    return {Runtime::IndexVar(0), {r_effect}};
}

OperationArgs::~OperationArgs()
{
    for(int i=0;i<n_allocated;i++)
	M.pop_temp_head();
}

Runtime::Exp get_arg(std::vector<Runtime::Exp>& args)
{
    auto arg = std::move(args.back());
    args.pop_back();
    return arg;
}
