#include "args.hh"
#include "graph_register.hh"

// Re-execution already has a new step. On first entry, allocations inherit the
// owner of the current register until a USE or an effect needs its own step.
OperationArgs::OperationArgs(reg_heap& m, int r_, bool changeable, int s)
    :M(m), r(r_), changeable_context(changeable),
     creator_step(s ? std::optional<int>(s) : m.creator_step_for_reg(r)), step(s)
{
}

// A changeable reduction needs exactly one step, whichever demand creates it.
void OperationArgs::make_changeable()
{
    if (not changeable_context) throw no_context();
    if (step) return;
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

int OperationArgs::allocate_non_contingent_reg()
{
    n_allocated++;
    return M.push_temp_head();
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
