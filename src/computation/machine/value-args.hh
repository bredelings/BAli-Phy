#ifndef MACHINE_VALUE_ARGS_HH
#define MACHINE_VALUE_ARGS_HH

#include "computation/machine/graph_register.hh"

// The interpreter has completed all demands before calling a vcall operation. The
// operation can borrow its operands until it returns, without reentering the machine.
class ValueArgs
{
    const reg_heap& heap;
    const Runtime::OperationApp& app;
    BlockEnvironment env;

public:
    ValueArgs(const reg_heap& m, const Runtime::OperationApp& op, BlockEnvironment e)
        :heap(m), app(op), env(e) {}

    // Each U or F slot names one of the block's fresh binders. The remaining indices
    // and direct references may be lazy, even if their registers happen to be in WHNF.
    int value_reg(int slot) const
    {
        int i = app.args[slot].as<Runtime::IndexVar>().index;
        int r = lookup_in_env(env.bindings, i);
        assert(heap[r].get_code().is_whnf());
        return r;
    }

    const closure& value_closure(int slot) const { return heap[value_reg(slot)]; }
    const Runtime::Exp& value(int slot) const { return value_closure(slot).get_code(); }

    // An R slot still points into the enclosing environment or to a pinned register.
    int reg_for_slot(int slot) const
    {
        const auto& arg = app.args[slot];
        assert(not arg.is<Runtime::IndexVar>() or arg.as<Runtime::IndexVar>().index >= env.bindings.size());
        return reg_for_ref(env, arg);
    }
};

#endif
