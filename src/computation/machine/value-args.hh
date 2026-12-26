#ifndef MACHINE_VALUE_ARGS_HH
#define MACHINE_VALUE_ARGS_HH

#include "computation/machine/args.hh"

// The interpreter has completed all demands before calling a vcall operation.
// Allocation can move the register pool and GC can shorten references in the
// environment. Borrow a closure or its code only until the next allocation.
class ValueArgs
{
    OperationArgs& reduction;
    const Runtime::OperationApp& app;
    std::size_t first, count;

    // The block's rooted inputs occupy the same positions even if the stack grows.
    std::span<const int> bindings() const
    {
        return std::span<const int>(reduction.memory().stack).subspan(first, count);
    }

public:
    // Each U or F slot names one of the block's fresh binders. The remaining indices
    // and direct references may be lazy, even if their registers happen to be in WHNF.
    int value_reg(int slot) const
    {
        int i = app.args[slot].as<Runtime::IndexVar>().index;
        int r = lookup_in_env(bindings(), i);
        assert(reduction.memory()[r].get_code().is_whnf());
        return r;
    }

    ValueArgs(OperationArgs& args, const Runtime::OperationApp& op, std::size_t n = 0)
        :reduction(args), app(op), first(args.memory().stack.size() - n), count(n) {}

    int n_args() const { return static_cast<int>(app.args.size()); }

    // An effect can refer to the original variable even though the block binds its
    // value. Input order is binder order, and de Bruijn indices count from the end.
    int source_reg(int slot) const
    {
        auto i = app.args[slot].as<R::IndexVar>().index;
        assert(i < count);
        const auto& block = reduction.current_expression().as<R::UseForceBlock>();
        return reg_for_ref(reduction.current_environment(), block.inputs[count-1-i].second);
    }

    // A USE can outlive the step that supplied its Int. regs_maybe_different_value
    // permits reuse across equal Ints in different registers, so retain an owned copy
    // in that case. A FORCE never justifies retaining the value it observes.
    int retain_used_value(int slot) const
    {
        int r = value_reg(slot);
        const auto& code = reduction.memory()[r].get_code();
        if (code.is_int() and reduction.memory().reg_is_contingent(r))
            return allocate(code);
        return r;
    }

    // Some constructors already hold WHNF registers in their fields, e.g. the tail of consRef.
    const closure& value_at(int r) const
    {
        const auto& c = reduction.memory()[r];
        assert(c.get_code().is_whnf());
        return c;
    }

    const closure& value_closure(int slot) const { return value_at(value_reg(slot)); }
    const Runtime::Exp& value(int slot) const { return value_closure(slot).get_code(); }

    // R slots name the original registers. U and F slots name the values instead.
    // A generated operation can accept a mixture, e.g. lazy fields and copied values.
    int reg_for_slot(int slot) const
    {
        return reg_for_ref(extend(reduction.current_environment(), bindings()), app.args[slot]);
    }

    reg_heap& memory() const { return reduction.memory(); }

    bool evaluate_changeables() const { return reduction.evaluate_changeables(); }
    void make_changeable() const { reduction.make_changeable(); }

    // An effect registers itself with the current step and returns its own reference.
    closure register_effect(int r) const
    {
        return reduction.register_effect(r);
    }

    // As for LET, new registers stay rooted until the reduction installs its result.
    int allocate_non_contingent_reg() const { return reduction.allocate_non_contingent_reg(); }
    int allocate_reg() const { return reduction.allocate_reg(); }
    int allocate(closure&& c) const { return reduction.allocate(std::move(c)); }
};

// The caller has determined which registers to demand. Returning a block gives
// them fixed edges in a child if the selection can change. The environment and
// the new binders have the same order, hence the same de Bruijn indices.
inline closure make_use_force_block(closure::Env_t entries, use_force_mode mode,
                                    const object_ptr<const Operation>& operation)
{
    R::OperationApp body(operation);
    if (entries.empty())
        return closure(std::move(body));

    R::UseForceBlock block;
    block.inputs.reserve(entries.size());
    body.args.reserve(entries.size());
    for (int i = checked_cpp_int(entries.size()); i > 0; --i)
    {
        block.inputs.emplace_back(mode, R::IndexVar(i-1));
        body.args.emplace_back(R::IndexVar(i-1));
    }
    block.body = std::move(body);
    closure result(std::move(block));
    result.Env = std::move(entries);
    return result;
}

// FORCE all supplied registers and discard the results, as for seq.
inline closure force_regs_return_unit(closure::Env_t entries)
{
    static const object_ptr<const Operation> unit = new Operation(
        [](const ValueArgs&) { return closure(R::ConstructorApp("()", 0, {})); }, "returnUnit");
    return make_use_force_block(std::move(entries), use_force_mode::force, unit);
}

#endif
