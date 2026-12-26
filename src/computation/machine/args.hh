#ifndef MACHINE_OPERATION_ARGS_HH
#define MACHINE_OPERATION_ARGS_HH

#include <optional>
#include "computation/closure.hh"
#include "computation/machine/graph_register.hh"

// State shared by operations in one reduction. The interpreter supplies the
// inputs. Allocations are rooted until the result has been installed.
class OperationArgs
{
    reg_heap& M;
    const int r;
    const bool changeable_context;
    int n_allocated = 0;
    std::optional<int> creator_step;
    int step;

public:
    OperationArgs(reg_heap&, int r, bool changeable, int step = 0);
    OperationArgs(const OperationArgs&) = delete;
    OperationArgs& operator=(const OperationArgs&) = delete;
    ~OperationArgs();

    reg_heap& memory() { return M; }
    const reg_heap& memory() const { return M; }
    int current_reg() const { return r; }
    int current_step() const { return step; }

    // Register allocation can move the heap. Reacquire these references after allocation
    // or nested evaluation, which can also cause GC to update the environment.
    const Runtime::Exp& current_expression() const { return M.closure_at(r).get_code(); }
    const closure::Env_t& current_environment() const { return M.closure_at(r).Env; }

    bool evaluate_changeables() const { return changeable_context; }
    void make_changeable();
    closure register_effect(int r_effect);

    int n_args() const { return current_expression().num_operation_args(); }
    int reg_for_slot(int slot) const
    {
        return reg_for_ref(current_environment(), current_expression().operation_arg(slot));
    }

    int allocate(closure&&);
    int allocate_reg();
    int allocate_non_contingent_reg();
};

Runtime::Exp get_arg(std::vector<Runtime::Exp>& args);

#endif
