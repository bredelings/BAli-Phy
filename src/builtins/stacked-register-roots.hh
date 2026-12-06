#ifndef BUILTINS_STACKED_REGISTER_ROOTS_HH
#define BUILTINS_STACKED_REGISTER_ROOTS_HH

#include <cstddef>
#include "computation/machine/args.hh"

// Keep registers discovered by a native operation rooted while it builds its result.
class stacked_register_roots
{
    OperationArgs& args_;
    std::size_t count_ = 0;

public:
    explicit stacked_register_roots(OperationArgs& args): args_(args) {}
    stacked_register_roots(const stacked_register_roots&) = delete;
    stacked_register_roots& operator=(const stacked_register_roots&) = delete;

    // Push one discovered register onto the evaluator's GC-root stack.
    void add(int reg)
    {
        args_.stack_push(reg);
        count_++;
    }

    // Remove the temporary roots in stack order on normal and exceptional
    // exits; all nested evaluator stack entries have already been removed.
    ~stacked_register_roots()
    {
        while(count_ > 0)
        {
            args_.stack_pop();
            count_--;
        }
    }
};

#endif
