#ifndef STACKED_REGISTER_ROOTS_HH
#define STACKED_REGISTER_ROOTS_HH

#include <cstddef>
#include "computation/machine/graph_register.hh"

// Keep registers discovered during a reduction rooted while it builds its result.
class stacked_register_roots
{
    reg_heap& memory_;
    std::size_t count_ = 0;

public:
    explicit stacked_register_roots(reg_heap& memory): memory_(memory) {}
    stacked_register_roots(const stacked_register_roots&) = delete;
    stacked_register_roots& operator=(const stacked_register_roots&) = delete;

    // Push one discovered register onto the evaluator's GC-root stack.
    void add(int reg)
    {
        memory_.stack_push(reg);
        count_++;
    }

    // Remove the temporary roots in stack order on normal and exceptional
    // exits; all nested evaluator stack entries have already been removed.
    ~stacked_register_roots()
    {
        while(count_ > 0)
        {
            memory_.stack_pop();
            count_--;
        }
    }
};

#endif
