#ifndef BUILTINS_HASKELL_LIST_INPUT_HH
#define BUILTINS_HASKELL_LIST_INPUT_HH

#include <algorithm>

#include "computation/machine/value-args.hh"

// The Haskell fold links each new cell to the WHNF of the previous cell. Recover
// the original order without evaluating any registers. Heads can still be lazy.
inline closure::Env_t read_reversed_list(const ValueArgs& args, int slot)
{
    closure::Env_t elements;
    auto cell = &args.value_closure(slot);
    while (cell->n_constructor_slots())
    {
        elements.push_back(cell->reg_for_constructor_slot(0));
        cell = &args.value_at(cell->reg_for_constructor_slot(1));
    }
    std::reverse(elements.begin(), elements.end());
    return elements;
}

#endif
