#ifndef BUILTINS_VECTOR_H
#define BUILTINS_VECTOR_H

#include <limits>
#include "computation/closure.hh"
#include "computation/machine/value-args.hh"
#include "util/myexception.hh"

// Validate a boxed Data.Vector closure and expose its lazy element registers
// without making separately loaded builtin modules share a helper symbol.
inline const closure::Env_t& boxed_vector_element_regs(const closure& value)
{
    auto app = value.get_code().to<Runtime::ConstructorApp>();
    if (not app or app->head.name() != "Vector")
        throw myexception()<<"Expression is not a boxed Vector: "
                           <<value.get_code().print();
    auto size = app->args.size();
    if (size > static_cast<std::size_t>(std::numeric_limits<int>::max()) or
        app->head.n_args() != static_cast<int>(size) or
        value.Env.size() != size)
        throw myexception()<<"Malformed boxed Vector representation with "
                           <<app->head.n_args()<<" declared fields, "
                           <<size<<" constructor fields, and "
                           <<value.Env.size()<<" environment registers";
    return value.Env;
}

// Lists and IntMaps select the element registers. A change in one element can
// then rebuild the vector without repeating the traversal that selected them.
inline closure use_regs_to_make_vector(closure::Env_t entries)
{
    // The USE block supplies one evaluated element per slot, in vector order.
    static const object_ptr<const Operation> pack = new Operation(
        [](const ValueArgs& args) -> closure
        {
            object_ptr<R::RVector> values(new R::RVector);
            values->reserve(args.n_args());
            for (int i = 0; i < args.n_args(); ++i)
                values->push_back(args.value(i));
            return values;
        }, "Vector:packValues");
    return make_use_force_block(std::move(entries), use_force_mode::use, pack);
}

#endif
