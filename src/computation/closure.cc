#include "computation/object.hh"
#include "computation/closure.hh"
#include "computation/operation.hh"
#include "computation/preprocess.hh"
#include "util/string/join.hh" // for join( )
#include <ranges>
#include <utility>

namespace views = std::views;

using std::vector;
using std::string;

void closure::set_code(Runtime::Exp c)
{
    code = std::move(c);
}

void closure::clear()
{
    code.clear();
    Env.clear();
}

string closure::print() const
{
    string result = deindexify(*this).print();
    if (Env.size())
	result += " {" + join(Env,", ") + "}";
    return result;
}

Runtime::Exp closure::constructor_slot(int i) const
{
    return slot_for_code(constructor_slot_ref(i));
}

int closure::reg_for_constructor_slot(int i) const
{
    return ::reg_for_ref(Env, constructor_slot_ref(i));
}

// Build the body closure as if bindings had been appended to Env. The newest binding
// has index zero, so the indices into Env are shifted by the number of bindings.
closure get_trimmed(const Runtime::TrimmedExp& code, const closure::Env_t& Env,
                    const closure::Env_t& bindings)
{
    int n_bindings = bindings.size();
    closure::Env_t trimmed_env;
    trimmed_env.reserve(code.indices.size());

    // The indices are increasing, but the environment stores the newest variable last.
    for(int index: code.indices | views::reverse)
    {
        int reg = index < n_bindings ? lookup_in_env(bindings, index)
                                     : lookup_in_env(Env, index - n_bindings);
        trimmed_env.push_back(reg);
    }

    return closure(code.body, trimmed_env);
}
