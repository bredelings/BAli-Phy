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

int closure::reg_for_function_arg(int i) const
{
    return ::reg_for_ref(Env, function_arg_ref(i));
}

int closure::reg_for_constructor_slot(int i) const
{
    return ::reg_for_ref(Env, constructor_slot_ref(i));
}

// Builds a closure for the body using the selected entries from Env.
closure get_trimmed(const Runtime::TrimmedExp& code, const closure::Env_t& Env)
{
    closure::Env_t trimmed_env;
    trimmed_env.reserve(code.indices.size());

    // Runtime environments store the newest variable first.
    for(int index: code.indices | views::reverse)
        trimmed_env.push_back(lookup_in_env(Env, index));

    return closure(code.body, trimmed_env);
}
