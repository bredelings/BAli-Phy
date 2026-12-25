#include "computation/object.hh"
#include "computation/closure.hh"
#include "computation/operation.hh"
#include "computation/preprocess.hh"
#include "util/string/join.hh" // for join( )
#include <utility>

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

int closure::reg_for_constructor_slot(int i) const
{
    return ::reg_for_ref(Env, constructor_slot_ref(i));
}
