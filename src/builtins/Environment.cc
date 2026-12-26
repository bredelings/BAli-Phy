#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"
#include "computation/machine/error_exception.hh"
#include "computation/machine/requested_exit.hh"
#include "util/myexception.hh"
#include "computation/machine/graph_register.hh"
#include "util/rng.hh"
#include "probability/choose.hh"
#include "util/log-level.hh"
#include <cstdlib> // for getenv

using namespace std;

extern "C" closure builtin_function_getArgsRaw(OperationArgs& Args)
{
    reg_heap& M = Args.memory();

    R::RVector V;
    for(const auto& arg: M.args)
        V.push_back(arg);

    return V;
}

extern "C" closure builtin_function_getEnvRaw(OperationArgs& Args)
{
    auto x = Args.evaluate_slot_to_value(0).as_string();
    const char* value = getenv(x.c_str());
    if (not value)
        throw error_exception("Environment variable '" + x + "' is not defined");

    return std::string(value);
}

extern "C" closure value_function_lookupEnvRaw(const ValueArgs& args)
{
    auto name = args.value(0).as_string();
    const char* value = getenv(name.c_str());
    if (value)
        return R::RMaybe(std::string(value));
    else
        return R::RMaybe();
}

extern "C" closure builtin_function_getProgNameRaw(OperationArgs& Args)
{
    return Args.memory().prog_name;
}

extern "C" closure value_function_getVerbosity(const ValueArgs&)
{
    return log_verbose;
}

// Unwind to the top-level runner so the machine can finish cleaning up on exit.
extern "C" closure builtin_function_exitWithRaw(OperationArgs& Args)
{
    throw requested_exit{Args.evaluate_slot_to_value(0).as_cpp_int()};
}
