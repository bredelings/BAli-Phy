#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/args.hh"
#include "computation/machine/value-args.hh"
#include "computation/operations.hh"
#include "util/string/convert.hh"
#include "util/string/format-double.hh"
#include "computation/machine/graph_register.hh"
#include "computation/machine/gcobject.hh"
#include "computation/haskell/Integer.hh"
#include "computation/runtime/ast.hh"

#include <cerrno>
#include <cctype>
#include <cmath>
#include <cstdlib>
#include <limits>

using boost::dynamic_pointer_cast;
using std::string;
using std::vector;

//*****************************************************//
// Convert the rounded Double directly in range. Outside it, preserve the low bits of the
// mathematical integer without an out-of-range floating-to-integral cast.
static haskell_int double_to_int(double x)
{
    if (x >= -0x1p63 and x < 0x1p63) return static_cast<haskell_int>(x);
    return std::isfinite(x) ? integer_to_int(integer(x)) : 0;
}

extern "C" R::Exp simple_function_truncate(vector<R::Exp>& args)
{
    double x = get_arg(args).as_double();

    return double_to_int(std::trunc(x));
}

extern "C" R::Exp simple_function_ceiling(vector<R::Exp>& args)
{
    double x = get_arg(args).as_double();

    return double_to_int(std::ceil(x));
}

extern "C" R::Exp simple_function_floor(vector<R::Exp>& args)
{
    double x = get_arg(args).as_double();

    return double_to_int(std::floor(x));
}


extern "C" R::Exp simple_function_round(vector<R::Exp>& args)
{
    double x = get_arg(args).as_double();

    return double_to_int(std::rint(x));
}

extern "C" R::Exp simple_function_doubleToInt(vector<R::Exp>& args)
{
    double x = get_arg(args).as_double();
    return double_to_int(x);
}

extern "C" R::Exp simple_function_divide_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();
    auto y = get_arg(args).as_double();

    return x / y;
}

extern "C" R::Exp simple_function_divide_logdouble(vector<R::Exp>& args)
{
    auto x = get_arg(args);
    auto y = get_arg(args);

    return x.as_log_double() / y.as_log_double();
}

extern "C" R::Exp simple_function_recip_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();

    return 1.0/x;
}

extern "C" R::Exp simple_function_recip_logdouble(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_log_double();
    x.log() = -x.log();

    return x;
}

// Also see function `div_t div(int,int)` in stdlib.h

// Give a nonzero remainder the divisor's sign, as required by Haskell mod.
template <typename T>
T mod(T x, T y)
{
    T z = x % y;
    if (z != 0 and ((z < 0) != (y < 0)))
	z += y;
    return z;
}

// Adjust C++'s truncating quotient when mathematical floor is one lower.
template <typename T>
T div(T x, T y)
{
    T q = x / y;
    T r = x % y;
    if (r != 0 and ((r < 0) != (y < 0)))
        q -= 1;
    return q;
}

// I think actually Char is a unicode character, not a 1-byte object.


// x `div` y should round towards -infinity
// Also, supposedly (x `div` y)*y + (x `mod` y) == x
// Therefore, (x `div` y) = (x - (x `mod` y))/y
extern "C" R::Exp simple_function_div_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();
  
    if (y == 0) throw myexception()<<"divide by zero";
    if (y == -1 and x == std::numeric_limits<haskell_int>::min()) throw myexception()<<"arithmetic overflow";
    return div<haskell_int>(x,y);
}

extern "C" R::Exp simple_function_mod_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();
  
    if (y == 0) throw myexception()<<"divide by zero";
    if (y == -1) return 0;
    return mod(x,y);
}

// x `quot` y should round towards zero.
// Therefore we use C integer division, which rounds towards 0.
extern "C" R::Exp simple_function_quot_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();
  
    if (y == 0) throw myexception()<<"divide by zero";
    if (y == -1 and x == std::numeric_limits<haskell_int>::min()) throw myexception()<<"arithmetic overflow";
    return x / y;
}

extern "C" R::Exp simple_function_rem_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();
  
    if (y == 0) throw myexception()<<"divide by zero";
    if (y == -1) return 0;
    return x % y;
}


// x `div` y should round towards -infinity
// Also, supposedly (x `div` y)*y + (x `mod` y) == x
// Therefore, (x `div` y) = (x - (x `mod` y))/y
extern "C" R::Exp simple_function_div_integer(vector<R::Exp>& args)
{
    using boost::dynamic_pointer_cast;

    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();
  
    return div(x,y);
}

extern "C" R::Exp simple_function_mod_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();
  
    return mod(x,y);
}

// x `quot` y should round towards zero.
// Therefore we use C integer division, which rounds towards 0.
extern "C" R::Exp simple_function_quot_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();

    return integer(x / y);
}

extern "C" R::Exp simple_function_rem_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();
  
    return integer(x % y);
}

extern "C" R::Exp simple_function_increment_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();

    return static_cast<haskell_int>(std::uint64_t(x) + 1);
}


extern "C" R::Exp simple_function_equals_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();

    return x == y;
}

extern "C" R::Exp simple_function_equals_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();

    return x == y;
}

extern "C" R::Exp simple_function_equals_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();
    auto y = get_arg(args).as_double();

    return x == y;
}

extern "C" R::Exp simple_function_equals_log_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_log_double();
    auto y = get_arg(args).as_log_double();

    return x == y;
}

extern "C" R::Exp simple_function_equals_char(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_char();
    auto y = get_arg(args).as_char();

    return x == y;
}

enum Ordering {LT=4,GT=5,EQ=6,DontKnow=7};

template <typename T>
Ordering compare(const T& x, const T& y)
{
    if (x < y) return Ordering::LT;
    if (x > y) return Ordering::GT;
    return Ordering::EQ;
}

extern "C" R::Exp simple_function_compare_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();

    if (x < y)
        return 0;
    else if (x == y)
        return 1;
    else if (x > y)
        return 2;
    else
        std::abort();
}

extern "C" R::Exp simple_function_compare_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();
    auto y = get_arg(args).as_double();

    if (x < y)
        return 0;
    else if (x == y)
        return 1;
    else if (x > y)
        return 2;
    else
        std::abort();
}

extern "C" R::Exp simple_function_compare_char(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_char();
    auto y = get_arg(args).as_char();

    if (x < y)
        return 0;
    else if (x == y)
        return 1;
    else if (x > y)
        return 2;
    else
        std::abort();
}

extern "C" R::Exp simple_function_lessthan_char(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_char();
    auto y = get_arg(args).as_char();

    return x < y;
}

extern "C" R::Exp simple_function_lessthan_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();
    auto y = get_arg(args).as_int();

    return x < y;
}

extern "C" R::Exp simple_function_lessthan_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();
    integer y = get_arg(args).as_integer();

    return x < y;
}

extern "C" R::Exp simple_function_lessthan_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();
    auto y = get_arg(args).as_double();

    return x < y;
}

extern "C" R::Exp simple_function_lessthan_log_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_log_double();
    auto y = get_arg(args).as_log_double();

    return x < y;
}

extern "C" R::Exp simple_function_doubleToLogDouble(vector<R::Exp>& args)
{
    double d = get_arg(args).as_double();
    return log_double_t(d);
}

extern "C" R::Exp simple_function_show_int(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_int();

    return std::to_string(x);
}

extern "C" R::Exp simple_function_show_integer(vector<R::Exp>& args)
{
    integer x = get_arg(args).as_integer();

    return x.str();
}

extern "C" R::Exp simple_function_show_double(vector<R::Exp>& args)
{
    auto x = get_arg(args).as_double();

    return format_double(x);
}

extern "C" R::Exp simple_function_show(vector<R::Exp>& args)
{
    auto x = get_arg(args);
  
    return x.print();
}

#include "computation/machine/error_exception.hh"

extern "C" closure value_function_error(const ValueArgs& args)
{
    string message = args.value(0).as_string();
  
    throw error_exception(message);
}

extern "C" R::Exp simple_function_read_int(vector<R::Exp>& args)
{
    string s = get_arg(args).as_string();

    if (auto i = can_be_converted_to<haskell_int>(s))
	return *i;
    else
	throw myexception()<<"Cannot convert string '"<<s<<"' to int!";
}

extern "C" R::Exp simple_function_read_double(vector<R::Exp>& args)
{
    string s = get_arg(args).as_string();

    if (auto d = can_be_converted_to<double>(s))
	return *d;
    else
	throw myexception()<<"Cannot convert string '"<<s<<"' to double!";
}

extern "C" R::Exp simple_function_read_int_at(vector<R::Exp>& args)
{
    string s = get_arg(args).as_string();
    auto offset = get_arg(args).as_int();
    if (offset < 0 or offset > s.size())
        return R::RPair(0, -1);

    auto pos = offset;
    while (pos < s.size() and std::isspace(static_cast<unsigned char>(s[pos]))) ++pos;
    bool negative = pos < s.size() and s[pos] == '-';
    if (negative or (pos < s.size() and s[pos] == '+')) ++pos;

    auto first_digit = pos;
    std::uint64_t bits = 0;
    // Read Int agrees with fromInteger even when the decimal input exceeds 64 bits.
    while (pos < s.size() and s[pos] >= '0' and s[pos] <= '9')
        bits = 10 * bits + (s[pos++] - '0');
    if (pos == first_digit) return R::RPair(0, -1);
    return R::RPair(static_cast<haskell_int>(negative ? -bits : bits), pos);
}

extern "C" R::Exp simple_function_read_integer_at(vector<R::Exp>& args)
{
    string s = get_arg(args).as_string();
    auto offset = get_arg(args).as_int();
    if (offset < 0 or offset > s.size())
        return R::RPair(R::Integer(integer(0)), -1);

    auto pos = offset;
    bool negative = false;
    if (pos < s.size() and (s[pos] == '-' or s[pos] == '+'))
    {
        negative = s[pos] == '-';
        pos++;
    }

    if (pos == s.size() or s[pos] < '0' or s[pos] > '9')
        return R::RPair(R::Integer(integer(0)), -1);

    integer value = 0;
    while(pos < s.size() and s[pos] >= '0' and s[pos] <= '9')
    {
        value *= 10;
        value += s[pos] - '0';
        pos++;
    }

    if (negative)
        value = -value;

    return R::RPair(R::Integer(value), pos);
}

extern "C" R::Exp simple_function_read_double_at(vector<R::Exp>& args)
{
    string s = get_arg(args).as_string();
    auto offset = get_arg(args).as_int();
    if (offset < 0 or offset > s.size())
        return R::RPair(0.0, -1);

    const char* start = s.c_str() + offset;
    char* end = nullptr;
    errno = 0;
    double value = std::strtod(start, &end);
    if (end == start or errno == ERANGE)
        return R::RPair(0.0, -1);

    return R::RPair(value, offset + (end - start));
}

extern "C" R::Exp simple_function_cNothing(vector<R::Exp>&)
{
    return R::RMaybe();
}

extern "C" R::Exp simple_function_cJust(vector<R::Exp>& args)
{
    auto x = get_arg(args);
    return R::RMaybe(x);
}

extern "C" R::Exp simple_function_cIsJust(vector<R::Exp>& args)
{
    auto arg = get_arg(args);
    const auto& x = arg.as_<R::RMaybe>();
    return bool(x);
}

extern "C" R::Exp simple_function_cFromJust(vector<R::Exp>& args)
{
    auto arg = get_arg(args);
    const auto& maybe = arg.as_<R::RMaybe>();
    return *maybe;
}

struct HaskellException
{
    int r;
};

extern "C" closure value_function_throw(const ValueArgs& args)
{
    int r = args.reg_for_slot(0);

    throw HaskellException{r};

    return closure(Runtime::ConstructorApp("()", 0, {}));
}

static void peel_closure_lambdas(closure& C, int n)
{
    assert(C.has_code());
    C.set_code(Runtime::peel_lambdas(C.get_code(), n));
}

// TODO: Investigate catch interacting with incremental evaluation. An exception escaping a
// changeable update can leave force counts and graph state incomplete, yet this catch resumes
// evaluation in the same heap. Determine how to distinguish such fatal failures from locally
// catchable exceptions and report them without further Haskell evaluation in the damaged heap.
extern "C" closure builtin_function_catchRaw(OperationArgs& Args)
{
    try
    {
        Args.evaluate_reg_to_closure(Args.reg_for_slot(0));
        int r = Args.reg_for_slot(0);
        return closure(Runtime::IndexVar(0), {r});
    }
    catch (HaskellException& H)
    {
        closure C = Args.evaluate_reg_to_closure(Args.reg_for_slot(1));

        peel_closure_lambdas(C, 1);
        C.Env.push_back(H.r);

        // If we have only 1 arg, we can always apply it.
        return C;
    }
}

//*****************************************************//
extern "C" closure value_function_newIORef(const ValueArgs& args)
{
    // 1. Initial value
    int r = args.reg_for_slot(0);

    Runtime::Exp E = Runtime::ConstructorApp("Data.IORef.IORef", 1,
                                             {Runtime::IndexVar(0)});

    int r_ioref = args.allocate(closure(std::move(E), {r}));

    return closure(Runtime::IndexVar(0), {r_ioref});
}

extern "C" closure value_function_readIORef(const ValueArgs& args)
{
    // 1. IORef
    const closure& C = args.value_closure(0);
    assert(Runtime::has_constructor(C.get_code(),"Data.IORef.IORef"));
    assert(C.Env.size() == 1);

    return closure(Runtime::IndexVar(0), {C.Env[0]});
}

// A persistent IORef may outlive the step which supplied its value. Copy the code
// with the new field registers once all step-owned fields have been copied.
static closure finish_copy(const ValueArgs& args)
{
    int r = args.allocate_non_contingent_reg();
    closure copy = args.value_closure(0);
    for (int i = 1; i < args.n_args(); ++i)
        copy.Env[i-1] = args.reg_for_slot(i);
    args.memory().set_C(r, std::move(copy));
    return {R::IndexVar(0), {r}};
}

static closure copy_out_of_machine(const ValueArgs&);

// Each copy demands one value. Only its WHNF determines which fields to copy next.
static closure copy_request(int source)
{
    static const object_ptr<const Operation> copy = new Operation(copy_out_of_machine, "copyOutOfMachine");
    return make_use_force_block({source}, use_force_mode::use, copy);
}

// Return a block that demands copies of the contingent fields. Other fields stay
// lazy. A separate reduction per copy lets each block record only fixed USE edges.
static closure copy_out_of_machine(const ValueArgs& args)
{
    if (args.value(0).is_gcable_object_value())
    {
        vector<int> regs;
        convert<GCObject>(args.value(0).as<R::ObjectValue>().value)->get_regs(regs);
        if (not regs.empty())
            throw myexception()<<"copy_out_of_machine: currently we don't handle GCObjects";
    }

    int n = checked_cpp_int(args.value_closure(0).Env.size());
    closure::Env_t fields(n, 0);
    int copies = 0;
    for (int i = 0; i < n; ++i)
    {
        int field = args.value_closure(0).Env[i];
        if (args.memory().reg_is_contingent(field))
        {
            fields[i] = args.allocate_reg();
            args.memory().set_C(fields[i], copy_request(args.value_closure(0).Env[i]));
            ++copies;
        }
    }
    if (not copies) return finish_copy(args);

    // The environment contains the fields followed by the source WHNF. Its binding
    // and the copy results follow in the same order as the block's inputs. An R
    // argument skips those bindings to refer to its original, unforced field.
    static const object_ptr<const Operation> finish = new Operation(finish_copy, "finishCopy");
    R::UseForceBlock block;
    R::OperationApp body(finish);
    block.inputs.emplace_back(use_force_mode::use, R::IndexVar(0));
    body.args.emplace_back(R::IndexVar(copies));
    int next = copies;
    for (int i = 0; i < n; ++i)
    {
        int index = n - i;
        if (fields[i])
        {
            block.inputs.emplace_back(use_force_mode::use, R::IndexVar(index));
            body.args.emplace_back(R::IndexVar(--next));
        }
        else
        {
            fields[i] = args.value_closure(0).Env[i];
            body.args.emplace_back(R::IndexVar(copies + 1 + index));
        }
    }
    fields.push_back(args.value_reg(0));
    block.body = std::move(body);
    closure result(std::move(block));
    result.Env = std::move(fields);
    return result;
}

// The second register is either the original thunk or the completed copy.
static closure store_io_ref(const ValueArgs& args)
{
    closure ref = args.value_closure(0);
    assert(R::has_constructor(ref.get_code(), "Data.IORef.IORef") and ref.Env.size() == 1);
    ref.Env[0] = args.reg_for_slot(1);
    args.memory().set_C(args.value_reg(0), std::move(ref));
    return closure(R::ConstructorApp("()", 0, {}));
}

// Only a write from a step to a non-contingent IORef needs to copy the value.
extern "C" closure value_function_writeIORef(const ValueArgs& args)
{
    int ref = args.value_reg(0);
    int value = args.reg_for_slot(1);
    if (args.memory().reg_is_contingent(ref) or not args.memory().reg_is_contingent(value))
        return store_io_ref(args);

    static const object_ptr<const Operation> store = new Operation(store_io_ref, "storeIORef");
    int copy = args.allocate_reg();
    args.memory().set_C(copy, copy_request(args.reg_for_slot(1)));
    return make_use_force_block({ref, copy}, use_force_mode::use, store);
}

// Both variants store the application before the strict variant forces it.
// Neither variant demands the old value if the update function ignores it.
static int modify_io_ref(const ValueArgs& args)
{
    int r = args.allocate_reg();
    closure ref = args.value_closure(0);
    assert(Runtime::has_constructor(ref.get_code(), "Data.IORef.IORef") and ref.Env.size() == 1);
    auto apply = R::apply(R::IndexVar(1), {R::IndexVar(0)});
    args.memory().set_C(r, {std::move(apply), {args.reg_for_slot(1), ref.Env[0]}});
    ref.Env[0] = r;
    args.memory().set_C(args.value_reg(0), std::move(ref));
    return r;
}

extern "C" closure value_function_modifyIORef(const ValueArgs& args)
{
    modify_io_ref(args);
    return closure(R::ConstructorApp("()", 0, {}));
}

extern "C" closure value_function_modifyIORefStrict(const ValueArgs& args)
{
    return force_regs_return_unit({modify_io_ref(args)});
}

extern "C" R::Exp simple_function_isWindows(vector<R::Exp>&)
{
#ifdef _WIN32
    return true;
#else
    return false;
#endif
}

// Unfinished design sketch. The old OperationArgs interface let builtins enter the evaluator.
#if 0
/* (ST m) >>= k
    = ST (\s ->
      case (m s) of (# new_s, r #) ->
      case (k r) of (ST k2 ->
      (k2 new_s)))
      
    = ST (andThenST m k s)
*/
extern "C" closure builtin_function_andThenST(OperationArgs& Args)
{
    closure m = Args.evaluate_reg_to_closure(Args.reg_for_slot(0));

    int s_reg = Args.reg_for_slot(2);

    peel_closure_lambdas(m, 1);
    m.Env.push_back(s_reg);

    // ms_result <- perform m as an operation with step S
    // ms_result SHOULD be in WHNF and have for the form (new_s_reg , r_reg)
    int new_s_reg = -1;
    int r_reg = -1;

    
    closure k = Args.evaluate_reg_to_closure(Args.reg_for_slot(1));
    peel_closure_lambdas(k, 1);
    k.Env.push_back(r_reg);

    // kr_result <- perform k as an operation with step S
    // kr_result SHOULD be in WHNF and have the form (ST k2_reg)

    int k2_reg = -1;

    closure k2 = Args.evaluate_reg_to_closure(k2_reg);
    peel_closure_lambdas(k2, 1);
    k2.Env.push_back(new_s_reg);

    // k2_new_result <- perform k2 as an operation with step S
    // k2_new_result should have the form (new_s2, x)

    // PROBLEM: The uses/forces of a reg should be FIXED and not depend on values of used regs,
    //            since those can change.
    //          So its ok to evaluate m and k, since those depend on the regs passed in.
    //          But its NOT ok to evaluate (m s), (k r), and (k2 new_s), since those depend
    //             on the VALUES passed in!

    // Normally we allocate a new expression and call it when the next step of evaluation depends
    // on the inputs.  However, our current architecture means that we should RE-PERFORM the next
    // action on the output of the current action, whereas we actually want to invalidate the current
    // action (m s) if the results of the next action (k2 new_s) change.
    std::exit(1);
}
#endif
