#ifndef OPERATION_H
#define OPERATION_H

#include <vector>
#include <string>

#include "computation/object.hh"
#include "type_constant.hh"

class OperationArgs;
class ValueArgs;
struct closure;

namespace Runtime
{
    struct Exp;
}

typedef closure (*o_operation_fn)(OperationArgs&);
using value_operation_fn = closure (*)(const ValueArgs&);

// An operation with unboxed arguments and unboxed result.
//   #
//   # -> #
//   # -> # -> #
//   # -> # -> # -> #
// etc.
//
// In theory we could handle
//   # -> * -> #
// if we knew not to evaluate the 2nd arg.
typedef Runtime::Exp (*e_operation_fn)(std::vector<Runtime::Exp>&);

struct Operation: public Object
{
    std::string name_;

    o_operation_fn op = nullptr;

    value_operation_fn v_op = nullptr;

    e_operation_fn e_op = nullptr;

    // These operations delimit a demand. Only the interpreter can run the
    // action within the scope of a handler or a temporary directory change.
    enum class Control: unsigned char { none, catch_exception, with_current_directory };
    Control control = Control::none;

    virtual Operation* clone() const {return new Operation(*this);}

    std::string name() const {return name_;}

    std::string print() const {return name_;}

    bool operator==(const Object& o) const
    {
	const Operation* O = dynamic_cast<const Operation*>(&o);
	if (not O) return false;

	if (op != O->op or v_op != O->v_op or control != O->control) return false;

	if (name() != O->name()) return false;

	return true;
    }

    type_constant type() const {return type_constant::operation_type;}
    Operation(Control c, const std::string& s):name_(s),control(c) { }
    Operation(o_operation_fn f, const std::string& s):name_(s),op(f) { }
    Operation(value_operation_fn f, const std::string& s):name_(s),v_op(f) { }
    Operation(e_operation_fn f, const std::string& s):name_(s),e_op(f) { }
};

std::string print_operator_expression(const std::vector<std::string>& arguments);

std::string print_infix_expression(const std::vector<std::string>& arguments);

bool is_eop_exp(const Runtime::Exp& E);
#endif
