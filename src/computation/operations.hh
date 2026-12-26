#ifndef OPERATIONS_H
#define OPERATIONS_H

#include "closure.hh"
#include "operation.hh"

class OperationArgs;

// CASE and APPLY can use the results of a block or the current closure's environment.
closure apply_op(OperationArgs&, const closure&, const Runtime::Exp&, const auto&);
closure alts_op(const auto&, const closure&, const Runtime::Case&);

closure apply_op(OperationArgs&);

closure case_op(OperationArgs&);

closure let_op(OperationArgs&);

#endif
