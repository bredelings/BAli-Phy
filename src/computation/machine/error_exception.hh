#ifndef ERROR_EXCEPTION_H
#define ERROR_EXCEPTION_H
#include "util/myexception.hh"

// Only exceptions explicitly thrown by Haskell carry a handler argument.
// Native errors and exit requests continue unwinding past a Haskell catch.
struct HaskellException
{
    int r;
};

class error_exception: public myexception
{
    using myexception::myexception;
};
#endif
