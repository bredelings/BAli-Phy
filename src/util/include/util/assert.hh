// Like <cassert>, this header intentionally redefines assert on every inclusion.
// Include it last so a later <cassert> does not restore the standard macro.
#define BOOST_ENABLE_ASSERT_DEBUG_HANDLER
#include <boost/assert.hpp>

#ifdef assert
#undef assert
#endif
#ifdef assert_msg
#undef assert_msg
#endif

#ifdef NDEBUG
// Check the condition and keep its variables in use without evaluating it.
#define assert(expr)              ((void)sizeof(static_cast<bool>(expr)))
#define assert_msg(expr,message)  ((void)sizeof(static_cast<bool>(expr)))
#else
#define assert(expr)  BOOST_ASSERT(expr)
#define assert_msg(expr,message)  BOOST_ASSERT_MSG(expr,message)
#endif
