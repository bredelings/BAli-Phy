#include "computation/closure.hh"
#include "computation/runtime/ast.hh"
#include "test-util.hh"

namespace bali_phy_test
{
namespace
{
    // Checks that applying a structural trim selects the requested environment entries.
    void check_closure_trim()
    {
        Runtime::TrimmedExp code({0, 2}, Runtime::IndexVar(1));
        auto C = get_trimmed(code, {10, 20, 30});

        require(C.has_code(), "trimmed runtime closure should preserve Runtime::Exp code");
        auto body = C.get_code().to<Runtime::IndexVar>();
        require(bool(body), "trimmed runtime closure should use the structural trim body");
        require(body->index == 1, "trimmed runtime closure body index mismatch");
        require((C.Env == closure::Env_t{10, 30}), "trimmed runtime closure environment mismatch");

        // A flat environment cannot expose an off-by-one error at the first outer index.
        // Keep this comparison while trimming accepts separate bindings.
        require(get_trimmed(code, {10}, {20, 30}) == C, "split and combined environments should trim identically");
    }

}

// Runs the direct closure representation and environment tests.
void run_closure_tests()
{
    check_closure_trim();
}
}
