#include "computation/closure.hh"
#include "computation/core/func.hh"
#include "computation/operation.hh"
#include "computation/preprocess.hh"
#include "computation/runtime/ast.hh"
#include "computation/runtime/indexify.hh"
#include "computation/runtime/trim.hh"
#include "test-util.hh"

namespace bali_phy_test
{
namespace
{
    // Constructs a Core integer constant for transformation test expressions.
    Core::Exp<> int_constant(int x)
    {
        Core::Constant c;
        c.value = x;
        return Core::Exp<>(c);
    }

    // Constructs nested binding and pattern scopes for inverse-preprocessing tests.
    Core::Exp<> inverse_preprocess_test_core()
    {
        Core::Var<> x("x");
        Core::Var<> z("z");
        Core::Var<> y("y");
        Core::Var<> w("w");
        Core::Var<> p("p");
        Core::Var<> q("q");

        Core::Decls<> decls;
        decls.push_back({y, Core::ConApp<>{"Pair", {z, x}}});

        Core::Pattern<> pair_pat;
        pair_pat.head = "Pair";
        pair_pat.args = {p, q};

        Core::Alt<> pair_alt{pair_pat, Core::ConApp<>{"Pair", {q, p}}};
        Core::Alt<> wildcard_alt{{}, z};

        Core::Exp<> body = Core::Case<>{w, {pair_alt, wildcard_alt}};
        body = Core::Let<>{Core::NonRec<>{{w, y}}, std::move(body)};
        body = Core::Let<>{Core::Rec<>{decls}, std::move(body)};
        body = Core::Let<>{
            Core::NonRec<>{{z, Core::ConApp<>{"Pair", {x, int_constant(3)}}}},
            std::move(body)};
        return Core::Lambda<>{x, body};
    }

    // Numerical results alone cannot distinguish USE from FORCE. While vcall lowers to
    // blocks, check that repeated references retain their individual modes across translation.
    void check_vcall_round_trip()
    {
        value_operation_fn op = [](const ValueArgs&) {return closure(0);};
        Core::Var<> x("x");
        Core::BuiltinOp<> call("Test", "mixed", "vcall", {x, x, x}, reinterpret_cast<void*>(op));
        call.argument_modes = "RUF";
        FreshVarState fresh;
        auto prepared = prepare_for_translation(fresh, Core::Lambda<>{x, call});
        const auto& block = prepared.as<Runtime::Lambda>().body.as<Runtime::UseForceBlock>();
        using enum use_force_mode;
        require(block.inputs.size() == 2 and block.inputs[0].first == use and block.inputs[1].first == force,
                "vcall lost or reordered the declared demands on a repeated argument");
        require(prepare_for_translation(fresh, unprepare_for_translation(prepared)) == prepared,
                "repreparing a vcall must preserve the block and its operation");
    }

    // Splitting f x y z into unary calls gives the same result but allocates intermediate
    // registers. Check the argument order and grouping while Runtime supports n-ary APPLY.
    void check_multi_argument_application()
    {
        Core::Var<> f("f"), x("x"), y("y"), z("z");
        auto call = make_apply(Core::Exp<>(f), std::vector<Core::Var<>>{x, y, z});
        FreshVarState fresh;
        auto code = prepare_for_translation(fresh, lambda_quantify({f, x, y, z}, call));
        auto application = Runtime::peel_lambdas(code, 4);
        const auto& block = application.as<Runtime::UseForceBlock>();
        using Runtime::IndexVar;
        require(block.inputs.size() == 1 and block.inputs.front().first == use_force_mode::use and
                    block.inputs.front().second == Runtime::Exp(IndexVar(3)),
                "only the function should be observed");
        const auto& body = block.body;
        require(body == Runtime::Exp(Runtime::FunctionApp(IndexVar(0), {IndexVar(3), IndexVar(2), IndexVar(1)})),
                "one application should supply three arguments in source order");
    }

    // While Runtime blocks bind inputs implicitly, check both trimming and reconstruction.
    // Keeping outer binders 1, 2 and 4 shifts every index, and deindexify could then reuse
    // the fourth binder's name. Checking the indices alone would miss that capture.
    void check_block_trimming()
    {
        using enum use_force_mode;
        Core::Var<> x("x"), y("y"), w("w"), a("a"), b("b"), z("z"), f("f");
        Core::Exp<> tuple = Core::ConApp<>{"Tuple4", {a, b, z, w}};
        Core::UseForceBlock<> block{{{use, x}, {use, y}}, lambda_quantify({a, b, z}, tuple)};
        Core::Exp<> let = Core::Let<>{Core::NonRec<>{{f, block}}, f};
        auto code = indexify(lambda_quantify({x, y, Core::Var<>("unused"), w, Core::Var<>("extra")}, let));

        auto binding = Runtime::peel_lambdas(code, 5);
        const auto& rhs = std::get<Runtime::NonRec>(binding.as<Runtime::Let>().binds.at(0)).rhs;
        require(rhs.indices == std::vector<int>{1, 3, 4}, "the block should drop only the unused variables");
        const auto& trimmed = rhs.body.as<Runtime::UseForceBlock>();
        using Runtime::IndexVar;
        require(trimmed.inputs.at(0).second == IndexVar(2) and trimmed.inputs.at(1).second == IndexVar(1),
                "block inputs must refer to the trimmed outer environment");
        const auto& body = trimmed.body.as<Runtime::Lambda>().body;
        require(body.constructor_args() == std::vector<Runtime::Exp>{IndexVar(2), IndexVar(1), IndexVar(0), IndexVar(3)},
                "the returned lambda must bind z after the block binds a and b");
        require(indexify(deindexify(code)) == code, "block binders should survive conversion back to Core");
    }

    // Checks inverse preprocessing against nested Core scopes and Runtime trimming.
    void check_inverse_preprocess_round_trip()
    {
        auto original = inverse_preprocess_test_core();

        FreshVarState fresh1;
        auto prepared = prepare_for_translation(fresh1, original);

        auto lambda = prepared.to<Runtime::Lambda>();
        require(bool(lambda), "mixed binding test should prepare to a Runtime lambda");
        auto let = lambda->body.to<Runtime::Let>();
        require(bool(let), "mixed binding test should retain its Runtime let");
        require(let->binds.size() == 3,
                "contiguous Core lets should form one Runtime let chain");
        require(std::holds_alternative<Runtime::NonRec>(let->binds[0]) and
                    std::holds_alternative<Runtime::Rec>(let->binds[1]) and
                    std::holds_alternative<Runtime::NonRec>(let->binds[2]),
                "flattened Runtime let should preserve binding-group order");

        auto recovered = unprepare_for_translation(prepared);

        FreshVarState fresh2;
        auto prepared_again = prepare_for_translation(fresh2, recovered);
        require(prepared_again == prepared,
                "inverse preprocess final Core should prepare back to the same Runtime expression");
    }

}

// Runs the direct Runtime indexing and Core conversion tests.
void run_transform_tests()
{
    check_inverse_preprocess_round_trip();
    check_multi_argument_application();
    check_vcall_round_trip();
    check_block_trimming();
}
}
