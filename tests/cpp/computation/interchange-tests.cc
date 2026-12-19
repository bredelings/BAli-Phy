#include "computation/module.hh"
#include "computation/parser/driver.hh"
#include "computation/machine/graph_register.hh"
#include "computation/program.hh"
#include "computation/runtime/interchangeable.hh"
#include "computation/runtime/modifiable.hh"
#include "test-util.hh"

namespace bali_phy_test
{

// Encode the three inputs in order so even a permutation that preserves their sum is observable.
static closure digits(OperationArgs& args)
{
    int x = args.evaluate_slot_to_value(0).as_cpp_int();
    int y = args.evaluate_slot_to_value(1).as_cpp_int();
    int z = args.evaluate_slot_to_value(2).as_cpp_int();
    return 100*x + 10*y + z;
}

// Ordinary proposals evaluate just one swap. Check that mixed changes also preserve each
// context's values across rollback and reuse, until full-program tests exercise these paths.
void run_interchange_tests(const std::shared_ptr<module_loader>& loader)
{
    // Heap initialization looks up these two names. Neither is executed by this program.
    LanguageExtensions extensions;
    extensions.set_extension(LangExt::ImplicitPrelude, false);
    auto file = std::make_shared<std::string>("Interchange.hs");
    auto parsed = parse_module_file("module Compiler.IO where\nunsafePerformIO x = x\nmain x = x\n", *file, extensions);
    auto module = std::make_shared<Module>(parsed.module, extensions, FileContents{*file, parsed.source});
    module->full_pathname = file;
    reg_heap heap(Program(loader, {module}));

    // Build the same persistent call as the runtime operations, keeping its address for proposals.
    auto link = [&](Operation* op, int target)
    {
        int r = heap.allocate_head({R::OperationApp(op, {}), {}});
        heap.mark_reg_changeable(r);
        heap.mark_reg_unforgettable(r);
        heap.set_call(heap.add_shared_step(r), target, true);
        return r;
    };

    int a = link(new modifiable, heap.allocate_head(1));
    int b = link(new modifiable, heap.allocate_head(2));
    int c = link(new modifiable, heap.allocate_head(3));
    int x = link(new interchangeable, a);
    int y = link(new interchangeable, b);
    int z = link(new interchangeable, c);
    int m = link(new modifiable, x);
    int u = link(new interchangeable, a);
    int v = link(new interchangeable, b);
    int other = link(new modifiable, heap.allocate_head(4));
    int chain = link(new modifiable, other);
    int w = link(new interchangeable, chain);
    int program = heap.allocate_head({R::OperationApp(new Operation(digits, "digits"),
                                                     {R::IndexVar(2), R::IndexVar(1), R::IndexVar(0)}), {m,y,z}});
    int original = heap.get_first_context(program, program);

    // Check the cached inputs as well as the consumer. Either can be stale independently.
    auto check = [&](int context, int expected)
    {
        int actual = heap.evaluate_program(context).get_code().as_int();
        require(actual == expected, "Expected " + std::to_string(expected) + ", got " + std::to_string(actual));
        BALI_PHY_TEST_CHECK(heap.value_for_precomputed_reg(x).get_code().as_int() == expected / 100);
        BALI_PHY_TEST_CHECK(heap.value_for_precomputed_reg(y).get_code().as_int() == expected / 10 % 10);
        BALI_PHY_TEST_CHECK(heap.value_for_precomputed_reg(z).get_code().as_int() == expected % 10);
#ifndef NDEBUG
        heap.check_force_counts();
#endif
    };

    // Revisit the proposal after rollback to exercise both directions of the result mapping.
    auto verify = [&](int proposal, int expected)
    {
        check(proposal, expected);
        check(original, 123);
        check(proposal, expected);
        heap.release_context(proposal);
    };

    check(original, 123);
    auto read = [&](int r, int context) { return heap.lazy_evaluate(r, context).get_code().as_int(); };

    // A read before program evaluation makes the machine reconstruct the pending operations.
    for(bool read_first: {false, true})
    {
        int p = heap.copy_context(original);
        heap.interchange_regs_in_context(x, y, p);
        if (read_first) BALI_PHY_TEST_CHECK(read(x, p) == 2);
        verify(p, 213);

        p = heap.copy_context(original);
        heap.interchange_regs_in_context(x, y, p);
        heap.set_reg_value_in_context(a, 4, p);
        if (read_first) BALI_PHY_TEST_CHECK(read(y, p) == 4);
        verify(p, 243);
    }

    int p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, y, p);
    heap.set_reg_value_in_context(a, 4, p);
    heap.set_reg_value_in_context(b, 5, p);
    verify(p, 543);

    // The last swap can cancel the first or overlap it. Reversing their order changes the result.
    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, y, p);
    heap.interchange_regs_in_context(x, y, p);
    verify(p, 123);

    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, y, p);
    heap.interchange_regs_in_context(y, z, p);
    verify(p, 231);

    p = heap.copy_context(original);
    heap.interchange_regs_in_context(y, z, p);
    heap.interchange_regs_in_context(x, y, p);
    BALI_PHY_TEST_CHECK(read(x, p) == 3);
    verify(p, 312);

    p = heap.copy_context(original);
    heap.set_reg_value_in_context(a, 4, p);
    heap.interchange_regs_in_context(x, y, p);
    verify(p, 243);

    // The parent has m = 1 cached. The proposal changes its value without assigning m.
    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, y, p);
    BALI_PHY_TEST_CHECK(read(m, p) == 2);
    verify(p, 213);

    // The final result alone cannot catch a stale read of m through x. While reads
    // can split assignments across tokens, also check that replay keeps the last write.
    for(bool overwrite: {false, true})
    {
        p = heap.copy_context(original);
        heap.set_reg_value_in_context(a, 4, p);
        BALI_PHY_TEST_CHECK(read(m, p) == 4);
        if (overwrite) heap.set_reg_value_in_context(a, 5, p);
        verify(p, overwrite ? 523 : 423);
    }

    // Swapping equal values must still swap the calls followed by subsequent assignments.
    p = heap.copy_context(original);
    heap.set_reg_value_in_context(b, 1, p);
    check(p, 113);
    heap.interchange_regs_in_context(x, y, p);
    check(p, 113);
    heap.set_reg_value_in_context(a, 4, p);
    verify(p, 143);

    // Neither of these calls is forced by the program.
    p = heap.copy_context(original);
    heap.interchange_regs_in_context(u, v, p);
    check(p, 123);
    BALI_PHY_TEST_CHECK(heap.call_for_reg(u) == b and heap.call_for_reg(v) == a);
    BALI_PHY_TEST_CHECK(not heap.has_result1(u) and not heap.has_result1(v));
    heap.release_context(p);

    // Assigning a constant cannot expose a missing count further down a newly demanded
    // chain. Keep this check until full-program tests cover assignments of register references.
    p = heap.copy_context(original);
    heap.set_reg_value_in_context(a, {R::IndexVar(0), {chain}}, p);
    verify(p, 423);

    // Swaps between equally forced registers cannot expose misplaced call counts. Cover
    // shared and dormant targets until full-program tests check these counts across rollback.
    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, v, p);
    verify(p, 223);

    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, w, p);
    verify(p, 423);

    p = heap.copy_context(original);
    heap.interchange_regs_in_context(x, w, p);
    heap.interchange_regs_in_context(y, w, p);
    verify(p, 413);

    heap.release_context(original);
}
}
