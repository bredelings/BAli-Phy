#include <ranges>
#include <iostream>
#include "graph_register.hh"
#include <algorithm>
#include "util/range.hh"
#include "mapping.hh"
#include "computation/runtime/interchangeable.hh"
#include "util/assert.hh"

using std::string;
using std::vector;
using std::pair;

using std::cerr;
using std::endl;

namespace views = std::views;

long total_steps_pivoted = 0;
long total_results_pivoted = 0;
long total_forces_pivoted = 0;
long total_force_counts_pivoted = 0;
long total_reroot = 0;
long total_reroot_one = 0;
long total_invalidate = 0;
long total_steps_invalidated = 0;
long total_results_invalidated = 0;
long total_forces_invalidated = 0;
long total_steps_scanned = 0;
long total_results_scanned = 0;
long total_forces_scanned = 0;
long total_invalid_control_flow = 0;
long total_valid_control_flow = 0;

void reg_heap::reroot_at_context(int c)
{
    reroot_at_token(token_for_context(c));
}

void reg_heap::reroot_at_token(int t)
{
    int old_root = root_token;

    // 1. Bail if we are already at the root.
    if (is_root_token(t)) return;

    total_reroot++;

    // 2. Get the tokens on the path to the root.
    boost::container::small_vector<int,10> path;
    path.push_back(t);
    while(not is_root_token(path.back()))
	path.push_back(parent_token(path.back()));

    // 3. Get the tokens on the path to the root.
    for(int i=int(path.size())-2; i>=0; i--)
        reroot_at(path[i]);

    // 4. Unregister steps that were in the initial root but not the final root.

    // We postpone registrations until evaluate_program( ), but UNregistrations are performed here so that
    // we don't have to scan for unregistrations in destroy_all_computations_in_token( ).
    do_pending_effect_unregistrations();

    // 4. Clean up old root token if it became an unused tip
    /*int t2 =*/ release_unreferenced_tips(old_root);

#ifdef DEBUG_MACHINE
    check_used_regs();
#endif

    // 5. Remove sequences of knuckles - only remove a knuckle if its child was part of the original path
//    for(; t2 != root_token;)
//        t2 = release_knuckle_tokens(t2);

//#ifdef DEBUG_MACHINE
//    check_used_regs();
//#endif
}


// reroot_at( ) is only called from (i) itself and (ii) reroot_at_context( ).
void reg_heap::reroot_at(int t)
{
    assert(not is_root_token(t) and is_root_token(parent_token(t)));

//#ifdef DEBUG_MACHINE
//    check_used_regs();
//#endif

    // 1. If this context isn't a direct child of the root, then make it one
    if (not is_root_token(parent_token(t)))
        reroot_at(parent_token(t));

    // re-rooting to the parent context shouldn't release its token.
    int parent = parent_token(t);
    assert(is_root_token(parent));

    // 2. Unshare regs
    maybe_unshare_regs(t);

    // 3. Change the relative mappings
    total_steps_pivoted += tokens[t].delta_step().size();
    total_results_pivoted += tokens[t].delta_result().size();
    total_force_counts_pivoted += tokens[t].delta_force_count().size();
    pivot_mapping(prog_steps, tokens[t].vm_step);
    std::swap(tokens[parent].vm_step, tokens[t].vm_step);
    pivot_mapping(prog_results, tokens[t].vm_result);
    std::swap(tokens[parent].vm_result, tokens[t].vm_result);
    pivot_mapping(prog_force_counts, tokens[t].vm_force_count);
    std::swap(tokens[parent].vm_force_count, tokens[t].vm_force_count);
    std::swap(tokens[parent].n_modifiables_set, tokens[t].n_modifiables_set);
    // The calls move with their steps. Cached results belong to the destination registers.
    // unsharing invalidates them and vm_result restores them on subsequent pivots.
    for(auto& [r1,r2]: tokens[t].interchanges)
    {
        int& s1 = prog_steps[r1];
        int& s2 = prog_steps[r2];
        assert(s1 > 0);
        assert(s2 > 0);

        assert(is_interchangeable(closure_at(r1).get_code()));
        assert(is_interchangeable(closure_at(r2).get_code()));

        assert(step_exists_in_root(s1));
        assert(step_exists_in_root(s2));

        assert(steps[s1].source_reg == r1);
        assert(steps[s2].source_reg == r2);

        std::swap(steps[s1].source_reg, steps[s2].source_reg);
        std::swap(s1, s2);
        // Don't swap force_counts.
        // The force count of reg r is a property of computations NOT at r.

        assert(steps[s1].source_reg == r1);
        assert(steps[s2].source_reg == r2);
    }
    // Swap the order of the interchanges so that the reverse pivot does them in reverse order.
    std::reverse(tokens[t].interchanges.begin(), tokens[t].interchanges.end());
    // The root token shouldn't have any interchanges on it.
    assert(tokens[parent].interchanges.empty());
    std::swap(tokens[parent].interchanges, tokens[t].interchanges);

    // 4. Alter the inheritance tree
    tokens[parent].parent = t;
    int index = remove_element(tokens[parent].children, t);
    assert(index != -1);

    tokens[t].parent = {};
    tokens[t].children.push_back(parent);

    root_token = t;
    assert(is_root_token(t));

    // 5. Pivot effects
    for(auto& [r,s1]: tokens[parent].delta_step())
    {
        if (s1 > 0)
            note_step_not_in_root(s1);

        int s2 = step_index_for_reg(r);
        if (s2 > 0)
            note_step_in_root(s2);
    }

    total_reroot_one++;
  
    for(int t2: tokens[t].children)
        assert(directed_token_type(t2) != token_type::reverse_set);

    assert(is_root_token(t));
}


void reg_heap::check_created_regs_unshared(int t)
{
    const auto& delta_step   = tokens[t].vm_step.delta();

    for(auto [_,s]: delta_step)
    {
        if (s < 0) continue;

        const auto& Step = steps[s];

        // Any results or steps in the delta should already have their regs unshared.
        for(int r2: Step.created_regs)
        {
            if (prog_steps[r2] > 0)
            {
                assert(reg_is_changeable(r2));
                assert(prog_temp[r2].test(unshare_result_bit));
                assert(prog_temp[r2].test(unshare_step_bit));
            }
        }
    }
}

/*
 * In the current framework, regs may be incorrectly shared, if they are not overridden in the child and should be.
 * However, if a reg is overridden in the child, then its result must be correct.
 * Therefore before pivoting a child of the root into the root, we just need to unshare steps and results that should not be shared.
 *
 * Consider a child of the root.
 *
 * - Some STEPS   in the root may be incorrectly shared into the child.
 *   This happens if the root STEP    uses a  RESULT that is overridden in the child, but the step   is shared into the child.
 *
 * - Some RESULTS in the root may be incorrectly shared into the child.
 *   This happens if the child RESULT calls a RESULT that is overridden in the child, but the result is shared into the child.
 *   The result is also incorrectly shared if the corresponding step is incorrectly shared.
 *
 * If a step is unshared, then its result must also be unshared.  Therefore, if we want to walk a list of unshared things that
 * we wish to consider processessing at a later time, we can just want the list of unshared results.
 *
 * Now, if we unshare all regs that are created in the root but overridden in the child,
 * then the child won't inherit any values from the root that it can't access.
 * This might help to ensure that when we delete a token, we destroy all of the objects that it created.
 * Currently we can't destroy created regs at the time of token destruction, because their steps might have floated down to the root.
 *
 * How do we add to this loop an unsharing of result AND steps for regs that were created by steps?
 * It seems like we could, in theory walk all the steps that we unshare after each round, and invalidate their steps and results,
 *  and then restart the inner loop to invalidate downstream steps and results.
 * result <-- called_by -- result
 * result <-- used_by_reg  --- (step,result)
 * result <-- used_by_step --- step
 *                         step <--- created_by --- reg <---located-at-- (step,result)
 */

void reg_heap::unshare_regs1(int t)
{
    // parent_token(t) should be the root.
    assert(is_root_token(parent_token(t)));
    assert(directed_token_type(t) != token_type::reverse_set);

#if DEBUG_MACHINE >= 2
    check_used_regs();
#endif

    total_invalidate++;

    auto& vm_result = tokens[t].vm_result;
    auto& vm_step = tokens[t].vm_step;
    auto& interchanges = tokens[t].interchanges;

    {
        // find all regs in t that are not shared from the root
        auto& delta_result = vm_result.delta();
        auto& delta_step   = vm_step.delta();

        // 0. Eliminate steps and regs that don't exist in the root
        for(int i=0;i<delta_result.size();)
        {
            auto [r,_] = delta_result[i];
            if (reg_exists(r))
                i++;
            else
            {
                delta_result[i] = delta_result.back();
                delta_result.pop_back();
            }
        }

        for(int i=0;i<delta_step.size();)
        {
            auto [r,_] = delta_step[i];
            if (reg_exists(r))
                i++;
            else
            {
                delta_step[i] = delta_step.back();
                delta_step.pop_back();
            }
        }
    }

    // find all regs in t that are not shared from the root
    const auto& delta_result = vm_result.delta();
    const auto& delta_step   = vm_step.delta();

    int n_delta_result0 = delta_result.size();
    int n_delta_step0   = delta_step.size();

    auto unshare_result = [&](int r)
                              {
                                  // This result is already unshared
                                  if (not prog_temp[r].test(unshare_result_bit))
                                  {
                                      prog_temp[r].set(unshare_result_bit);
                                      vm_result.add_value(r, non_computed_index);
                                  }
                              };

    auto unshare_step = [&](int r)
                            {
                                // This step is already unshared
                                if (prog_temp[r].test(unshare_step_bit)) return;

                                unshare_result(r);

                                prog_temp[r].set(unshare_step_bit);
                                vm_step.add_value(r, non_computed_index);
                            };

    // 1. Mark unshared regs in prog_temp.

    // 1a. All the regs with delta_result set have results invalidated in t
    for(auto [r,_]: delta_result)
    {
        prog_temp[r].set(unshare_result_bit);
        assert(prog_temp[r].test(unshare_result_bit));
    }

    // 1b. All the regs with delta_step set have steps (and results) invalidated in t
    for(auto [r,_]: delta_step)
    {
        prog_temp[r].set(unshare_step_bit);
        assert(prog_temp[r].test(unshare_result_bit));
        assert(prog_temp[r].test(unshare_step_bit));
    }

#ifndef NDEBUG
    check_created_regs_unshared(t);
#endif

    int i =0; // (FIXME?) We have to rescan all the existing steps and results because there might be new EDGES to them that have been added.

    auto do_result_changed = [&](int r)
    {
        auto& R = regs[r];

        // Look at steps that CALL the reg in the root (that has overridden result in t)
        for(int s2: R.called_by)
            if (int r2 = steps[s2].source_reg; prog_steps[r2] == s2)
                unshare_result(r2);

        // Look at steps that USE the reg in the root (that has overridden result in t)
        for(auto& [r2,_]: R.used_by_reg)
            if (prog_steps[r2] > 0)
                unshare_step(r2);

        // Look at steps with dependent USE edges to the changed reg.
        for(auto& [s2,_]: R.used_by_step)
            if (int r2 = steps[s2].source_reg; prog_steps[r2] == s2)
                unshare_step(r2);
    };

    // 2. Scan regs with different result in t that are used/called by root steps/results
    // A swapped call can also have a new target value. Queue each cached result once
    // so the ordinary scan below invalidates its callers and users.
    for(auto [r1,r2]: interchanges)
        for(int r: {r1,r2})
        {
            assert(has_step1(r));
            if (has_result1(r)) unshare_result(r);
        }

    for(;i<delta_result.size();i++)
        if (auto [r,_] = delta_result[i]; has_result1(r))
            do_result_changed(r);

    // 4. Scan unshared steps, and unshare steps for created regs IF THEY HAVE A STEP.

//  int j = delta_step.size();
    int j=0; // FIXME if the existing steps don't share any created regs, then we don't have to scan them.
             // FIXME: while the overriding steps in the child should have their created regs unshared, the overridden steps in the root need not!
             //        this means that we need to scan all overridden steps each time :-(

    // Also unshare any results and steps that are for regs created in the root context.
    // LOGIC: Any reg that uses or call a created reg must either
    //          (i) be another created reg, or
    //          (ii) access the created reg through a chain of use or call edges to the step that created the reg.
    //        In the former case, this loop handles them.  In the later case, they should be invalid.
    for(;j<delta_step.size();j++)
        if (auto [r,_] = delta_step[j]; has_step1(r))
            for(int r2: step_for_reg(r).created_regs)
            {
                if (prog_steps[r2] > 0)
                {
                    assert(reg_is_changeable(r2));
                    unshare_step(r2);
                }
                else if (prog_results[r2] > 0)
                {
                    assert(reg_is_changeable_or_forcing(r2));
                    unshare_result(r2);
                }
            }

#ifndef NDEBUG
    check_created_regs_unshared(t);
#endif

    // 5. Erase the marks that we made on prog_temp.
    for(auto [r,_]: delta_result)
    {
        prog_temp[r].reset(unshare_result_bit);
        prog_temp[r].reset(unshare_step_bit);
    }

    total_results_invalidated += (delta_result.size() - n_delta_result0);
    total_steps_invalidated += (delta_step.size() - n_delta_step0);

    total_results_scanned += delta_result.size();
    total_steps_scanned += delta_step.size();

#if DEBUG_MACHINE >= 2
    check_used_regs();
#endif
}

template <typename V,typename F>
void filter_unordered_vector(V& x, F ok)
{
    for(int i=0;i<x.size();)
    {
        if (ok(x[i]))
            i++;
        else
        {
            x[i] = std::move(x.back());
            x.pop_back();
        }
    }
}

// find all regs in t that are not shared from the root
void reg_heap::find_unshared_regs(vector<int>& unshared_regs, vector<int>& zero_count_regs_initial, int t)
{
    auto& delta_result = tokens[t].vm_result.delta();
    auto& delta_step   = tokens[t].vm_step.delta();
    auto& interchanges = tokens[t].interchanges;

    auto unshare_result = [&](int r)
                              {
                                  assert(reg_is_changeable_or_forcing(r));

                                  if (prog_unshare[r].none())
                                      unshared_regs.push_back(r);
                                  prog_unshare[r].set(unshare_result_bit);
                              };

    auto unshare_step = [&](int r)
                            {
                                assert(reg_is_changeable(r));

                                if (prog_unshare[r].none())
                                    unshared_regs.push_back(r);
                                prog_unshare[r].set(unshare_result_bit);
                                prog_unshare[r].set(unshare_step_bit);
                            };

    // 1. Mark unshared regs.  All modified regs should have STEP/RESULT/FORCE unshared.
    for(auto [r,s]: delta_step)
    {
        assert(s > 0);
        unshare_step(r);

        if (not reg_is_forced(r))
        {
            zero_count_regs_initial.push_back(r);

            // Check that this reg is already in prog_unshare.
            assert(not prog_unshare[r].none());
            prog_unshare[r].set(initially_unforced_bit);
        }
    }
    // All the same regs should have (r,-) in the result.
    assert(delta_step.size() == delta_result.size());

    // 2. Scan regs with different result in t that are used/called by root steps/results
    auto do_result_changed = [&](int r)
    {
        auto& R = regs[r];

        // Look at steps that CALL the reg in the root (that has overridden result in t)
        for(int s2: R.called_by)
            if (int r2 = steps[s2].source_reg; prog_steps[r2] == s2 and has_result1(r2))
                unshare_result(r2);

        // Look at steps that USE the reg in the root (that has overridden result in t)
        for(auto& [r2,_]: R.used_by_reg)
            if (prog_steps[r2] > 0 and has_result1(r2))
                unshare_step(r2);

        // Look at steps with dependent USE edges to the changed reg.
        for(auto& [s2,_]: R.used_by_step)
            if (int r2 = steps[s2].source_reg; prog_steps[r2] == s2 and has_result1(r2))
                unshare_step(r2);
    };

    // Keep the steps, but recompute cached results from the swapped calls just as in
    // unshare_regs1. An unforced register may have no result to invalidate.
    for(auto [r1,r2]: interchanges)
        for(int r: {r1,r2})
        {
            assert(has_step1(r));
            if (has_result1(r)) unshare_result(r);
        }

#ifndef NDEBUG
    check_created_regs_unshared(t);
#endif

    for(int i=0;i<unshared_regs.size();i++)
    {
        do_result_changed(unshared_regs[i]);
    }
}

// Remove (r,-) entries from Delta, and remove the unshare bit for the (r,>0) remainder.
void reg_heap::tweak_deltas_and_unshare_bits(int t)
{
    auto& delta_result = tokens[t].vm_result.delta();
    auto& delta_step   = tokens[t].vm_step.delta();

    // 1. We can't have (r,-) entries in deltas, because they if we execute them, we would add a
    //     second override during execution.
    auto keep = [](const pair<int,int>& p) {return p.second > 0;};

    filter_unordered_vector(delta_step, keep);
    filter_unordered_vector(delta_result, keep);

    // 2. We can't have bits on the remaining (r,+) entries in the deltas during execution
    //    because (r,x)* is really shorthand for -/x at r, and we have x/y at r.
    for(auto& [r,_]: delta_step)
        prog_unshare[r].reset(unshare_step_bit);

    for(auto& [r,_]: delta_result)
        prog_unshare[r].reset(unshare_result_bit);
}

void reg_heap::reroot_at_token_with_tweaked_deltas_and_bits(int t)
{
    assert(is_root_token(parent_token(t)));
    int t2 = root_token;

    // 1. Mark tokens as having tweaked bits.
    tokens[t].flags.set(0);
    tokens[t2].flags.set(0);

    // 2. Mark tokens as having tweaked bits.
    reroot_at_token(t);

    assert(tokens[t].children.size() == 1);
    assert(tokens[t].children[0] == t2);

    // 3. Unmark tokens
    tokens[t].flags.reset(0);
    tokens[t2].flags.reset(0);
}

void reg_heap::increment_counts_from_new_step_demands()
{
    int t2 = tokens[root_token].children[0];
    const auto& interchanges = tokens[t2].interchanges;

    // Force counts stay with registers, but outgoing contributions move with steps.
    // Before changing any counts, replay just the contribution status in the original
    // swap order (rerooting reversed the list). The bit records a difference from
    // the register's initial forced status. Swapping unequal statuses flips both bits.
    auto counted = [&](int r)
    {
        return reg_is_forced(r) != prog_unshare[r].test(interchange_count_changed_bit);
    };
    for(auto [a,b]: interchanges | views::reverse)
        if (counted(a) != counted(b))
        {
            prog_unshare[a].flip(interchange_count_changed_bit);
            prog_unshare[b].flip(interchange_count_changed_bit);
        }

    // Count the demands of a step newly installed at a forced register.
    auto add_step_demands = [&](int r)
    {
        const auto& step = step_for_reg(r);
        for(const auto& edge: step.used_forced_regs)
            inc_count(edge.reg);

        // Protect an already forced target before removing old demands. A zero-count
        // target needs evaluation to activate its own demands if this call survives.
        int call = step.call;
        if (reg_is_constant(call)) return;
        if (reg_is_changeable_or_forcing(call) and reg_is_forced(call))
            inc_count(call);
        else
        {
            assert(step.used_forced_regs.empty());
            prog_unshare[r].set(step_edges_uncounted_bit);
        }
    };

    for(auto [r,_]: tokens[t2].vm_step.delta())
        if (reg_is_forced(r)) add_step_demands(r);

    // Clear each addition once, even if the same register occurs in several swaps.
    for(auto [a,b]: interchanges)
        for(int r: {a,b})
            if (prog_unshare[r].test(interchange_count_changed_bit) and reg_is_forced(r))
            {
                prog_unshare[r].reset(interchange_count_changed_bit);
                add_step_demands(r);
            }
}

void reg_heap::evaluate_unconditional_regs(const vector<int>& unshared_regs)
{
    for(int r: unshared_regs | views::reverse)
        if (regs[r].is_unconditionally_evaluated() and not has_result2(r))
        {
            incremental_evaluate2(r,false);
            assert(has_result2(r));
        }
}

void reg_heap::decrement_counts_from_invalid_step_demands(const vector<int>& unshared_regs, vector<int>& zero_count_regs)
{
    int t2 = tokens[root_token].children[0];

    auto* vm_step2   = &tokens[t2].vm_step;
    auto* vm_count2  = &tokens[t2].vm_force_count;

    auto dec_force_count = [&](int r)
    {
        assert(reg_is_changeable_or_forcing(r));
        if (not prog_unshare[r].test(unshare_count_bit))
        {
            prog_unshare[r].set(unshare_count_bit);
            vm_count2->add_value(r, prog_force_counts[r]);
        }

        prog_force_counts[r]--;
        assert(prog_force_counts[r] >= 0);

        if (prog_force_counts[r] == 0)
            zero_count_regs.push_back(r);
    };

    // Decrement the outgoing demands owned by a step: dependent USE/FORCE
    // edges first, then the call edge that represents the step result.
    auto dec_step_demands = [&](int s) -> bool
    {
        bool decremented = false;
        for(const auto& edge: steps[s].used_forced_regs)
        {
            dec_force_count(edge.reg);
            decremented = true;
        }

        int call = steps[s].call;
        assert(call > 0);
        if (reg_is_changeable_or_forcing(call))
        {
            dec_force_count(call);
            decremented = true;
        }

        return decremented;
    };

    // The remaining marks identify old contributions to remove. Early evaluation
    // may already have added a new contribution from the same step.
    for(auto [a,b]: tokens[t2].interchanges)
        for(int r: {a,b})
            if (prog_unshare[r].test(interchange_count_changed_bit))
            {
                prog_unshare[r].reset(interchange_count_changed_bit);
                dec_step_demands(prog_steps[r]);
            }

    // 1. Decrement demands from steps bumped during execution.
    //    A bumped old step owned outgoing counts only if its source was forced
    //    before unsharing started; current force counts are transient here.
    for(auto& [r,s]: vm_step2->delta())
    {
        // We can get bumped -1 steps here from executing new regs.
        if (s > 0 and not prog_unshare[r].test(initially_unforced_bit))
        {
            // But we should only be able to bump old steps here with new valid steps.
            assert(prog_steps[r] > 0);
            dec_step_demands(s);
        }
    }

    // 2. Decrement demands from invalid steps.
    int n_invalid_control_flow = 0;
    for(int r : unshared_regs)
    {
        // At this point, unshare_step bit only picks out regs that are really -1,
        // and so excludes e.g. the calls from modifiables.
        if (prog_unshare[r].test(unshare_step_bit))
        {
            // These regs may still be forced.

            // We tentatively remove counts from the old invalid step-owned demands.
            // If the step is later retained, step_edges_uncounted_bit tells
            //   incremental_evaluate2_changeable_() to add those demands back.
            prog_unshare[r].set(step_edges_uncounted_bit);
            int s = prog_steps[r];
            if (dec_step_demands(s))
                n_invalid_control_flow++;
        }
    }

    if (n_invalid_control_flow > 0)
        total_invalid_control_flow++;
    else
        total_valid_control_flow++;

    // 3. Iteratively decrement counts from steps of zero_count regs.
    for(int i=0;i<zero_count_regs.size();i++)
    {
        int r = zero_count_regs[i];
        for(const auto& edge: regs[r].used_forced_regs)
            dec_force_count(edge.reg);

        // Invalid steps have already lost their counts. A deferred call may have lost
        // its last incoming demand before evaluation ever counted the call.
        if (reg_is_changeable(r) and not prog_unshare[r].test(step_edges_uncounted_bit))
        {
            assert(not prog_unshare[r].test(unshare_step_bit));
            int s = prog_steps[r];
            assert(s > 0 and s < steps.size());
            dec_step_demands(s);
        }
    }

}

void reg_heap::evaluate_forced_invalid_regs(const std::vector<int>& unshared_regs)
{
    // The reverse order here is not what guarantees that we reach a fixed point
    //  in evaluating all regs with a positive force count.
    // If a reg has a positive force count because of an earlier-executed reg, then
    //  we can follow this chain backward to a reg that is not dependent on an
    //  earlier-executed reg.
    // Such a reg will have a positive force count, so it will be executed.
    // Additionally, when it is executed, it will execute all the dependent regs
    //  as well.

    for(int r: unshared_regs | views::reverse)
    {
        if (reg_is_forced(r) and not has_result2(r))
        {
            incremental_evaluate2(r,false);
            assert(has_result2(r));
        }
    }

    // We can't clear the different_result_bit until evaluation is finished!
    for(int r: unshared_regs)
        prog_unshare[r].reset(different_result_bit);

#ifndef NDEBUG
    for(int r: unshared_regs | views::reverse)
        if (reg_is_forced(r))
            assert(has_result2(r));
#endif
}

void reg_heap::cleanup_count_deltas_and_bits()
{
    int t2 = tokens[root_token].children[0];
    auto& delta_count = tokens[t2].vm_force_count.delta();

    // 1. Clear unsharing bits for vm_
    for(auto [r,_]: delta_count)
        prog_unshare[r].reset(unshare_count_bit);

    // 2. Remove count overrides that are of no effect.
    auto count_changed = [&](const pair<int,int>& p)
    {
        auto [r,count] = p;
        return count != prog_force_counts[r];
    };

    filter_unordered_vector(delta_count, count_changed);
}

void reg_heap::remove_zero_count_regs(const std::vector<int>& zero_count_regs_initial, const std::vector<int>& zero_count_regs)
{
    int t2 = tokens[root_token].children[0];

    auto* vm_result2 = &tokens[t2].vm_result;
    auto* vm_step2   = &tokens[t2].vm_step;

    // 1. Bump zero-count previously-executed regs to child token, and clear result and step bits.
    for(int r: zero_count_regs)
    {
        // Any regs that still have invalid_step or invalid_result should be zero-count,
        // so we can clear the bits here.
        prog_unshare[r].reset();

        if (reg_is_forced(r)) continue;

        if (has_result1(r))
        {
            vm_result2->add_value(r, prog_results[r]);
            prog_results[r] = non_computed_index;
        }

        // Only the step on unforgettable regs is unforgettable.
        if (has_step1(r) and reg_is_forgettable(r))
        {
            // Bump the step into the root child.
            int s = prog_steps[r];
            assert(s > 0);
            vm_step2->add_value(r, s);

            note_step_not_in_root(s);
            prog_steps[r] = non_computed_index;
        }
    }

    // 2. Remove new steps and results for unforced modifiables.
    //
    //    * We need to make sure that unshared results in the form [-]* are pushed into delta result;
    //      QUESTION: does [-]* mean [result=-,unshared_result=true}?
    //
    //    * We should ideally consider modifiable that start with {0,+} counts and end with {0,+} counts.
    //      This block handles regs that start with 0 and end with 0.
    //      QUESTION: does {0,+} mean {count=0,step>0}?

    for(int r: zero_count_regs_initial)
    {
        prog_unshare[r].reset(initially_unforced_bit);

        if (reg_is_forced(r))
        {
            assert(prog_unshare[r].none());
            continue;
        }

        if (prog_unshare[r].test(unshare_result_bit))
        {
            assert(not has_result1(r));
            vm_result2->add_value(r, prog_results[r]);
        }
        prog_results[r] = non_computed_index;

        // Eliminate steps if the reg is either not created or forgettable.
        int s = prog_steps[r];
        if (has_step1(r) and (not reg_exists(r) or reg_is_forgettable(r)))
        {
            note_step_not_in_root(s);
            prog_steps[r] = non_computed_index;

            destroy_step_and_created_regs(s);
        }

        prog_unshare[r].reset();
    }
}

void reg_heap::unregister_effects_for_bumped_steps()
{
    int t2 = tokens[root_token].children[0];

    for(auto [_,s]: tokens[t2].vm_step.delta())
    {
        if (s > 0)
        {
            if (steps[s].has_effect())
                assert(not steps[s].has_pending_effect_registration());
        }
    }

    do_pending_effect_unregistrations();
}

void reg_heap::mark_as_program_execution_token(int t)
{
    auto t3 = unset_prev_prog_token(t);
    set_prev_prog_token(t, prev_prog_token_t(t,0,true));
    if (t3)
        release_unreferenced_tips(*t3);
}

// This routine does not perform any evaluations that will not be kept.
// Any evaluations that are not forced in the new program are immediately removed.
// One goal is to avoid walking the entire program.
// Instead the amount of work is proportional to the size of the changed part.
//
// This routine does not walk the entire program to find forced regs that are invalid.
// Instead it uses force counts to determine which invalid regs need to be executed.
// Force counts track the transitive closure from the program head under use, force,
//  and call edges.
// Additionally, we are guaranteed to find all forced regs by evaluating invalid regs
//  that have positive force counts solely from regs outside the invalidated region.
// 
// We use force counts are used instead of force bits because then we know what to
// do when an individual forcer goes away.
void reg_heap::unshare_regs2(int t)
{
    // parent_token(t) should be the root.
    assert(is_root_token(parent_token(t)));
    assert(directed_token_type(t) != token_type::reverse_set);

#if DEBUG_MACHINE >= 2
    check_used_regs();
#endif

    total_invalidate++;

    auto& delta_result = tokens[t].vm_result.delta();
    auto& delta_step   = tokens[t].vm_step.delta();

    int n_delta_result0 = delta_result.size();
    int n_delta_step0   = delta_step.size();

    // 1. Mark regs with unshared steps or result.
    auto& unshared_regs = get_scratch_list();
    auto& zero_count_regs_initial = get_scratch_list();

    find_unshared_regs(unshared_regs, zero_count_regs_initial, t);

    // 2. Fixup deltas and unshare bits
    tweak_deltas_and_unshare_bits(t);

    // 3. Reroot to token t.
    int t2 = root_token;
    reroot_at_token_with_tweaked_deltas_and_bits(t);

    // 4. Determine which invalid regs we can safely execute.

    // 4a. Increment counts for new step demands, if count > 0
    //
    //     Add counts from assignments and interchanges to already forced targets.
    //     Other calls will activate their targets when evaluated.
    //     This must happen before subtracting invalid old step demands, or the
    //     forced-invalid scan can temporarily undercount regs demanded by newly
    //     installed steps.
    //
    increment_counts_from_new_step_demands();

    tokens[t2].flags.set(0);    // Before execution: mark t2 a root-child for execution

    auto& zero_count_regs = get_scratch_list();

    // 4b. Evaluate unconditionally-executed regs.
    //
    //     OPTIMIZATION: This avoids decrementing and re-incrementing invalid steps that are
    //       retained after execution.
    //
#ifdef DEBUG_DEPENDENT_REPLAY
    // Exercise replay after count removal by disabling only the early-evaluation optimization.
    // Stage 5 still evaluates every required register; ordinary builds retain the usual schedule.
    static const bool late_replay = [] { const char* v = std::getenv("BALI_PHY_REPLAY_LATE");
                                        return v and std::string(v) == "1"; }();
    if (not late_replay)
#endif
        evaluate_unconditional_regs(unshared_regs);

    // 4c. Decrement counts from bumped and invalid-but-not-bumped step demands
    //
    //     We need to know which regs have counts that will not go down to zero
    //       in order to know which ones we are allowed to re-execute.
    //
    decrement_counts_from_invalid_step_demands(unshared_regs, zero_count_regs);

    // 5. Evaluate all forced invalid regs.
    //
    //    This depends on recursively visiting all children, but does not
    //     depend on walking the regs backward.
    //
    evaluate_forced_invalid_regs(unshared_regs);
    tokens[t2].flags.reset(0);    // unmark t2 a root-child for execution

    // 6. Get the program result.
    //
    //    Evaluation does not descend into any reg with a positive force count.
    //    Since the head has a positive force count, why do we need this?
    //
    lazy_evaluate2(heads[*program_result_head]);

    // 7. Clear unshare_count_bit and remove no-effect override from delta-force-count
    cleanup_count_deltas_and_bits();

    // 8. Remove zero count regs (previously-executed, and new modifiables) and clear unshare_* bits on unexecuted regs.
    remove_zero_count_regs(zero_count_regs_initial, zero_count_regs);

    release_scratch_list(); // zero_count_regs
    release_scratch_list(); // zero_count_regs_initial
    release_scratch_list(); // unshared_regs

#ifdef DEBUG_MACHINE
    check_force_counts();

    for(int r=1;r<regs.size();r++)
    {
        if (regs.is_free(r)) continue;

        if (reg_is_changeable_or_forcing(r) and reg_is_forced(r))
            assert(reg_exists(r));
    }
#endif

    // 9. Handle moving steps out of the root.
    unregister_effects_for_bumped_steps();

    // 10. Mark the current token as a previous_program_token.
    mark_as_program_execution_token(t);

    auto* vm_result2 = &tokens[t2].vm_result;
    auto* vm_step2   = &tokens[t2].vm_step;

    total_results_invalidated += (vm_result2->delta().size() - n_delta_result0);
    total_steps_invalidated += (vm_step2->delta().size() - n_delta_step0);

    total_results_scanned += vm_result2->delta().size();
    total_steps_scanned += vm_step2->delta().size();

#if DEBUG_MACHINE >= 2
    check_used_regs();
#endif

}

void reg_heap::check_unshare_regs(int t)
{
    assert(t >= 0);

#ifdef DEBUG_MACHINE
    const auto& delta_result = tokens[t].vm_result.delta();
    const auto& delta_step = tokens[t].vm_step.delta();

    // All the regs with delta_result set have results invalidated in t
    for(auto [r,_]: delta_result)
    {
        prog_temp[r].set(unshare_result_bit);
        assert(prog_temp[r].test(unshare_result_bit));
    }

    // All the regs with delta_step set have steps (and results) invalidated in t
    for(auto [r,_]: delta_step)
    {
        prog_temp[r].set(unshare_step_bit);
        assert(prog_temp[r].test(unshare_result_bit));
        assert(prog_temp[r].test(unshare_step_bit));
    }

    for(int j=0;j<delta_step.size();j++)
        if (auto [r,_] = delta_step[j]; has_step1(r))
            for(int r2: step_for_reg(r).created_regs)
            {
                if (prog_steps[r2] > 0)
                {
                    assert(reg_is_changeable(r2));
                    assert(prog_temp[r].test(unshare_step_bit));
                }
                assert(prog_temp[r].test(unshare_result_bit));
            }

    // Erase the marks that we made on prog_temp.
    for(auto [r,_]: delta_result)
    {
        prog_temp[r].reset(unshare_result_bit);
        prog_temp[r].reset(unshare_step_bit);
    }
#endif
}

void reg_heap::maybe_unshare_regs(int t)
{
    // parent_token(t) should be the root.
    assert(is_root_token(parent_token(t)));
    assert(directed_token_type(t) != token_type::reverse_set);

    if (directed_token_type(t) == token_type::set)
    {
        unshare_regs1(t);

        tokens[t].utype = token_type::set_unshare;
    }
    else if (not is_root_token(parent_token(t)) or not tokens[t].flags.test(0))
        check_unshare_regs(t);
}
