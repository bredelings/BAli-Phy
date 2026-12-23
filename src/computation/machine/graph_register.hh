#ifndef GRAPH_REGISTER_H
#define GRAPH_REGISTER_H

#include "config.h"

#include <string>
#include <vector>
#include <unordered_set>
#include <unordered_map>
#include <cstdint>
#include "computation/object.hh"
#include <utility>
#include "computation/closure.hh"
#include "pool.hh"
#include "computation/program.hh"
#include "computation/fresh_vars.hh"
#include <boost/container/small_vector.hpp>
#include <boost/multi_index_container.hpp>
#include <boost/multi_index/hashed_index.hpp>
#include <boost/multi_index/identity.hpp>
#include <boost/multi_index/sequenced_index.hpp>
#include "computation/loader.hh"
#include "computation/machine/eval_result.hh"
#include "util/assert.hh"
#include "util/bitmask.hh"
#include "mcmc/prob_ratios.hh"
#include "mapping.hh"
#include "effects.hh"

namespace Runtime
{
    struct Exp;
}

struct prev_prog_token_t
{
    int token;
    std::optional<int> index;
    bool can_revert;
    prev_prog_token_t(int i, std::optional<int> oi, bool b):token(i),index(oi),can_revert(b) {}
};

enum class use_force_mode : unsigned char {use, force};

struct use_force_edge
{
    use_force_mode mode;
    // reg is the observed demand target.  USE edges also use target/back_index
    // for invalidation backrefs; FORCE edges leave them zero.
    int reg;
    int target;
    int back_index;
};

#ifdef DEBUG_DEPENDENT_REPLAY
// Requests need not create an edge; a USE request can also produce a FORCE edge.
// Only kinds and edge positions are retained: raw request addresses may be reclaimed by GC.
struct DependentDemandObservation
{
    use_force_mode mode;
    int edge_index;
};

bool trace_dependent_replay();
#endif

struct Step
{
    int source_reg = -1;

    int call = 0;

    // NOTE: There is a space-time trade-off in the number of use/force edges here.
    //       However, small_vector< ,1> takes little or no extra space, and noticeably saves time.

    /// Does C reduce to another reg that we need to evaluate to get the true value?
    std::optional<std::tuple<int,int,int>> call_edge;

    /// Dependent USE/FORCE edges discovered while executing this step.
    boost::container::small_vector<use_force_edge, 2> used_forced_regs;
#ifdef DEBUG_DEPENDENT_REPLAY
    std::vector<DependentDemandObservation> dependent_observations;
#endif

    boost::container::small_vector< int, 2 > created_regs;

    bitmask_8 flags;
    int pending_effect_slot = -1;

    // Bit 6 for being an effect step.

    bool has_effect() const;

    void mark_with_effect();

    // Bit 5 for being on the pending-registration list.

    bool has_pending_effect_registration() const;

    void set_pending_effect_registration();

    void clear_pending_effect_registration();

    // Bit 4 for being on the pending-unregistration list.

    bool has_pending_effect_unregistration() const;

    void set_pending_effect_unregistration();

    void clear_pending_effect_unregistration();

    // End bits

    void clear();

    void check_cleared() const;

    Step& operator=(const Step&) = delete;
    Step& operator=(Step&&) noexcept;

    Step() = default;

    Step(const Step&) = delete;
    Step(Step&&) noexcept;
};

// Bits in on regs[r].flags
constexpr int reg_is_on_stack_bit = 3;
constexpr int reg_is_unforgettable_bit = 4;
constexpr int reg_is_always_evaluated_bit = 6;
constexpr int reg_is_pinned_bit = 7;

constexpr int non_computed_index = -1;

constexpr int non_existant_index = -2;

enum class token_type {none,root,set,set_unshare,execute,execute2,reverse_set,reverse_set_unshare,reverse_execute,reverse_execute2};

token_type reverse(token_type);

std::ostream& operator<<(std::ostream& o, token_type);

class effect;

class reg
{
public:
    /* The closure */
    closure C;

    enum class type_t
    {
        unevaluated=0,
        ref_no_force=1,
        constant=2,
        changeable=3,
        ref_with_force=4
    };

    type_t type = type_t::unevaluated;

    /// Which regs were used or forced to reduce this expression, in observation order.
    boost::container::small_vector<use_force_edge, 2> used_forced_regs;

    /// Which regs (reg,edge-index) USE this reg?
    boost::container::small_vector<std::pair<int,int>, 2> used_by_reg;

    /// Which steps (step,edge-index) dynamically USE this reg?
    boost::container::small_vector<std::pair<int,int>, 2> used_by_step;

    /// Which reduction values made use of the value of this expression (via call)
    boost::container::small_vector<int, 5> called_by;

    std::optional<std::pair<int, int>> created_by_step;

    bitmask_8 flags;

    void mark_unconditionally_evaluated();
    bool is_unconditionally_evaluated() const;

    void clear();

    void check_cleared() const;

    reg& operator=(const reg&) = delete;
    reg& operator=(reg&&) noexcept;

    reg() = default;

    reg(const reg&) = delete;
    reg(reg&&) noexcept;
};

struct set_op
{
    int reg;
    closure value;
};

struct interchange_op
{
    int r1;
    int r2;
};

typedef std::variant<set_op, interchange_op> set_interchange_op;

// These bits are used in evaluation as well as unsharing.

constexpr int unshare_result_bit = 1;
constexpr int unshare_step_bit   = 2;
constexpr int unshare_count_bit  = 3;
// An invalid step had its demands removed, or a valid step's only demand (its call)
// was deferred. Evaluation counts the demands as it replays or follows the step.
constexpr int step_edges_uncounted_bit = 4;
// This bit can only be set if unshare_result_bit was originally set.
// If we don't follow this rule, it could be set on regs not in unshared_regs,
//   and then it might not get cleared.
// It is only tested in one place - force_regs_check_same_inputs( ).
constexpr int different_result_bit = 5;
constexpr int initially_unforced_bit = 6;
// The old and new sources of an interchanged step differed in whether they were forced.
// Phase 4a handles additions and leaves removals for 4c.
constexpr int interchange_count_changed_bit = 7;

// Keep one temporary effect handler installed for exactly this lexical scope.
template<class Handler>
class handler_registration
{
    std::vector<Handler>& handlers;

public:
    template<class F>
    handler_registration(std::vector<Handler>& handlers_, F&& handler): handlers(handlers_)
    {
        handlers.emplace_back(std::forward<F>(handler));
    }

    handler_registration(const handler_registration&) = delete;
    handler_registration& operator=(const handler_registration&) = delete;

    ~handler_registration() noexcept
    {
        assert(not handlers.empty());
        handlers.pop_back();
    }
};

// How do we handle parameters?
// * well, parameters could be reg's, so that a separate reg must be a separate parameter.
// * how, then, do we handle reg NAME's, if reg's are not uniquely identified by their names?

class reg_heap: public Object
{
    pool<reg> regs;

    mutable pool<Step> steps;

    mutable int n_active_scratch_lists = 0;
    mutable std::vector< object_ptr<Vector<int> > > scratch_lists;

    std::vector<std::function<void(int, int)>> register_dist_handlers;
    std::vector<std::function<void(int, int)>> unregister_dist_handlers;

    std::vector<std::function<void(const register_prob&, int)>> register_likelihood_handlers;
    std::vector<std::function<void(const register_prob&, int)>> unregister_likelihood_handlers;

    std::vector<std::function<void(const register_prob&, int)>> register_prior_handlers;
    std::vector<std::function<void(const register_prob&, int)>> unregister_prior_handlers;
public:
    std::vector<std::function<void(int, int)>>   register_tk_handlers;
    std::vector<std::function<void(int, int)>> unregister_tk_handlers;

private:
    void resize(int s);

    void reclaim_used(int);

    bool reg_is_called_by(int, int) const;
    bool reg_is_used_by_reg(int, int) const;
    bool reg_is_used_by_step(int, int) const;
    bool reg_is_forced_by(int, int) const;
    bool reg_is_forced_by_step(int, int) const;

    void allocate_identifiers_for_program();

public:
    const closure& closure_at(int r) const {assert(r>0); return regs.access(r).C;}
    const closure& operator[](int r) const {return closure_at(r);}

    bool reg_is_used(int r) const {return regs.is_used(r);}
    reg::type_t reg_type(int r) const {return regs.access(r).type;}
    bool reg_is_contingent(int r) const;
    bool reg_exists(int r) const;
    bool step_exists_in_root(int s) const;
    size_t size() const;

    reg_heap* clone() const {std::abort();}

    void check_used_regs_in_token(int) const;
    void check_used_regs() const;
    void check_used_regs1() const;

    void collect_garbage();
    void trace_root();
    void trace(std::vector<int>& remap);
    void trace_and_reclaim_unreachable();
    bool reg_is_evaluated(int r) const;
    bool reg_is_unevaluated(int r) const;
    void mark_reg_unevaluated(int r);
    bool reg_is_constant(int r) const;
    void mark_reg_constant(int r);
    bool reg_is_changeable(int r) const;
    void mark_reg_changeable(int r);
    bool unevaluated_reg_is_ref_no_force(int r) const;
    bool reg_is_ref_no_force(int r) const;
    void mark_reg_ref_no_force(int r);
    bool reg_is_ref_with_force(int r) const;
    void mark_reg_ref_with_force(int r);
    bool reg_is_changeable_or_forcing(int r) const;
    bool reg_is_to_changeable(int r) const;
    bool reg_has_forces(int r) const;
    std::optional<int> reg_has_single_force(int r) const;
    bool reg_is_on_stack(int r) const;
    bool regs_maybe_different_value(int r1, int r2) const;
    bool reg_is_unforgettable(int r) const;
    bool reg_is_forgettable(int r) const;
    void mark_reg_unforgettable(int r);
    bool reg_is_pinned(int r) const;
    void mark_reg_pinned(int r);

    void set_used_reg(int r1, int r2);
    int set_forced_reg(int r1, int r2);
    void set_used_reg_for_step(int s1, int r2);
    int set_forced_reg_for_step(int s1, int r2);
    void set_call(int s, int r2, bool = false);
    void destroy_step_and_created_regs(int s);
    void destroy_all_computations_in_token(int t);
    void clear_call(int s);
    void clear_call_for_reg(int R);
    void clear_C(int R);
    void set_C(int R, closure&& C);
    int allocate();
    int allocate_reg_from_step(int s);
    int allocate_reg_from_step(int s, closure&& C);
    void mark_reg_created_by_step(int r, int s);
    void mark_step_with_effect(int s);
    void check_reg_vars_are_pinned(const Runtime::Exp&) const;
    Runtime::TrimmedExp translate_refs(const Runtime::TrimmedExp&);

    void get_roots(std::vector<int>&, bool keep_identifiers=true) const;

    // the list of expressions that we are temporarily evaluating
    std::vector<int> temp;
  
    // the list of expressions that we are interested in evaluating.
    std::vector<int> heads;

    std::map<std::string,int> named_heads;

    int add_named_head(const std::string&, int);
    std::optional<int> lookup_named_head(const std::string&);

    std::optional<int> main_head;
    std::optional<int> program_result_head;
    std::optional<int> logging_head;
    std::optional<int> perform_io_reg_;

    /// Return the pinned global register for unsafePerformIO.
    /// Runtime perform calls use this directly instead of adding a closure Env slot.
    int perform_io_reg();

    // the list of regs that are currently being evaluated
    std::vector<int> stack;

    void stack_push(int r);
    void stack_pop(int r);
    int stack_pop();

    std::set<int> find_affected_sampling_events(int c, const std::function<void()>& do_changes);

private:
    void do_pending_effect_registrations();

    void do_pending_effect_unregistrations();

    void mark_effect_to_register_at_step(int s);

    void unmark_effect_to_register_at_step(int s);

    void mark_effect_to_unregister_at_step(int s);

    void unmark_effect_to_unregister_at_step(int s);

    void note_step_not_in_root(int s);

    void note_step_in_root(int s);

#ifdef DEBUG_DEPENDENT_REPLAY
    friend class OperationArgs;
#endif
    friend class RegOperationArgs1Changeable;
    friend class RegOperationArgs1Unevaluated;
    friend class RegOperationArgs2Changeable;
    friend class RegOperationArgs2Unevaluated;

    void _register_effect_at_reg(int r, int s);

    void _unregister_effect_at_reg(int r, int s);

public:
    bool step_has_effect(int s) const;

    const closure& get_effect(int s) const;

private:
    void compute_initial_force_counts();
    void mark_unconditional_regs();
    void first_evaluate_program(int r_prog, int r_log, int c);

    bool simple_set_path_to(int child_token) const;

    std::vector<set_interchange_op> find_set_regs_on_path(int child_token) const;

    int force_simple_set_path_to_PPET(int c);

    void unshare_and_evaluate_program(int c);

public:
    const closure& evaluate_program(int c);

    /* ---- */

    ProbDensity prior_for_context(int c);

    ProbDensity likelihood_for_context(int c);

    ProbDensity probability_for_context(int c);

    prob_ratios_t probability_ratios(int c1, int c2);

    // the likelihood term
    std::unordered_map<int, register_prob> likelihood_terms;

    void register_likelihood_(const register_prob& E, int s);
    void unregister_likelihood_(const register_prob& E, int s);

    // the prior terms
    std::unordered_map<int, register_prob> prior_terms;

    void   register_prior(const register_prob& e, int s);
    void unregister_prior(const register_prob& e, int s);

    int next_interchangeable_id = 0;
    std::uint64_t next_interchangeable_serial = 0;
    std::map<int, std::map<std::uint64_t, int>> interchangeables;

    void   register_interchangeable(const RegisterInterchangeable& I, int s);
    void unregister_interchangeable(const RegisterInterchangeable& I, int s);

    // Visit registrations in arrival order when assigning the scheduler's random draws.
    using kernel_registrations = boost::multi_index_container<int, boost::multi_index::indexed_by<
        boost::multi_index::sequenced<>, boost::multi_index::hashed_unique<boost::multi_index::identity<int>>>>;
    kernel_registrations transition_kernels_;

    const auto& transition_kernels() const { return transition_kernels_; }

    void   register_transition_kernel(int r, int s);
    void unregister_transition_kernel(int r, int s);

    // the list of transition kernels
    std::unordered_set<int> loggers_;

    const std::unordered_set<int>& loggers() const;

    void   register_logger(int r, int s);
    void unregister_logger(int r, int s);

    haskell_int next_sampling_event_id = 0;

    // Since there is only one out-edges, should we remove this?
    // No, if we observe the same data twice, we still need separate sampling events.
    std::map<int, std::string> dist_type;

    // For each distribution, the argument name should be unique.
    std::map<int, std::map<std::string, int>> in_edges_to_dist;
    // NOTE: no indexing by node (->dist) because node is lazily evaluated.

    // FIXME: Use boost::multi-index?
    std::map<int, int> out_edges_from_dist;
    std::map<int, std::set<int>> out_edges_to_var;
    std::map<int, std::map<std::string, int>> dist_properties;

    void register_in_edge(int r, int s);
    void unregister_in_edge(int r, int s);

    void register_out_edge(int r, int s);
    void unregister_out_edge(int r, int s);

    void   register_dist(int r, int s);
    void unregister_dist(int r, int s);

    void register_dist_property(int r, int s);
    void unregister_dist_property(int r, int s);

    /// Probably this would be non-parameter identifiers
    std::map<std::string, int> identifiers;
  
    std::unique_ptr<Program> program;

    FreshVarState fresh_var_state;

    std::vector<std::string> args;

    // Basename used by the Haskell System.Environment.getProgName interface.
    std::string prog_name;

    // FIXME: maybe this should really take a FastString = (String, Int)
    /// Get the memory location (reg) for a given identifier (string)
    int reg_for_id(const Runtime::GlobalVar&);

    /// Resolve runtime globals and verify that direct register references are pinned.
    Runtime::Exp translate_refs(const Runtime::Exp& R);

    closure preprocess(Runtime::Exp E, closure::Env_t Env = {});

    closure preprocess(const Core::Exp<>& E);

    /*----- Modifiable regs ----*/
private:
    std::optional<int> find_update_modifiable_reg(int& R);

public:
    std::optional<int> find_modifiable_reg(int R);

    std::optional<int> find_precomputed_const_or_modifiable_reg(int r);
    std::optional<int> find_precomputed_const_or_modifiable_reg_in_context(int r, int c);
    int find_const_or_modifiable_reg_in_context(int r, int c);

    std::optional<int> find_precomputed_modifiable_reg_in_context(int R, int c);

    std::optional<int> find_precomputed_interchangeable_reg(int R);
    std::optional<int> find_precomputed_interchangeable_reg_in_context(int R, int c);

    std::optional<int> find_modifiable_reg_in_context(int R, int c);

    std::optional<int> compute_expression_is_modifiable_reg(int index);

    /*----- Random variables ----*/
public:

    /*----- Token manager ------*/

    std::int64_t total_tokens_created = 0;

    struct Token
    {
        // The context this context is derived from.
        std::optional<int> parent;
        // Contexts that are derived from this one.
        std::vector<int> children;
        // Order of token creation.
        std::int64_t creation_time = -1;

        // Contexts that point here
        std::vector<int> context_refs;
        bool is_referenced() const {return not context_refs.empty() or not prev_prog_active_refs.empty();}
        bool is_root() const {return not parent.has_value();}
        std::vector<int> neighbors() const;
    
        /// Mapping from closures to steps/results
        const auto& delta_force_count() const { return vm_force_count.delta(); }
        const auto& delta_result() const { return vm_result.delta(); }
        const auto& delta_step() const {return vm_step.delta(); }

        mapping vm_result;
        mapping vm_step;
        mapping vm_force_count;
        int n_modifiables_set = 0;

        std::vector<interchange_op> interchanges;

        boost::container::small_vector< int, 2> prev_prog_active_refs;
        boost::container::small_vector< int, 2> prev_prog_inactive_refs;
        std::optional<prev_prog_token_t> prev_prog_token;

        token_type utype = token_type::none;
        bool used = false;
        bitmask_8 flags;
    };

    void set_prev_prog_token(int t, std::optional<prev_prog_token_t> prev_prog_token);
    std::optional<int> unset_prev_prog_token(int t);
    std::optional<int> get_prev_prog_token_for_token(int t) const;
    std::optional<int> get_prev_prog_token_for_context(int c) const;
    bool is_program_execution_token(int) const;

    bool token_younger_than(int t1, int t2) const;
    bool token_older_than(int t1, int t2) const;
    std::vector<int> younger_neighbors(int t) const;
    std::optional<int> older_child(int t) const;
    std::optional<int> older_parent(int t) const;
    std::optional<int> older_neighbor(int t) const;
    std::optional<int> execution_neighbor(int t) const;
    token_type undirected_token_type(int t) const;
    token_type directed_token_type(int t) const;
    int revert_token(int t) const;
    std::vector<int> equivalent_tokens(int t) const;
    std::vector<int> equivalent_contexts(int c) const;

private:
    int root_token = -1;

    /// The roots for each token
    std::vector<Token> tokens;

    /// The list of unused_tokens
    std::vector<int> unused_tokens;

    std::vector<int> prog_steps;
    std::vector<int> prog_results;
    std::vector<int> prog_force_counts;
    mutable std::vector<bitmask_8> prog_temp;
    mutable std::vector<bitmask_8> prog_unshare;

    struct pending_effects
    {
        std::vector<int> slots;   // Positive step IDs in enqueue order, with zero for a canceled entry.
        size_t live = 0;
    };

    pending_effects pending_registrations, pending_unregistrations;
    void enqueue_effect(pending_effects&, int s);
    void remove_pending_effect(pending_effects&, int s);

public:

    /// Is a particular token unused?
    bool token_is_used(int) const;

    void check_tokens() const;

    /// How many tokens are there, maximum?
    int get_n_tokens() const {return tokens.size();}
    int get_n_active_tokens() const {return tokens.size() - unused_tokens.size();}

    const Token& get_token(int t) const {return tokens[t];}

    /// Acquire an unused token
    int get_unused_token(token_type type, std::optional<int> prev);

    /// Report all used tokens
    std::vector<int> get_used_tokens() const;

    /// Releases the token, and also the parent if its an unreferenced knuckle
    int release_unreferenced_tips(int);

    /// Release the tip token
    void release_tip_token(int);

    /// Merge the knuckle token and release it
    int release_knuckle_tokens(int);

    void capture_parent_token(int);

    bool is_terminal_token(int) const;

    bool is_root_token(int) const;

    int get_root_token() const;

    int parent_token(int) const;

    const std::vector<int>& children_of_token(int) const;

    int degree_of_token(int) const;

    /// Acquire a copy of a token
    int make_child_token(int c, token_type type);

    /// Make a child of the current token, point to the child, and unreference the current token.
    int switch_to_child_token(int c, token_type type);

    void merge_split_mappings(const std::vector<int>&);

    /*------------- Stuff for context indices -----------*/
    std::vector<int> unused_contexts;

    std::vector<int> token_for_context_;

    int get_n_contexts() const { return token_for_context_.size(); }

    int get_n_active_contexts() const { return get_n_contexts() - unused_contexts.size(); }

private:
    std::pair<int,std::optional<int>> unset_token_for_context_no_release_tips_(int c);

    void set_token_for_unset_context_(int c, int t);

    // This is the safe interface that allows resetting things and releases unreferenced tips.
    void set_token_for_context(int c, std::optional<int> t);

    int get_new_context();

public:
    int copy_context(int);

    /// Make the context point to the token of another context
    void switch_to_context(int c1, int c2);

    int get_first_context(int r_prog, int r_log);

    void release_context(int);

    int token_for_context(int) const;

    const closure& get_reg_value_in_context(int& R, int c);

private:
    void interchange_regs_in_context_(int r1, int r2, int c);

public:
    void interchange_regs_in_context(int r1, int r2, int c);

    int set_reg_value_in_context(int index, closure&& C, int c);

    int get_modifiable_value_in_context(int R, int c);

    /*------------------------------------------------*/

    const std::vector<int>& get_temp_heads() const {return temp;}

    const std::vector<int>& get_heads() const {return heads;}

    const std::map<std::string,int>& get_identifiers() const {return identifiers;}
    std::map<std::string,int>& get_identifiers()       {return identifiers;}

    /// Find out which reg the head `index` points to.
    int reg_for_head(int index) const;

    /// Make heads[index] point to r
    int set_head(int index, int r);
    int set_head(int index, closure&& C);

    /// Allocate a reg in context t and put it on the top of the head stack.
    int allocate_head(closure&& C);
    int add_compute_expression(const Core::Exp<>&);
    int add_compute_closure(closure&&);

    /// Allocate a reg in context t and put it on the top of the temporary-head stack.
    int push_temp_head();
    int push_temp_head(closure&& C);

    /// Deallocate the temporary head on the top of the temporary-head stack.
    void pop_temp_head();

    /// Add a new identifier, pointing to a newly allocated location
    int add_identifier(const std::string&);

    /*----- Graph walking ------*/
    friend void write_dot_graph(const reg_heap&, std::ostream&);

    void find_all_regs_in_context(int, bool, std::vector<int>&) const;
    void find_all_used_regs_in_context(int, bool, std::vector<int>&) const;

    void find_all_regs_in_context_no_check(int, bool, std::vector<int>&) const;
    void find_all_regs_in_context_no_check(int, std::vector<int>&,std::vector<int>&) const;

    std::vector<int> find_all_regs_in_context(int, bool) const;
    std::vector<int> find_all_used_regs_in_context(int, bool) const;

    std::vector<int> find_all_regs_in_context_no_check(int, bool) const;

    /*----- Virtual memory ------*/
    int step_index_for_reg(int r) const;
    const Step& step_for_reg(int r) const ;
    Step& step_for_reg(int r);
    bool has_step1(int r) const;
    bool has_step2(int r) const;
    bool has_result1(int r) const;
    bool has_result2(int r) const;
    bool reg_has_value(int r) const;
    int follow_reg_ref(int r) const;
    int follow_reg_ref_target(int r) const;
    int follow_reg_ref_no_force(int r) const;
    int follow_single_force_ref(int r) const;

    // Retarget only the value reference, leaving FORCE edges and counts unchanged.
    // Embedded RegRefs require pinned targets; other targets belong in the closure environment.
    void retarget_reg_ref(int r, int target)
    {
        assert(regs.is_used(target));
        auto& C = regs[r].C;
        if (auto index = C.get_code().to<Runtime::IndexVar>())
        {
            assert(index->index >= 0 and index->index < C.Env.size());
            C.Env[C.Env.size() - 1 - index->index] = target;
        }
        else
        {
            assert(C.get_code().to<Runtime::RegRef>());
            if (reg_is_pinned(target))
                C = closure(Runtime::RegRef(target));
            else
                C = closure(Runtime::IndexVar(0), {target});
        }
    }
    bool reg_is_forced(int r) const;
    int inc_count(int r);
    int dec_count(int r);

    // Account for a recorded FORCE edge after evaluation. Bypassing an unforced single-force
    // reference transfers its outgoing count to this edge; replay may already supply another.
    void count_new_force_edge(int evaluated_reg, int destination, bool count_already_restored)
    {
        const bool supplied_by_wrapper =
            destination != evaluated_reg and not reg_is_forced(evaluated_reg);

        if (count_already_restored)
        {
            // Both counts describe the same replacement edge. Removing the duplicate must
            // leave the destination forced, so no outgoing counts need to be released.
            if (supplied_by_wrapper)
                dec_count(destination);
        }
        else if (not supplied_by_wrapper)
            inc_count(destination);

        assert(reg_is_forced(destination));
    }
    int result_for_reg(int r) const;
    bool reg_has_call(int r) const;
    int call_for_reg(int r) const;
    bool force_regs_check_same_inputs(int r, int& replayed_prefix);
    void force_reg_no_call(int r);
    void force_reg_with_call(int r);

    const closure& access_value_for_reg(int R1) const;

    const closure& value_for_precomputed_reg(int r) const;

    int remove_shared_result(int t, int r);

    int get_shared_step(int r);

    int add_shared_step(int r);

    void clear_step(int r);
    void clear_result(int r);

    void clear_back_edges_for_reg(int r, bool creator_survives=true);
    void clear_back_edges_for_step(int s);

    void check_back_edges_cleared_for_reg(int r) const;
    void check_back_edges_cleared_for_step(int s) const;

    int value_for_reg(int r) const;

    void set_result_for_reg(int r1);

    std::optional<int> creator_step_for_reg(int r) const;
    std::vector<int> used_regs_for_reg(int r) const;
    std::vector<int> forced_regs_for_reg(int r) const;

    void reroot_at(int t);

    void reroot_at_token(int t);
    void reroot_at_context(int c);

    /*----- Graph splitting -----*/
    /// Update the value of a non-constant, non-computed index
    void interchange_regs(int r1, int r2, int t);
    int set_reg_value(int index, closure&&, int t, bool unsafe = false);
    bool reg_is_shared(int t, int r) const;
    void check_created_regs_unshared(int t1);
    void unshare_regs1(int t1);

    void find_unshared_regs(std::vector<int>&, std::vector<int>&, int t);
    void tweak_deltas_and_unshare_bits(int t);
    void reroot_at_token_with_tweaked_deltas_and_bits(int t);
    void increment_counts_from_new_step_demands();
    void evaluate_unconditional_regs(const std::vector<int>& unshared_regs);
    void decrement_counts_from_invalid_step_demands(const std::vector<int>&, std::vector<int>&);
    void evaluate_forced_invalid_regs(const std::vector<int>&);
    void cleanup_count_deltas_and_bits();
    void remove_zero_count_regs(const std::vector<int>&, const std::vector<int>&);
    void unregister_effects_for_bumped_steps();
    void mark_as_program_execution_token(int t);
    void check_force_counts() const;
    void unshare_regs2(int t1);

    void check_unshare_regs(int t);
    void maybe_unshare_regs(int t1);
    bool execution_allowed_at_root() const;

    EvalResult incremental_evaluate_in_context(int R, int c);

    EvalResult incremental_evaluate1(int R);

    EvalResult incremental_evaluate2(int R, bool);

    std::optional<int> precomputed_value_in_context(int R, int c);

private:
    class evaluation_stack_guard;

    EvalResult incremental_evaluate1_(int R);
    EvalResult incremental_evaluate1_changeable_(int R);
    EvalResult incremental_evaluate1_ref_with_force_(int R);
    EvalResult incremental_evaluate1_unevaluated_(int R);
    EvalResult incremental_evaluate2_(int R);
    EvalResult incremental_evaluate2_ref_with_force_(int R);
    EvalResult incremental_evaluate2_changeable_(int R);
    EvalResult incremental_evaluate2_unevaluated_(int R);
    int incremental_evaluate_unchangeable_(int R);

public:
  
    int incremental_evaluate_unchangeable(int R);

    const closure& lazy_evaluate1(int& R);

    const closure& lazy_evaluate2(int& R);

    const closure& lazy_evaluate(int& R, int c);

    const closure& lazy_evaluate_head(int h, int c);

    const closure& lazy_evaluate_unchangeable(int& R);

    std::vector<int>& get_scratch_list() const;
    void release_scratch_list() const;

    void run_main();
    
    reg_heap(std::unique_ptr<Program> P);
    reg_heap(const Program& P);
};

void write_dot_graph(const reg_heap& C, std::ostream& o);

void write_dot_graph(const reg_heap& C);


void write_token_graph(const reg_heap& C, std::ostream& o);

void write_token_graph(const reg_heap& C);

struct no_context: public std::exception
{
};

extern long total_reductions;
extern long total_reg_allocations;
extern long total_comp_allocations;
extern long total_reroot;
extern long total_tokens;

/// Inlined functions

inline bool reg_heap::reg_is_unevaluated(int r) const
{
    return regs.access(r).type == reg::type_t::unevaluated;
}

inline bool reg_heap::reg_is_evaluated(int r) const
{
    return not reg_is_unevaluated(r);
}

inline bool reg_heap::reg_has_forces(int r) const
{
    for(const auto& edge: regs[r].used_forced_regs)
        if (edge.mode == use_force_mode::force)
            return true;
    return false;
}

inline bool reg_heap::reg_is_on_stack(int r) const
{
    return regs[r].flags.test(reg_is_on_stack_bit);
}

inline bool reg_heap::reg_is_unforgettable(int r) const
{
    return regs[r].flags.test(reg_is_unforgettable_bit);
}

inline bool reg_heap::reg_is_forgettable(int r) const
{
    return not reg_is_unforgettable(r);
}

inline void reg_heap::mark_reg_unforgettable(int r)
{
    assert(reg_is_changeable(r));
    regs[r].flags.set(reg_is_unforgettable_bit);
}

inline bool reg_heap::reg_is_pinned(int r) const
{
    return regs[r].flags.test(reg_is_pinned_bit);
}

inline void reg_heap::mark_reg_pinned(int r)
{
    assert(r > 0);
    assert(regs.is_used(r));
    regs[r].flags.set(reg_is_pinned_bit);
}

inline void reg_heap::mark_reg_unevaluated(int r)
{
    regs[r].type = reg::type_t::unevaluated;
}

inline bool reg_heap::reg_is_constant(int r) const
{
    return regs.access(r).type == reg::type_t::constant;
}

inline void reg_heap::mark_reg_constant(int r)
{
    assert( reg_is_constant(r) or reg_is_unevaluated(r));

    regs[r].type = reg::type_t::constant;
}

inline bool reg_heap::reg_is_changeable(int r) const
{
    return regs.access(r).type == reg::type_t::changeable;
}

inline void reg_heap::mark_reg_changeable(int r)
{
    assert( reg_is_changeable(r) or reg_is_unevaluated(r));

    regs.access(r).type = reg::type_t::changeable;
}

inline bool reg_heap::unevaluated_reg_is_ref_no_force(int r) const
{
    return regs.access(r).type == reg::type_t::ref_no_force;
}

inline bool reg_heap::reg_is_ref_no_force(int r) const
{
    assert(not reg_is_unevaluated(r));
    return unevaluated_reg_is_ref_no_force(r);
}

inline void reg_heap::mark_reg_ref_no_force(int r)
{
    assert( unevaluated_reg_is_ref_no_force(r) or reg_is_unevaluated(r));
    assert( closure_at(r).is_reg_ref() );

    regs.access(r).type = reg::type_t::ref_no_force;
}

inline bool reg_heap::reg_is_ref_with_force(int r) const
{
    return regs.access(r).type == reg::type_t::ref_with_force;
}

inline void reg_heap::mark_reg_ref_with_force(int r)
{
    assert( reg_is_ref_with_force(r) or reg_is_unevaluated(r) );
    assert( closure_at(r).is_reg_ref() );

    regs.access(r).type = reg::type_t::ref_with_force;
}

inline bool reg_heap::reg_is_changeable_or_forcing(int r) const
{
    return regs.access(r).type >= reg::type_t::changeable;
}

inline bool reg_heap::reg_is_to_changeable(int r) const
{
    return reg_is_changeable(follow_reg_ref_target(r));
}

inline bool reg_heap::reg_is_forced(int r) const
{
    assert(reg_is_changeable_or_forcing(r) or reg_is_unevaluated(r));
    return prog_force_counts[r] > 0;
}

inline void reg_heap::note_step_not_in_root(int s)
{
    if (steps[s].has_effect())
    {
        if (steps[s].has_pending_effect_registration())
            unmark_effect_to_register_at_step(s);
        else
            mark_effect_to_unregister_at_step(s);
    }
}

inline void reg_heap::note_step_in_root(int s)
{
    if (steps[s].has_effect())
    {
        if (steps[s].has_pending_effect_unregistration())
            unmark_effect_to_unregister_at_step(s);
        else
            mark_effect_to_register_at_step(s);
    }
}

#endif
