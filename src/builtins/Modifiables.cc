#pragma clang diagnostic ignored "-Wreturn-type-c-linkage"
#include "computation/machine/value-args.hh"
#include "computation/machine/effects.hh"
#include "computation/operations.hh"
#include "util/myexception.hh"
#include "computation/machine/graph_register.hh"
#include "computation/runtime/modifiable.hh"
#include "computation/runtime/interchangeable.hh"

using boost::dynamic_pointer_cast;

using std::optional;
using std::vector;

extern "C" closure value_function_registerPrior(const ValueArgs& args)
{
    // We are supposed to evaluate the random_variable before we register
    int r_from_dist = args.retain_used_value(0);

    const auto& prob_value = args.value(1);
    auto prob = prob_value.as_<Box<ProbDensity>>().value();

    int r_prob = args.source_reg(1);

    r_prob = args.memory().follow_reg_ref_no_force(r_prob);

    object_ptr<effect> e(new register_prior(r_from_dist, r_prob, prob));

    int r_effect = args.allocate(closure(e));

    return args.register_effect(r_effect);
}

extern "C" closure value_function_registerLikelihood(const ValueArgs& args)
{
    int r_from_dist = args.retain_used_value(0);

    // We are supposed to evaluate the likelihood before we register
    const auto& prob_value = args.value(1);
    auto prob = prob_value.as_<Box<ProbDensity>>().value();

    int r_prob = args.source_reg(1);

    r_prob = args.memory().follow_reg_ref_no_force(r_prob);

    object_ptr<effect> e(new register_likelihood(r_from_dist, r_prob, prob));

    int r_effect = args.allocate(closure(e));

    return args.register_effect(r_effect);
}

// Q. How do we ensure that each call is unique?
//    We don't have a state thread...

extern "C" closure value_function_registerInEdge(const ValueArgs& args)
{
    int r_from_var = args.reg_for_slot(0);
    int r_to_dist  = args.retain_used_value(1);
    std::string role = args.value(2).as_string();

    R::Exp E = R::ConstructorApp("Effect.InEdge", 3,
                                 {R::IndexVar(0), r_to_dist, role});

    int r_effect = args.allocate(closure{std::move(E), {r_from_var}});

    return args.register_effect(r_effect);
}

extern "C" closure value_function_registerOutEdge(const ValueArgs& args)
{
    int r_from_dist = args.retain_used_value(0);
    int r_to_var    = args.memory().follow_reg_ref(args.source_reg(1));

    R::Exp E = R::ConstructorApp("Effect.OutEdge", 2,
                                 {R::IndexVar(1), R::IndexVar(0)});

    int r_effect = args.allocate(closure{std::move(E), {r_from_dist, r_to_var}});

    return args.register_effect(r_effect);
}

extern "C" closure value_function_registerDist(const ValueArgs& args)
{
    std::string name = args.value(0).as_string();

    int observation = args.value(1).as_cpp_int();

    // The effect to register the sampling event is self-referential,
    // so we need to allocate the location BEFORE we construct the object.

    int r_effect = args.allocate_reg();

    auto& M = args.memory();
    // Keep the creation ID on the event so re-registering it preserves its order.
    R::Exp E = R::ConstructorApp("Effect.Dist", 4,
                                 {R::IndexVar(0), observation, name, M.next_sampling_event_id++});
    M.set_C(r_effect, closure{std::move(E), {r_effect}});

    return args.register_effect(r_effect);
}

extern "C" closure value_function_registerDistProperty(const ValueArgs& args)
{
    int r_from_dist = args.retain_used_value(0);
    int r_to_prop = args.reg_for_slot(1);
    std::string property = args.value(2).as_string();

    R::Exp E = R::ConstructorApp("Effect.DistProperty", 3,
                                 {r_from_dist, property, R::IndexVar(0)});

    int r_effect = args.allocate(closure{std::move(E), {r_to_prop}});

    return args.register_effect(r_effect);
}

extern "C" closure value_function_getProperties(const ValueArgs& args)
{
    auto& M = args.memory();

    // 1. Get the reg for the observed/sampled variable

    // NOTE: If we are getting properties for e.g. (data !! 2), then we might need to perform
    //       some computation to find the reg that is annotated as being observed.

    // QUESTION: If this is a SAMPLED (not observed) variable, will this find the modifiable or the value?
    //           We want the modifiable.

    int r_var = args.value_reg(0);

    // 2. Find the distribution from which it was sampled / observed
    auto it1 = M.out_edges_to_var.find(r_var);
    if (it1 == M.out_edges_to_var.end())
        throw myexception()<<"This reg is not a random variable!";
    auto& to_var = it1->second;
    if (to_var.size() > 1)
        throw myexception()<<"This data has been observed more than once!";

    int s_dist = *to_var.begin();

    // 3. Get the properties from the distribution
    auto& dist_properties = M.dist_properties;

    auto it = dist_properties.find(s_dist);
    if (it == dist_properties.end())
        throw myexception()<<"No properties for distribution!";

    // 4. Get the "properties" property.
    int r_properties_effect = it->second.at("properties");
    int r_properties = M.closure_at(r_properties_effect).Env[0];

    return {R::IndexVar(0), {r_properties}};
}

extern "C" closure value_function_modifiable(const ValueArgs& args)
{
    int r_value = args.reg_for_slot(0);

    // Allocate a reg, and fill it with a modifiable of the correct index
    return {R::OperationApp(new modifiable, {R::IndexVar(0)}), {r_value}};
}


extern "C" closure value_function_changeable_apply(const ValueArgs& args)
{
    args.make_changeable();

    int f_reg = args.reg_for_slot(0);
    int x_reg = args.reg_for_slot(1);

    return {R::apply(R::IndexVar(1), {R::IndexVar(0)}), {f_reg, x_reg}};
}


extern "C" closure value_function_modifiable_apply(const ValueArgs& args)
{
    int f_reg = args.reg_for_slot(0);
    int x_reg = args.reg_for_slot(1);

    // Allocate a reg, and fill it with a modifiable of the correct index
    return {R::OperationApp(new modifiable, {R::IndexVar(1), R::IndexVar(0)}), {f_reg, x_reg}};

}


extern "C" closure value_function_interchangeable(const ValueArgs& args)
{
    int f_reg = args.reg_for_slot(0);
    int x_reg = args.reg_for_slot(1);

    // Allocate a reg, and fill it with a modifiable of the correct index
    return {R::OperationApp(new interchangeable, {R::IndexVar(1), R::IndexVar(0)}), {f_reg, x_reg}};
}


// See: builtins/Prelude.cc - builtin_function_seq( )
// See: computation/operations.{H,cc} - struct Seq, seq_op(OperationArgs&)
extern "C" closure value_function_withEffect(const ValueArgs& args)
{
    int R = args.reg_for_slot(1);

    return {Runtime::IndexVar(0),{R}};
}
