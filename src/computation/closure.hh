#ifndef CLOSURE_H
#define CLOSURE_H

#include <cstdlib>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <utility>
#include <boost/container/small_vector.hpp>
#include "computation/object.hh"
#include "computation/haskell/ids.hh"  // for bool_true_name, bool_false_name
#include "computation/runtime/ast.hh"
#include "util/assert.hh"

struct closure
{
private:
    /// The runtime expression
    Runtime::Exp code;

public:
    typedef boost::container::small_vector<int,10> Env_t;
    /// The environment (regs bound to free variables of E).
    Env_t Env;

    /// Is the closure not empty
    operator bool() const {return bool(code);}

    bool has_code() const { return not code.empty(); }

    const Runtime::Exp& get_code() const {return code; }

    void set_code(Runtime::Exp e);

    bool operator==(const closure& C2) const {return code == C2.code and Env == C2.Env;}

    const Runtime::Exp& constructor_slot_ref(int i) const { return code.constructor_arg(i); }

    int reg_for_constructor_slot(int i) const;

    int n_constructor_slots() const { return code.num_constructor_args(); }

    bool is_reg_ref() const
    {
        return code.to<Runtime::IndexVar>() or code.to<Runtime::RegRef>();
    }

    std::optional<int> reg_for_code(const R::Exp& E) const;

    std::optional<int> reg_for_ref_maybe() const
    {
        return reg_for_code(code);
    }

    int reg_for_ref() const;

    int lookup_in_env(int i) const;

    /// Clear the closure.
    void clear();

    std::string print() const;

    closure& operator=(const closure& C)
    {
        code = C.code;
        Env = C.Env;
        return *this;
    }

    closure& operator=(closure&& C) noexcept
    {
        code = std::move(C.code);
        Env = std::move(C.Env);
        return *this;
    }

    // Default
    closure() = default;

    closure(const closure& C)
        :code(C.code),
         Env(C.Env)
    { }

    closure(closure&& C) noexcept
        :code(std::move(C.code)),
         Env(std::move(C.Env))
    { }

    // Constructing from runtime code.
    closure(Runtime::Exp e)
        :code(std::move(e))
    {
    }

    closure(Runtime::Exp e, const Env_t& E)
        :code(std::move(e)),
         Env(E)
    {
    }

    closure(Runtime::Exp e, std::initializer_list<int> E)
        :code(std::move(e)),
         Env(E)
    { }

    // Builtin-type arguments
    template <typename T>
    requires (std::same_as<T,int> or std::same_as<T,haskell_int>)
    closure(T x):closure(Runtime::Int(x)) {}

    closure(char32_t x):closure(Runtime::Char(x)) {}
    closure(char) = delete;
    closure(signed char) = delete;
    closure(unsigned char) = delete;

    template <typename T>
    requires std::same_as<std::remove_cvref_t<T>, double>
    closure(T x):closure(Runtime::Double(x)) {}

    template <typename T>
    requires std::same_as<std::remove_cvref_t<T>, log_double_t>
    closure(T x):closure(Runtime::Exp(x)) {}

    template <typename T>
    requires std::same_as<std::remove_cvref_t<T>, bool>
    closure(T x):closure(Runtime::Exp(x)) {}

    closure(std::string x):closure(Runtime::String(std::move(x))) {}

    closure(integer x):closure(Runtime::Integer(std::move(x))) {}

    closure(const Box<std::string>& x) = delete;

    closure(const Box<integer>& x) = delete;

    // Constructing w/o an environment
    closure(Object* o)
        :closure()
    {
        set_code(Runtime::Exp(o));
    }

    closure(const object_ptr<const Object>& o)
        :closure()
    {
        set_code(Runtime::Exp(o));
    }

    template <typename T>
    closure(const object_ptr<T>& o)
        :closure()
    {
        set_code(Runtime::Exp(o));
    }

    closure(const Object& O)
        :closure()
    {
        set_code(Runtime::Exp(O));
    }
};

// A view of an environment followed by additional bindings. Both parts borrow their
// storage, so the view lasts only until the next allocation or change to either source.
template<class E, class T>
struct ExtendedEnvironment
{
    E outer;
    T bindings;
};

using BlockEnvironment = ExtendedEnvironment<std::span<const int>, std::span<const int>>;

// Copy spans and nested views by value so extend(extend(env, values), fields) also works.
inline auto extend(const auto& env, const auto& bindings)
{
    // Only the owning register vector needs converting to a view.
    auto view = []<class T>(const T& part)
    {
        if constexpr (std::is_same_v<T, closure::Env_t>)
            return std::span<const int>(part.data(), part.size());
        else
            return part;
    };
    return ExtendedEnvironment{view(env), view(bindings)};
}

// De Bruijn index zero denotes the last binding.
inline int lookup_in_env(const auto& env, int i)
{
    assert(i >= 0 and i < env.size());
    return env[env.size() - 1 - i];
}

// Older indices skip the entire extension before looking in the outer environment.
template<class E, class T>
inline int lookup_in_env(const ExtendedEnvironment<E,T>& env, int i)
{
    int n = env.bindings.size();
    if (i < n) return lookup_in_env(env.bindings, i);
    return lookup_in_env(env.outer, i - n);
}

inline int closure::lookup_in_env(int i) const {return ::lookup_in_env(Env,i);}

// Resolve a local or direct register reference, leaving other expressions for the caller.
inline std::optional<int> reg_for_code(const auto& Env, const R::Exp& E)
{
    if (auto index_var = E.to<Runtime::IndexVar>())
        return lookup_in_env(Env, index_var->index);
    if (auto reg_ref = E.to<Runtime::RegRef>())
        return reg_ref->target;
    return {};
}

// Use this in positions where the runtime expression must be a register reference.
inline int reg_for_ref(const auto& Env, const R::Exp& E)
{
    if (auto r = reg_for_code(Env, E))
        return *r;
    std::abort();
}

inline std::optional<int> closure::reg_for_code(const R::Exp& E) const {return ::reg_for_code(Env, E);}

inline int closure::reg_for_ref() const {return ::reg_for_ref(Env, code);}

// Select the free variables for the new closure. The indices are increasing, but the
// environment stores the newest variable last.
inline closure get_trimmed(const Runtime::TrimmedExp& code, const auto& env)
{
    closure result(code.body);
    result.Env.reserve(code.indices.size());
    for(int index: code.indices | std::views::reverse)
        result.Env.push_back(lookup_in_env(env, index));
    return result;
}

#endif
