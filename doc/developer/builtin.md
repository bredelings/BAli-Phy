% Adding a C++ function

A builtin is a C++ operation declared in a Haskell module. The declaration specifies which
arguments the interpreter evaluates and which values the result depends on.

## Declaring a C++ builtin in Haskell

A `vcall` declaration tells the interpreter [which arguments to evaluate](#declaring-which-arguments-to-evaluate)
before calling C++. For example, [Poisson.hs](../../haskell/Probability/Distribution/Poisson.hs)
declares the Poisson density as

``` Haskell
foreign import vcall @U "Distribution:" poisson_density :: Double -> Int -> Log Double
```

Here `@U` means that the density uses the values of both arguments. The quoted string gives the
module and symbol name. An empty symbol after the colon uses the Haskell name, here `poisson_density`.

## Writing a `vcall` builtin in C++

In the corresponding module under [src/builtins](../../src/builtins), include
`computation/machine/value-args.hh` and prefix the symbol name with `value_function_`.
Declare the function `extern "C"` to avoid name mangling. For example,
[Distribution.cc](../../src/builtins/Distribution.cc) defines

``` C++
extern "C" closure value_function_poisson_density(const ValueArgs& args)
{
    double mu = args.value(0).as_double();
    auto n = args.value(1).as_int();

    return { poisson_pdf(mu,n) };
}
```

`args.value(i)` gives the `Runtime::Exp` for an evaluated argument. Read a number with
`.as_int()`, `.as_double()` or `.as_log_double()`. The function returns a `closure`.
Here the braces construct a closure from the `log_double_t` returned by `poisson_pdf`.

## Declaring which arguments to evaluate

A `vcall` declaration gives one mode per argument, in order. For example,

``` Haskell
foreign import vcall RUU "IntMap:findWithDefault" findWithDefault :: a -> Int -> IntMap a -> a
```

The interpreter keeps the default as a reference, then evaluates the key and the map from left to
right. The C++ function can return the default without evaluating it.

* `R` passes the original register. Read its number with `args.reg_for_slot(i)`.
* `U` evaluates the argument and makes the result depend on its value.
* `F` also evaluates the argument, but a change in its value alone does not cause re-execution.

Both `U` and `F` supply a value through `args.value(i)`. Slots start at zero and include the
`R` arguments. Use `@U`, `@F` or `@R` for a uniform mode. Omit the implicit world argument of
an `IO` action. For instance, [normal sampling](distribution.md#c-sample) uses `@F` so changes to
the distribution parameters do not trigger a new draw.

A `trcall` declaration can also specify modes. These apply to the arguments after the generated
Haskell wrapper has translated them. For example, [Multinomial.hs](../../haskell/Probability/Distribution/Multinomial.hs)
uses `RURRR` for three Haskell arguments because the last one, an unboxed vector, supplies three
slots for its offset, length and underlying storage.

If the builtin allocates a machine register, the register pool may move. Read any borrowed
values again through `args` after an allocation.

When the choice of arguments depends on a value, make that choice in Haskell or return a
closure for the interpreter to evaluate. For example, [IntMap.cc](../../src/builtins/IntMap.cc)
selects the registers for a set of keys and returns a USE block to evaluate their contents.

# Types

## `log_double_t`
This is the C++ representation of a positive real number in terms of its logarithm. Operators have been
defined so that you can multiply, add, subtract, and divide this type. Haskell exposes the corresponding
value as `Log Double`, a newtype whose underlying `Double` contains the logarithm. Both forms cross the
FFI boundary as a `Runtime::Double`; converting a runtime value with `.as_log_double()` reconstructs the
C++ `log_double_t` view.

## `Object`
C++ objects exposed to Haskell as object pointers inherit from this type.

## `Runtime::Exp`
A runtime expression value is represented by the variant AST in [src/computation/runtime/ast.hh](https://github.com/bredelings/BAli-Phy/blob/master/src/computation/runtime/ast.hh).

## `closure`
A closure stores a `Runtime::Exp` with an environment.

See [src/computation/closure.hh](https://github.com/bredelings/BAli-Phy/blob/master/src/computation/closure.hh)
