% Adding a C++ function

To add a "builtin" C++ operation to bali-phy's Haskell code, you need to do two things:
1. *write* the code for function in a C++ file.
2. *declare* the C++ builtin function in a Haskell module.
The second step is necessary to make the C++ function visible in Haskell.

## Declaring a C++ builtin in Haskell

Use `bpcall` when the C++ function decides which arguments to evaluate. If the demands are
fixed, [`vcall`](#declaring-which-arguments-to-evaluate) lets the interpreter evaluate them first.

A `bpcall` declaration has the form

``` Haskell
foreign import bpcall "module_name:cpp_func_name" haskell_name :: Type
```

For example, the Haskell function `poisson_density` is declared with the following line from [haskell/Probability/Distribution/Poisson.hs](https://github.com/bredelings/BAli-Phy/blob/master/haskell/Probability/Distribution/Poisson.hs):

``` Haskell
foreign import bpcall "Distribution:" poisson_density :: Double -> Int -> Log Double
```

The quoted string gives the module and symbol name. An empty symbol after the colon uses
the Haskell name.
Since this function is in the module "Distribution", its source code goes in [src/builtins/Distribution.cc](https://github.com/bredelings/BAli-Phy/blob/master/src/builtins/Distribution.cc).

The C++ function name is obtained by adding `builtin_function_` in front of `poisson_density`.
So the C++ function will be called `builtin_function_poisson_density`.

The rest of the declaration specifies the Haskell name (`poisson_density`) and the type
(`Double -> Int -> Log Double`).

## Writing a `bpcall` builtin in C++

The C++ function for a `bpcall` builtin must be defined in one of the C++ files in the [src/builtins](https://github.com/bredelings/BAli-Phy/blob/master/src/builtins) directory, and the function name must begin with `builtin_function_`.  The function must also be declared `extern "C"` (to avoid name mangling).

For example, the poisson density function is written in [src/builtins/Distribution.cc](https://github.com/bredelings/BAli-Phy/blob/master/src/builtins/Distribution.cc) as follows:

``` C++
extern "C" closure builtin_function_poisson_density(OperationArgs& Args)
{
    double mu = Args.evaluate_slot_to_value(0).as_double();
    auto n = Args.evaluate_slot_to_value(1).as_int();
  
    return { poisson_pdf(mu,n) };
}
```

Input:

* The function takes a single `OperationArgs& Args` argument.
* The `n`th argument is fetched by calling `Args.evaluate_slot_to_value(n)`, and is of type `Runtime::Exp`.
* The `Runtime::Exp` can be converted to `int`, `double`, or `log_double_t` using the methods `.as_int()`, `.as_double()` and `.as_log_double()`.

Output:

* The function returns a `closure` object ([src/computation/closure.hh](https://github.com/bredelings/BAli-Phy/blob/master/src/computation/closure.hh))
* A closure can be created from a `double`, `int`, or `log_double_t`. Here an explicit conversion is
  invoked by surrounding a `log_double_t` with curly braces.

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

Include `computation/machine/value-args.hh` and use the prefix `value_function_` for the C++ symbol.
The declaration above calls

``` C++
extern "C" closure value_function_findWithDefault(const ValueArgs& args);
```

The C++ function borrows the values until it returns. It cannot use `ValueArgs` to evaluate another
register or allocate a machine register. The declaration and the C++ function must agree on which
slots supply values and which supply references.

# Types

## `log_double_t`
This is the C++ representation of a positive real number in terms of its logarithm. Operators have been
defined so that you can multiply, add, subtract, and divide this type. Haskell exposes the corresponding
value as `Log Double`, a newtype whose underlying `Double` contains the logarithm. Both forms cross the
FFI boundary as a `Runtime::Double`; converting a runtime value with `.as_log_double()` reconstructs the
C++ `log_double_t` view.

## `Object`
All C++ objects are accessed from Haskell inherit from this type.

## `Runtime::Exp`
A runtime expression value is represented by the variant AST in [src/computation/runtime/ast.hh](https://github.com/bredelings/BAli-Phy/blob/master/src/computation/runtime/ast.hh).

## `closure`
A closure stores a `Runtime::Exp` with an environment.

See [src/computation/closure.hh](https://github.com/bredelings/BAli-Phy/blob/master/src/computation/closure.hh)
