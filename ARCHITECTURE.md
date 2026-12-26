# BAli-Phy Code Overview

This directory is the BAli-Phy source tree: a C++23 phylogenetics and MCMC application with its own Haskell-like modeling language, runtime, built-in modules, command-line model bindings, tools, documentation, examples, and tests.

## High-Level Shape

- `meson.build` defines project `bali-phy` version 4.2, licensed under GPLv2, built with Meson and C++23.
- The main executable is `bali-phy`, with the entry point in `src/bali-phy/bali-phy.cc`.
- `src/` contains the C++ implementation.
- `haskell/` contains the Haskell-like standard library and domain modules installed with the program.
- `bindings/` contains JSON metadata that exposes functions, distributions, and models through the command-line interface.
- `tests/` contains fixtures and expected outputs for parsing, MCMC, IO, Haskell language behavior, probabilistic programs, and command-line tools.

## Main Components

- `src/bali-phy/`: application entry point, command-line parsing, path setup, help, run directory handling, and overall orchestration.
- `src/computation/`: custom Haskell-like compiler/interpreter pipeline, including parser, renamer, desugarer, typechecker, optimizer, runtime AST, lazy graph machine, effects, module loader, and evaluator.
- `src/builtins/`: C++ shared modules loaded by the runtime, such as `Prelude`, `Distribution`, `MCMC`, `Likelihood`, `SModel`, `Alignment`, `Matrix`, `File`, and `TreeDist`.
- `src/models/`: parser/compiler for model expressions and command-line model specifications, plus code generation for full BAli-Phy model programs.
- `src/mcmc/`: MCMC moves and samplers for branch lengths, topology, alignments, nodes, and dynamic-programming-backed alignment changes.
- `src/dp/`: dynamic programming engines for pairwise and multiway alignment likelihood/sampling.
- `src/substitution/`: substitution likelihood, parsimony, caches, and substitution operations.
- `src/alignment/`, `src/sequence/`, `src/tree/`, and `src/tree-align/`: biological sequence, alphabet, alignment, Newick tree, random tree, and indel/tree-alignment data structures and algorithms.
- `src/tools/`: standalone command-line utilities for alignments, trees, statistics, consensus, drawing, bootstrapping, and post-processing.

## Runtime Flow

The `bali-phy` executable parses CLI/config options, initializes settings and the random number
generator, and sets up the module loader. For inference, it builds a `Program` from the sequence
files supplied as positional arguments or as `:align` entries in a command file. The `run` and
`print` subcommands build a `Program` from a Haskell program or a model expression, respectively.
The executable then initializes the graph-machine runtime and runs `main`.

For alignment runs, it also creates the output directory, records run metadata, emits initial alignments, reports the log files that will be written, and then starts MCMC computation. Standalone model programs run with `bali-phy run` perform their own model-specific output and MCMC setup.

## Language and Model System

BAli-Phy does not use GHC. It ships its own Haskell-like standard library in `haskell/` and compiles/interprets it through `src/computation/`.

A [builtin declaration](doc/developer/builtin.md) specifies how to call a C++ function. For example,

```haskell
foreign import vcall @U "Distribution:" poisson_density :: Double -> Int -> Log Double
```

The interpreter evaluates both arguments before calling `value_function_poisson_density`
in `src/builtins/Distribution.cc`.

Command-line-visible models and functions are registered through JSON files under `bindings/`. These bindings describe the CLI name, Haskell call expression, imports, result type, constraints, arguments, defaults, citations, and descriptions.

## Other Directories

- `doc/` and `help/`: manual pages, user docs, generated help text, and developer docs.
- `examples/`: biological sequence, alignment, and tree example datasets.
- `scripts/`: helper scripts, R plotting/reporting scripts, benchmarking, and packaging helpers.
- `python/`: small Python helper package, mainly for printers.
- `external/` and `subprojects/`: vendored or fallback dependencies such as immer, dlfcn-win32, fmt, and xxhash wraps.
