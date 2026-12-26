# FortFront roadmap

FortFront reads standard Fortran and Lazy Fortran, determines the meaning of every name and
expression, and rejects invalid programs with a reason. It serves the compiler ffc, the checker
fluff, the build tool fo and fortad.

It is rewritten together with ffc. The [design of ffc](https://github.com/lazy-fortran/ffc/blob/main/DESIGN.md) gives
measurements and reasons, its [plan](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) the order.
The present source stays usable until then and gets only repairs that a user needs, except for the
safety analysis.

## Target

| Present | New |
|---|---|
| tree of classes with `select type` in nearly 1,000 places | one record type in one array: kind, children, type, symbol, place in the source |
| lexer and parser 34,000 lines | the syntax rules of the standard as data, one parser of 600 lines that follows them ([frontend](frontend/README.md)) |
| checks in FortFront and again in ffc | all checks here, one procedure per rule of the standard, with its number in the message |
| several interfaces for tools, compiler and transformations | one interface: tree, symbols, types, diagnostics, comments |
| inference by separate passes over text and tree | the same pass that determines types also fills in missing declarations |
| standardiser and output of source, 24,000 lines | one printer from the tree. Conversions added by the analysis are marked and not printed. It is a separate file list, because the compiler does not need it |

- Written in [Core](https://github.com/lazy-fortran/standard/blob/main/docs/core.md), a small subset of
  Fortran 2008 that the bootstrap chain of FortOS can translate.
- Parts that do not depend on Fortran form a file list of their own, `common.txt`: source files and places, messages, tree storage,
  tables of names with scopes, exact arithmetic for constants, layout of C types (for `bind(c)`), and the preprocessor for `.F90`. The later
  [C mode of ffc](https://github.com/lazy-fortran/fortos/blob/main/design/C.md) uses the same list. Tokens, grammar, types and checks stay separate for each language.
- Works on incomplete source, because editors need this: an error node replaces what could not be read.
- Each program unit is analysed by itself. The result can be stored under the hash of its source and the
  interfaces it uses.

## Safe Fortran

The second goal is static guarantees at or above those of Rust
and Go, at no run-time cost, checked while gfortran, flang or ifx build the
code. Stage 1 (definite allocation and initialisation, bounds, error status,
aliasing, races on module state, overflow, module summaries) is in place. Next
come pointer lifetimes (#3121), data-sharing races (#3122), overflow in size
arithmetic (#3123), dead code and shadowing (#3124), contracts proven by an
SMT solver (#3125) and status-dependent effects (#3126). The
[design note](docs/architecture/SAFETY_ANALYSIS.md) compares each guarantee
with Rust and Go and records the measurements on MILCA and fortnum.

This work continues on the present source, because fo already uses it with gfortran. It then moves to the
new tree, where one record type replaces its own search through classes. FortOS will use it for the kernel and
all services.

## Steps

1. Core language and features of the FortOS kernel, together with step 1 of ffc.
   Tokens and tree are done for all of Fortran 2023. Names, types and checks follow.
2. Fortran 2023 by area, in the order of ffc.
3. Lazy Fortran and the printer.
4. The safety analysis moves to the new tree with the same findings. fluff, fo and fortad change to the new
   interface.
5. Deletion of the old source, its interfaces and documents.

Done when every program that the old version reads correctly is read correctly, and no program of the
test collections is wrongly rejected. The
[issue tracker](https://github.com/lazy-fortran/fortfront/issues) holds examples.
