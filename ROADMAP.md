# FortFront roadmap

FortFront reads standard Fortran and Lazy Fortran, determines the meaning of every name and
expression, and rejects invalid programs with a reason. It serves the compiler ffc, the checker
fluff, the build tool fo and fortad.

It is rewritten together with ffc. The [design of ffc](https://github.com/lazy-fortran/ffc/blob/main/DESIGN.md) gives
measurements and reasons, its [plan](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) the order.
The present source stays usable until then and gets only repairs that a user needs.

## Target

| Present | New |
|---|---|
| tree of classes with `select type` in nearly 1,000 places | one record type in one array: kind, children, type, symbol, place in the source |
| parser 31,000 code lines | one procedure per rule of the standard's grammar, tables for statements and operators |
| checks in FortFront and again in ffc | all checks here, one procedure per rule of the standard, with its number in the message |
| several interfaces for tools, compiler and transformations | one interface: tree, symbols, types, diagnostics, comments |
| inference by separate passes over text and tree | the same pass that determines types also fills in missing declarations |
| standardiser and output of source, 24,000 lines | one printer from the tree. Conversions added by the analysis are marked and not printed. It is a separate file list, because the compiler does not need it |

- Written in [Core](https://github.com/lazy-fortran/logos/blob/main/bootstrap/CORE.md), a small subset of
  Fortran 2008 that the bootstrap chain of Logos can translate.
- Works on incomplete source, because editors need this: an error node replaces what could not be read.
- Each program unit is analysed by itself. The result can be stored under the hash of its source and the
  interfaces it uses.

## Steps

1. Core language and features of the Logos kernel, together with step 1 of ffc.
2. Fortran 2023 by area, in the order of ffc.
3. Lazy Fortran and the printer.
4. fluff, fo and fortad change to the new interface.
5. Deletion of the old source, its interfaces and documents.

Done when every program that the old version reads correctly is read correctly, and no program of the
test collections is wrongly rejected. The
[issue tracker](https://github.com/lazy-fortran/fortfront/issues) holds examples.
