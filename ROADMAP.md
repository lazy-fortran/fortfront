# FortFront roadmap

FortFront reads standard Fortran and Lazy Fortran, determines the meaning of every name and
expression, and rejects invalid programs with a reason. It serves the compiler ffc, the checker
fluff, the build tool fo and fortad. The order of work is the [plan of ffc](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md).

## Target

- The syntax rules are data. They come from the drafts of the standard through [fortgram](https://github.com/lazy-fortran/fortgram), with the years in which
  each one is valid. One parser follows them. The default is the newest published standard, older ones and dialects are chosen.
- All checks are here, one procedure for each rule of the standard, with its number in the message.
- One interface for tools and compiler: tree, symbols, types, messages, comments.
- The pass that determines types also fills in the declarations that Lazy Fortran leaves out.
- One printer writes source from the tree.
- Written in [Core](https://github.com/lazy-fortran/standard/blob/main/docs/core.md), a small subset of
  Fortran 2008 that the bootstrap chain of FortOS can translate.
- Parts that do not depend on Fortran form a file list of their own, `common.txt`: source files and places, messages, tree storage,
  tables of names with scopes, exact arithmetic for constants, layout of C types (for `bind(c)`), and the preprocessor for `.F90`. The later
  [C mode of ffc](https://github.com/lazy-fortran/fortos/blob/main/design/C.md) uses the same list. Tokens, grammar, types and checks stay separate for each language.
- Works on incomplete source, because editors need this: an error node replaces what could not be read.
- Each program unit is analysed by itself. The result can be stored under the hash of its source and the
  interfaces it uses.

## Safe Fortran

The second goal is static guarantees at or above those of Rust, at no run-time cost, defined in [Safe Fortran](https://github.com/lazy-fortran/standard/blob/main/docs/safe-fortran.md).
The analysis that fo uses today is in the tag `old-compiler`. It is written again on the new tree and has to give the same findings on its
test programs. Open: accesses that are not proven (#3175), contracts on array contents (#3176), overflow of sizes (#3123).

## Steps

1. Core and the features of the FortOS kernel, together with step 1 of ffc. Done: tree for all of Fortran 2023, names, types and checks for Core.
2. Done: the syntax of all Fortran from 1956 to the draft of 2028, with one table for all, and fixed form.
3. Fortran 2023 by area, in the order of ffc.
4. Lazy Fortran and the printer.
5. Safety analysis. fo, fluff and fortad change to this front end.
