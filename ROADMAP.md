# FortFront roadmap

FortFront reads standard Fortran and Lazy Fortran, determines the meaning of every name and
expression, and rejects invalid programs with a reason. It serves the compiler ffc, the checks of fortcheck, the formatter fortfmt, the command fo and fortad. The
[design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) gives the borders between them and the common order, the
[plan of ffc](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) the order of the language.

## Target

- The syntax rules are data. They come from the drafts of the standard through [fortgram](https://github.com/lazy-fortran/fortgram), with the years in which
  each one is valid. One parser follows them. The default is the newest published standard, older ones and dialects are chosen.
- All checks are here, one procedure for each rule of the standard, with its number in the message.
- One interface for tools and compiler: tree, symbols, types, messages, comments. The tree does not change after parsing, types stand in tables beside it.
- Tokens keep comments, blank lines and line breaks with their places, for formatter and editors.
- A module interface is a small text: public names, types and contracts. It is there. The effects of procedures, such as the module variables that they
  change, follow. A program that stores the text gives it a hash.
- Messages name place, rule, cause and a possible repair, in one record for all tools.
- The pass that determines types also fills in the declarations that Lazy Fortran leaves out.
- One printer writes source from the tree, for generated code and Lazy Fortran. Source written by people is formatted by fortfmt from its tokens.
- Written in [Core](https://github.com/lazy-fortran/standard/blob/main/docs/core.md), a small subset of
  Fortran 2008 that the bootstrap chain of FortOS can translate.
- Parts that do not depend on Fortran form a file list of their own, `common.txt`: source files and places, messages, tree storage,
  tables of names with scopes, exact arithmetic for constants, layout of C types (for `bind(c)`), and one preprocessor for `.F90` and C with two sets of tokens. The
  C mode of ffc uses the same list. Tokens, grammar, types and checks stay separate for each language.
- Works on incomplete source, because editors need this. A program that uses the front end runs it again without the statement at fault (`add_gap`), and names that
  this statement declared are no mistake then.
- Each program unit is analysed by itself. The result can be stored under the hash of its source and the
  interfaces it uses.

## Safe Fortran

Contracts and markers (`!$fo require(...)`) are part of the grammar and stand in the tree. The analysis itself is the task of
[fortcheck](https://github.com/lazy-fortran/fortcheck). fo uses the old one from the tag `old-compiler` until then. This tag and the older releases stay here as long as a project
pins them. A copy of everything before the rewrite is in [fortfront-archive](https://github.com/lazy-fortran/fortfront-archive).

## Steps

1. Core and the features of the FortOS kernel, together with step 1 of ffc. Done: tree, names and types for all of Fortran 2023, all checks for Core,
   and most constraints beyond it. Of the 2,172 test programs that gfortran 16 rejects as Fortran 2023, 1,374 are rejected. Open: the values of arguments
   of intrinsic procedures, formats, locality in `do concurrent`, global and binding names, `equivalence` and `common`, shapes by dimension.
2. Done: the syntax of all Fortran from 1956 to the draft of 2028, with one table for all, and fixed form.
3. Fortran 2023 by area, in the order of ffc.
4. Lazy Fortran and the printer.
5. Done: contracts, module interface, tokens with comments. Next: fortad changes to this front end.

## Speed

Parsing 96,440 lines and checking their meaning takes 0.13 s with gfortran `-O2`. In this order, each by measurement:

1. Read and write whole blocks instead of single bytes, check the space in buffers once per block. At present these take about a fifth of the time.
2. Generate code for each rule instead of tables, if a trial shows a clear gain. Following the tables takes about a third. The tree stays the same.
