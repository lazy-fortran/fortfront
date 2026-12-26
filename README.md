# FortFront

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223531.svg)](https://doi.org/10.5281/zenodo.24223531)

The front end of the compiler [ffc](https://github.com/lazy-fortran/ffc). It reads Fortran 2023 in free form and builds the tree of the program.
Names, types and checks cover [Core](https://github.com/lazy-fortran/standard/blob/main/docs/core.md) so far, everything else is rejected.
It is written in Core itself, so F1 of [FortOS](https://github.com/lazy-fortran/fortos) translates it as well as gfortran, Flang and LFortran.

[ROADMAP.md](ROADMAP.md) gives the next steps. The first front end with its analysis, tools interface and Lazy Fortran is the tag
[`old-compiler`](https://github.com/lazy-fortran/fortfront/tree/old-compiler). fo, fluff and fortad use it until this one can replace it.

| File | Task |
|---|---|
| `buffers.f90`, `names.f90` | growing texts, table of names. Also used by the C mode of ffc |
| `fortran_tokens.f90` | characters to tokens and statements |
| `tree.f90` | the nodes: rule, token, parts |
| `expressions.f90` | expressions and variables, by precedence |
| `syntax.f90` | the parser. It follows the rules and knows no statement by itself |
| `syntax_rules.f90` | the rules, a generated file |
| `make_syntax_rules.f90` | makes it from the two tables below |
| `front_end.f90` | input to tree |
| `messages.f90` | line, reason and text of a mistake |
| `symbols.f90` | types, names and scopes |
| `intrinsics.f90` | table of the intrinsic procedures |
| `expression_types.f90` | names, types and constant values in expressions |
| `declarations.f90` | specification parts and interfaces |
| `program_units.f90` | modules, programs, procedures and the checks of statements |
| `fortran_to_tree.f90`, `check_fortran.f90` | programs for the tests: the tree, the first mistake |

The rules come from [`syntax/fortran-2023.txt`](https://github.com/lazy-fortran/standard/blob/main/syntax/fortran-2023.txt),
the table of all syntax rules of the standard. `syntax_changes.txt` holds the few places where a parser needs another form, with the reason.
A new statement is a new line in one of the tables, then `make syntax-rules`.

```sh
make -j test                                        # needs FortOS and the standard beside FortFront
make test-front-end PROGRAM_FOLDERS=FOLDER             # every program there that gfortran accepts has to be read
```

The parser reads 7,368 of 7,371 valid integration programs of LFortran and 5,280 of 5,292 of gfortran.
[test/programs](test/programs) is a collection of 1,916 small valid programs, sorted by area, for this parser and for ffc. [`test/unread.txt`](test/unread.txt) has the reasons for the others. It reads 800,000 lines per second.

## License

MIT, see [LICENSE](LICENSE). To cite FortFront, use its [Zenodo record](https://doi.org/10.5281/zenodo.24223531).
