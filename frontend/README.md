# New front end

Reads Fortran 2023 in free form and builds the tree of the program. Written in
[Core](https://github.com/lazy-fortran/standard/blob/main/docs/core.md), so F1 of
[FortOS](https://github.com/lazy-fortran/fortos) translates it as well as gfortran, Flang and LFortran.

| File | Task |
|---|---|
| `buffers.f90`, `names.f90` | growing texts, table of names. Also used by the C mode of ffc |
| `fortran_tokens.f90` | characters to tokens and statements |
| `tree.f90` | the nodes: rule, token, parts |
| `expressions.f90` | expressions and variables, by precedence |
| `syntax.f90` | the parser. It follows the rules and knows no statement by itself |
| `syntax_rules.f90` | the rules, a generated file |
| `make_syntax_rules.f90` | makes it from the two tables below |
| `fortran_to_tree.f90` | program that prints the tree, for tests |

The rules come from [`syntax/fortran-2023.txt`](https://github.com/lazy-fortran/standard/blob/main/syntax/fortran-2023.txt),
the table of all syntax rules of the standard. `syntax_changes.txt` holds the few places where a parser needs another form, with the reason.
A new statement is a new line in one of the tables, then `make syntax-rules`.

```sh
make -j test                                        # needs FortOS and the standard beside FortFront
make test-syntax PROGRAM_FOLDERS=FOLDER             # every program there that gfortran accepts has to be read
```

The parser reads 7,368 of 7,371 valid integration programs of LFortran and 5,280 of 5,292 of gfortran.
`test/unread.txt` has the reasons for the others. It reads 800,000 lines per second.
