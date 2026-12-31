# FortFront

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223531.svg)](https://doi.org/10.5281/zenodo.24223531)

The front end of the compiler [ffc](https://github.com/lazy-fortran/ffc). It reads Fortran and builds the tree of the program.
The syntax is that of Fortran 2023, or of the language in the first line, such as `!$fo language(2008)`: 1956, 1958 (Fortran II), 1966, 1977, 1990, 1995, 2003, 2008, 2018, 2028, `lfortran` or `gnu` (Fortran 2023 with
the [usual extensions](https://github.com/lazy-fortran/standard/blob/main/docs/gnu.md)).
Another such line at the start of a later line begins a file in its own language and form.
The languages before 1990 are read in fixed form, the others with `!$fo language(1995) form(fixed)`. With `escapes(backslash)` in the same line, texts can have
`\n`, `\x41` or `\u20ac` as in C, like with the option `-fbackslash` of gfortran. With `links(c)` the program calls C, and
procedures without a definition are left to the linker. `integers(8)`, `reals(8)` and `doubles(16)` set the kinds of numbers and logical values
that are declared or written without a kind, for the whole program, like `-fdefault-integer-8` and `-fdefault-real-8`.
Nothing is said about names from modules whose source is not there, or behind an `include` line that nobody has replaced.
Names and types are determined for all of Fortran 2023.
It is written in [F1](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md), a small subset of Fortran 2008, so the compiler F1 translates it as well as gfortran, Flang and LFortran.

[ROADMAP.md](ROADMAP.md) gives the next steps. The first front end with its analysis, tools interface and Lazy Fortran is the tag
[`old-compiler`](https://github.com/lazy-fortran/fortfront/tree/old-compiler).

| File | Task |
|---|---|
| `buffers.f90`, `names.f90` | growing texts, table of names. Also used by the C mode of ffc |
| `languages.f90` | the languages and what their expressions have, a generated file |
| `fixed_form.f90` | fixed form to free form, where blanks count |
| `fortran_tokens.f90` | characters to tokens and statements |
| `tree.f90` | the nodes: rule, token, parts |
| `expressions.f90` | expressions and variables, by precedence |
| `loose_statements.f90` | spellings that other compilers take beside the rules, such as `doi = 1, 3`, written anew before the syntax |
| `syntax.f90` | the parser. It follows the rules and knows no statement by itself |
| `syntax_rules.f90` | the rules, a generated file |
| `front_end.f90` | input to tree |
| `messages.f90` | line, reason and text of a mistake |
| `symbols.f90` | types, names and scopes |
| `intrinsics.f90` | table of the intrinsic procedures |
| `constant_values.f90` | values of constant expressions |
| `constant_ranges.f90` | results of constant expressions that their type cannot hold |
| `array_sizes.f90` | how many elements an array has, if that is known |
| `references.f90` | which procedure a name means, and whether the arguments fit |
| `constraints.f90` | attributes, types and generic names that contradict each other |
| `labels.f90` | labels that are used and given |
| `transfers.f90` | input and output |
| `expression_types.f90` | names and types in expressions |
| `shared_names.f90` | use, public and private, generic names |
| `declarations.f90` | specification parts and interfaces |
| `statements.f90` | statements and the names that constructs add |
| `program_units.f90` | modules, programs and procedures |
| `unit_order.f90` | modules before the program units that use them |
| `loop_calls.f90` | calls in a loop that change its variable |
| `pointer_uses.f90` | whether all uses of a procedure pointer agree on function or subroutine |
| `clause_rules.f90` | tables with the clauses that each directive of OpenMP and OpenACC takes |
| `directive_constructs.f90` | the constructs and clauses of OpenMP and OpenACC, if the first line has `directives(openmp,openacc)`: `!$omp parallel do` becomes two constructs in each other |
| `old_structures.f90` | structures, unions, records and TYPE as PRINT of DEC Fortran, if the first line has `structures(dec)`: they become derived types before the syntax is read |
| `construct_ends.f90` | the first END statement that does not fit to its beginning, for the message |
| `chosen_directives.f90` | metadirectives of OpenMP become one of their directives, and those without an effect are left out |
| `list_rules.f90` | which variables can stand in the list of a clause, and in which clauses of a directive together |
| `value_rules.f90` | what stands in the brackets of a clause: words, modifiers, values, and copies of copies |
| `region_rules.f90` | which constructs of OpenMP and OpenACC can stand in which, and the levels of the loops and procedures of OpenACC |
| `loop_rules.f90` | the loops of a directive: how many, their bounds, and what can stand between them |
| `branch_rules.f90` | branches into and out of the constructs of directives |
| `body_rules.f90` | the statements in atomic, workshare and target |
| `declared_directives.f90` | the directives routine and declare of OpenACC |
| `variant_rules.f90` | the directives declare variant, declare simd, declare target and groupprivate of OpenMP |
| `requires_rules.f90` | the directive requires of OpenMP, and what is only possible with it |
| `directive_meaning.f90` | the variables that a construct has for itself, with the statements for their first and last values |
| `comments.f90` | the comments between the tokens, for formatters and other tools. The compiler does not use it |
| `contracts.f90` | conditions in comments, such as `!$fo require(n > 0)`, with names and types, for checking tools. The compiler does not use it |
| `omp_directives.f90` | the directives of OpenMP as lists of tokens, for the same tools. The compiler does not use it |
| `module_interfaces.f90` | the text of a module without what its users cannot see. It is Fortran too, and if it stays the same, nobody who uses the module has to be translated again |
| `included_files.f90` | files in the places of their `include` lines, for programs that read whole files |
| `directive_lines.f90` | lines that begin with `!$fo` or `!$omp`, for the ones that read directives |
| `app/fortran_to_tree.f90`, `app/check_fortran.f90`, `app/write_module_interfaces.f90` | programs for the tests: the tree, the first mistake, the interfaces of all modules |

The rules come from the [standard](https://github.com/lazy-fortran/standard), where each way to read a rule has the editions that contain it.
[`rules/app/write_syntax_rules.f90`](rules/app/write_syntax_rules.f90) writes one table for all languages with
[fortgram](https://github.com/lazy-fortran/fortgram). It also has the few places where a parser needs another form, with the reason.
What the languages have in expressions comes from the same rules. Not checked is what the old texts say about the inside of a subscript
(`2*I+1` in Fortran 66) and about the length of names.

```sh
fo test                                             # on Linux x86-64 also what F1, the first compiler from the seed, makes of the front end
fo test test_compilers                              # every Fortran compiler installed here accepts the sources without a warning
fo build && build/fo/bin/test_front_end FOLDER      # every program there that gfortran accepts has to be read
sh rules/write_rules.sh                             # after a change of the rules, needs fpm, fortgram and the standard beside FortFront
```

The parser reads 7,368 of 7,371 valid integration programs of LFortran and 5,280 of 5,292 of gfortran.
Of 1,469 files in fixed form that gfortran accepts, from ScaLAPACK, LIBSTELL and its own tests, it reads 1,467, and 1,468 give the same tree without their blanks.
[test/programs](test/programs) is a collection of 1,916 small valid programs, sorted by area, for this parser and for ffc. [`test/unread.txt`](test/unread.txt) has the reasons for the others. It reads 800,000 lines per second.

## License

MIT, see [LICENSE](LICENSE). To cite FortFront, use its [Zenodo record](https://doi.org/10.5281/zenodo.24223531).
