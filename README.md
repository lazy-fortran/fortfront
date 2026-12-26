# FortFront

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24223531.svg)](https://doi.org/10.5281/zenodo.24223531)

> **Note**: This project is experimental. The main implementation of a Fortran variant for "lazy" developers is now in [LFortran](https://github.com/lfortran/lfortran) via its interactive mode and planned `infer` mode.

A Fortran frontend that transforms Lazy Fortran to standard-conforming
Fortran and exposes AST/tooling APIs for downstream tools.

FortFront is not a complete compiler backend. It does not emit backend IR,
objects, or executables. Compiler work belongs in downstream drivers such as
[ffc](https://github.com/lazy-fortran/ffc), which consumes FortFront through
compiler-facing APIs and lowers the supported subset to native code.

## Features

- Pipeline of lexing, parsing, semantic analysis and standard Fortran emission
- Lazy Fortran to standard Fortran conversion with type inference
- Semantic checks such as duplicate local declarations, type/entity name
  collisions, assignments to named constants and mismatched closing construct
  names, while preserving legal shadowing
- CLI and library APIs for scripting, pipelines and embedding in other tools

Current limits:

- Cross-file inference and specialization are not implemented here.
- The C API is a small validation/status bridge, not a full AST or semantic API.
- Nested internal procedures and some newer/legacy Fortran constructs remain
  unsupported.
- Fortran 2023 conditional expressions and conditional arguments are diagnosed
  as unsupported.

## Lazy Fortran vs Standard Fortran

Lazy Fortran omits boilerplate that fortfront infers automatically:

- **Type declarations**: `x = 5` becomes `integer :: x`
- **Function return types**: inferred from usage
- **Array bounds**: automatic shape inference for allocatables
- **Program structure**: wraps bare statements in `program main ... end program`

Example:
```fortran
! input.lf
function add(a, b)
    result = a + b
end function
x = add(5, 3)
```

## Build and run

```sh
fpm build
fpm run --target fortfront -- input.lf > output.f90
echo "x = 5" | fpm run --target fortfront > output.f90
```

### Options
- `-h, --help` Show help
- `-v, --version` Show version
- `--infer` Infer mode (default): accepts top-level statements and infers missing structure
- `--std=lf`, `--std lf` Strict mode: require explicit `program`/`module`/procedure units (rejects bare statements)
- `--trace[=on|off]` Enable/disable tracing
- `--trace-file <path>` Trace output path
- `--` End of options (for filenames starting with `-`)

## Library API

FortFront provides a modular API for integration into downstream tools such as
linters and formatters. Compiler drivers should use `fortfront_compiler`; more
specialized semantic query helpers are still a roadmap item.

- `fortfront_lexer` - Tokenization and lexical analysis
- `fortfront_ast` - AST node types and traversal utilities
- `fortfront_semantic` - Type inference and semantic validation
- `fortfront_transform` - High-level transformation pipeline
- `fortfront_tooling` - Convenience functions for tool developers
- `fortfront_compiler` - Compiler-facing parse and semantic result API

See [docs/guides/LIBRARY_USAGE.md](docs/guides/LIBRARY_USAGE.md) for worked examples.

## Related projects

- [ffc](https://github.com/lazy-fortran/ffc): compiler driver that lowers the fortfront AST to native code
- [fluff](https://github.com/lazy-fortran/fluff): linter and formatter built on fortfront
- [fortrun](https://github.com/lazy-fortran/fortrun): experimental build/run helper (on hold)

See [support and limitations](docs/STATUS.md), the [documentation index](docs/README.md),
[contribution guide](CONTRIBUTING.md) and [changelog](CHANGELOG.md).
FortFront is released under the MIT licence, see [LICENSE](LICENSE). Some test programs in `examples/f90` come from GCC and are under the GPL, see [examples/GCC_TESTS.md](examples/GCC_TESTS.md).

## Citation

Cite fortfront through its Zenodo record,
[doi:10.5281/zenodo.24223531](https://doi.org/10.5281/zenodo.24223531), which
always resolves to the latest release; release 0.2.0 is
[doi:10.5281/zenodo.24223532](https://doi.org/10.5281/zenodo.24223532).
[CITATION.cff](CITATION.cff) holds the full citation metadata.
