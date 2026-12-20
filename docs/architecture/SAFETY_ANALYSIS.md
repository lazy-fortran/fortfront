# Static safety analysis and module summaries

Safe Fortran reaches or exceeds the static guarantees of Rust and Go without
run-time cost in release builds. Fortran already has most of Rust's semantics:
allocatables are single-owner values freed at scope exit and moved by
`move_alloc`, array shapes are part of declarations, and the standard forbids
modifying an entity through one dummy argument while it is accessed through
another or through module data. What is missing is enforcement. FortFront
supplies it as a per-file dataflow analysis that writes a summary of every
module it defines and reads the summaries of the modules it uses, so a build
driver such as `fo` checks a whole program file by file in dependency order.

Entry points: `safety_check_file` and `safety_check_source` in
`src/fortfront_safety.f90`. The analysis runs on the parsed AST without type
inference and does not change compilation results.

Every check, diagnostic, contract proof, the safe profile, the unsafe inventory
and the contract guard work in FortFront and `fo` while gfortran, flang or ifx
build the code. Directives are comments that these compilers ignore. FFC is
not used in production; its parts (reading summaries in place of re-parsing,
IR semantics, dropping proven run-time checks) are optional extras, and nothing
here requires FFC.

## Guarantees

| # | Guarantee | Rust | Go | Safe Fortran | Status |
| --- | --- | --- | --- | --- | --- |
| 1 | Initialisation | definite assignment, compile error | zero value, silent | definite assignment over the control-flow graph, including function results and `intent(out)` dummies, whose undefined value is an error where the caller reads it; a callee that reads an `intent(inout)` dummy before writing it requires a defined actual | stage 1 |
| 2 | Allocation, ownership | `Box`/`Vec` ownership and moves | nil slice, run-time panic | definite allocation per variable, interprocedural through summaries (`requires`, `effect`) and checked from program entry points | stage 1 |
| 3 | Bounds | run-time panic, check elided where LLVM proves it | run-time panic | value ranges of indices against declared or allocated extents: proven violations are errors, unprovable indices keep the opt-in run-time check | stage 1 |
| 4 | Aliasing | borrow checker | none | no-alias rule of the standard checked at every call site from the callee's read/write summary of dummies and module variables; definite only when the callee makes both accesses on every execution | stage 1 |
| 5 | Lifetimes | borrow lifetimes | garbage collector | pointers as non-owning references: association before use, use after the target is freed, freeing a target not allocated through a pointer, a local target outlived by a module, result or dummy pointer, also through callees (`stores`); allocatable components tracked per variable | stage 2 |
| 6 | Data races | `Send`/`Sync` | race detector, dynamic | module, `SAVE` and shared procedure data written by parallel iterations, directly or through callees; private from clauses, the indices of all DO loops in the region and BLOCK locals; element writes safe when a subscript is injective in the parallel loop index or in a private value of `omp_get_thread_num()`; `intent(in)` dummies are never written; DO CONCURRENT locality specs | stage 2 |
| 7 | Unchecked errors | `#[must_use]`, `?` | `errcheck` linter | `stat=`, `iostat=`, status arguments and `!$fo must_use(arg)` dummies must be read before they are overwritten or the procedure returns | stage 1 |
| 8 | Integer overflow | panic in debug, wraps in release | wraps | default-integer values proven beyond 32 bits, products of sizes | stage 1 partial, #3123 |
| 9 | Dead code, shadowing | clippy | `go vet` | unreachable statements, unused entities, host shadowing | stage 2, #3124 |
| 10 | Unsafe surface | `unsafe` with `SAFETY:` comment | `unsafe`, cgo | `!$fo unsafe(kind): reason`, kinds `ffi`, `pointer`, `global`, `omp`, recorded in the summary and counted by `fo` | stage 1 |

Safe Fortran exceeds Go wherever Go checks at run time or not at all (1, 3, 4,
6, 7, 8) and exceeds Rust where Fortran semantics allow a static proof that
Rust leaves to run time: bounds of shaped arrays (3) and aliasing of procedure
arguments, which the standard already forbids (4).

The unsafe surface is pointer/target, unprotected mutable module state, C
interoperability and OpenMP regions whose safety cannot be proven. Owned data
lives in allocatables. In unmarked code a violation is an error; in code marked
`!$fo unsafe(kind): reason` the matching findings drop to warnings and may get
a run-time check in debug builds. The reason is mandatory (code 821).

## Diagnostics

Odd codes are definite (severity error): every execution that reaches the
statement fails. Even codes are possible (severity warning): some path fails or
the analysis cannot exclude it. A definite finding never depends on a
condition of a callee: a callee that uses a module variable only on some of its
paths gives a possible finding at the call site.

| Codes | Class | Example |
| --- | --- | --- |
| 801/802 | allocation | `m_e = 0.0` with `m_e` unallocated; double `allocate` |
| 803/804 | initialisation | read of a local before any definition |
| 805/806 | bounds | `t(n)` after `allocate (t(n))` with `n` possibly 0 |
| 807/808 | error status | `iostat=ios` overwritten before `ios` is read |
| 809/810 | aliasing | `call scale(u, u)` where `scale` writes one dummy |
| 811/812 | races | module variable written in `!$omp parallel do` |
| 813/814 | overflow | `m = n*n` with `n = 50000` in default integer |
| 815/816 | lifetime | module pointer left associated with a local; use after `deallocate` |
| 817/818 | contract | `!$fo require(lda >= max(1, m))` violated at a call; unproven |
| 821 | unsafe directive | `!$fo unsafe(global):` without a reason |

## Analysis

Each procedure is analysed once over its structured control flow: `if`,
`select case/type/rank`, `do`, `do while`, `where`, `forall`, `associate`,
`block`, `exit`, `cycle`, `return` and `stop`. A loop iterates to a fixed point
silently and reports in one final pass. `goto`, alternate returns, `entry` and
`err=`/`end=` branches make a procedure unsound: it reports nothing and its
summary claims unknown effects.

Per variable $v$ the state holds four facts:

1. allocation bits $\{U, A, E, T\}$: unallocated, allocated, as on entry,
   unknown;
2. definiteness bits $\{\text{undefined}, \text{defined}, \text{entry value}\}$;
3. an integer interval $[l_v, h_v]$ and a symbolic bound $v \le w + c$;
4. per dimension the extents as affine forms $\text{lb}_d = w + c$,
   $\text{ub}_d = w' + c'$.

Joins take the union of bits, the hull of intervals and drop symbolic facts
that differ. Conditions refine the state: `allocated(a)`, comparisons of an
affine form with a constant, `.not.`, `.and.`, `.or.` and literal `.false.`.
`do i = a, b` gives $i \in [l_a, h_b]$ and $i \le b$ in the body, and a trip
implies $b \ge a$.

An index $e$ of dimension $d$ of $t$ is a definite violation when

$$h_e < \text{lb}_d \quad\text{or}\quad l_e > \text{ub}_d \quad\text{or}\quad
e = w + k,\ \text{ub}_d = w + k',\ k > k',$$

and a possible violation when $e = \text{ub}_d$ symbolically while
$\text{ub}_d < \text{lb}_d$ is not excluded (zero-size write), when a loop index
bounded by $w + c$ is shifted past $\text{ub}_d = w + c'$, or when a finite
range overlaps the outside of constant bounds.

Two actuals of one call alias when they name the same variable, at least one of
the dummies is written by the callee and their index ranges intersect.
Constant ranges and ranges over one symbol, such as `u(k)` and `u(k+1)`, are
proven disjoint. `value`, `pointer` and `target` dummies are exempt as the
standard allows.

A source line that names a tracked variable absent from the AST nodes of that
line was not parsed as written; such variables are not tracked. OpenMP regions
are read from the source text, because directives inside constructs are not all
kept in the AST.

## Summary format

One text per file, version 1, one record per line, tokens separated by blanks
(a blank inside a token is written `%20`). Every module of the file follows the
header; procedures outside modules form the module `*external*FILE`.

```text
fortfront-summary 1
module fields
var m_e type=real rank=1 alloc=1 ptr=0 param=0 public=1 threadprivate=0
var nf type=integer rank=0 alloc=0 ptr=0 param=1 public=1 threadprivate=0 value=8
generic NAME SPECIFIC...
proc update kind=subroutine public=1 sound=1
arg 1 ideal type=logical rank=0 intent=in alloc=0 optional=0 value=0 ptr=0 target=0 access=R must=R reads_entry=1 undefined=0 asserts=0
effect fields::m_e exit=A
requires fields::m_e state=E via=- path=some loc=fields.f90:17
access fields::m_e W via=-
call alloc_fields loc=fields.f90:13
must_use NAME
unsafe KIND:REASON
endproc
endmodule
```

| Record | Meaning |
| --- | --- |
| `var` | module variable: type, rank, attributes, integer parameter value |
| `arg` | dummy: interface, `access` R/W by the procedure and its callees, whether its entry value is read |
| `effect` | allocation bits at exit; `E` keeps the entry state, `arg:i` a dummy, `*` any module variable (a call into code without summary) |
| `requires` | a use that needs allocation, with the bits at the use, the call chain below, whether every execution reaches it, and the source location |
| `access` | module variables read or written, also through callees |
| `call` | calls in source order |
| `status`, `cond` | the dummy that reports success and its success value; outputs (allocation, definiteness) on success and otherwise |
| `stores` | pointer dummy whose target the procedure leaves associated with a module pointer |
| `contract` | `require` or `ensure` expression over the dummy names |
| `dtypes` | allocatable components of the module's derived types, `type%comp:rank` |

The `proc` record carries `returns=0` when no path returns normally.

Readers skip unknown records, so later versions add fields without breaking
older readers. FFC reads the interface records in place of re-parsing a used
module; `fo` caches summaries per file content and feeds them to dependants.

## Measurement

Whole program through `fo lint`, MILCA at commit edb83ac9 (537 files of `src`
and `app`) and fortnum at commit c7abfbe, after stage 2:

| Code | MILCA | fortnum |
| --- | ---: | ---: |
| 801 allocation, definite | 0 | 0 |
| 802 allocation, possible | 174 | 2 |
| 803 initialisation, definite | 0 | 2 |
| 804 initialisation, possible | 400 | 146 |
| 806 bounds, possible | 38 | 11 |
| 807 error status, definite | 7 | 0 |
| 808 error status, possible | 124 | 21 |
| 809 aliasing, definite | 6 | 0 |
| 810 aliasing, possible | 0 | 17 |
| 811 races, definite | 0 | 0 |
| 812 races, possible | 149 | 10 |
| 815 lifetime, definite | 0 | 0 |

Every definite finding was read against the source: the 7 overwritten
`iostat` values (one GEQDSK reader), the 6 aliasing violations (an actual
passed to an `intent(in)` and an `intent(out)` dummy of one call, and a host
variable assigned while passed as `intent(in)`) violate the rules above.

## Motivating defects

A survey of 41 recent defects in our codes found 26 statically catchable and 8
possibly catchable; `-fcheck=all` caught about 10. Each class below has a
minimal test pattern.

| Class | Defects | Example pattern | Guarantee | `-fcheck=all` can catch |
| --- | ---: | --- | --- | --- |
| allocation state | 6 | automatic array sized by `size(op%m)` before `if (allocated(op%m))`; READ into an unallocated component; module state read before written | 2 | partly |
| strings, bounds | 6 | `len(s)>0 .and. s(1:1)`; substring of an empty string; counter into a fixed 100-row table; stencil index `iend+1` | 3 | partly |
| ignored status | 5 | `info` of a solver never read; bare `STOP` on an error path; failure flag never queried | 7 | no |
| conformance | 3 | recursion without `RECURSIVE`; character constructor with unequal lengths | 9 | no |
| OpenMP shared state | 3 | module or `SAVE` variables written in code reached from a parallel region | 6 | no |
| int32 size arithmetic | 3 | `sum(len)` of counts, `int32` column pointers of $A+A^T$ | 8 | no |
| initialisation | 2 | undefined actual for `intent(inout)`; variable set in one branch and used in another | 1 | no |
| library contracts | 3 | `lda >= max(1, m)`; MPI byte counts; loop index used after the loop | contracts | no |

## Stages after stage 1

1. Lifetimes (guarantee 5) and data-sharing races (6) as above.
2. Contracts with automatic proof (#3125, implemented): `!$fo require(expr)`
   and `!$fo ensure(expr)` on procedures, `!$fo assume(expr)` and
   `!$fo invariant(expr)` at statements, over integer arithmetic, `size()`,
   `max()`, `min()`, comparisons and `.and.`/`.or.`/`.not.`. The analysis
   assumes `require` on entry, checks `ensure` at exit and `require` at every
   call through the summaries, and takes `ensure` as a fact after a call. A
   contract that is false is violated (817). One it cannot decide (818) comes
   with an SMT-LIB script of the facts known about its terms; `fo lint` runs
   z3 on it and drops the finding when the script is unsatisfiable. An
   element write in a parallel loop that no index argument shows private to
   its iteration (812) carries a script for two different iterations, with
   loop ranges, private scalars replaced by the value they were assigned,
   arrays as functions and `require(all(x(l+1:u) >= x(l:u-1)))` as the
   statement that `x` does not decrease on `l..u`. It is unsatisfiable when
   no other iteration reads or writes the written elements. Numerical
   specifications and translation validation of generated kernels are planned
   in [fortsym](https://github.com/lazy-fortran/fortsym) (#239 to #243);
   convergence and property tests in
   [fortnum](https://github.com/lazy-fortran/fortnum) (#199 to #201).
3. Optional, FFC only: formal semantics of the safe subset on FFC's IR, so
   that checks become proofs, with the frontend in the trusted base.
4. A `fo` check that reports, as its own failing check for human sign-off, any
   change that weakens a contract, widens an `assume`, adds an `unsafe` marker
   or loosens a test tolerance.

## Limits

- Components are tracked for scalar variables of derived types whose
  definition the file or an imported summary provides; components of array
  elements and character substrings are not tracked.
- A pointer associated with another pointer's target inherits what is known
  about that target; association through procedure pointers is unknown.
- Parser defects that drop statements are worked around by not tracking the
  affected variables, which loses findings but adds none.
