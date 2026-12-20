# FortFront roadmap

FortFront aims to interpret standard Fortran and Lazy Fortran reliably, expose
source-backed semantic facts to downstream tools, and diagnose unsupported
input clearly. Its [current support boundaries](docs/STATUS.md) apply to all
of these goals.

The next work is to extend Fortran 2023 declarations, expressions, I/O,
intrinsic signatures and coarray facts; resolve valid programs currently
rejected by the frontend; and preserve type, kind, rank, binding and ownership
information for compiler consumers. Conditional expressions and conditional
arguments still need their evaluation semantics implemented before they can
be accepted.

Safe Fortran is the second goal: static guarantees at or above those of Rust
and Go, at no run-time cost, checked while gfortran, flang or ifx build the
code. Stage 1 (definite allocation and initialisation, bounds, error status,
aliasing, races on module state, overflow, module summaries) is in place. Next
come pointer lifetimes (#3121), data-sharing races (#3122), overflow in size
arithmetic (#3123), dead code and shadowing (#3124), contracts proven by an
SMT solver (#3125) and status-dependent effects (#3126). The
[design note](docs/architecture/SAFETY_ANALYSIS.md) compares each guarantee
with Rust and Go and records the measurements on MILCA and fortnum.

The [issue tracker](https://github.com/lazy-fortran/fortfront/issues) holds
reproducers and acceptance criteria. Each added feature needs an independent
oracle and useful unsupported boundaries. Internal representation changes are
justified by supported behavior or a concrete consumer need.
