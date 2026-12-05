# Vendored Lean libraries

Unchanged copies of selected modules from two Apache-2.0 Lean libraries, built as the lean_libs
`PaperLib` and `TauCeti` (see `../lakefile.toml`). Both pin the same Lean (v4.36.0) and Mathlib
commit (fc4f59e577fe) as this project, so no porting was needed.

| Library | Upstream | Commit |
| --- | --- | --- |
| PaperLib | https://github.com/google-deepmind/formal-papers | 73c76b4ba5589d4214cc55baeacc7d3984d29c86 |
| TauCeti | https://github.com/TauCetiProject/TauCeti | d91980bdc255e6e50506be147ad9bcb88eb9fcc0 (tag v4.36.0) |

Licences: `LICENSE-formal-papers`, `LICENSE-TauCeti` (Apache-2.0). Upstream copyright headers
are kept in every file.

**What is copied.** The full import closure (within these two libraries) of these PaperLib roots:
`Probability.FunctionalLimit.{ContinuousMapping, SkorokhodRepresentation, MartingaleFCLT.FDD,
PoissonLimit, Donsker}` and `Probability.EmpiricalProcess.DudleyUniformCLT`: 56 PaperLib and 184
TauCeti modules (about 90k lines), listed in `modules.txt`. No file in the closure declares an
`axiom` or a `megatheorem`.

**Build options.** TauCeti relies on Lean's default auto-bound implicits, so its lean_lib sets `autoImplicit = true, relaxedAutoImplicit = true` (this package turns them off by default). PaperLib uses `autoImplicit = false`, as upstream.

**Axiom audit (2026-12-05).** All 96 theorems declared in the six root modules depend only on `propext`, `Classical.choice` and `Quot.sound`. No clashes when imported together with `UnivariateML` and `Asymptotics`.

**Trust.** Both libraries are AI-generated and kernel-checked; statements can still misstate the
intended mathematics. Check `#print axioms` and read the statement of every vendored theorem
before relying on it.

**Updating.** Re-copy whole files from a new upstream pin with the same toolchain and Mathlib;
never edit them here. To add modules, extend the root list and copy the new closure.
