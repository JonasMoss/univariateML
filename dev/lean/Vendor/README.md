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

**What is copied.** The six PaperLib roots are
`Probability.FunctionalLimit.{ContinuousMapping, SkorokhodRepresentation, MartingaleFCLT.FDD,
PoissonLimit, Donsker}` and `Probability.EmpiricalProcess.DudleyUniformCLT`. The additional
TauCeti root `TauCeti.Analysis.Contour.Argument.PowerSum` supplies the weighted argument
principle for [the contour root count](../UnivariateML/Generic/ContourRootCount.lean).
Its import closure contains 35 TauCeti modules, three shared with the PaperLib closure.
The combined list in [modules.txt](modules.txt) contains 56 PaperLib and 216 TauCeti modules
(about 96k lines). No file in the closure declares an `axiom` or a `megatheorem`.

**Build options.** TauCeti relies on Lean's default auto-bound implicits, so its lean_lib sets `autoImplicit = true, relaxedAutoImplicit = true` (this package turns them off by default). PaperLib uses `autoImplicit = false`, as upstream.

**Axiom audit (2026-12-05).** All 96 theorems declared in the six PaperLib root modules depend only on `propext`, `Classical.choice` and `Quot.sound`. No clashes when imported together with `UnivariateML` and `Asymptotics`.

**PowerSum audit (2026-12-13).** All 216 TauCeti source files matched the pinned checkout
byte for byte. We built `TauCeti.Analysis.Contour.Argument.PowerSum` and
`UnivariateML.Generic.ContourRootCount` with `dev/tools/cloud-lean-check.py`.
We ran the pinned upstream [axiom audit](https://github.com/TauCetiProject/TauCeti/blob/d91980bdc255e6e50506be147ad9bcb88eb9fcc0/scripts/Axioms.lean)
with its module list restricted to the 35-module PowerSum closure. It found no duplicate
declarations and all 419 declarations passed the axiom check. Separate `#print axioms`
checks of the eight PowerSum theorems, `AnalyticOnNhd.mem_zeroMultiset_iff` and all
12 contour root count theorems reported only `propext`, `Classical.choice` and `Quot.sound`.

**Trust.** Both libraries are AI-generated and kernel-checked; statements can still misstate the
intended mathematics. Check `#print axioms` and read the statement of every vendored theorem
before relying on it.

**Updating.** Re-copy whole files from a new upstream pin with the same toolchain and Mathlib;
never edit them here. To add modules, extend the root list and copy the new closure.

## Separate Stirling build

The [Stirling backport](stirling/README.md) builds outside this checkout.
It uses the existing Lean and Mathlib pins and generates its own TauCeti
sources. Its modules are excluded from the vendored counts above.
The [held-threshold Feller–Pareto criterion](stirling/FellerParetoComplete.lean)
is checked against this build and the main project together. See the
[reproduction commands](stirling/README.md#reproduce-in-the-cloud).
