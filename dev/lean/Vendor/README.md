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

**What is copied.** The original six PaperLib roots are
`Probability.FunctionalLimit.{ContinuousMapping, SkorokhodRepresentation, MartingaleFCLT.FDD,
PoissonLimit, Donsker}` and `Probability.EmpiricalProcess.DudleyUniformCLT`. The additional
TauCeti root `TauCeti.Analysis.Contour.Argument.PowerSum` supplies the weighted argument
principle for [the contour root count](../UnivariateML/Generic/ContourRootCount.lean).
Its import closure contains 35 TauCeti modules, three shared with the PaperLib closure.
The five pointwise roots below add six PaperLib and 21 TauCeti files.
`TauCeti.Analysis.Convex.LogConcave` is one file without TauCeti imports. It supplies the
definition of log-concavity for [the location bound](../Asymptotics/Uniform/LogConcaveTail.lean).
`TauCeti.Probability.Distributions.Dirichlet.Factorization` adds five files. It supplies the
independence of the sum and the normalized vector for [gamma samples](../Asymptotics/Uniform/GammaCorner.lean).
The combined list in [modules.txt](modules.txt) contains 62 PaperLib and 243 TauCeti modules. No file in the closure declares an `axiom` or a `megatheorem`.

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

**Pointwise audit (2026-12-14).** The [source list](../../roadmap/2026-12-14-pointwise-lean.sha256)
records the additional import closure at the same pins. The five roots cover extended
argmax selection, empirical weak convergence, exponential spacings, Γ-convergence and
Scheffé's lemma. The [audit](PointwiseAudit.lean) checks every theorem in these
27 modules including private helpers. All 761 passed with only `propext`,
`Classical.choice` and `Quot.sound` allowed. The
[roadmap](../../roadmap/2026-12-14-pointwise-lean.md#what-to-reuse-on-the-same-pins)
lists the intended applications. From the repository root in the default cloud setup run

```sh
python3 dev/tools/cloud-lean-check.py \
  PaperLib.MeasureTheory.Constructions.UscMaximumSelection \
  PaperLib.Probability.WeakConvergence.Varadarajan \
  PaperLib.Probability.Distributions.OrderStatistic.ExponentialSpacings \
  TauCeti.Topology.Semicontinuity.GammaConvergence \
  TauCeti.MeasureTheory.Integral.Scheffe
cd dev/lean
sha256sum -c ../roadmap/2026-12-14-pointwise-lean.sha256
LEAN_NUM_THREADS=1 nice -n 10 lake --packages=/workspace/lean-cloud/packages.json env lean Vendor/PointwiseAudit.lean
```

**LogConcave audit (2027-01-02).** `TauCeti/Analysis/Convex/LogConcave.lean` matches the pinned
upstream file byte for byte (SHA-256 `1167b3c177a2780929eea7a99daf14c8dc179fa8c3ecf18435218ab51e528673`).
It builds here. All 15 theorems of the module, private and generated ones included, depend only on
`propext`, `Classical.choice` and `Quot.sound`.

**Dirichlet audit (2027-01-02).** The five files of this closure match the pinned upstream files
byte for byte and build here. All 156 theorems in them depend only on `propext`,
`Classical.choice` and `Quot.sound`.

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
