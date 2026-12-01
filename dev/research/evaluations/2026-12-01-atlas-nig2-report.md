# Independent review of the third-pass NIG Lean claims

TASK-601.10 · 2026-12-01 · Base `c6d4fb4b`

The all-free criterion, failure classification and one-sided uniqueness claim each earn full Lean coverage. The map records 30 public theorems across eight modules. The six claims for held `mu` and held `beta+mu` have written evidence and no mapped Lean coverage for those regimes. The atlas changes only the all-free NIG row. [Lean map](../existence-atlas/lean-map.d/lean-nig3.csv) · [Atlas overview](../existence-atlas/overview.md) · [First review](2026-11-30-atlas-nig-report.md) · [Coverage standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged)

## Attainment

`attainment_iff_reduced_face_sup` proves both directions on every nonempty sample in the full open all-free domain. The forward direction derives boundedness from a maximum, obtains mass safety and uses the full-boundary criterion. Each retained value belongs to the boundary values, so their supremum is at most the full boundary supremum. For the reverse direction, take a maximizing sequence when the feasible supremum exceeds the witness. A feasible subsequential limit attains the maximum by continuity. If the sequence escapes, a competitive subsequence gives either a trace bounded by the retained supremum, contradicting the strict gap above the witness, or an omitted trace strictly improved by a feasible point, contradicting the definition of the supremum. This proves the reduced test for attainment and allows equality in the witness comparison. It leaves open whether the two numerical boundary suprema coincide on particular samples. [Criterion and trace comparison](../../lean/UnivariateML/Family/NIG3Criterion.lean#L82) · [Full-boundary criterion](../../lean/UnivariateML/Family/NIG2Criterion.lean#L139)

`RetainedFace` includes zero by convention, every positive-curvature normal, threshold IG with positive scale and rate in either orientation, closed-cone half-contact coefficients at exact half mass, and the sharp third-contact envelope at exact one-third mass at an extreme. Mass safety excludes an extreme half contact on a nonempty sample. Taking the supremum over the half-contact coefficients implements the envelope comparison, and `half_envelope_max` supplies a maximizing shape and tilt. Positive-scale Cauchy and skew-Cauchy and the two rate-zero Lévy faces are removed by strict inward improvements. Constant data violate mass safety at the common atom of multiplicity n. The proof derives nonconstancy from mass safety internally, and the iff itself assumes only a nonempty sample. [RetainedFace and exclusions](../../lean/UnivariateML/Family/NIG3Criterion.lean#L22) · [Half-envelope maximization](../../lean/UnivariateML/Family/NIG2Boundary.lean#L322)

## Failure classification

`failure_classification` gives the exact unboundedness iff on nonempty samples, including constants and strict excess over one-third mass at extremes or half mass in the interior. Its classifier applies to every eventually feasible escaping sequence on nonconstant data whose joint likelihood is eventually bounded below by a positive constant. Here escape means that there is no subsequence with a feasible limit. The theorem extracts a strictly increasing subsequence and exposes the following limits. [Joined theorem](../../lean/UnivariateML/Family/NIG3Failure.lean#L856) · [Escape definition](../../lean/UnivariateML/Family/NIG2Escape.lean#L33)

| Trace | Public payload |
| --- | --- |
| Normal | Divergent radius, positive finite curvature and finite center, with pointwise density convergence and the joint product limit. |
| Cauchy and skew-Cauchy | Finite limiting shape, tilt, positive scale and location on the closed-cone boundary. Zero shape gives Cauchy. Positive shape with boundary tilt gives skew-Cauchy. The payload gives pointwise densities and the joint product. |
| Oriented IG and Lévy | Divergent shape, vanishing scale, finite threshold, positive limit of αδ², finite nonnegative rate and eventual tilt orientation. Zero rate gives Lévy. The payload gives pointwise densities and the joint product. |
| Half contact | Exact half mass, finite closed-cone shape and tilt, scale tending to zero, finite location and offset in scale units. The exact product equals the half coefficient divided by the offset penalty, so the coefficient bounds it. |
| Third contact | Exact one-third mass on the occupied extreme side, divergent shape, vanishing scale and αδ², finite nonnegative limiting rate and eventual aligned tilt. The payload exposes the exact product for both offset charts and bounds it by the sharp third envelope. Finite positive αδ allows a finite signed offset in δ units. Divergent αδ requires a finite positive signed offset in αδ² units. |
| Supercritical contact | Strict mass excess and the normalized likelihood limit for bounded shape, or the eventual path-weight lower bound in the large-shape chart. The joint limit is extended real and may be finite. |

The join includes all eligible contact envelopes in `FaceValue`. For a nonzero value, membership in `boundaryValues` unfolds to an actual escaping path with the stated limit. Zero membership alone can come from the inserted convention. The half-contact reachability proof takes zero offset, and the sharp third-contact proof constructs the maximizing peak with zero rate, then reflects the path when the occupied side is left. The losing-face branches quantify over all closed-cone positive-scale values and both Lévy orientations and give a strictly better feasible value for each. [Detailed traces and exact products](../../lean/UnivariateML/Family/NIG3Failure.lean#L51) · [ExcessTrace](../../lean/UnivariateML/Family/NIG2Escape.lean#L120) · [Contact paths](../../lean/UnivariateML/Family/NIG2Boundary.lean#L178) · [Boundary convention](../../lean/UnivariateML/Generic/NIG2SequentialCompactness.lean#L28)

## Uniqueness

`all_free_uniqueness` states both branches of the one-sided claim. For each fixed vector of positive integer counts, the weighted joint likelihood is the product of densities raised to those counts. The almost-everywhere quantifier precedes the quantifiers over both feasible global maximizers. A single exceptional set on that count chart therefore works for every pair in the full feasible set. Restricting the level vectors to distinct ordered levels gives the count stratum. Unit weights and the transfer of Lebesgue-null sets to an absolutely continuous law give the parenthetical raw-sample case, also stated publicly in `ae_joint_unique`. The joined theorem proves uniqueness if attained, and the example proves at least two maxima. [Weighted product](../../lean/UnivariateML/Family/NIG3UniqueAE.lean#L62) · [Joined theorem and joint-law corollary](../../lean/UnivariateML/Family/NIG3Uniqueness.lean#L100)

The analytic log kernel and spatial-score identification are proved before the conditional fixed-count theorem is applied. Analytic incidence rules out identical spatial scores at all levels for distinct parameter pairs when there are more than eight levels. For the remaining ties, the compact-envelope argument uses the maximum of the envelopes of two comparison pieces containing the putative global winners. At the observed sample both likelihood functions touch this envelope from below. Rademacher differentiability and the countable piece-pair cover force their sample derivatives to agree almost everywhere. This argument covers all global winners, including winners in different pieces. The broader Sard/Fubini statement for equal-value stationary pairs stays outside the atlas claim. [Analytic incidence and derivative argument](../../lean/UnivariateML/Generic/AE5Weighted.lean#L103) · [Piece-pair envelope](../../lean/UnivariateML/Generic/UniqueAE.lean#L185) · [Written Sard/Fubini argument](2026-11-30-nig-uniq-report.md#almost-everywhere-uniqueness)

The example uses the signs of the 1,001 radii, with index 1,000 giving 4 and indices 0–999 giving 1 + j/10⁶. The permutation swaps signs and injectivity proves all 2,002 points are distinct. The witness (10, 999/100, 1/100, −1) is proved feasible. The two inner density bounds give a pair product greater than 1/10. The pair at ±4 exceeds (1/3)²⁴⁰, which suffices with the 1,000 inner pairs to exceed (3/40)¹⁰⁰¹. The source proves the rational inequalities with exact arithmetic and invokes the proved small-argument and Jensen bounds on the scaled Bessel integral for the density comparisons. The reflection-fixed and normal bounds are at most (1/15)¹⁰⁰¹. The oriented IG bound is at most (3/40)¹⁰⁰¹, with the zero-rate endpoint included. Strict mass safety excludes critical contacts, so the reduced criterion gives attainment. Any maximizer fixed by reflection would have a value below the feasible witness. Reflection preserves both feasibility and the joint likelihood, giving two distinct global maximizers. [Sample and witness](../../lean/UnivariateML/Family/NIG3Reflection.lean#L117) · [Rational product comparison](../../lean/UnivariateML/Family/NIG3Reflection.lean#L344) · [Bessel bounds](../../lean/UnivariateML/Generic/NIGBessel.lean#L114) · [IG comparison](../../lean/UnivariateML/Family/NIG3Reflection.lean#L647) · [Counterexample](../../lean/UnivariateML/Family/NIG3Counterexample.lean#L21)

## Statement limits and proposed wording

- Regular trace conclusions cover pointwise density and joint likelihood. The broader weak-closure and density-metric results in the written analysis are outside the failure row as scoped for this review. The excess branch permits a finite limiting value even though the mass test proves the existence of an unbounded path on that sample.
- The third-contact helper theorems start with specified charts. The detailed classifier establishes chart selection. The half-contact maximum is a boundary coefficient result. Likewise, the reflection-fixed bound alone constrains only β = μ = 0. The counterexample uses that bound after proving global attainment.
- The docstring on `ae_weighted_unique` describes a singleton. Its actual conclusion is at most one feasible maximizer almost everywhere, with a singleton when attainment is known. The counterexample exposes a pair and leaves the number of further maximizers open.
- The proposed criterion row spells out the reduced comparison. The proposed failure row makes the pointwise and joint scope explicit and describes the supercritical path payload as an eventual lower bound. Both proposals remove the now-closed formalization work from the frontier. [Proposed proof rows](2026-12-01-atlas-nig2-data/proofs.csv)

## Counts and checks

Both snapshots contain 88 families and 523 base regimes. The before snapshot is the saved atlas at the start of this review, including both held-location rows. Partial-only counts include mapped evidence below full coverage.

| Base-atlas measure | Before | After |
| --- | ---: | ---: |
| Criterion with full Lean coverage | 518 | 519 |
| Failure with full Lean coverage | 520 | 521 |
| Cardinality with full Lean coverage | 454 | 455 |
| Criterion with partial-only Lean coverage | 3 | 2 |
| Failure with partial-only Lean coverage | 1 | 0 |
| Cardinality with partial-only Lean coverage | 65 | 65 |
| All three questions proved, exact or iff | 376 | 376 |
| Criterion proved, uniqueness open in the overview | 147 | 147 |
| Criterion open | 0 | 0 |
| Literally criterion only, other questions unproved | 0 | 0 |
| Main written claims below full Lean coverage | 77 | 74 |
| Main written claims with zero mapped Lean evidence | 8 | 7 |
| Unproved main claims | 0 | 0 |
| Lean claims including named cases, paths and detectors | 1888 | 1891 |
| Written claims including named cases, paths and detectors | 390 | 387 |
| Unproved claims including named cases, paths and detectors | 188 | 188 |

The overview's exact-cardinality grouping keeps the NIG row under “Criterion proved, uniqueness open” because its uniqueness claim remains one-sided. The strict-mass named case already had full Lean coverage. Comparing every saved claim with the regenerated atlas, including paths, detectors and named cases, found zero status regressions. The tracked baseline check passed and required zero new exception entries.

On the workstation, two generator runs with `--overview` gave identical SHA-256 digests for the two atlases and two overviews. The atlas `--check`, the source-line and signature audit for all 30 map entries, and `git diff --check` passed. The review used source inspection without builds. The author report records the earlier Lean build. [Third-pass build record](2026-11-30-lean-nig3-report.md#effort-and-verification)

The workstation link checker exited 1 with 47 inherited diagnostics and 19 it labels new relative to its historical baseline. All 19 predate the review. They consist of the beta-prime formula at line 461 and 18 paths in `2026-11-28-trunc-est4-math-data/`. The batteries documentation path was absent from the checker output. No link diagnostic points to this review.

## Open questions

Exact all-free cardinality remains open for strata with at most eight distinct levels and for exceptional samples on larger strata, including the complete maximizing set of the 2,002-point example. A complete answer would need exclusion or enumeration of further maximizers in those cases. A computable global comparison covering individual winning normal and IG faces and a signed critical-contact collar remain open. [Written certification gaps](2026-11-30-nig-math-report.md#fitter-structure-and-certification)
