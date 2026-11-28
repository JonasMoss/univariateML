# Re-audit of full Lean grades across 30 atlas fragments

TASK-531 · 2026-11-28 · Revision `34485f31fae84856300d2a54f513d4a6a68bf6e2`

**478 of 525 grades stand.** The 47 proposed downgrades (9.0%) affect 44 claim
cells. Applying them together would change 35 cells from `lean` to `written`.
The other nine cells have another full grade in the current map.
[All verdicts](2026-11-28-atlas-audit5-data/verdicts.csv) ·
[Proposed regrades](2026-11-28-atlas-audit5-data/regrades.csv)

| Atlas question | Full stands | Partial | Total |
|---|---:|---:|---:|
| Criterion | 186 | 15 | 201 |
| Failure | 176 | 22 | 198 |
| Uniqueness | 116 | 10 | 126 |
| **Total** | **478** | **47** | **525** |

## Coverage standard

The 30 fragments contained 535 eligible full grades at this revision. Ten
were already judged in the first audit and were excluded. Three other
grades from that audit’s tables were already partial at this revision.
Each verdict compares the declaration at the mapped Lean line with the
current generated claim and the corresponding reviewed wording where
present. Six fully held claims use the generated singleton wording.
The unit is one fragment, family, held mask, question and declaration.
[First audit](2026-11-28-atlas-audit1-report.md) ·
[Atlas](../existence-atlas/atlas.csv) · [Reviewed proofs](../existence-atlas/proofs.csv)

Direct specializations, coordinate changes, feasible unbounded slices and
elementary consequences count toward coverage. A uniqueness claim can
use the companion criterion to identify the attained regime. A failure
claim about the only height that can prevent attainment is covered by
the exact height comparison. Wording that specifies how the height is
approached or classifies all positive escaping limits requires the
corresponding boundary statement. A public sibling can supply a missing
clause for a future joined theorem. Where a sibling covers only part of
the gap, the verdict describes the remaining obligation.

## Patterns in the proposed regrades

- **Boundary behavior (20).** A strict least upper bound can decide
  nonattainment without specifying a divergent coefficient, as in the
  left-rate-held double Pareto. The skew-Student decisions compare
  candidates with the supremum of a set of face heights. Compact
  superlevels above that supremum leave room for other positive limits
  at lower heights. The moving-face lemmas supply several individual
  limits and contact factors, and some exhaustion arguments are local
  to the proofs. PGW’s mapped maximizing-sequence classification also
  assumes nonattainment, leaving out escapes that tie a finite winner.
  [Double Pareto path](../../lean/UnivariateML/Family/HeldSweepDoublePareto.lean#L94) ·
  [Skew-Student faces](../../lean/UnivariateML/Family/Student2Skew.lean#L615) ·
  [PGW classification](../../lean/UnivariateML/Family/PGWEnvelope.lean#L1339)
- **Omitted sample or hold branches (8).** The fixed-size beta-binomial
  failure declaration assumes size at least two. Its claim also
  includes the size-one excluded endpoint constants and the size-zero
  flat likelihood. Several continuous criteria prove that a contact
  or constant sample has no finite fit while the claim separately
  asserts divergence on that branch.
  [Beta-binomial failure](../../lean/UnivariateML/Family/Base8bBBinom.lean#L2615)
- **Finite decision procedures (7).** The hypergeometric and negative
  hypergeometric statements sometimes give existential cutoffs,
  polynomials or slice heights. For claims that give a procedure,
  the statement also needs to connect those quantities to the
  likelihood comparisons that identify the finite prefix, residue
  signs, equality rays or exact slice heights. The tail-table and
  cutoff lemmas give the underlying comparisons. This distinction
  leaves the negative hypergeometric all-free attainment equivalence
  in place while downgrading its computability claim.
  [Hypergeometric tail table](../../lean/UnivariateML/Family/Base7bHyperResidue.lean#L291) ·
  [Negative hypergeometric cutoff](../../lean/UnivariateML/Family/Base7bNHyperResidue.lean#L698)
- **Maximizer identities and sets (7).** A knot criterion can give
  every winning knot and width while leaving conditional width
  uniqueness implicit in a sibling result. Two distinct co-winners
  give a tie witness. The stronger paralogistic declaration identifies
  exactly two at the named crossing. The joined atlas wording adds
  almost-everywhere uniqueness, which neither tie declaration gives.
  [Triangular declarations](../../lean/UnivariateML/Family/LocScaleTriangular.lean) ·
  [Paralogistic crossing](../../lean/UnivariateML/Family/TiesParalogisticJoint.lean)
- **Missing implications (5).** The EMG nonattainment equivalences
  place the least-upper-bound clause inside the nonattainment branch.
  They allow the logical possibility of an attained maximum below the
  named face. The explicit face paths exclude that possibility.
  In the fixed-shape exponentiated Weibull, an equivalence about
  existence of exactly one winner needs the separate constant-sample
  concentration result to exclude all winners there.
  [EMG criteria](../../lean/UnivariateML/Family/SkewLSEMG.lean) ·
  [Exponentiated Weibull constant path](../../lean/UnivariateML/Family/Shape2ExpWeibull.lean#L376)

## Open coverage

- **Paralogistic and inverse paralogistic, all-free uniqueness.**
  The forward crossing and reciprocal bijection supply the exact
  two-winner example. I found no public theorem for almost-everywhere
  uniqueness when attained on each positive fixed-count stratum with
  at least four occupied levels. The forward result plus a
  null-set-preserving reciprocal transfer would cover that branch.
  [Tie and reciprocity source](../../lean/UnivariateML/Family/TiesParalogistic.lean)
- **Beta-negative-binomial, all-free uniqueness.** The size–beta swap
  covers the orbit labels. I found no public declaration for the
  exact Poisson supporting test or its strict exclusion of finite
  winners on the adjacent-count branch. The reviewed claim has a
  written proof.
  [Written proof](2026-11-27-uniq-discrete-math-report.md#bnbinom-held-all-free)
- **Skew-Student failure.** The CSV names public individual-face
  lemmas. For claims about every positive escaping limit, a joined
  public statement still needs to quantify over escaping sequences
  under the relevant holds, including the critical displacement and
  moving or held contact factors. The public decisions quantify over
  the aggregate face heights.
  [Skew-Student source](../../lean/UnivariateML/Family/Student2Skew.lean)
- **EMG with rate and scale held.** The fit proof uses private
  `density_location_left` and `density_location_right` limits.
  A public statement joining the two product tails to the fitted
  location result would cover the no-escape claim.
  [EMG location proof](../../lean/UnivariateML/Family/SkewLSEMG.lean#L228)
- **Skew GED with skew held.** The proof builds a range-uniform
  recovery path from `TwoPieceGED.uniform_path_freeSd` and uses
  `TwoPieceSGED.heldSkew_collapse` for constants. The missing public
  clause classifies maximizing escapes on the fixed-skew chart,
  including the case where a finite winner ties the uniform.
  [Skew GED criterion proof](../../lean/UnivariateML/Family/TwoPiece2SGED.lean#L653)

## Claims that would lose Lean status

The generator first reproduced the saved atlas. I then applied just the
47 proposals to the source entries in memory and regenerated the claim
cells. Every status loss falls back to `written`.

| Family | Held | Question | Result |
|---|---|---|---|
| bbinom | size | criterion | written |
| bbinom | size | failure | written |
| bnbinom | all free | uniqueness | written |
| dblpareto | left_rate | criterion | written |
| dblpareto | right_rate | criterion | written |
| emg | lambda+sigma | failure | written |
| emg | sigma | failure | written |
| gev | all free | failure | written |
| gpd | mu | criterion | written |
| gpd | xi | failure | written |
| hyper | k | criterion | written |
| hyper | k | uniqueness | written |
| hyper | m | criterion | written |
| hyper | m | uniqueness | written |
| invparalogis | all free | uniqueness | written |
| nhyper | all free | uniqueness | written |
| nhyper | m | failure | written |
| nhyper | r | criterion | written |
| nhyper | r | failure | written |
| paralogis | all free | uniqueness | written |
| pgw | all free | failure | written |
| sged | nu+xi | uniqueness | written |
| sged | xi | failure | written |
| sn | alpha | criterion | written |
| snorm | all free | failure | written |
| st | all free | failure | written |
| st | alpha | failure | written |
| st | alpha+nu | failure | written |
| st | alpha+xi | failure | written |
| st | nu | failure | written |
| st | nu+xi | failure | written |
| st | omega | failure | written |
| st | xi | failure | written |
| triang | a | uniqueness | written |
| triang | b | uniqueness | written |

The nine cells still marked `lean` are CMP with `lambda` held (failure),
double Pareto with `left_rate+scale` held (failure), EMG with `lambda`,
`lambda+mu`, `mu` or `mu+sigma` held (criterion), exponentiated Weibull
with `shape` held (criterion), generalized gamma with `mu` held
(criterion), and half-t with `mu` held (criterion). This is a check of
the generator’s behavior under this proposal. It makes no fresh coverage
judgment about grades outside the audit scope.

## Verification

The workstation passed `python3 dev/tools/existence_atlas.py --check`.
The export check verified the mapped declaration lines and public sibling
names, round-tripped both CSV files, checked that verdict keys are unique,
and matched every proposed change to exactly one full grade. The review
used Lean source statements without compiling them.
The workstation also passed `just test-changed --no-long-double` through
`run4`. It selected zero families at the stated merge base, so it ran
without builds. All 20 report links passed the local link check.
