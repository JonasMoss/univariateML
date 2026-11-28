# Re-audit of full Lean grades in the main existence map

TASK-528 · 2026-11-28 · Base revision `34485f31fae84856300d2a54f513d4a6a68bf6e2`

**91 of 206 full grades stand. The other 115 should be partial.** Applying
those changes would remove Lean status from 41 distinct atlas claims.
Seventeen other affected claims would retain it through a surviving full
grade. [Verdict ledger](2026-11-28-atlas-audit2-data/verdicts.csv) ·
[Proposed regrades](2026-11-28-atlas-audit2-data/regrades.csv)

| Question | Full stands | Partial | Reviewed |
|---|---:|---:|---:|
| Criterion | 24 | 51 | 75 |
| Failure | 33 | 38 | 71 |
| Uniqueness | 34 | 26 | 60 |
| **Total** | **91** | **115** | **206** |

## Scope and judgment

The requested families have 207 current full grades for these three
questions in the main map. Audit 1 already judged the held-scale double
Pareto uniqueness grade. It also judged the held-location Cauchy
failure grade on `heldLocation_iff`, which is already partial at this
revision. Both prior verdicts were kept out of the ledger. The remaining
206 grades span 18 families. The main map has no eligible grades for
`bbinom`, `cmp`, `generic` or `gengamma`. Fragment grades entered the
status replay and the search for companion declarations.
[Audit 1 standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged) ·
[Main map](../existence-atlas/lean-map.csv) ·
[Atlas claims](../existence-atlas/atlas.csv) ·
[Reviewed claims](../existence-atlas/proofs.csv)

I read the Lean statement at each mapped line and checked the current
claim in both CSVs. I counted definitional reductions and elementary
consequences, including the immediate all-zero exponential reduction to
a positive multiple of log rate. A criterion stated using unique
existence still needs to rule out any maximizer on its excluded branch.
For example, the discrete Laplace all-zero residual objective decreases
strictly by its explicit formula, whereas the two-free-shape beta claim
requires the independent constant-data exclusion. I read “No escape”
as no boundary-induced failure of attainment. In particular, the
compatible held-`prob = 0` binomial has a flat maximizing size ray, so
the phrase would be false if read as excluding maximizing sequences
with size going to infinity.
[Discrete Laplace objective](../../lean/UnivariateML/Family/Discrete2.lean#L235) ·
[Beta constant-data exclusion](../../lean/UnivariateML/Family/Beta.lean#L560) ·
[Binomial endpoint compatibility](../../lean/UnivariateML/Family/Discrete.lean#L216)

## Patterns in the regrades

- **Split attainment conditions.** The held-first-shape Burr and
  held-threshold fatigue maps grade the attained and excluded branches
  independently as full for the same iff. The held-shape Fréchet
  condition similarly needs three branches, with separate declarations
  for positive, zero and negative collapse exponent. For GED, the
  mapped criterion begins at shape one, and a positive subunit hold
  remains admissible. The later maximizing-set declaration covers all
  positive held shapes.
  [Burr](../../lean/UnivariateML/Family/BurrHeld.lean#L299) ·
  [Fatigue](../../lean/UnivariateML/Family/Fatigue.lean#L471) ·
  [Fréchet equality branch](../../lean/UnivariateML/Family/Frechet.lean#L501) ·
  [GED positive held shape](../../lean/UnivariateML/Family/TwoPiece2GED.lean#L47)
- **Supremum and nonattainment are separate assertions.** The binomial
  all-free failure grades separately give strict loss to Poisson, the
  Poisson supremum, and nonattainment. Each omits a required part of the
  current claim. For joint Cauchy at an unbalanced half atom, the
  no-maximum theorem needs the finite collapse height and the collapse
  path. The strict-majority case has its own divergence theorem.
  [Binomial comparison](../../lean/UnivariateML/Family/BinomialSize.lean#L490) ·
  [Binomial supremum](../../lean/UnivariateML/Family/BinomialSize.lean#L546) ·
  [Cauchy half-mass supremum](../../lean/UnivariateML/Family/Cauchy.lean#L317)
- **Cardinality and the full maximizing set differ.** The discrete
  Laplace singleton test omits the full median interval at its common
  scale. The double Pareto interval theorem covers an exactly balanced
  gap and the general quantile inequalities cover single-knot crossings
  as well. Under held scale, Cauchy's balanced-pair formula omits
  unequal-count and one-level samples, finite polynomial root and
  product comparison, and fixed-count almost-everywhere uniqueness from
  three occupied levels. The weighted ordinary-Student theorem
  supplies those clauses at df one. Its log likelihood differs from
  Cauchy's by an additive constant independent of location at fixed
  positive scale, as computed in `StudentCauchy`.
  [Discrete Laplace argmax](../../lean/UnivariateML/Family/Discrete2.lean#L402) ·
  [Double Pareto quantile rule](../../lean/UnivariateML/Family/DoublePareto.lean#L812) ·
  [Weighted Student theorem](../../lean/UnivariateML/Family/AE7Student.lean#L759) ·
  [Shape-one likelihood identity](../../lean/UnivariateML/Family/StudentCauchy.lean#L21)

The same declaration can have a different verdict for another question.
For example, the Burr held-first-shape theorem gives uniqueness
throughout the attained regime, while the iff also requires the
constant-data exclusion. Grades on a declaration whose hypotheses
exclude the entire claimed case also receive `partial`, the
available downgrade in this audit. The ledger names public companion
declarations wherever identified. All in-scope grades have verdicts.

## Claims that would lose Lean status

I regenerated the base atlas in memory with the proposed grades and
with all other map grades loaded. The unmodified in-memory baseline
equaled the checked-in atlas. The surviving evidence includes joined
fragment declarations for the all-free binomial criterion and both the
criterion and failure of all-free discrete Weibull. The fallback labels
below come from the existing atlas evidence rules. An `unproved` label
can coexist with public declarations for the individual branches listed
in the ledger.
[Generator](../../tools/existence_atlas.py) ·
[Joined binomial criterion](../../lean/UnivariateML/Family/JoinsBinomialSize.lean#L19) ·
[Joined discrete Weibull classification](../../lean/UnivariateML/Family/JoinsDiscreteWeibull.lean#L18)

| Family | Held | Becomes written | Becomes cited | Becomes unproved |
|---|---|---|---|---|
| beta | all free | | | criterion |
| betapr | scale | criterion, failure | | |
| binom | all free | | failure | |
| binom | prob | criterion, failure, uniqueness | | |
| binom | size | | | criterion, uniqueness |
| burr | scale | | | criterion, failure |
| burr | shape1 | | | criterion |
| cauchy | all free | | | failure, uniqueness |
| cauchy | location | failure | | criterion |
| cauchy | scale | uniqueness | | |
| dblpareto | all free | | | criterion, failure |
| dblpareto | left_rate+right_rate | | | uniqueness |
| dblpareto | scale | | | failure |
| dweibull | shape1 | criterion, uniqueness | | |
| fatigue | beta+mu | | | criterion |
| fatigue | mu | | | criterion |
| foldnorm | mu | criterion | | |
| foldnorm | sigma | | | criterion, failure, uniqueness |
| frechet | lambda | criterion | | failure |
| gamma | all free | criterion | | |
| ged | mean+nu | | | criterion |
| ged | nu | criterion | | |
| gev | xi | criterion, failure | | |
| gompertz | all free | criterion, uniqueness | | failure |
| gompertz | a | criterion, uniqueness | | |
| **Total** | | **19** | **1** | **21** |

## Verification

On the workstation, `python3 dev/tools/existence_atlas.py --check`
and `just test-changed --no-long-double` passed under `run` and `run4`
respectively. The targeted check selected zero families, so it triggered
no builds. The audit checked the mapped lines, the CSV keys and
round-trip, all 87 named public companion declarations, and the replayed
status changes against the baseline. Lean verification was by source
inspection. The report and its two CSVs are the only deliverables.
