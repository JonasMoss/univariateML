# Re-audit of full Lean grades from GPD through lognormal

TASK-529 · 2026-11-28 · Revision `34485f31fae84856300d2a54f513d4a6a68bf6e2`

**126 of 172 grades stand. The other 46 should change from `full` to
`partial`.** Applying the proposals would remove Lean status from 26
claim cells. Four other affected cells have a separate full declaration.
[All verdicts](2026-11-28-atlas-audit3-data/verdicts.csv) ·
[Proposed regrades](2026-11-28-atlas-audit3-data/regrades.csv)

| Question | Full stands | Partial | Total |
|---|---:|---:|---:|
| Criterion | 37 | 28 | 65 |
| Failure | 47 | 6 | 53 |
| Uniqueness | 42 | 12 | 54 |
| **Total** | **126** | **46** | **172** |

## Scope and grading

The scope was the full criterion, failure, and uniqueness grades in the
main `lean-map.csv` for the 19 assigned families. I used the atlas
generator's regime normalization and read the Lean declaration at each
mapped line against the current generated claim and its reviewed wording
where present. For the fully held inverse gamma criterion, the generated
single-vector wording and the shorter reviewed singleton wording agree.
I skipped the prior audit's main-map keys. Its two Huber uniqueness
grades and its held-scale log-logistic criterion grade were already
partial at this revision. Its held-location Laplace uniqueness grade
remains full. Other fragments were consulted for supporting declarations
and included in the status calculation.
[Prior grading standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged) ·
[Atlas](../existence-atlas/atlas.csv) · [Reviewed claims](../existence-atlas/proofs.csv)

I credited direct specialization, coordinate changes, unpacking definitions,
and elementary consequences of the stated result. In simple collapse cases,
the likelihood formula identifies the path immediately. For example, at the
common observation the location-scale log likelihood is a constant minus
the sample size times the log of scale. I interpreted uniqueness on the
attained regime unless the claim itself specified empty-set cases. In a
failure cell, attainment covers the absence of an escape that prevents a
finite fit. A claim giving a particular boundary height or path needs
that additional conclusion. I graded each mapped declaration separately
when the claim joined independent branches.

## Why grades change

- **Separate directions of an attainment criterion.** This accounts for
  23 grades across 12 cells. For example, the Gumbel nonconstant theorem
  establishes attainment and the constant theorem establishes unboundedness.
  A joined result can cover the criterion using the two existing declarations.
  The prior audit had already downgraded the attaining direction of the
  held-scale log-logistic criterion. This audit downgrades its complementary
  constant-sample declaration.
- **Omitted failure branches or a mismatch in fitted domain.** Four
  half-Cauchy grades cover only one of half-mass finite collapse and
  majority divergence. The held-threshold-and-shape GPD failure grade
  proves a subuniform result outside the fitted shape floor. The fitted
  all-zero path, critical height and negative-exponent divergence have
  separate results. The GPD criterion and uniqueness entries in that
  mask also omit zero-excess cases or the uniform branch.
- **Incomplete maximizing sets.** The half-Cauchy joint reduction
  identifies the threshold and leaves scale uniqueness to a companion.
  Huber's held-scale-and-tuning interval theorem needs the singleton
  branch, and its singleton theorem needs the interval description.
  The Laplace singleton theorem omits the graph of the common scale
  over all medians. Its companion graph theorem covers that claim.
  Positive-held-count hypergeometric slice theorems omit the flat
  feasible set when a held count is zero. The fixed-population swap
  theorem is conditional on a winner and omits the slice comparison
  and the two named winner sets.
- **Open formal coverage.** GPD at held threshold has a formal witness
  tying the uniform and an interior fit. I found no public GPD
  declaration establishing almost-everywhere uniqueness on the claimed
  positive strata with at least two levels. The written argument and the
  generic derivative-agreement results give ingredients for a family
  theorem. The family specialization, including comparison against
  the optimized uniform on each maximum-contact chart, is the missing
  formal coverage. [Written GPD argument](2026-11-27-uniq-shape-math-report.md#gpd-held-mu)

The fixed-population hypergeometric examples can use different routes.
The positive mixed-binary saturation theorem specializes to the two
winners at population five. At population three, the sample with one
zero and one one cannot reach saturation, so its three-way tie needs
the finite rational height comparison. For GPD with threshold and shape
held, the nonuniform criterion and collapse results cover the main
branches, while the scale-score identification is used inside the
nonuniform existence proof. The full uniqueness cell needs that
identification in the public statement.

## Claim cells that would lose Lean status

The generator was replayed with all proposed coverage changes applied
in memory, with every map fragment loaded. The listed statuses are the
generator's fallback statuses. In particular, `unproved` here means
the atlas lacked a fallback proof status for that claim.

| Family | Held | Questions and resulting statuses |
|---|---|---|
| GPD | `mu` | Uniqueness → written |
| GPD | `mu+xi` | Criterion, failure, uniqueness → written |
| Gumbel | all free | Criterion → written |
| Half-Cauchy | all free | Failure → unproved, uniqueness → written |
| Half-Cauchy | `mu` | Failure → written |
| Huber | `epsilon` | Criterion → unproved |
| Huber | `epsilon+mu` | Criterion → unproved |
| Huber | `epsilon+sigma` | Uniqueness → unproved |
| Hypergeometric | `N` | Uniqueness → written |
| Hypergeometric | `N+k` | Criterion and uniqueness → unproved |
| Hypergeometric | `N+m` | Criterion and uniqueness → unproved |
| Hypergeometric | `k+m` | Uniqueness → written |
| Inverse gamma | all free | Criterion → written |
| Inverse transformed gamma | `shape1` | Criterion → written |
| Inverse transformed gamma | `shape2` | Criterion → written |
| Inverse Weibull | all free | Criterion → written |
| Inverse Weibull | `scale` | Criterion → written |
| Kumaraswamy | all free | Criterion → written |
| Laplace | `mu` | Criterion → written |
| Log-logistic | all free | Criterion → written |
| Log-logistic | `scale` | Criterion → written |

The four affected cells that retain Lean status are Huber failure and
uniqueness at held `epsilon+mu`, hypergeometric criterion at held
`k+m`, and all-free Laplace uniqueness.

## Verification

On the workstation, the unmodified atlas regenerated exactly and
`python3 dev/tools/existence_atlas.py --check` passed. The in-memory
counterfactual matched each proposed key to a single existing full grade.
Both CSVs passed round-trip checks, and the inventory had one verdict
per in-scope key. The workstation's targeted
`just test-changed --no-long-double` check passed through `run4`
and selected zero families. The Lean audit used source inspection.
