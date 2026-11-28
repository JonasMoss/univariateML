# Re-audit of full Lean grades from logistic to zeta

TASK-530 · 2026-11-28 · Base revision `34485f31fae84856300d2a54f513d4a6a68bf6e2`

Of 181 grades reviewed, **108 stand and 73 are partial**. Applying the
proposed changes would remove Lean status from **40 claims**. The
row-level findings and proposed edits are in [verdicts.csv](2026-11-28-atlas-audit4-data/verdicts.csv)
and [regrades.csv](2026-11-28-atlas-audit4-data/regrades.csv).

| Question | Full stands | Partial | Reviewed |
|---|---:|---:|---:|
| Criterion | 26 | 51 | 77 |
| Failure | 39 | 15 | 54 |
| Uniqueness | 43 | 7 | 50 |
| **Total** | **108** | **73** | **181** |

## Scope and grading

I matched each full grade by fragment, family, held mask, question and fully
qualified theorem. I read the statement at the mapped Lean line and used
the current wording in the generated atlas and the reviewed claims. For
fully held fits I used the atlas's singleton wording. The main map
contained 183 eligible grades before excluding the previously reviewed
`nsbeta` held-`max+min` uniqueness and `pareto` held-`a+b` failure grades.
The other two main-map grades in these families reviewed by the first audit
were already partial at this revision. No `nhyper` grade met the scope.
The fragments enter the status replay because they can independently
supply full evidence. [First audit](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged),
[main Lean map](../existence-atlas/lean-map.csv), [atlas](../existence-atlas/atlas.csv),
[reviewed claims](../existence-atlas/proofs.csv).

As in the first audit, I counted specialization, feasible unbounded slices,
coordinate changes and elementary consequences of a statement. I read
uniqueness on the attained regime unless the claim itself names another
branch. An iff for **unique** attainment still needs to rule out a tie on
the excluded branch when the atlas claims **no** attainment. A theorem
identifying an unattained face height covers the comparison to that face.
A claim specifying how a parameter approaches a boundary needs the
corresponding path.

## Recurring gaps

- **Complementary directions graded separately as full.** The main map
  assigns full grades to both the nonconstant attainment statement and
  the constant-sample divergence statement for several criteria. This
  occurs in Pareto, power, Nakagami, transformed gamma and Weibull. Both
  theorem directions are available, so joining them would cover the
  criterion. [Endpoint statements](../../lean/UnivariateML/Family/Endpoint.lean),
  [Nakagami statements](../../lean/UnivariateML/Family/Transfers2.lean#L209),
  [transformed gamma statements](../../lean/UnivariateML/Family/TransformedGamma.lean),
  [Weibull statements](../../lean/UnivariateML/Family/Weibull.lean).
- **Unique attainment versus existence.** Normal, logit-normal, nonstandard
  beta, Pareto III, Yule–Simon and zeta have iff statements for exactly one
  maximizer. Each has separate public evidence that the excluded case has
  no maximizer. The uniqueness grades on the attained regime still stand.
  [Normal](../../lean/UnivariateML/Family/ClosedForm.lean#L286),
  [logit-normal](../../lean/UnivariateML/Family/Transfers2.lean#L143),
  [nonstandard beta and Pareto III](../../lean/UnivariateML/Family/Transfers3.lean),
  [Yule–Simon](../../lean/UnivariateML/Family/Discrete2.lean#L215),
  [zeta](../../lean/UnivariateML/Family/Discrete2.lean#L978).
- **Joined claims require every branch.** The negative binomial needs
  the interior variance criterion and the degenerate all-zero faces.
  The triangular uniqueness claim needs both the knot comparison and
  the zero-likelihood tie when both endpoints occur. For fixed-location
  and fixed-shape Student fits, the critical finite supremum and the
  divergent branch are distinct. The all-tied sample also falls outside
  the off-location hypothesis in the mapped maximum theorem.
  [Negative binomial](../../lean/UnivariateML/Family/NegBinomial.lean),
  [triangular](../../lean/UnivariateML/Family/Triangular.lean#L274),
  [Student t](../../lean/UnivariateML/Family/TDist.lean).
- **Optimizer identity and boundary paths.** The all-free uniform and
  held-shape Pareto uniqueness rows give a singleton without naming the
  sample extremes. Their generic `mle` siblings expose the optimizer
  through `fit`. The all-free logistic failure statement asserts joint
  unboundedness, while its held-location sibling gives an explicit
  shrinking-scale path at the common observation.
  [Uniform](../../lean/UnivariateML/Family/Endpoint.lean#L142),
  [Pareto](../../lean/UnivariateML/Family/Endpoint.lean#L412),
  [logistic path](../../lean/UnivariateML/Family/HeldSweepLocScale.lean#L260).

## Open statement coverage

- **Collapse paths.** I found no public declaration stating the exact
  Gaussian and logit-normal shrinking-scale paths, the all-free uniform
  shrinking-width path, or the held-endpoint Pareto shape-infinity path.
  The public formulas give these directly. At zero residuals the Gaussian
  log likelihood is a constant minus the sample size times log scale.
  The logit transform adds a parameter-independent term. On compatible
  collapsing uniform intervals the likelihood is width to the power
  minus sample size. At the common Pareto endpoint the gap is zero, so
  log likelihood grows as sample size times log shape. The CSV names
  those formula declarations where the limit still needs to be stated.
  [Normal](../../lean/UnivariateML/Family/ClosedForm.lean#L199),
  [logit-normal](../../lean/UnivariateML/Family/Transfers2.lean#L93),
  [uniform](../../lean/UnivariateML/Family/Endpoint.lean#L118),
  [Pareto](../../lean/UnivariateML/Family/Endpoint.lean#L330).
- **Paralogistic held-fit escapes.** The two mapped theorems give finite
  attainment. At held scale the source already proves coercivity in the
  private `shapeLik_escape` lemma and transfers the objective in the
  private `heldScale_map` lemma. At held shape, the log-density terms
  involving the scale have the form `z - (a + 1) * softplus(z)`, with
  `z = a * log(x / scale)` and `a > 0`. The bound
  `softplus(z) ≥ max(0, z)` gives decay at both ends. I found no public
  statement of either held-fit escape result.
  [Paralogistic source](../../lean/UnivariateML/Family/Paralogistic.lean),
  [log-density definition](../../lean/UnivariateML/Family/BurrHeld.lean#L47).
- **Rayleigh rejection.** The public `likelihood_zero` sibling gives
  the exact height for a zero-containing sample. The additional claim
  about the fitter is supported by its C++ zero-likelihood guard and R
  rejection tests. I found no corresponding Lean statement about the
  fitter's behavior. [Lean likelihood](../../lean/UnivariateML/Family/ClosedForm.lean#L607),
  [fitter](../../../univariateML-cpp/include/cppunivariate/distributions/rayleigh/mle.hpp),
  [R tests](../../../bindings/r/distributions/rayleigh/test.R).

## Claims that would lose Lean status

I changed the 73 grade entries in memory, kept all other entries and ran
the atlas generator's coverage and audit functions. The fallback status
comes from the current atlas evidence rules. The replay returned 25
`written` and 15 `unproved`. The latter 15 would trigger the existing
proof-status baseline guard if the changes were applied by themselves.
Of the 41 distinct claims touched by the proposals, only `std` held
`mean+nu` failure keeps Lean status. Its `StudentFaces.std_held_mean_df_collapse`
grade in `lean-student.csv` covers equality and negative exponent after
the positive rescaling. [Student failure theorem](../../lean/UnivariateML/Family/StudentFaces.lean#L205),
[fragment](../existence-atlas/lean-map.d/lean-student.csv).

| Family | Held mask and question | Fallback |
|---|---|---|
| logis | all free · criterion, failure | written |
| logitnorm | all free · criterion, failure / mu · criterion | unproved |
| lst | df+mu · criterion, failure | written |
| naka | all free, scale · criterion | written |
| nbinom | all free · criterion, uniqueness | written |
| norm | all free, mean · criterion, failure | unproved |
| nsbeta | max+min · criterion | written |
| paralogis | scale, shape · failure | unproved |
| pareto | all free · criterion / a · uniqueness / b · criterion, failure | written |
| pareto3 | min, min+scale · criterion | written |
| power | all free, alpha · criterion | written |
| rayleigh | all free · failure | unproved |
| std | mean+nu · criterion | written |
| trgamma | shape1, shape2 · criterion | written |
| triang | a+b · uniqueness | unproved |
| unif | all free, max, min · criterion | written |
| unif | all free · failure, uniqueness | unproved |
| weibull | all free, scale · criterion | written |
| yulesimon | all free · criterion | unproved |
| zeta | all free · criterion | unproved |

## Verification

On the workstation, `python3 dev/tools/existence_atlas.py --check` passed.
The baseline replay exactly matched the saved atlas before the proposed
changes. CSV round-trips verified both output schemas, every source
coverage key was matched to its original full grade, and every named
sibling in the CSV resolved to a public declaration. The final
`just test-changed --no-long-double` run through `run4` passed with zero
families selected. No build was needed.
