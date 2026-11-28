# Audit of full Lean grades on the base existence atlas

TASK-527 · 2026-11-28 · Base revision `7eed039ef227deb94828ac15505e949a4b116c9f`

**Seven of the 30 sampled older grades (23.3%) overstate the mapped theorem.**
Two of the 12 targeted grades (16.7%) also overstate it. The two groups
serve different purposes. The random sample estimates the rate among the
older grades eligible for the supplied draw. The targeted group checks
claims with screens, sufficient conditions, or named samples. The
[nine proposed regrades](2026-11-28-atlas-audit1-data/regrades.csv) are all
from `full` to `partial`.

## How coverage was judged

The unit is a map row and its graded question. I matched each row by
fragment, family, held mask, question, and fully qualified theorem name,
then read the declaration at its mapped line and compared it with
[atlas.csv](../existence-atlas/atlas.csv) and
[proofs.csv](../existence-atlas/proofs.csv). All 42 mapped lines pointed to
their declarations. For fully held regimes I used the generated singleton
wording in the atlas. The reviewed criterion cells for CMB and Pareto III
use shorter singleton wording, and the fully held EMG, Laplace, and Pareto
cells are generated without corresponding reviewed rows for these questions.

I counted direct specialization, a feasible unbounded slice, a parameter
coordinate change, and elementary consequences of a declaration as
coverage. For a uniqueness-only claim, I used the attained regime
specified by the companion criterion when interpreting the claim's scope.
I counted each independent branch of a joined claim. A separately proved
branch does not by itself extend the mapped declaration's coverage. For
a failure comparison, a theorem that identifies the only height which can
prevent attainment covers that decision. An explicit assertion about
which parameter diverges also requires the path. These choices matter
for the Huber, double Pareto, held-scale Student and power entries below.

## Where the gaps occur

| Random sample | Overstated | Reviewed |
|---|---:|---:|
| `lean-map.csv` | 6 | 11 |
| `lean-joins.csv` | 1 | 1 |
| Eight other sampled fragments | 0 | 18 |
| Total | **7** | **30** |

The seven random misses span criterion (2 of 9), failure (2 of 9), and
uniqueness (3 of 12). They fall into three kinds. The LogLogistic and
Pareto III criteria each lose one direction. Cauchy and double Pareto
lose part of a boundary description. The Huber rows and the power row
lose part of the maximizing set or the identity of its point. The two
targeted misses are the forward and reciprocal versions of the same
pattern. An exact two-observation tie does not supply the adjoining
four-level almost-everywhere theorem.

The coverage lines for all nine proposals date to November 27.
Git attributes the six main-map lines to `68fcd92b` (TASK-391)
and the two tie lines and one join line to `9c59a717` (TASK-411).
This dates the map entries, and the sample does not establish when each
semantic gap first arose. The concentration in the main map and the
paired tie finding point to two follow-up checks.

- Review other main-map declarations graded against an `iff` or `exact`
  claim, especially where the declaration name or hypotheses indicate
  a one-sided result, or the claim names a boundary limit or optimizer.
  Cauchy's collapse declarations, the two LogLogistic branches, and
  Pareto III's separate attainment result show how to look for the
  missing clause.
- Review other tie-only grades in `lean-ties.csv`, including the
  all-free paralogistic pair, and any joined failure entry in
  `lean-joins.csv` whose claim explicitly names a path. Compare the
  current claim with the exact graded declaration and any independent
  companion results. These rows are follow-up candidates outside this
  audit's count.

The two Huber declarations together cover both interval geometry and the
singleton criterion. The Cauchy limits, the double Pareto limit, the
missing LogLogistic and Pareto III directions, and the power endpoint
identity also have source evidence identified below. For the two
paralogistic rows, the missing coverage is a theorem that gives
almost-everywhere uniqueness for positive fixed multiplicities on charts
with at least four occupied levels at each positive held scale, or a
joined statement that supplies that result along with the exact tie.
The displayed tie theorems give a two-level witness at scale one.
All audited rows have a verdict.

## Targeted claims

| Fragment | Family | Held | Question | Mapped Lean declaration | Verdict | Comparison |
|---|---|---|---|---|---|---|
| `lean-ae5.csv` | invpareto | all free | uniqueness | [AE5Lomax.invpareto](../../lean/UnivariateML/Family/AE5Lomax.lean#L270) | Full stands | The three conjuncts give count-stratum almost-everywhere uniqueness when attained, pointwise two-level uniqueness, and exactly two winners at the reciprocal 1/10/10 crossing sample. |
| `lean-ae6.csv` | genbeta | shape2 | uniqueness | [AE6GenBeta.held_shape2](../../lean/UnivariateML/Family/AE6GenBeta.lean#L83) | Full stands | The seven-level, above-one result, the unit-shape product ridge at the sample maximum, and the explicit two-observation rate are all in the statement. |
| `lean-ae7.csv` | lst | df | uniqueness | [AE7Student.lst_df](../../lean/UnivariateML/Family/AE7Student.lean#L865) | Full stands | The statement gives almost-everywhere uniqueness and strict collapse comparisons, pointwise strict-atom uniqueness at df at least one, the balanced Cauchy arc, and the exact reflected sample. Its five distinct values give exponent at least 5 - 1.5 > 0 at df one-half. |
| `lean-ae8.csv` | genbeta | scale+shape2 | uniqueness | [AE8GenBeta.held_scale_shape2](../../lean/UnivariateML/Family/AE8GenBeta.lean#L151) | Full stands | The product ridge yields the named example by substituting scale one and summing log 2 plus log 4. The almost-everywhere clause expands positive fixed counts and requires four distinct interior levels. |
| `lean-ae9.csv` | betapr | shape2 | uniqueness | [AE9BetaPrime.held_shape2](../../lean/UnivariateML/Family/AE9BetaPrime.lean#L591) | Full stands | The statement has the three-level almost-everywhere implication and an exact two-element maximizing set for the reciprocal crossing at held shape2 one. The proof uses the source Lomax crossing via the AE3 transfer. |
| `lean-ae9.csv` | invburr | shape2 | uniqueness | [AE9Burr.invburr_held_power](../../lean/UnivariateML/Family/AE9Burr.lean#L327) | Full stands | The pointwise two-level clause, almost-everywhere uniqueness on fixed-count strata, and the explicit reciprocal 1/10/10 sample at unit power cover all three parts. |
| `lean-base7.csv` | invpareto | all free | uniqueness | [Base7InversePareto.uniqueness](../../lean/UnivariateML/Family/Base7InversePareto.lean#L65) | Full stands | Weighted winner equality in the reciprocal Lomax chart gives almost-everywhere uniqueness when attained. The two-level and exact reciprocal tie conjuncts cover the remaining branches. |
| `lean-betapr.csv` | invburr | all free | failure | [BPInverseBurr.inverse_all_free_failure](../../lean/UnivariateML/Family/BPInverseBurr.lean#L1572) | Full stands | Constant divergence, the strict unattained maximum of the two face heights, finite normalized convex order, and the signed inverse-Weibull screen are present. The entropy cutoff is the zero-log count divided by the remaining count, and the dual cover starts at that cutoff. |
| `lean-sged3.csv` | sged | mean+nu+xi | uniqueness | [SG3MeanShapeSkew.unique_when_attained_and_subunit_tie](../../lean/UnivariateML/Family/SG3MeanShapeSkew.lean#L85) | Full stands | The width-coordinate result covers shape at least one and the named subunit tie. The weight is 1/(1+xi^2), and inverse total kernel width is a bijective coordinate on positive scale. |
| `lean-student2.csv` | slash | all free | failure | [Student2Slash.joint_majority_and_half_failure](../../lean/UnivariateML/Family/Student2Slash.lean#L28) | Full stands | The theorem gives majority divergence, the highest half-tie collapse and its strict-loss equivalence, and the exact pairing test with two copies of the centre and symmetric positive offsets in each block. |
| `lean-ties.csv` | invparalogis | scale | uniqueness | [TiesParalogistic.inverse_held_scale_global_tie](../../lean/UnivariateML/Family/TiesParalogistic.lean#L464) | **Partial** | The scale-one reciprocal sample has exactly two winners. The statement omits fixed-count almost-everywhere uniqueness on strata with at least four occupied levels. |
| `lean-ties.csv` | paralogis | scale | uniqueness | [TiesParalogistic.held_scale_global_tie](../../lean/UnivariateML/Family/TiesParalogistic.lean#L440) | **Partial** | The exact held-scale crossing has two winners. The statement omits fixed-count almost-everywhere uniqueness on strata with at least four occupied levels. |

## Random sample

| Fragment | Family | Held | Question | Mapped Lean declaration | Verdict | Comparison |
|---|---|---|---|---|---|---|
| `lean-endpoint2.csv` | fpareto | scale | criterion | [Endpoint2FellerPareto.free_lower_shape_or_power](../../lean/UnivariateML/Family/Endpoint2FellerPareto.lean#L151) | Full stands | Fixing the scale and taking a free lower shape or power provides arbitrarily high interior values for every compatible finite nonempty sample. |
| `lean-endpoint2.csv` | fpareto | scale+shape1 | uniqueness | [Endpoint2FellerPareto.free_lower_shape_or_power](../../lean/UnivariateML/Family/Endpoint2FellerPareto.lean#L151) | Full stands | The free power still gives unbounded interior values when scale and lower shape are held, leaving the maximizing set empty. |
| `lean-endpoint2.csv` | genbeta | shape3 | criterion | [Endpoint2GeneralizedBeta.free_second_shape_unbounded](../../lean/UnivariateML/Family/Endpoint2GeneralizedBeta.lean#L192) | Full stands | Choose any positive first shape and the held positive third shape. The theorem gives unboundedness and no maximum on the domain with the free second shape, including its allowed unit-shape contact. |
| `lean-endpoint2.csv` | nsbeta | all free | criterion | [Endpoint2NonstandardBeta.free_endpoints_unbounded](../../lean/UnivariateML/Family/Endpoint2NonstandardBeta.lean#L319) | Full stands | Fix any one admissible positive subunit shape and a positive other shape. The resulting unbounded endpoint slice is contained in the all-free domain. |
| `lean-endpoint2.csv` | pareto4 | scale | criterion | [Endpoint2FellerPareto.structural_unbounded](../../lean/UnivariateML/Family/Endpoint2FellerPareto.lean#L375) | Full stands | A free lower shape or power meets the structural hypothesis while scale is held. The theorem explicitly excludes a finite maximizer. |
| `lean-endpoint2.csv` | pareto4 | shape1 | uniqueness | [Endpoint2FellerPareto.structural_unbounded](../../lean/UnivariateML/Family/Endpoint2FellerPareto.lean#L375) | Full stands | Free power meets the structural hypothesis at held lower shape. The theorem explicitly gives an empty maximizing set. |
| `lean-endpoint3.csv` | pareto2 | scale+shape | uniqueness | [Endpoint3ParetoII.threshold_contact_iff](../../lean/UnivariateML/Family/Endpoint3ParetoII.lean#L28) | Full stands | The translated nonnegative gaps have a zero and the unique maximizing threshold gap is zero, with closed contact included. |
| `lean-heldsweep.csv` | cmb | nu+prob+size | criterion | [HeldSweepSingleton.singleton_fit](../../lean/UnivariateML/Generic/HeldSweepSingleton.lean#L12) | Full stands | The supplied point is the unique maximizer on its singleton domain, establishing the generated attainment wording. |
| `lean-heldsweep.csv` | emg | lambda+mu+sigma | failure | [HeldSweepSingleton.singleton_fit](../../lean/UnivariateML/Generic/HeldSweepSingleton.lean#L12) | Full stands | With all parameters fixed, the theorem's singleton domain admits only the constant parameter sequence, so no sequence leaves the domain's compact singleton. |
| `lean-heldsweep.csv` | laplace | mu+sigma | uniqueness | [HeldSweepSingleton.singleton_fit](../../lean/UnivariateML/Generic/HeldSweepSingleton.lean#L12) | Full stands | The theorem explicitly gives a unique maximizer on the singleton feasible domain. |
| `lean-heldsweep.csv` | pareto3 | min+scale+shape | criterion | [HeldSweepSingleton.singleton_fit](../../lean/UnivariateML/Generic/HeldSweepSingleton.lean#L12) | Full stands | The supplied compatible vector is the unique maximizing point of the singleton feasible domain. |
| `lean-joins.csv` | dblpareto | right_rate+scale | failure | [JoinsDoublePareto.held_right_rate](../../lean/UnivariateML/Family/JoinsDoublePareto.lean#L43) | **Partial** | The statement gives the finite unattained height at zero left deviation but omits convergence of the left rate to infinity along the Pareto escape. The limit is in HeldSweepDoublePareto.held_right_rate_zero_deviation. |
| `lean-map.csv` | cauchy | location | failure | [Cauchy.heldLocation_iff](../../lean/UnivariateML/Family/Cauchy.lean#L1057) | **Partial** | The statement characterizes a unique scale MLE by strict minority mass. It omits the finite scale-zero limit at half mass and divergence above half, proved by half_collapse and majority_collapse. |
| `lean-map.csv` | dblpareto | scale | uniqueness | [DoublePareto.held_kink_unique_iff](../../lean/UnivariateML/Family/DoublePareto.lean#L281) | Full stands | The theorem gives exactly one joint rate pair on the attained regime, where both deviations are positive. |
| `lean-map.csv` | huber | epsilon | uniqueness | [Huber.joint_interval](../../lean/UnivariateML/Family/Huber.lean#L531) | **Partial** | The statement describes the nonempty eroded interval at the common scale, including its degenerate case. It omits attained fits with an empty eroded interval, for which the joint maximizing set is a singleton. |
| `lean-map.csv` | huber | epsilon | uniqueness | [Huber.joint_unique_iff](../../lean/UnivariateML/Family/Huber.lean#L538) | **Partial** | The statement gives the singleton criterion. It omits the location interval and common-scale description for a non-singleton maximizing set. |
| `lean-map.csv` | invtrgamma | shape1 | failure | [InverseTransformedGamma.heldShape_constant_unbounded](../../lean/UnivariateML/Family/TransformedGamma.lean#L473) | Full stands | On a compatible positive constant sample, the location of concentration is the common observation as scale, and the free power goes to positive infinity with log likelihood diverging. |
| `lean-map.csv` | laplace | mu | uniqueness | [Laplace.heldLocation](../../lean/UnivariateML/Family/Laplace.lean#L244) | Full stands | On the attained regime the mean absolute residual is positive. The theorem identifies that scale as the entire maximizing set. |
| `lean-map.csv` | llogis | scale | criterion | [LogLogistic.heldScale_unique](../../lean/UnivariateML/Family/LogLogistic.lean#L279) | **Partial** | The statement proves finite attainment when some observation differs from held scale. It omits nonattainment when all observations equal held scale, proved separately by heldScale_unbounded. |
| `lean-map.csv` | nsbeta | max+min | uniqueness | [NonstandardBeta.jointMLE_iff](../../lean/UnivariateML/Family/Transfers3.lean#L174) | Full stands | The current criterion specifies nonconstant strictly interior data as the attained regime. The theorem gives exactly one shape pair throughout that regime. |
| `lean-map.csv` | pareto | a+b | failure | [Endpoint.ParetoPower.bothHeld](../../lean/UnivariateML/Family/Endpoint.lean#L494) | Full stands | The parameter-domain equality to a singleton directly excludes parameter escape for compatible fixed holds. |
| `lean-map.csv` | pareto3 | min | criterion | [ParetoIII.joint_unbounded](../../lean/UnivariateML/Family/Transfers3.lean#L75) | **Partial** | The statement excludes attainment on constant positive excesses by unboundedness. It omits finite attainment on nonconstant positive excesses, proved separately by jointMLE_iff. |
| `lean-map.csv` | power | beta | uniqueness | [Endpoint.ParetoPower.heldShape](../../lean/UnivariateML/Family/Endpoint.lean#L476) | **Partial** | The statement proves a unique positive endpoint fit but omits that its endpoint equals the sample maximum. The proof uses mle at the explicit fit, whose first coordinate for power is the sample maximum. |
| `lean-robust.csv` | bhatt | a+mu | uniqueness | [RBBhatt.held_width_centre_unique](../../lean/UnivariateML/Family/RBBhatt.lean#L798) | Full stands | The theorem assumes attainment and concludes exactly one positive scale for the held width and centre. |
| `lean-robust.csv` | huber | mu | failure | [RBHuber.held_location_comparison](../../lean/UnivariateML/Family/RBHuber.lean#L635) | Full stands | The failure equivalence covers unboundedness for zero residuals and strict loss to the larger matched-location normal or Laplace height otherwise. |
| `lean-shape2.csv` | fatigue | alpha+beta | failure | [Shape2Fatigue.held_alpha_beta_threshold_ends](../../lean/UnivariateML/Family/Shape2Fatigue.lean#L334) | Full stands | Positive threshold gaps range over the whole interior interval. Log likelihood tends to minus infinity at both ends, so likelihood vanishes at contact and at infinite gap. |
| `lean-shapefaces.csv` | pareto4 | min+scale | uniqueness | [ShapeFacesParetoIV.held_scale_unique](../../lean/UnivariateML/Family/ShapeFacesParetoIV.lean#L80) | Full stands | The theorem gives a unique shape pair under the exact attained-regime conditions stated in the criterion cell: nonconstant positive excesses and at least one strictly below the held scale. |
| `lean-student.csv` | ht | mu+sigma | failure | [StudentFaces.half_fixed_endpoint_scale_ends](../../lean/UnivariateML/Family/StudentFaces.lean#L534) | Full stands | Only positive df varies. The two exhaustive ends have zero likelihood at df zero, including ties, and the matched half-normal height at infinite df. |
| `lean-student2.csv` | lst | sigma | failure | [Student2Free.lst_held_scale_decision](../../lean/UnivariateML/Family/Student2Free.lean#L1001) | Full stands | The included df-one candidates appear explicitly, and nonattainment is equivalent to strict loss of every feasible value to the matched-scale Gaussian supremum. |
| `lean-student2.csv` | st | alpha+nu+xi | criterion | [Student2Skew.fixed_slant_decision](../../lean/UnivariateML/Family/Student2Skew.lean#L1682) | Full stands | Set both optional holds to some. The excluded heights are zero alone for positive exponent and include the zero-displacement collapse height at equality. The compactness and failure equivalence yield the finite-value comparison, with no free-df face. |

## Verification

The workstation passed `python3 dev/tools/existence_atlas.py --check`
and the targeted `just test-changed --no-long-double` check through
`run4`. The targeted check selected zero families. A CSV round-trip and
comparison against the source maps checked all proposed keys and grades
and reproduced both sample totals. The audit read Lean source and did not
build it. All links in this report passed. The repository-wide link check
flagged 19 other broken links already present at the audited revision.
