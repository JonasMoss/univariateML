# Pointwise likelihood expansions on the line

**A fixed truth, any finite parameter dimension.** The essential observation is that one can maximize the square-root remainder separately at each observation. Definability bounds the total variation of these maximizing parameters along the observation line. This converts ordinary quadratic-mean differentiability and a pairwise Hellinger bound into an integrated supremum bound. A second theorem derives both starting hypotheses from a single integrated energy test.

These are written proofs and an application audit at repository snapshot `ea2a97166`. The [Lean plan](lean-plan.md) lists the verified components. The linear-space Gaussian theorem is checked for Hellinger-consistent fits under the stated geometric and likelihood assumptions. The [VC specialization](lean-plan.md#vc-subgraphs-on-one-hellinger-ball) derives the empirical bound, including a version using countable pointwise approximation. The [ordered comparison criterion](lean-plan.md#ordered-comparisons) verifies the VC step for beta, gamma, normal and Weibull log-density forms. The family audit remains a written argument. There is no claim of priority.

The [thin-box proof](thin-boxes.md) gives an alternative energy argument and an intrinsic equivalence for short selectors. See the [checked assumptions](lean-plan.md#energy-and-selectors).

The [directional test](rays.md) gives a box-free equivalence. The [segment criterion and audit](rays.md#one-segment-test-for-the-entire-regular-ledger) verify its local inputs for all 422 chart rows in writing.

The [strict differentiability study](strict.md) gives the energy equivalence, projected graph criterion and a local oscillation proof of both envelope and empirical bounds. The [energy equivalence](lean-plan.md#strict-differentiability-and-energy) and [projected graph criterion](lean-plan.md#projected-graphs-and-reachability) are Lean-checked. Both the [scalar shortcut](lean-plan.md#scalar-paths-and-the-empirical-contraction) and the [multidimensional oscillation bound](lean-plan.md#multidimensional-oscillation) are checked through the Gaussian limit in Lean. The latter can discharge both uniform bounds from selectors for projected residuals. For [raw kernels](lean-plan.md#raw-kernels), [selectors and Lipschitz envelopes](lean-plan.md#two-routes-to-raw-oscillation) now feed the same Gaussian theorem.

The [pointwise root theorem](contrast/roots.md) gives the intrinsic Gaussian limit from one square-root bound, pointwise tangency, separability, VC and reachability. The same note constructs a consistent MLE with an arbitrarily slow rate when complexity is uncontrolled.

The [regular chart theorem](contrast/roots.md#returning-to-a-regular-parameter-chart) returns the Gaussian law of the reported parameter in Lean from the log gap, a whitened score, local coverage, complexity, consistency and likelihood comparison.

## Reading guide

The [parameter-consistent theorem](frame/parameter.md) returns the Gaussian law in reported coordinates using VC on a parameter ball.

The [pointwise application audit](frame/screen.md) separates 378 open branches from three cell reductions and measures where the proofs spend their lines.

The [pointwise chart theorem](frame/README.md) constructs the derivative in $L^2$ and the entire score frame and gives a Gaussian limit for fitted densities.

Start with [Ordinary maximum likelihood at a fixed truth](ordinary.md) for the two overarching theorems, their proofs and the raw-kernel application checklist. See [stress tests](ordinary-stress.md) for the simplified assumptions and failure examples.

The [Lean compression audit](lean-compression.md) measures repeated proof blocks, existing dependencies and migration costs.
The [Huber and two-piece normal experiment](pair/README.md) saves 825 code lines using a shared normalized likelihood proof. The earlier square-root oscillation probe remains available for comparison.
The [Slash, skew normal and skew Student replacement](pair/score.md) saves 397 more lines with a shared information identity that permits rank loss.
The [parallel review](parallel/README.md) saves 666 more lines across three Student regimes and smooth GED. It also adds a [first-order square-root argument](parallel/root.md) and a [search for repeated proofs](parallel/repeats.md).
The [second parallel round](reuse/README.md) shares free and held proofs, uses fixed reference laws, and derives centering from two-sided reach. Its net reduction is 700 lines after charging the new shared proofs.
The [dominated C1 screen](pair/coverage.md) identifies 309 local envelope candidates, including 301 interior candidates after the dimension and cell checks. See the [84-family index](pair/families.md).
The [log-increment theorem and family screen](contrast/README.md) extend the population calculation to heavy tails, cusps and count models.

1. [Theorems and proofs](theory.md) covers the maximal inequality, weaker energy test, normalization, latent variables, uniform local asymptotic normality (LAN), localization, efficiency and constrained gains.
2. [Counterexamples](counterexamples.md) explains the roles of versions, dimension, boundedness and the estimator comparison.
3. [Family calculations](applications.md) and [information rank](rank.md) verify the free charts.
4. [The 422-row ledger](coverage.csv) records coordinates, conditions, proof route, fitting qualifications and the original evidence. [Sources](references.md) gives context.
5. [Two-window consistency and stress tests](windows.md) and the [row assignments](windows.csv) audit global law consistency separately from the local expansions.
6. [Maximum likelihood on Hellinger balls](intrinsic.md) gives a coordinate-free local theorem, verification tests and counterexamples.
7. [Lean implementation plan and build evidence](lean-plan.md) separates the formalized steps from open proof obligations.

See the [raw-kernel audit](raw.md) for the newer selector allocation, the [setting summary](raw_summary.md) and the [full table](raw_table.csv).
## How far the arguments reach

Of 1,049 rows in the original inventory, 397 carry the regular label and 25 the nonsmooth-DQM label. The following 422 rows across 84 families are the entire prespecified search pool. The other 627 were excluded by geometry before this audit. Counts denote index rows, not independent theorems, all possible truths or newly proved global fits.

| Proof route | Families | Rows | Main calculation |
|------------|---------:|------:|-----------------------------------------------|
| E | 23 | 47 | Exponential moments on a larger box |
| L | 9 | 25 | Weighted location-scale energy |
| P | 12 | 86 | Two power tails and the moving edge pole |
| B | 3 | 32 | Bounded power edges |
| J | 7 | 76 | Kinks, joins and cusp derivatives |
| T | 5 | 35 | Student and skew derivative envelopes |
| W | 9 | 55 | Positive shapes, thin tails and the zero-shape extension |
| Q | 3 | 13 | Score bounds in quantile coordinates |
| M | 9 | 35 | Integrating out a hidden variable or binning |
| D | 4 | 18 | Direct count envelopes |

**287 rows** use the definable energy argument (L, P, B, J, W, Q). **135** use complementary sufficient conditions, comprising 47 exponential, 53 smooth (T and D) and 35 marginal. This is an allocation of proofs, not a maximum possible reach of definability. Several families have more than one route. In all cases we get (U) and bounded-window LAN in the specified continuous chart, allowing ambient extensions and fixed integer cells. The proofs do not assume the reported log likelihood is twice differentiable. A positive information conclusion requires the rank guards.

The [local recovery audit](recovery.md) uses the law-closure chapters to test whether distant labels can approach an ordinary truth. The [filterable table](raw_table.html) records recovery by mask.

The [finite CDF theorem](diagnostics.md) separates control relative to truth from chart coverage. The [empirical CDF restriction](cdf-fit.md) gives a way to localize likelihood without knowing the truth, including when unrestricted likelihood is unbounded. The [stress tests](cdf-stress.md) show finite-sample and nonuniform failures and give a two-tail repair on the power slice. These are written results.

The [spacing audit](spacings.md) gives sharp local floors, a finite-sample bound in 31 of 32 local-only rows, an equal-spacing escape in generalized beta and a general pilot density cap.
The [pilot stress tests and attainment theorem](pilot.md) give a compact restricted fit for all 32 local-only settings and show when the pilot can be omitted.

## Which estimators does this settle?

| Inventory screen | Rows | Use of the theorem |
|------------------------|-------:|-----------------------------------------------|
| Interior candidate | 366 | Efficient expansion for the regular identified chart under the stated comparison. Check the actual domain at the chosen truth. |
| Local only | 32 | Unbounded global likelihood. Compare over a small fixed ball. |
| Interior and bound | 12 | Separate the interior from the active half-space. |
| Bound only | 9 | The GED or SGED restriction admits only exponent one in this row. Use the ambient expansion and projection. |
| Within cell | 3 | Take the continuous coordinate at size one. Proving integer recovery is separate. |

The screen uses explicit source qualifications. It is not an exhaustive detector of restrictions at every numeric truth. In particular the first line counts candidates, not a certification of global consistency. For a consistent near-maximizer of the total log likelihood in an unrestricted full-rank chart the efficient Gaussian and Wilks results follow. Under an active coordinate bound the projection describes the scaled fit and gain but does not determine exact selection. A consistent local root alone is insufficient. Consult the [global verdicts](../asymptotics-coverage/global.csv) for the independent global results.

## Family index by proof route

- **E**  beta, gamma, exp, norm, invgauss, naka, rayleigh, invgamma, invexp, lgamma, lnorm, logitnorm, hnorm, pareto, power, binom, geom, pois, lgser, zeta, cmp, dlaplace, cmb
- **L**  cauchy, logis, gumbel, slash, laplace, weibull, invweibull, llogis, hcauchy
- **P**  betapr, burr, invburr, invparalogis, paralogis, invpareto, lomax, pareto2, gb2, fpareto, pareto3, pareto4
- **B**  nsbeta, genbeta, kumar
- **J**  ged, sged, dblpareto, triang, huber, snorm, sstd
- **T**  std, lst, ht, st, sn
- **W**  expweibull, pgw, gompertz, sgomp, trgamma, invtrgamma, gengamma, frechet, fatigue
- **Q**  gev, gpd, tlambda
- **M**  emg, bhatt, nig, foldnorm, pig, skellam, dgamma, dnorm, dweibull
- **D**  bbinom, nbinom, bnbinom, yulesimon

Of the 287 energy rows, 179 have at least two continuous coordinates. The largest is Feller–Pareto with five. The selector bound uses the order of observations even in that five-dimensional ball.

## Reproduction

Run `python3 dev/research/regular-mle/inventory.py --check` from the repository root. Omit the flag to regenerate. The script checks matching source keys, free coordinates, evidence labels, dossier existence and the complete family assignment. The proof assignments are written mathematical judgments. The code checks the bookkeeping only.
