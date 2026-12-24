# Lean plan for pointwise maximum likelihood

Scope is [law consistency](windows.md), the [intrinsic theorem](intrinsic.md), the [local verification methods](theory.md) and eventual specialization to the [ledger](coverage.csv). Work in [Asymptotics/Intrinsic](../../lean/Asymptotics/Intrinsic/). Names below without links to source code are planned interfaces. A conditional theorem counts only for its stated implication.

The [model inclusion review](frame/inclusions.md) tracks which restricted fits can share existing proofs.

## Target and acceptance criteria

At a fixed dominated truth, a consistent near-maximizer within a vanishing total log likelihood error has a scaled doubled square-root chord asymptotic to the projected empirical score. Its doubled gain and four times sample size times squared Hellinger distance have the same projected Gaussian limit. Prove the linear and closed convex cases first. Treat nonconvex cones separately. Prove consistency independently, then compose. Include the actual fitted domain and likelihood comparison in each family statement.

* Represent laws by actual nonnegative measurable normalized densities. Evaluate the likelihood with extended logs and fixed versions. Form chords in real L² over the common base measure. Use the Hellinger convention without a half. Use the true law for increments and empirical estimates. Never evaluate an L² equivalence class directly at the data.
* Allow a common null exceptional set for a simultaneous bound. Use measurable majorants or outer event bounds for suprema. Keep the off-support trial mass explicit. A pointwise-in-trial almost-everywhere assertion does not justify a random choice of trial.
* Use arbitrary trial indices without topology for comparisons. Require analytic envelopes on all laws in a ball. A chart is a way to verify these conditions only when it covers the relevant laws.
* Use total error tending to zero for selection. Sublinear total error suffices for consistency. Existence, numerical accuracy, exact face selection and recovery of a reported parameter are separate claims.

## Implementation order

| Stage | Deliverable and stopping test | Reuse or dependency |
|---|---|---|
| 1. Deterministic identities | Exact drift, upper likelihood bound, observed support clearance, quantitative Taylor and projection inequalities | [RootDensityRatio](../../lean/Asymptotics/Local/RootDensityRatio.lean), [ExtendedMaximizes](../../lean/Asymptotics/Basic/ExtendedMaximizes.lean) |
| 2. Square-root geometry | Package the truth, doubled chord, tangent projection, measurable basis representatives and observed residual. Prove U-H implies U-S implies norm tangency, including support leakage. | Stage 1 and Mathlib L² |
| 3. Rate | Derive root-n tightness from consistency, comparison with truth and a local centered increment bound. Obtain the dyadic sum with first-moment decay. | Stage 1. Compare [EnergyPeeling](../../lean/Asymptotics/Chaining/EnergyPeeling.lean), whose tail hypothesis is stronger than the required inverse square root of energy. |
| 4. Uniform expansion | On every fixed scaled ball prove simultaneous clearance, quadratic variation and linear approximation using U-S, (E) and finite score moments. Apply the finite Taylor estimate. | Stages 1–2, [empirical lemmas](../../lean/Asymptotics/Basic/Empirical.lean) |
| 5. Selection and limits | Use finite nets for inner reachability and outer tangency for the random fit. Combine tightness, expansion and projection comparison. Prove the CLT in an orthonormal basis and transfer to L². Derive the gain, smooth functionals and local shifts. | Stages 2–4, [limit tools](../../lean/Asymptotics/Basic/Limit.lean), [moving support](../../lean/Asymptotics/Local/MovingSupport.lean) |
| 6. Global consistency | First prove the clipped penalty inequality conditional on a uniform strong law. Discharge the law on countable spaces by truncation and on the line by binning truth and integrating levels. Derive the window, fixed-anchor and transformed corollaries. | Stage 1, independent of stages 2–5. Compare [Wald](../../lean/Asymptotics/Wald/) |
| 7. Verification methods | Prove the ordered selector bound, then chart transport and finite unions. Separate the VC entropy implication from the theorem taking (E) directly. Use explicit crossing and variation bounds until the required tame-geometry facts are proved. | Stages 2 and 4, [chaining library](../../lean/Asymptotics/Chaining/) |
| 8. Applications | Pilot a positive finite alphabet, a Gaussian location family and a one-sided constraint. Then group rows by global and local proof routes, checking coverage of every nearby law and the fitted restrictions. | Stages 5–7. Preserve the existing ledger until theorem-by-theorem checks pass. |
| 9. Extensions | Nonconvex projection via almost-everywhere uniqueness, weaker tail criterion via spacings, and sharpness examples. | Separate from the regular theorem |

Stages 2–5 now have a linear-space implementation under the conditions below. Stage 6 can proceed independently. For an early complete example, take the fair coin with all nearby probabilities before attempting the full entropy machinery. Use the sparse coin to check why inner reachability cannot be dropped. Test unequal support with a pair of disjoint point masses and a trial losing an observed sample point. Test the projection bounds with identity projection and with the positive half-line.

## Evidence policy

Check each new module with its imports under the pinned cloud helper. Recheck the combined targets and inspect the axioms of the public results. Register public imports in Asymptotics.lean. Track separately the conditional theorem, discharged analytic assumptions, whole-model coverage, and a concrete estimator comparison. Stop an application batch when every row has a checked theorem reference or a specific missing hypothesis. An assignment by the Python scripts is never Lean evidence.

## First implementation

All names in this table are in `Asymptotics.Intrinsic`. The key distinction is between a finite inequality on a given event and a theorem showing that event occurs with high probability.

| Module | Public results | What remains |
|---|---|---|
| [Drift](../../lean/Asymptotics/Intrinsic/Drift.lean) | `mean_increment` gives the exact true-law integral. `sample_bound` bounds extended log likelihood by the true log likelihood plus centered fluctuation less sample size times squared Hellinger distance. | Construct the stochastic bound on the centered sum. |
| [Envelope](../../lean/Asymptotics/Intrinsic/Envelope.lean) | `UniformFlat.observed` transfers a common squared residual majorant to the true law and bounds four times the off-support mass using the same budget. | Supply tangent representatives supported on the true support, connect to orthogonal projection and prove the norm approximation. |
| [Expansion](../../lean/Asymptotics/Intrinsic/Expansion.lean) | `observed_log` and `expansion_bound` turn bounds on the maximum increment, linear term and quadratic variation into support clearance and an explicit error. | Prove those bounds simultaneously on scaled balls. |
| [Peeling](../../lean/Asymptotics/Intrinsic/Peeling.lean) | `sample_localization` bounds the chance of any fit in the comparison domain within one total unit of truth and at scaled Hellinger radius at least M by 2C/M, for M at least two. | Supply the inverse-radius tail on balls, consistency into the domain, and comparison with truth. |
| [Projection](../../lean/Asymptotics/Intrinsic/Projection.lean) | `projection_error`, `score_error` and `gain_error` compare the fitted chord and the projected score with outer error, comparison error, expansion error and optimization slack. | Prove the variational hypotheses for the limiting set and produce comparison chords at random scores. |
| [Penalty](../../lean/Asymptotics/Intrinsic/Penalty.lean) | `penalty_distance` gives squared Hellinger distance at most the average slack plus three times the normalized empirical error. | Instantiate the average with the sample criterion, prove the normalized uniform law and supply fixed-mass loss sets. |

### Reproduction

From the repository root, with the isolated cloud dependencies installed,

```sh
python3 dev/tools/cloud-lean-check.py Asymptotics.Intrinsic.Drift Asymptotics.Intrinsic.Envelope Asymptotics.Intrinsic.Expansion Asymptotics.Intrinsic.Peeling Asymptotics.Intrinsic.Penalty Asymptotics.Intrinsic.Projection
```

### Checked status

The six explicit targets above built together with their imports using the pinned Lean 4.36.0 cloud helper on the workspace based on `ea2a97166`. All 20 theorem declarations in those modules were inspected with `#print axioms` after importing the compiled modules. Every result depends only on `propext`, `Classical.choice` and `Quot.sound`. No new module produced a warning in the final build. The full Asymptotics umbrella was not built. The subsequent combined build is recorded below.

## Intrinsic Gaussian limit

The entry point is [FlatModel.gaussian_limit](../../lean/Asymptotics/Intrinsic/Gaussian.lean#L115). It proves convergence in distribution of the fitted doubled root chord in the ambient real L² space. The limit is the image of a standard multivariate Gaussian under a linear isometry J. Euclidean coordinates describe tangent vectors only. No topology or inverse map on reported parameters occurs in the statement.

| Step | New Lean evidence |
|---|---|
| Orthogonal splitting | [Tangent](../../lean/Asymptotics/Intrinsic/Tangent.lean) constructs the L² chord for integrable nonnegative densities and proves its squared norm is four times squared Hellinger distance. Projection gives an exact sum of two squares. The common envelope bounds the normal square by ε times squared radius. |
| Uniform quadratic variation | [Variation](../../lean/Asymptotics/Intrinsic/Variation.lean#L175) applies the strong law once to the empirical second moment operator. The squared residual sum is controlled by a common integrable majorant and Markov's inequality. This works simultaneously over arbitrary trials, even when the supremum is not known to be measurable. |
| Observed support | [Clearance](../../lean/Asymptotics/Intrinsic/Clearance.lean) truncates the squared score at a growing threshold and uses dominated convergence. The maximum observed increment goes to zero uniformly. |
| Likelihood expansion | [Window](../../lean/Asymptotics/Intrinsic/Window.lean) gives a uniform expansion with the centered root process. Its event also guarantees positivity at every observed point. No entropy bound is needed for this version. |
| Selection | [Selection](../../lean/Asymptotics/Intrinsic/Selection.lean) proves localization, uniform quadratic approximation under score linearization, asymptotic linearity and transfer of a score limit. |
| Gaussian conclusion | [Gaussian](../../lean/Asymptotics/Intrinsic/Gaussian.lean) derives the score CLT and uniform comparison on bounded tangent sets from pointwise reachability using compactness. Tightness gives a comparison chord near the random score. |

### Conditions for use

* Supply a fixed iid law and a domain of actual normalized densities containing truth. A local domain suffices when the fit enters it with high probability. In that case prove entry separately, for example via Hellinger consistency and coverage of a Hellinger neighborhood.
* Supply the flat model in [Window](../../lean/Asymptotics/Intrinsic/Window.lean). This includes (U-H), a tangent subspace with orthogonal projection, score representatives and matching projection lengths. The score has finite second moment and identity second moment operator. For the Gaussian conclusion it must also be centered. The ambient L² is equipped with a second-countable Borel structure.
* Prove reachability of each fixed J-direction at every sufficiently large sample size to arbitrary accuracy. A common application takes J to be the isometry from the score coordinates onto the tangent space. The theorem tests the actual embedding via reachability and linearization.
* Prove the two empirical bounds below. Supply a measurable scaled fit and eventual comparison in probability to every trial with positive likelihood, up to arbitrarily small fixed total loss. The fit must itself have positive likelihood on that event.

### Where the empirical assumptions enter

Write F for the centered sum of doubled root increments. The **tail** input bounds the probability of any trial with nH² at most 4R² and F at least R²/2 by C/R, for R at least two and all sufficiently large n. This is used for localization. The **linear** input controls the difference between F and the inner product of the embedded normalized score with the scaled chord, uniformly in probability on each fixed root-n window. It is used for selection. Neither input is used for the quadratic variation theorem or the uniform expansion retaining F.

For Hellinger-consistent fits the theorem below derives both inputs locally from one bound on centered residuals. Uniform flatness alone cannot supply the linear input. The [stress tests](intrinsic.md#independent-stress-tests) explain the obstruction. The nonconvex and constrained limits, family verification, optimizer existence and global consistency from window assumptions still require separate proofs.

### Combined build evidence

From the repository root the checked command was

```sh
python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean
```

All twelve modules built together with their imports on Lean 4.36.0. The six additional modules contribute 28 theorems. A fresh import and `#print axioms` audit of all 48 public theorems reported only `propext`, `Classical.choice` and `Quot.sound` for each. The umbrella import list was updated. This check excluded unrelated umbrella modules and did not rerun the family ledger.


## One empirical condition for consistent fits

[FlatModel.gaussian_of_empirical](../../lean/Asymptotics/Intrinsic/Empirical.lean#L225) gives the same Gaussian law under the flat model, centered score, reachability, comparison and measurability assumptions above. It assumes Hellinger consistency in probability and one local condition (E). There is no rate assumption on consistency.

Write $Z_n$ for the embedded normalized score and $d_q$ for the doubled root chord. For every $\epsilon>0$ there is a $\rho>0$ such that for every $0<r\le\rho$ and $n\ge1$ an integrable nonnegative majorant satisfies
$$
|F_n(q)-\langle Z_n,\sqrt n d_q\rangle|\le B_{n,r}
\quad\text{simultaneously for }H(p,q)\le r\text{ almost surely},
\qquad E B_{n,r}\le\epsilon\sqrt n r.
$$
This is [EmpiricalSmall](../../lean/Asymptotics/Intrinsic/Empirical.lean#L87). The majorant avoids assuming measurability of a supremum. When J maps into T and sends each coefficient vector to the orthogonal projection of its chord, [centered_identity](../../lean/Asymptotics/Intrinsic/Empirical.lean#L268) identifies the expression inside the absolute value with the centered sum of score residuals. Apply `empirical_of_residual` to use a maximal inequality in that form.

* For linearization, take $r=M/\sqrt n$ and apply Markov's inequality. The expected error is at most $\epsilon M$ for every sufficiently large n.
* For localization, fix the radius supplied by (E) at $\epsilon=1$. Restrict the trial class to that ball and use $r=\min(\rho,2R/\sqrt n)$. The expected majorant is at most $2R$. The normalized score has the same second moment as one observation by independence and centering. The score term therefore also has an expected bound proportional to R, giving the required $C/R$ tail at threshold $R^2/2$.
* Consistency puts the fit in the restricted class with high probability on the comparison event. Reachability survives because approximations to any fixed scaled tangent vector have bounded scaled norm and hence eventually lie in every fixed Hellinger neighborhood.

The VC specialization below derives (E) from (U-H), finite VC dimension and a measurability condition. The direct interface remains useful for classes with a different maximal inequality.

### Build with the empirical condition

The combined build command above covered 13 intrinsic modules including Empirical. Its ten new theorems bring the total to 58. A fresh import and axiom audit reported only `propext`, `Classical.choice` and `Quot.sound` for each theorem. This check covers the intrinsic modules and their imports. The full umbrella and family ledger were outside this run.

## VC subgraphs on one Hellinger ball

The most directly applicable entry point is [FlatModel.gaussian_of_vc_dense](../../lean/Asymptotics/Intrinsic/Separable.lean#L113). Retain the flat model with (U-H), centered scores, truth in the model, tangent reachability, Hellinger consistency, approximate likelihood comparison and measurability of the scaled fit. Use an aligned frame, meaning that $J$ maps into $T$ and $J a_q$ is the projection of the doubled chord $d_q$. Then the following two local checks suffice for the empirical part.

1. On one fixed Hellinger ball the actual functions $x\mapsto\sqrt{q(x)}$ have finite VC-subgraph dimension. The threshold test is strict. In particular the bound is uniform as the radius shrinks.
2. For each sufficiently small ball choose a countable sequence of **residual functions from that ball**. Each residual must be the pointwise limit of a sequence drawn from this list on one common set of full truth probability. The approximating sequence may depend on the trial. The null exception may depend on the radius. For example, continuity of all residual evaluations outside a common null set on a separable metric index space gives this condition by choosing a dense sequence within the ball.

The second condition is sufficient for measurability. [FlatModel.gaussian_of_vc](../../lean/Asymptotics/Intrinsic/VC.lean#L270) instead accepts an integrable version of the paired supremum. [FlatModel.gaussian_of_entropy](../../lean/Asymptotics/Intrinsic/Entropy.lean#L206) accepts polynomial covers and paired suprema. The earlier (E) theorem remains applicable even when the paired supremum is unavailable.

### Why these conditions work

* [VC](../../lean/Asymptotics/Intrinsic/VC.lean) turns finite shattering dimension into a polynomial count of traces by Sauer–Shelah. A shattered list of score evaluations must consist of linearly independent score vectors. A dependence would give two opposite sign patterns whose score difference has strictly positive pairing with that dependence. The score dimension therefore bounds its VC dimension. On the truth support, a threshold for the root increment transforms into a threshold for the root density. Off support the increment is constant.
* [Packing](../../lean/Asymptotics/Intrinsic/Packing.lean) converts trace growth to covers without random subsampling. If vectors bounded coordinatewise by $G$ have squared pairwise distances exceeding $4\delta\sum_i G_i^2$, some threshold test separates a fraction at least $\delta$ of the remaining distinct pairs. Integrating cuts of one coordinate counts the absolute gap. Summing over coordinates with weights $2G_i$ dominates the squared distance. After $m$ tests at most $N^2 e^{-m\delta}$ pairs remain. Taking this below one forces distinct traces. The polynomial trace bound limits $N$ and a maximal packing gives a cover.
* Write $F_r$ for the observed residual envelope and $A(x)=\|s(x)\|$. Both increments and projected scores are bounded by $G_r=(2F_r^2+8r^2A^2)^{1/2}$. Cover them separately and subtract the nets. This avoids assuming closure of VC classes under subtraction. The population norms satisfy $\|F_r\|_2=o(r)$ and $\|G_r\|_2=O(r)$.
* [Signs](../../lean/Asymptotics/Intrinsic/Signs.lean) proves the Rademacher exponential bound and chains successive finite nets. At mesh $J4^{-k}$ allow $\exp(c(k+1))$ points. For vectors of norm at most $F$, starting at depth $m$ gives an expected absolute signed supremum bounded by $(F+4^{-m}J)(12c(m+1)+9)$. Here $F$ and $J$ are sample Euclidean radii. A finite stopping depth depending on the sample size bounds the last error uniformly.
* [Symmetrization](../../lean/Asymptotics/Intrinsic/Symmetrization.lean) swaps corresponding observations of two independent samples. Averaging over swaps costs a factor of two. Integrating over the independent copy gives a common majorant for centered sums. [Separable](../../lean/Asymptotics/Intrinsic/Separable.lean) proves the paired measurability criterion above.
* [Entropy](../../lean/Asymptotics/Intrinsic/Entropy.lean) takes expectations of the sample radii using their second moments. Choose $m$ large enough that $(m+1)4^{-m}$ is small, then use (U-H) to ensure $\|F_r\|_2\le 4^{-m}r$. The resulting bound is uniform over every positive sample size. This proves (E).

The model-specific tasks left by this argument include checking the common versions, (U-H), VC and measurability, reachability, consistency and likelihood comparison. The implication from o-minimal definability to VC and the family ledger are separate projects.

### Combined VC build evidence

The command above, `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean`, built all 19 intrinsic modules and their imports on Lean 4.36.0. The six new modules contribute 39 theorems. A fresh import and `#print axioms` for all 97 intrinsic theorems reported only `propext`, `Classical.choice` and `Quot.sound`. No intrinsic module emitted a warning. The umbrella import list includes the new modules. The full umbrella and family ledger were outside this check.

## Ordered comparisons

[FlatModel.gaussian_of_crossing](../../lean/Asymptotics/Intrinsic/Crossing.lean#L233) takes the hypotheses of the countably approximable VC limit with one change. On a single Hellinger ball around truth, give a uniform bound on the length of a strictly alternating subsequence of pairwise comparisons. A length of three means two changes of winner. Observations with tied densities can be skipped. The check uses actual density versions, and monotonicity transfers the bound to the square roots.

| Available evidence | VC-subgraph dimension bound | Lean theorem |
|---|---:|---|
| Each strict comparison is the union of at most $K$ order-connected pieces | $2K$ | [ComparisonIntervals.vc](../../lean/Asymptotics/Intrinsic/Crossing.lean#L103) |
| A continuous sign witness with at most $K$ zeros on an interval containing all strict comparisons | $K+1$ | [ComparisonRoots.vc](../../lean/Asymptotics/Intrinsic/Crossing.lean#L169) |

The [local coverage lemma](../../lean/Asymptotics/Intrinsic/Crossing.lean#L213) accepts an arbitrary indexing family. Prove its alternation bound once and show that every density version in the ball equals some family member. This allows nonunique parametrizations and restrictions to held coordinates. The original paired-supremum route is also available via `LocalCrossing.vc`.

### Four log-density forms

[LogCrossing](../../lean/Asymptotics/Intrinsic/LogCrossing.lean) verifies two zeros at most for the log differences of unequal pairs, giving **VC dimension at most three**. Off the indicated support all versions must agree. The intercept absorbs any normalizing constant. These lemmas concern complexity alone.

| Family | Log density on the support | Reason |
|---|---|---|
| [Beta](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L102) | $a+b\log x+c\log(1-x)$ on $(0,1)$ | Multiply the derivative by $x(1-x)$. |
| [Gamma](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L125) | $a+b\log x+cx$ on $(0,\infty)$ | Multiply the derivative by $x$. |
| [Normal](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L142) | $a+bx+cx^2$ on the line | The derivative is affine. |
| [Weibull](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L193) | $a+(k-1)\log x-bx^k$ on $(0,\infty)$ with $k,b>0$ | Rescale the derivative as below. |

The first three are instances of [log_pair_roots](../../lean/Asymptotics/Intrinsic/LogCrossing.lean#L58). For $a+bF+cH$, two distinct stationary points of a difference force equal coefficients of $F,H$ if their derivative vectors at those points are linearly independent. A constant difference is handled separately. Rolle's theorem rules out three zeros of a nonconstant difference.

For Weibull compare shapes $k,l$ and power coefficients $b,c$. The derivative of the log ratio multiplied by $x^{1-l}$ is
$$
 (k-l)x^{-l}-bk x^{k-l}+cl.
$$
For $k>l$ it decreases strictly and for $k<l$ it increases strictly. At equal shapes a stationary point forces $b=c$. This gives the same two-zero certificate even though the powers depend on the family member.

### Sharpness

[comparison_sharp](../../lean/Asymptotics/Intrinsic/Crossing.lean#L174) proves that the interval bound $2K$ is optimal for ordered function classes. On a chain of $2K$ points every binary labelling is available, and each adjacent pair contributes at most one interval to a comparison.

The following extension to normalized densities is a written argument. For $K\ge1$ take $2K+1$ successive half-open unit bins with baseline height $h=1/(2K+1)$. Give each of the first $2K$ bins an independent perturbation $\pm\epsilon$ and subtract their sum on the last bin, with $0<2K\epsilon<h$. Use zero outside. Midpoints of the first $2K$ bins are shattered at root threshold $\sqrt h$. To have $K+1$ positive runs a pair must have positive differences on every odd bin and nonpositive differences on every even bin. The differences on odd bins before the last are $2\epsilon$, while those on even bins are at least $-2\epsilon$. Their total before the last is nonnegative, so normalization forbids a positive last difference. The interval bound thus remains sharp for densities. All examples can lie in an arbitrarily small ball about one of these densities by shrinking $\epsilon$.

The zero bound $K+1$ is sharp for real function classes by polynomial interpolation of arbitrary signs at $K+1$ distinct points using polynomials of degree at most $K$. These sharpness examples do not establish the exact VC dimension of any of the four normalized parametric families.

### Combined ordered comparison build evidence

The same command, `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean`, built the 21 intrinsic modules and their imports on Lean 4.36.0. Crossing and LogCrossing add 19 theorems. A fresh import and axiom audit of all 116 intrinsic theorems reported only `propext`, `Classical.choice` and `Quot.sound`. The umbrella import list was extended. This run covered the intrinsic modules and dependencies, without a full umbrella build or a new family ledger audit.

## Energy and selectors

The [thin-box proof](thin-boxes.md) gives two routes to `UniformFlat`, the (U-H) field of `FlatModel`. The one-dimensional order enters only through a selector. The energy argument uses a finite number of gradient components and works for general observation spaces with the stated measure assumptions.

| Question | Checked Lean result |
|---|---|
| When can the supremum move inside the integral? | [ShortSelector.iff_normalSmall](../../lean/Asymptotics/Intrinsic/Energy.lean#L203) gives the equivalence for the projected residual under a short traversal condition. [ShortPaths.maximal](../../lean/Asymptotics/Intrinsic/Energy.lean#L75) gives the quantitative bound. |
| What makes the traversal short? | [OrderedSelector.short](../../lean/Asymptotics/Intrinsic/Selector.lean#L129) sorts preimages of a countable dense subset of the maximizing image. It derives the length bound from a Lipschitz estimate and uniformly few intervals above each coordinate threshold. |
| How does the trace control one direction? | [TraceComparison.strong](../../lean/Asymptotics/Intrinsic/Trace.lean#L38) proves strong convergence of the component difference using the positive-part estimate. [SecantEnergy.normalSmall](../../lean/Asymptotics/Intrinsic/Trace.lean#L103) passes to the normal part. |
| How do gradients give secants? | [low_edge](../../lean/Asymptotics/Intrinsic/Box.lean#L28) and [GradientBox.select](../../lean/Asymptotics/Intrinsic/Box.lean#L110) use the line integral identities, Fubini, Jensen and averaging. The same file proves the endpoint shift estimate, the essential energy bound after averaging, and the implication from pointwise differentiation to edge regularity. |
| What is the intrinsic endpoint? | [BoxTest.uniformFlat](../../lean/Asymptotics/Intrinsic/Box.lean#L211) proves (U-H) given the box and ordered-selector hypotheses for the projected residual, with integrable nonnegative densities and consistent tangent representatives. |
| What if projection involves difficult integrals? | [ChartBoxes.differentiable](../../lean/Asymptotics/Intrinsic/ChartEnvelope.lean#L216) proves Fréchet differentiation into L². [ChartBoxes.chartFlat](../../lean/Asymptotics/Intrinsic/ChartEnvelope.lean#L226) adds a local Lipschitz constant and a tame maximizer of the raw remainder. [ChartFlat.project](../../lean/Asymptotics/Intrinsic/ChartEnvelope.lean#L105) transfers to the projected envelope using local coverage and square-integrable tangent evaluation norms. Existing DQM can enter directly at [chartFlat_of_dqm](../../lean/Asymptotics/Intrinsic/ChartEnvelope.lean#L69). |

### Formalization boundary

The input `GradientBox` explicitly supplies a measure-preserving line parametrization for each direction, the fundamental theorem along almost every line, the moving frame trace identity, the integrated energy bound, and regularity of the secants on positive-energy observations. `BoxTest` and `ChartBoxes` ask for such data along arbitrary approaching sequences, with a displacement comparison. These inputs have no conclusion about convergence in L². The automatic construction of the rotated boxes from the Euclidean model, the translated-segment Lipschitz argument, and the derivation of linewise absolute continuity from definability are written arguments. Neither a formal o-minimal cell decomposition theorem nor an automatic definable selector is assumed available in Lean. The comparison-set VC check and the selector-coordinate check remain distinct.

For a chart application, use the chart version if the law-space orthogonal projection or the Hellinger ball itself has unknown definability. Prove the raw envelope on ordinary parameter balls, handle any normalization, then verify the coverage and actual version equalities for `ChartFlat.project`. No chart inverse, attainment or global consistency follows from this calculation alone.

### Combined energy build evidence

The command `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean` built the 26 intrinsic modules and their imports under Lean 4.36.0. Energy, Selector, Trace, Box and ChartEnvelope add 29 theorems. A fresh import and `#print axioms` for all 145 intrinsic theorems reported only `propext`, `Classical.choice` and `Quot.sound`. No intrinsic module warned. The umbrella imports were updated. The full umbrella and family ledger were outside this run.

### Directional alternative

[Rays.lean](../../lean/Asymptotics/Intrinsic/Rays.lean) proves `rayUpper_iff_differentiable` under local Lipschitz control and separate pointwise directional regularity where each prediction is nonzero. `rayUpper_of_energy` supplies one way to verify the inequality from an averaged derivative representation. `RayUpper.chartFlat` adds the selector and actual versions. See the [statement and normal calculation](rays.md). The earlier ambient trace route still needs the box construction. The command above now builds 27 intrinsic modules and the fresh axiom check covers 153 public theorems, including the eight new public results.

## Scalar paths and the empirical contraction

[PathProcess.lean](../../lean/Asymptotics/Intrinsic/PathProcess.lean) implements the [one-parameter argument](strict.md#4-a-scalar-shortcut-and-a-sharp-obstruction). For each positive sample size the centered normalized iid sum is a linear contraction in squared mean. Apply the path inequality to its values in the sample probability space. There is no empirical entropy hypothesis in this route.

| Input | Lean result |
|---|---|
| Measurable square-integrable function | [iidProcess_contraction](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L39) bounds the second moment by the original uncentered second moment. |
| Countable path approximating the class, norms at most $a$, finite traversals of length at most $b$ | [PathBound.maximal](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L136) gives measurable majorants for the observation and empirical suprema, both with squared integral at most $a^2+2ab$. Dominated convergence extends centering to each trial. |
| Continuous sections off one common null set on a nonempty second-countable ordered parameter space | [pathBound_of_variation](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L178) uses the variation bound along monotone lists. [pathBound_of_scalar](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L215) supplies $b=2AR$ for an $A$-Lipschitz path in a monotone scalar coordinate in $[-R,R]$. The cover may include extra points. |
| Actual doubled chord residuals with a full path on each small Hellinger ball, $a=o(r)$ and $b=O(r)$ | [RootPath.controls](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L367) supplies both UniformFlat and LocalPath. Division by the true root contracts each increment by dropping the off-support part of its energy. |
| LocalPath and the remaining Gaussian hypotheses | [FlatModel.gaussian_of_path](../../lean/Asymptotics/Intrinsic/PathProcess.lean#L285) gives convergence in distribution of the scaled fitted chord. |

For an application first obtain the pair from `RootPath.controls`, use its first component in the flatness field of `FlatModel`, then its second component in `FlatModel.gaussian_of_path`. The score frame, projection alignment, reachability, consistency, likelihood comparison and measurability requirements remain. The covering version equalities in the scalar criterion are actual function equalities. The full path must approximate each trial on a common full-measure set. A list that only witnesses maxima at single observations cannot in general determine sample sums.

The ledger has 186 rows of continuous dimension one. This count identifies candidates. Checking their fitted cells, path bounds, local coverage and remaining model hypotheses is separate. See also the [several-parameter inequality](#multidimensional-oscillation).

Verification with Lean 4.36.0 used `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean` from the repository root. All 28 intrinsic modules built. A fresh import with `#print axioms` for the 167 public theorems in the audit, including all 14 new ones, reported only `propext`, `Classical.choice` and `Quot.sound`. The umbrella import was added. The full umbrella was outside this run.

## Strict differentiability and energy

[Strict.lean](../../lean/Asymptotics/Intrinsic/Strict.lean) checks the first section of the [strict differentiability study](strict.md#1-what-energy-detects). It uses Mathlib's `HasStrictFDerivAt w A 0` for the original chart into real $L^2(\mu)$, a finite-dimensional Euclidean parameter, and sigma-finite $\mu$ for the segment integration.

1. Use [segmentGradient_of_chart](../../lean/Asymptotics/Intrinsic/Strict.lean#L390) with actual jointly measurable kernel and gradient versions. Supply $L^2$ representatives of the kernel and all gradient columns, and the continuous linear prediction $A$ represented by the dot product with the gradient at zero. These maps are supplied globally in Lean. Only their values on a neighborhood matter for the local calculus, so local data can be extended outside the ball. Each fixed trial and direction needs its ordinary two-sided directional derivative almost everywhere. Each segment needs absolutely continuous sections almost everywhere. Neither step requires a common exceptional set over all segments or directions.
2. [segment_ftc](../../lean/Asymptotics/Intrinsic/Strict.lean#L144) uses the measurable convergence event of a sequence of difference quotients to exchange the two almost-everywhere quantifiers. Absolute continuity identifies the limit with the line derivative and gives the integral identity. [segment_jensen](../../lean/Asymptotics/Intrinsic/Strict.lean#L171) derives product integrability and bounds the squared increment. No box, segment integral identity or nearby DQM proof is an application input.
3. [forward](../../lean/Asymptotics/Intrinsic/Strict.lean#L259) bounds the two-point remainder by $a|h-k|$ if the sum of squared column differences is at most $a^2$ across the ball. [reverse](../../lean/Asymptotics/Intrinsic/Strict.lean#L223) bounds that sum by $da^2$ on the inner ball if the two-point estimate holds on twice its radius. The converse uses truncated squares of difference quotients along each coordinate.
4. [strict_iff_continuous](../../lean/Asymptotics/Intrinsic/Strict.lean#L361) identifies strict differentiability with continuity of the finite tuple of gradient columns in $L^2$. For the scalar criterion, [gradientRegular_of_versions](../../lean/Asymptotics/Intrinsic/Strict.lean#L373) converts actual pointwise continuity on positive-energy observations into a sequential statement independent of representative choices. Then [strict_iff_energy](../../lean/Asymptotics/Intrinsic/Strict.lean#L366) gives equivalence with the ordinary integrated trace upper limit. The converse needs no pointwise gradient continuity.

This verifies a common analytic theorem. The 422-row application audit remains mathematical work on paper. It does not certify a global estimator for any row.

Verification under Lean 4.36.0 used `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean` from the repository root. All 29 intrinsic modules built. The fresh import audit of 186 public theorems, including 19 in Strict, reported only `propext`, `Classical.choice` and `Quot.sound`. The inventory check passed. The full umbrella build was outside this run.

## Projected graphs and reachability

[Graph.lean](../../lean/Asymptotics/Intrinsic/Graph.lean) checks the [local geometry](strict.md#2-intrinsic-geometry) first for a set $S$ containing zero in a real inner product space, then for $S=\{2(\sqrt q-\sqrt p):q\in Q\}$ in $L^2(\mu)$. A chord radius $r$ corresponds to Hellinger radius $r/2$. Local identification here distinguishes laws. It cannot distinguish versions on null sets.

* [flatSecants_iff_graph](../../lean/Asymptotics/Intrinsic/Graph.lean#L119) identifies vanishing relative normal secants with a graph on the projected image of a fixed local patch. Lean stores the whole lift $L(u)$, with $L(u)-u$ normal to $T$. Only values on the projected image enter the graph criterion. The [sharp inverse bound](../../lean/Asymptotics/Intrinsic/Graph.lean#L48) is $\|\Pi z\|\ge\sqrt{1-\alpha^2}\,\|z\|$ when the normal part has norm at most $\alpha\|z\|$. For the construction it suffices to use inverse constant two on one patch.
* [strictChart_iff](../../lean/Asymptotics/Intrinsic/Graph.lean#L242) gives an open chart over finite-dimensional $T$ with derivative inclusion and projection as local inverse exactly when the secants are flat and every sufficiently small patch projects onto a neighborhood of zero. The definition asks this for every positive radius, equivalently by nesting. Filling a single graph patch suffices by [ProjectedGraph.chart](../../lean/Asymptotics/Intrinsic/Graph.lean#L157) and the converse. Filling by faraway points alone would say nothing about local reachability.
* From another parametrization supply [StrictChart](../../lean/Asymptotics/Intrinsic/Graph.lean#L150), including local coverage of the fitted set. An injective derivative on finite-dimensional parameters gives [local inverse Lipschitz control](../../lean/Asymptotics/Intrinsic/Graph.lean#L201) and [identification](../../lean/Asymptotics/Intrinsic/Graph.lean#L292). If its range is $T$, [secants](../../lean/Asymptotics/Intrinsic/Graph.lean#L216) and [filling](../../lean/Asymptotics/Intrinsic/Graph.lean#L177) follow. The latter applies the strict inverse function theorem to the projected chart.
* [FlatSecants.reach](../../lean/Asymptotics/Intrinsic/Graph.lean#L259) gives, for every $u\in T$ and tolerance, at every sufficiently large $n$, an $x\in S$ with $\Pi(\sqrt n x)=u$ exactly and $\sqrt n x$ within tolerance of $u$. The [chord specialization](../../lean/Asymptotics/Intrinsic/Graph.lean#L344) can supply the reachability argument of any of the Gaussian theorems.
* [FlatSecants.normalSmall](../../lean/Asymptotics/Intrinsic/Graph.lean#L319) needs no filling. A [short selector](../../lean/Asymptotics/Intrinsic/Graph.lean#L337) and consistent representatives then give (U-H). [FlatModel.gaussian_of_graph](../../lean/Asymptotics/Intrinsic/Graph.lean#L355) uses the two geometric conditions in place of explicit reachability. It retains the flat model including its envelope, score alignment and centering, empirical control, consistency, comparison and measurability inputs.

For a constrained model the projected image can have holes. Use the weaker reachability criterion directly when applicable. The examples separating these properties remain written arguments.

Lean 4.36.0 verification used `python3 dev/tools/cloud-lean-check.py dev/lean/Asymptotics/Intrinsic/*.lean` from the repository root. All 30 intrinsic modules built. A fresh import and `#print axioms` audit of 206 public theorems, including the 20 in Graph, reported only `propext`, `Classical.choice` and `Quot.sound`. The regular inventory check passed. The umbrella import was added, with the full umbrella outside this run.

## Multidimensional oscillation

The [nested upper bracket proof](strict.md#nested-upper-brackets) separates the empirical inequality from the construction of the envelopes.

* [BracketChain.maximal](../../lean/Asymptotics/Intrinsic/Brackets.lean#L279) bounds a one-sided centered iid process by an integrable majorant using finite upper brackets. Successive minima give nonpositive increments. The only moment hypothesis is square integrability.
* [Oscillation.maximal](../../lean/Asymptotics/Intrinsic/Oscillation.lean#L180) applies this to both signs on a finite-dimensional ball. With radius $R$, global envelope norm at most $b$ and cell envelope norms at most $L\delta$ at radius $\delta$, the majorant has mean at most $(48c+24)D$ for any $D>0$ with $D\ge b$ and $D^2\ge bLR$. The [cover constant](../../lean/Asymptotics/Intrinsic/Oscillation.lean#L28) depends only on the coordinate space. On Hellinger balls of radius $r$, [LocalOscillation](../../lean/Asymptotics/Intrinsic/Oscillation.lean#L209) takes $R=Mr$ and $b=tr$ for arbitrarily small $t>0$ with fixed $M,L$ and coordinate dimension. This gives [empirical smallness](../../lean/Asymptotics/Intrinsic/Oscillation.lean#L222) without a VC or separability hypothesis on the class.
* [CellSelector](../../lean/Asymptotics/Intrinsic/CellSelector.lean#L42) works on ordered observations. The remainder vanishes at zero, is individually $o(\|h\|)$ in $L^2$ and locally Lipschitz in pairs with constant $A$. On every translated ball inside the chart, require a pointwise maximizer of the absolute increment with at most $K$ order-connected pieces per coordinate strict superlevel and almost sure continuity of the increment on the selector range. In dimension $m$ this yields $L=A\sqrt{1+8mK}$ and a small global envelope. [Division by the true root](../../lean/Asymptotics/Intrinsic/CellSelector.lean#L133) preserves the bounds under the sampling law, including when the root has zeros.
* [CellSelector.controls](../../lean/Asymptotics/Intrinsic/CellSelector.lean#L174) gives both (U-H) and LocalOscillation under the density assumptions when every fitted law in each small Hellinger ball has its actual projected doubled-root residual represented by $F(y)$ with $\|y\|\le Mr$. Coverage uses equality of functions. Separate almost-everywhere equalities depending on the law would leave a common-version issue. Use the first conclusion in the flat model and the second in [FlatModel.gaussian_of_oscillation](../../lean/Asymptotics/Intrinsic/CellSelector.lean#L226). The latter retains flat secants, filling, score centering and alignment, Hellinger consistency, comparison and measurability.

The selector hypothesis is supplied explicitly. Projection coefficients may involve integrals, so tameness of a raw kernel alone does not verify it. The [raw kernel theorem](#raw-kernels) bypasses selectors for projected residuals. Family applications remain written arguments.

Lean 4.36.0 built all 33 intrinsic modules with the cloud checker. An import audit of 230 public theorems including 24 in these three modules reported only propext, Classical.choice and Quot.sound. The regular inventory check passed. The umbrella imports were updated without rebuilding the full umbrella.

## Raw kernels

The [cancellation proof](strict.md#normalization-and-projection-by-cancellation) takes [raw oscillation](#two-routes-to-raw-oscillation) on the unnormalized **remainder**, after removing a baseline and linear approximation. This distinction matters when checking a particular kernel.

* [RawKernelCover](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L147) specifies local coverage, a bounded multiplier and actual versions from a common space $D$ with square-integrable evaluation norm. [of_normalize](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L201) constructs this cover for ordinary division by the raw norm from a nonzero baseline, the global raw envelope and the local representation. The multiplier bound follows automatically.
* [decompose](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L163) bounds the combined correction by the individual normal chord error plus the scaled raw error. [oscillation](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L253) needs only small normal chords at this step. [lift_kernel](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L65) uses the product of raw coordinates, a scaled scalar and $D$. [LocalOscillationIn](../../lean/Asymptotics/Intrinsic/Oscillation.lean#L209) permits this product norm and keeps the existing Euclidean specialization.
* [controls](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L301) uses flat secants and gives both (U-H) and local observed oscillation. [gaussian](../../lean/Asymptotics/Intrinsic/RawKernel.lean#L333) assumes finite-dimensional $D$ and derives the Gaussian limit directly. It retains density and score conditions, projection alignment and representatives, flat secants, filling, Hellinger consistency, likelihood comparison and measurability. Neither uniform bound is an input.

The user of this theorem must still supply the evaluation versions, raw oscillation and local chart coverage. Pointwise equalities in the cover prevent law-dependent exceptional sets from invalidating simultaneous bounds. The theorem does not require differentiability of the normalizer or definability of any projection integral.

Lean 4.36.0 built all 34 modules matching Asymptotics/Intrinsic/*.lean with the cloud checker. The import audit of 237 public theorems reported only propext, Classical.choice and Quot.sound. The inventory check passed. The updated umbrella was outside this build.

## Two routes to raw oscillation

[RawOscillation](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L28) concerns a remainder $F_y$ on a full Euclidean neighborhood with specified $L^2$ versions. A single $L$ works for every tolerance $t>0$ and all sufficiently small radii $r$. The whole ball admits an envelope of norm at most $tr$. On each cell of radius $w\le r$ a common approximation has error envelope of norm at most $Lw$. These are simultaneous almost-everywhere bounds. Reindexing on any local fitted subfamily preserves them.

* [CellSelector.rawOscillation](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L33) combines the earlier DQM and ordered selector results. Only this constructor needs ordered observations.
* [LipschitzRemainder.rawOscillation](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L184) uses a fixed $B\in L^2$ with $|F_y-F_z|\le B\|y-z\|$ across the patch. Assume $F_0=0$ and derivative zero at the truth almost surely. For smooth examples [of_derivative](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L81) applies the mean value theorem to a uniform bound on the remainder derivative. A bound $G$ on the original derivative gives $B=2G$ by subtraction.

For the latter route, take the [scaled width](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L103)
$$
 W_r(x)=r^{-1}\sup_{\|y\|\le r}|F_y(x)|.
$$
A countable dense sequence in each ball gives a measurable version by Lipschitz continuity. The width tends to zero pointwise almost everywhere by differentiability at zero and is bounded by $B$. [Dominated convergence](../../lean/Asymptotics/Intrinsic/RawOscillation.lean#L146) along any sequence of shrinking radii gives $\|W_r\|_2\to0$. Use $rW_r$ globally and $wB$ on cells centered within twice the radius. Other cells are empty. This avoids requiring continuity or measurability of a derivative supremum.

The normalization, projected oscillation, controls and Gaussian theorems in RawKernel now accept RawOscillation directly. Existing selector callers pass h.rawOscillation in place of h. The [audit](raw.md) assigns 403 selector and 19 envelope rows to these inputs. The counts refer to written local calculations, with no change to estimator qualifications.

At the raw-kernel milestone Lean 4.36.0 built all 35 modules matching Asymptotics/Intrinsic/*.lean. A fresh import audit of 244 public theorems reported only propext, Classical.choice and Quot.sound. The inventory and raw table checks passed. The umbrella import was added without rebuilding the full umbrella. See the [Laplace and power edge tests](strict.md#a-fixed-lipschitz-envelope-also-handles-moving-kinks) for the written distinction between the constructors.

## Pointwise roots and log increments

[Pointwise](../../lean/Asymptotics/Intrinsic/Pointwise.lean) derives UniformFlat from a measurable squared majorant and a simultaneous pointwise limit. Countable pointwise approximation of residuals on each small ball suffices both for the dominated convergence argument and for paired measurability. PointwiseTangent.gaussian combines this with local VC, the specified score frame, reachability, consistency and approximate maximization. [LogTangent](../../lean/Asymptotics/Intrinsic/LogTangent.lean) supplies the root bound and pointwise tangency from the common-carrier gap and log expansion. See the [statement, chart deduction and slow-rate counterexample](contrast/roots.md). At this stage the chart deduction and counterexample were written proofs.

Lean 4.36.0 checked the two new modules and imported all 37 Intrinsic modules together. All 250 audited declarations use only propext, Classical.choice and Quot.sound. The [six new checks](contrast/CheckRoots.lean) have [recorded output](contrast/root-axioms.txt). The umbrella imports were updated without rebuilding the full umbrella. The source inventory, chart ledger, raw table and contrast screen checks passed.

## From the log gap to the reported parameter

[logChartLimit](../../lean/Asymptotics/Intrinsic/ChartLimit.lean) completes the [regular chart deduction](contrast/roots.md#returning-to-a-regular-parameter-chart) for a supplied whitened score. FirstChart.of_log, scoreFrame and FirstChart.gaussian construct the tangent geometry. The reported parameter result derives law consistency and uses undoChart to invert the limit along a consistent branch. No pairwise lower bound is used. The slow-rate example remains a written proof.

Lean 4.36.0 checked the three new modules and imported all 40 Intrinsic modules together. All 264 audited declarations used only propext, Classical.choice and Quot.sound. See the [14 new checks](contrast/CheckChart.lean) and [output](contrast/chart-axioms.txt). The umbrella imports were updated without a full umbrella build. The new modules add 549 code lines. No family proofs have been retired.

## First family replacement

[Huber and two-piece normal](pair/README.md#implemented-replacement) now use Chaining.dominatedC1. The density gap supplies a shared population bound. The existing empirical chaining and held-coordinate proofs remain in use. The pair saves 825 code lines including the shared constructor, helper and umbrella import. No intrinsic module is required for this saving. See the [32 checks](pair/CheckDominated.lean) and [audit output](pair/dominated-axioms.txt).

## Second family replacement

[Slash, skew normal and skew Student](pair/score.md) now share the dominatedScore theorem. It proves centering and the information identity before rank enters. The limit files remain unchanged. The net reduction is 397 code lines after the shared module and import, bringing the two replacements to 1,222 saved lines. All 112 distinct audited declarations used only the standard three axioms. This is independent of the intrinsic and dominated C1 routes.

## Parallel review

[Student and GED](parallel/README.md) share the same dominated argument with different integrable weights. [FirstChart.of_score](parallel/root.md) turns an envelope for density times squared score norm into a doubled-root chord bound with no loss in the constant. This handles the analytic estimate at a moving join where the score can fail to be differentiable. Two-piece Student keeps its four-dimensional limit while the separate chart coverage and complexity requirements remain open for that route.

## Centering and shared local proofs

[Two-sided reach implies centering](reuse/README.md#automatic-centering-without-a-chart) for a represented score frame. In the chart theorem use `H.centered B J hj hl hq` to discharge the mean-zero input. The [affinity proof](../../lean/Asymptotics/Intrinsic/Affinity.lean) supplies centering directly to Huber and two-piece normal. [LipschitzScore](../../lean/Asymptotics/Basic/LipschitzScore.lean) handles an exceptional set for the score derivative at the truth. The [second parallel review](reuse/README.md) records the family replacements, accounting and scope of the checks.

## Automatic score construction

[FirstChart.gaussian_of_injective](frame/README.md) takes an injective doubled-root derivative. Two-sided reach gives support and centering, and isometry gives the second moments. The [sparse Bernoulli example](frame/README.md#what-reach-still-buys-us) distinguishes subsequential tangents from the reach used for likelihood comparison.

## Constructing the derivative

[PointwiseChart.gaussian](frame/README.md#how-the-derivative-is-constructed)
takes pointwise Fréchet differentiability and a scalar rank test. It returns
the doubled-root derivative in $L^2$ together with the fitted-law limit.
The construction of the derivative also works with deficient rank.

## Parameter consistency and a local patch

[RootPatch.parameterLimit](frame/parameter.md) dispenses with the global
Hellinger cover and scaled-chord measurability. It localizes comparisons
without modifying the estimator. The [two-piece normal pilot](frame/TwoPiece.lean)
checks the VC condition by splitting ordered comparisons at the two joins.

## Moving powers

[PowerFeature](frame/power.md) proves the exact local envelope threshold
for an absolute power and a positive-part power. The GED specialization
covers the full observation line for a fixed width and subunit or unit shape.

## Reported efficiency

[RootPatch.efficient](frame/efficiency.md) converts a pointwise Gram identity
and full rank into the existing inverse-information conclusion. The [GED cluster reduction](frame/ged.md) shares the two-piece pullback
across ordinary location and scale fits. The root pilot remains independent.
