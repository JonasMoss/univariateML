# TASK-671 — moving-kink and cusp asymptotics (2026-12-05)

## Disposition

**Four of 24 complete coverage rows proved; one additional row proved on the unit-shape slice only.** The other rows are not closed. This report does not change the coverage CSV. The new Lean files contain completed lemmas and theorems, not placeholders. The family-level Gaussian limits do not assume consistency; the generic local results explicitly require it. No existing existence-library source was modified.

## Generic local results

Two local routes were developed.

- `NonsmoothShell.lean`: `shell_fields_of_residual_envelope_six` and `nonsmooth_mle_limit_of_envelope_six`. An L6 envelope bounds increments of the linear residual on a shrinking ball and tends to zero in L6 by dominated convergence. This uses the sixth-moment shell machinery for dimension less than six. It does not require pointwise C1 of the score at the moving join.
- `SecondChaining.lean`, `SecondShell.lean`, `L2PathShell.lean`: second-moment increment control and peeling for dimension strictly less than two. Jensen and Fubini turn an actual line integral of the score into the required L2 modulus; no pointwise Lipschitz envelope is assumed. `L2PathContinuity.lean` proves convergence in L2 from a.e. convergence and convergence of second moments. `L2NormalizedMean.lean` derives the population quadratic by normalizing the likelihood ratio. The reusable scalar theorem constructs its shell modulus directly from L2 continuity:



```lean
theorem scalar_path_mle_limit (ℓ S : X → ℝ → ℝ) (c I : ℝ) (hI : 0<I)
    (hℓ : ∀ t, Measurable (fun x ↦ ℓ x t))
    (hcont : ∀ x, Continuous (ℓ x))
    (hS : Measurable (fun z : X × ℝ ↦ S z.1 z.2))
    (hLp : ∀ t, MemLp (fun x ↦ S x t) 2 ν)
    (hMean : (∫ x,S x c ∂ν)=0)
    (hVar : Var[fun x ↦ S x c;ν]=I)
    (hL2 : Tendsto (fun t ↦ ∫ x,(S x t-S x c)^2 ∂ν) (𝓝 c) (𝓝 0))
    (hpath : ∀ x s t, t≠s →
      (∫ u,S x (s+u*(t-s))-S x c ∂unitPath) =
        (ℓ x t-ℓ x s)/(t-s)-S x c)
    (hInt : ∀ h, Integrable (fun x ↦ ℓ x (c+h)-ℓ x c) ν)
    (hquad : Tendsto (fun h : ℝ ↦ (∫ x,ℓ x (c+h)-ℓ x c ∂ν)/h^2)
      (𝓝[≠] 0) (𝓝 (-I/2)))
    (sample : IIDSample P ν) (m : EstimatorSequence Ω U)
    (hc : Consistent P m.estimate (Held.scalar c))
    (hm : MaximizesInProbability sample (fun x u ↦ ℓ x (u 0)) univ m) :
    Consistent P m.estimate (Held.scalar c) ∧ Efficient P m.estimate (Held.scalar c) (!![I])
```

The hypotheses are genuine model-specific obligations, not an assertion that an arbitrary nonsmooth likelihood satisfies them. The scalar GED proof discharges those obligations by explicit cusp integrals. The multidimensional L2 route remains open: the second-moment Kolmogorov chaining condition requires dimension less than two. A bracketing/entropy argument or a different higher-dimensional local expansion is needed, rather than assuming an L6 envelope.

## Family results

The statements below are copied from the checked modules (namespace prefixes and ambient variables are declared in the modules).

### Laplace, held sigma — closed

`Families/LaplaceHeldScale.lean`


```lean
theorem heldScale_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (p 1) x) univ m) :
    Consistent P m.estimate (Held.scalar (p 0)) ∧
      Efficient P m.estimate (Held.scalar (p 0))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))
```

The Laplace location-only criterion is the absolute-loss criterion. The held coordinate transfer uses the existing nonsmooth location-scale theorem and the scalar information submatrix. In physical coordinates the information is $1/\sigma^2$; the inverse information is $\sigma^2$. The location escape is excluded by the convex consistency argument; the held width cannot collapse or diverge. No consistency or local-expansion hypothesis is left to the caller.

### Triangle, held a+b — closed

`Families/TriangHeldMode.lean`


```lean
theorem held_mode_mle_limit (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω ℝ)
    (hm : ModeFits s m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((c-a)*(b-c)).toNNReal)
```

The compact mode interval includes the two endpoint-collision limits. A square-root likelihood-ratio separation gives consistency on this compact interval. The empirical left/right counts bracket the maximizer; the bracket has width at most one observation almost surely. The exact CDF has derivative (2/(b-a)) at the true mode, and the fraction to its left is ((c-a)/(b-a)). Relative ECDF tightness and the local increment bound give the scalar linearization, then the CLT. Information in mode coordinates is (1/((c-a)(b-c))). The theorem uses product-likelihood maximization in probability (`ModeFits`), with positive observations in the interior of the fixed support almost surely. No unproved stochastic-equicontinuity premise remains.

### Double Pareto, both rates held — closed

`Families/DoubleParetoFreeScale.lean`


```lean
theorem scale_mle_limit (hp : p ∈ domain) {c : ℝ} (hc : 0<c)
    (sample : IIDSample P (physicalLaw c p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ physicalLogDensity t x p) (Ioi 0) m) :
    Consistent P m.estimate c ∧
    TendstoInDistribution (rootNError m.estimate c) atTop id (fun _ ↦ P)
      (gaussianReal 0 (c^2/(p 0*p 1)).toNNReal)
```

On the log scale, write the positive rates as \(\alpha,\beta\) and the scale as (c>0). The log-location score gives a weighted-quantile crossing, with CDF target $\beta/(\alpha+\beta)$ and slope $\alpha\beta/(\alpha+\beta)$. The log-scale information is $\alpha\beta$; the physical information is $\alpha\beta/c^2$. The crossing excludes log-location escape in both directions. After the log transformation of the sample and exponential delta method the variance is (c^2/$\alpha\beta$). This argument also accommodates nonunique finite-sample maximizers.

### Double Pareto, other regimes — consistency only

`Families/DoubleParetoConsistency.lean`


```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    {D : Set Parameter} (hD : D⊆domain) (hpD : p∈D)
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p
```

All moving-join regimes are transferred to the two-piece GED kernel at shape one, with chart `(1, c, 1/alpha, 1/beta)` in log-data coordinates. The existing kernel confinement/consistency proof excludes the one-sided width-zero Pareto faces, widths escaping to infinity, joint collapse and location escape using a strict population gap. The theorem works for any subset of the positive-rate domain containing the truth, so includes all three remaining held-rate patterns. What remains is a joint local envelope and population quadratic, full or held information matrix, and the physical-coordinate delta transfer. No joint Gaussian limit is claimed.

### GED, held nu+sd — closed

`Families/GedCuspLocationLimit.lean`


```lean
theorem held_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion (heldReportedParam μ σ v)) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧
      Efficient P m.estimate (Held.scalar μ)
        (!![(v/(σ/UnivariateML.Ged.sdFactor v))^2*Gamma ((2*v-1)/v)/Gamma (1/v)])
```

This is the full interval $1/2<\nu\le1$, not just the Laplace endpoint. The parameter used here is the original positive-shape density with physical width $w=\sigma/\mathrm{sdFactor}(\nu)$; the finite log likelihood is proved equal to the existence-library likelihood by `held_reported_finLogLikelihood_eq`. This bypasses the all-free fitted-domain lower bound on shape, without silently clamping a held shape. Positive-shape normalization, strict identification and KL separation are proved independently. The location-escape envelope on \(|x|\le1\) is a normalizing constant minus $R^\nu$ when \(|\mu'|\ge1+wR\); the remaining parameter set is compact. The score has finite second moment exactly in the required range. Shifted scores converge in L2, the contrast is the actual integral of the score across the cusp, and the normalizing identity supplies the population second-order expansion. The local second-moment shell theorem finishes the Gaussian limit. The displayed scalar information is in physical mean units.

### GED, held nu — unit-shape slice only

`Families/GedUnitShape.lean`


```lean
theorem mle_limit {p : V} (hp : p∈LocScale.domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Matrix.diagonal ![2/(p 1)^2,1/(p 1)^2])
```

At shape one, the physical (mean, sd) chart is the linear reparameterization of the Laplace (location, width) model, $w=\sigma/\sqrt{2}$. The existing joint nonsmooth Laplace theorem implies the displayed diagonal information. Joint width/location confinement comes from that theorem on the unit slice. For $1/2<\nu<1$, joint confinement and local stochastic equicontinuity with a moving singularity remain unproved. The scalar shell proof is not dimension-free.

### SGED — score moments only

`Families/SgedSubunitMoments.lean`


```lean
theorem joinScore_variance {q : Parameter} (hq : q∈domain) (hv : 1/2<q.1) :
    Var[joinScore q;law q]=
      q.1^2/(q.2.2.1*q.2.2.2)*Gamma ((2*q.1-1)/q.1)/Gamma (1/q.1)
```

The positive-shape two-piece kernel is normalized for all (v>0). The half-line real gamma moments are evaluated also for negative orders greater than −1. For fixed shape and fixed left/right widths (l,r>0), the join score has mean zero and belongs to L2 if (v>1/2). Its variance is the expression above, also the mean-coordinate score variance when shape, sd and skew are held (the join shifts by the same amount as the reported mean). This is not an MLE limit. Translated L2 continuity, the path identity, population quadratic and positive-subunit location confinement still need to be instantiated for SGED. Joint regimes additionally need joint confinement, chart derivatives and a local uniform expansion. The existing kernel confinement for shapes at least one cannot simply be applied below one.


## Shape constraints and remaining escape obligations

For the GED and SGED rows with free shape, shapes strictly below one are outside the fitted free-shape domain. At one the shape is on a boundary; an unconstrained Gaussian prediction is not correct in general. A cone-limit proof using the Face machinery is required. This applies also when other parameters are held. No boundary theorem is claimed here.

For GED with width free, the regular confinement analysis treats width collapse and divergence, location escape and (when shape is free) the uniform limit as shape tends to infinity. The subunit fixed-shape case requires a separate small-width envelope; the scalar fixed-width escape proof does not address it. For SGED, the existing kernel confinement additionally treats left/right one-sided faces, total-width collapse (including coincident observations), and location/width escape, with the uniform shape limit when shape varies. Transfer to reported held constraints and extension of the estimates to fixed subunit shape are unfinished.

A genuine analytic obstruction to using the usual pointwise Lipschitz route is proved in `GedSubunitMoments.no_cusp_lipschitz`: for subunit shape the moving cusp prevents a finite local pointwise Lipschitz constant even arbitrarily near the true location. The sixth score moment is also divergent for shape at most 5/6 (near the join the sixth power behaves as |z|^(6(v−1))). Thus replacing a missing pointwise Lipschitz envelope by the sixth-moment shell bound without a new argument is not justified. The scalar L2 route avoids both issues. These obstructions are to the attempted proof routes, not to the asserted asymptotic results. The unfinished rows are listed explicitly below.

## Coverage audit

| Family | Held regime | Point | Result |
|---|---|---|---|
| dblpareto | all free | interior | Consistency proved; joint local limit open |
| dblpareto | left_rate | interior | Consistency proved; joint local limit open |
| dblpareto | left_rate+right_rate | interior | Closed |
| dblpareto | right_rate | interior | Consistency proved; joint local limit open |
| ged | all free | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| ged | nu | 1/2<nu<=1 | Unit-shape slice closed; subunit joint limit open |
| ged | nu+sd | 1/2<nu<=1 | Closed |
| ged | sd | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| laplace | sigma | interior | Closed |
| sged | all free | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | mean | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | mean+nu | 1/2<nu<=1 | Fixed-shape joint confinement/local expansion open |
| sged | mean+nu+sd | 1/2<nu<=1 | Skew-only constrained chart: global separation, join-motion L2 expansion and information open |
| sged | mean+nu+xi | 1/2<nu<=1 | Width-only constrained chart: global separation, join-motion L2 expansion and information open |
| sged | mean+sd | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | mean+xi | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | nu | 1/2<nu<=1 | Fixed-shape joint confinement/local expansion open |
| sged | nu+sd | 1/2<nu<=1 | Fixed-shape joint confinement/local expansion open |
| sged | nu+sd+xi | 1/2<nu<=1 | Scalar score moments proved; local expansion and confinement open |
| sged | nu+xi | 1/2<nu<=1 | Fixed-shape joint confinement/local expansion open |
| sged | sd | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | sd+xi | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| sged | xi | 1/2<nu<=1 | Unit-shape boundary cone limit open; below one infeasible with free shape |
| triang | a+b | interior | Closed |


## Validation

Individual successful Lean checks (elapsed wall time in seconds, peak resident memory in KiB; final successful iteration where recorded). Each was run under the requested CPU reservation, nice priority and one Lean thread; no Mathlib rebuild, cache fetch, non-Lean build, git write or board edit.

| Module | Seconds | Peak KiB |
|---|---:|---:|
| LaplaceHeldScale | 2.40 | 1789920 |
| QuantileCrossing | 6.02 | 2171264 |
| TriangHeldMode | 7.82 | 2189748 |
| DoubleParetoFreeScale | 12.06 | 1881728 |
| DoubleParetoConsistency | 2.38 | 1830160 |
| NonsmoothShell | 3.68 | 1847296 |
| SecondChaining | 2.62 | 1842616 |
| SecondShell | 6.37 | 1951608 |
| L2PathShell | 22.73 | 1882140 |
| L2PathContinuity | 5.37 | 1817352 |
| L2NormalizedMean | 3.11 | 1847424 |
| GedSubunitMoments | 3.27 | 1882960 |
| GedSubunitLocation | 3.65 | 1823488 |
| GedCuspL2 | 2.73 | 1870448 |
| GedCuspMean | 6.59 | 1869328 |
| GedCuspLocationLimit | 3.75 | 1888336 |
| GedUnitShape | 3.19 | 1856748 |
| SgedSubunitMoments | 2.86 | 1854308 |
| ScalarPathLimit | checked | not recorded |

Final aggregate build: **PASS**, with all 19 new modules temporarily imported in `Asymptotics.lean`. The first full build reached the required 20-minute timeout (exit 124, peak RSS 3,762,608 KiB), without a Lean error. Resuming from the saved Lake artifacts completed successfully (9,876 jobs, exit 0, elapsed 4:58.69, peak RSS 1,943,780 KiB). These are the process-tree maximum RSS values reported by GNU time, not summed memory across build workers. The individual iteration checks ran one Lean process at a time; Lake's prescribed aggregate build scheduled its own jobs with one thread per Lean worker. The temporary imports were removed on both exits; `git diff --exit-code dev/lean/Asymptotics.lean` passed. A source scan of all 19 new modules found no forbidden proof shortcuts. No commit or board change was made.

The remaining 20 coverage rows are unfinished at the granularity requested, despite the partial unit-slice and consistency results. In particular, the scalar theorem does not establish a general multidimensional DQM-to-MLE theorem. This is a partial formalization report, not a claim that TASK-671 is ready to close.
