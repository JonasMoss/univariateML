# Joined Lean statements for the existence atlas

TASK-517 · 2026-11-28 · base `5c93d4eb`

Sixteen public theorems in thirteen Lean modules cover the three named targets and thirteen sweep declarations. The [Lean map fragment](../existence-atlas/lean-map.d/lean-joins2.csv) has one row per declaration, with coverage cells reserved for independent review.

## Named targets

| Atlas claim | Result and proof effort |
| --- | --- |
| `ht`, `sigma` held, uniqueness | `ht_sigma_joined` retains the weighted almost-everywhere result and the exact one-magnitude attainment test. At every nonempty sample, holding the fitted shape fixed makes the fitted threshold a conditional maximizer. The checked fixed-shape endpoint theorem then identifies it with the sample minimum. This comparison takes one slice argument and applies also to constant samples and ties at the minimum. |
| `sged`, `mean+xi` held, failure | `heldMean_failure_joined` distinguishes a sample equal to the held mean from any sample with largest absolute residual ρ > 0. In the latter case it realizes the unpenalized height at inverse width tending to 1/(2ρ) and shape tending to infinity. Under nonattainment, the entire maximizing sequence converges in the inverse-width and reciprocal-shape chart. The proof retains the exterior-loss and peak bounds from the source and uses them to force equality of the limiting inverse width. To construct one joint sequence, it closes the likelihood graph first at each strict-support width and then at the tight width. A compact-superlevel argument upgrades the cluster-point conclusion to convergence. |
| `sged`, `nu+sd` held, failure | `freeMean_failure_joined` recovers both half heights without loss at supported contacts. On constants the heights tie and every finite fit loses. In nonattainment each maximizing sequence admits a convergent subsequence, and each subsequential limit is exactly a winning half at its corresponding extreme. The proof uses compactness of positive superlevels, a strict one-factor improvement to identify the extreme join, and an explicit even/odd interleaving construction at equal face heights. The resulting sequence is maximizing when this common face height is the supremum. |

The half-Student theorem uses the same occupied-level count strata and the same fitted interval `df >= 1` as the atlas. The two SGED failure theorems use the source likelihood charts. Their trace statements give sample likelihood and limiting chart coordinates. A separate transport to the package's skew and moment coefficients or to weak convergence of the fitted laws would be needed for claims phrased in those terms. The uniform recovery explicitly takes the reciprocal shape to zero from above and gives divergence of the ordinary shape.

[Half-Student written proof](2026-11-27-uniq-locscale-math-report.md#ht-held-sigma) · [SGED written proof](2026-11-27-sged-atlas-math-report.md#sged-held-meanxi) · [SGED review](2026-11-28-atlas-coverage11-report.md) · [Student review](2026-11-28-atlas-coverage13-report.md)

## Sweep joins

| Review | Atlas claim | Result and proof effort |
| --- | --- | --- |
| 7 | `cmb`, `prob` held, failure | `held_probability_failure_joined` joins the capped profile comparison to the fixed-size classification. It takes a winning excluded size from the comparison and identifies the actual mass at every count for each such size at the global height, including ties between excluded sizes. The sign of the dispersion route comes from the log-binomial statistic. Subtracting its extremal value and cancelling the common exponential factor gives the conditional mass law and zero mass off the support. Flat fibers at the two probability endpoints and at sizes zero and one cannot enter this excluded branch. |
| 7 | `gev`, all free, path 2 | `all_free_shape_one_path` joins feasibility, the exact endpoint identity, convergence of location and scale, and the finite and divergent height branches. A direct reciprocal-sum comparison shows scale strictly decreases as the positive gap decreases. |
| 7 | `pareto4`, `min+shape2` held, uniqueness | `held_min_power_joined` joins the weighted two-level-or-more generic statement, the pointwise two-level result and the exact unit-power tie. The proof transports rate back by the positive-scale bijection and keeps both winners. The translated witness works at any held minimum, with the atlas example at zero. The fitted domain is strictly positive excesses, as in the atlas. |
| 8 | `genbeta`, `scale+shape2` held, uniqueness | `held_scale_shape2_joined` joins the nonunit weighted comparison and the pointwise unit ridge. The proof transfers the endpoint objective to zero gap, where the full ridge lies, through a sample-only log Jacobian. It computes the physical rate 2/(3 log 2) at the named sample. |
| 8 | `pgw`, `shape` held, uniqueness | `held_shape_joined` retains the weighted comparison and maps the complete winning retained list to the physical maximizing set. The proof identifies the unique scale in each inverse-exponent section, confines each global winner to the checked stationary window and reconstructs winners at ties with the Gompertz height. The profile includes a sample-only log Jacobian, which is explicit in the face comparison. |
| 9 | `betapr`, `shape1` held, uniqueness | `held_shape1_joined` conjoins generic weighted uniqueness and the exact unit-shape tie. Inversion of the second coordinate transfers the entire reciprocal-scale winner set to physical scale. |
| 9 | `betapr`, `shape2` held, uniqueness | `held_shape2_joined` directly conjoins the two checked public results, both already in physical scale. |
| 9 | `invburr`, `shape2` held, uniqueness | `held_power_joined` conjoins the generic statement, the exact pointwise two-level singleton and the unit-power tie. The generic part requires the additive likelihood identity and bijectivity of the scale-to-powered-rate map. |
| 9 | `emg`, `mu` held, criterion and failure | `held_location_joined` joins the explicit RMS and compatible exponential comparison to both reachable heights and the joint collapse at zero residuals. The exponential trace retains the half factor at contacts and is zero if a residual is negative. The proof composes the family comparison and path lemmas and splits on a nonzero residual. |
| 10 | `lomax`, all free, criterion | `lomax_criterion_joined` adds the existing pointwise sign criterion to the almost-everywhere fixed-count statement by conjunction. Constants remain in the pointwise domain. |
| 10 | `invpareto`, all free, criterion | `invpareto_criterion_joined` joins the corresponding reciprocal pointwise sign test and fixed-count statement. Constants remain in the pointwise domain. |
| 10 | `pareto2`, `min` held, criterion | `pareto2_criterion_joined` joins the fixed-count test to the closed-compatibility pointwise criterion. The endpoint component requires strictly positive excesses for attainment, so threshold ties are included in the decision. |
| 12 | `sn`, `omega` held, criterion and failure | `held_scale_joined` joins the pointwise comparison, the two moving half-normal traces and the constant-sample tie with strict finite loss. The two slice first-order conditions give an equivalent joint stationary witness formulation. The proof transports the positive product comparison to log likelihood. |

### Source scope and discrepancies

- The review 7 description of the older GEV path referred to contact at finite parameters. At the current base the atlas says “minimum minus a positive gap.” The theorem proves that formula and the strict-support inequality for each positive gap. [Review 7](2026-11-28-atlas-coverage7-report.md) · [GEV path source](../../lean/UnivariateML/Family/GEV.lean#L218)
- The CMB center law at size three has support {1, 2}. At p = 3/4 the conditional weights give mass 3/4 at 2. Review 7 identifies the disagreeing fitter witness. The joined theorem concerns the exact capped likelihood law. [CMB written proof](2026-11-25-cmb-math-report.md#free-size) · [Review 7](2026-11-28-atlas-coverage7-report.md)
- The beta-prime written discussion also treats separation from gamma faces and the special unit-shape pointwise two-level case. The current held-shape uniqueness claims specify weighted generic conditional uniqueness and the exact finite crossing. The new declarations cover those clauses. [Beta-prime written proof](2026-11-27-uniq-shape-math-report.md#betapr-held-shape1) · [Review 9](2026-11-28-atlas-coverage9-report.md)
- The held-scale skew-normal atlas uses a finite witness. The written proof describes a stationary profiled slant. The new theorem supplies the exact comparison, the constant branch, and a stationary witness in both physical coordinates. A statement about the derivative or finiteness of the whole slant profile remains a separate claim. [Skew-normal written proof](2026-11-25-sn-math-report.md#existence-under-all-holds) · [Review 12](2026-11-28-atlas-coverage12-report.md)
- The SGED proofs use copied or re-derived local lemmas. The two `import all` directives expose the bodies of the public likelihood definitions for local definitional equalities. All imported proof declarations used by the joins are public. [Uniform source](../../lean/UnivariateML/Family/SG3Uniform.lean) · [Fixed-moment source](../../lean/UnivariateML/Family/SG3FixedMoments.lean)

### Previously joined or outside this sweep

Some older partial entries already have public full-scope declarations on the current base. The held-draw and held-mark hypergeometric decisions have the full residue tests and deterministic cases. The held-stop and all-free negative hypergeometric statements already have the complete slice searches, and the all-free failure statement includes zero and positive constants. The held-scale GPD, fixed-endpoint nonstandard beta, generalized-beta free endpoint at held upper shape, and unit-contact Feller–Pareto and Pareto IV comparisons already have their joined public clauses. The current atlas also cites full named constant paths for held-scale Fréchet and exponentiated Weibull. [Atlas](../existence-atlas/atlas.csv) · [Review 7](2026-11-28-atlas-coverage7-report.md) · [Review 8](2026-11-28-atlas-coverage8-report.md) · [Review 12](2026-11-28-atlas-coverage12-report.md)

The following gaps require substantive additional analysis or a separate claim review.

- **Review 7, beta binomial** · Growing-size NB and Poisson exhaustion, exact equality exclusion, effective unbounded-size cutoffs, and semialgebraic fixed-size classification remain separate.
- **Review 7, binomial** · The strict middle comparison and the arithmetic exclusion of adjacent-height ties still require proofs.
- **Review 7, beta negative binomial** · The all-free seam, uniform second-order held-shape bounds, and binary diagonal monotonicity are additional analyses.
- **Review 7, all-free CMB uniqueness** · The size-two, size-three frequency identity, and rational positive-support saturation tests are absent as Lean family results in the reviewed module. The finite capped argmax and algebraic odds lemmas alone do not prove them.
- **Review 7, held-dispersion CMB** · Effective algebraic root isolation and exact comparisons remain to be formalized.
- **Review 7, discretized gamma and triangular** · The former needs nuisance-rate analyticity and trace control. The latter needs nullity of competing fitted-knot ties.
- **Reviews 7–12, GEV uniqueness** · The reverse branch leaves cross-chart winner derivatives, mixed-chart incidence, and exact global crossings.
- **Reviews 7–12, Fréchet and exponentiated Weibull** · Exact crossings, full face comparisons in measure, and stationary-list scope outside the checked clauses require further analysis. Law-level assertions for named paths require a distributional proof where the current theorem gives a likelihood limit.
- **Review 7, all-free hypergeometric** · The exact dispersion-split cutoff and exclusion of Poisson equality go beyond joining the fixed-design and binary checks.
- **Reviews 8 and 10, GB2 tree** · The remaining gamma and power envelopes, nuisance-edge exhaustion, finite stationary inventories and exact Burr crossings remain open in Lean, including their Feller–Pareto and inverse-transformed transports.
- **Reviews 8 and 10, generalized beta** · Nonunit optimized gamma and power comparisons, jointly moving endpoint traces, arbitrary constant-path concentration and fixed-scale nuisance/root control require new bounds.
- **Reviews 8 and 10, Tukey lambda** · Nonuniform winner comparison, moving support contacts, strict collars and the exact reflected/cross-shape witnesses remain separate. The held-shape held-scale range detector has an open proof direction in the reviewed map, and the held-location detector wording exceeds its stated mask.
- **Reviews 8 and 12, fatigue** · The remaining comparisons require stationary-component finiteness, exact algebraic height selection, off-null face separation or full escape rates, depending on the hold.
- **Review 8, PGW held scale** · Stationary-root confinement for the scale-held profile is distinct from joining the already retained held-shape list.
- **Reviews 8–10, generalized gamma, skew Student, GED and SGED incidence** · The low-level likelihood bridges, contact exclusion, mixed-chart incidence and exact height comparisons are additional proofs.
- **Review 9, all-free inverse Burr criterion and detector** · Positive inward slope, the optimized profiled proposal, the missing interval certificate replay and soundness of the actual routing are distinct from the checked conditional implications.
- **Review 9, Huber** · Finite stationary cutoff lists, cutoff-contact perturbations and all even-size weighted plateau assertions remain separate.
- **Review 9, Bhattacharjee** · The all-center and free-chart pieces leave the mixed pinned/free incidence, second-moment threshold and exact crossings. The held-width main claims already have joined statements.
- **Reviews 9 and 12, EMG other remaining grades** · Stationary-list finiteness, contact and joint escape bounds where missing, pinned-level transport, and the exact all-free crossing remain separate. The held-rate contact lemma's assumed limiting CDF factor by itself supplies a conditional trace.
- **Review 11, remaining SGED masks** · Held `sd+xi` and held `sd` need optimized joint contact bounds. Held `mean+sd`, held `mean`, and all free need moving-skew and moving-shape exhaustion and the corresponding witness comparisons.
- **Review 11, SGED paths and detectors** · The chart paths supply the likelihood traces. The separate indexed path claims still require an audited direction and the package-coordinate transport described in the review. Numerical retained-candidate and delegate detectors require soundness of the specified comparisons.
- **Review 12, skew-normal uniqueness** · The exact reflected global ties and full stationary-slant inventory remain separate from the finite witness and constant-sample join.
- **Review 13, half-Student held `mu` and `mu+sigma)** · Stationary root exclusion at the small-shape and normal ends requires the corresponding score estimates. Compact interval finiteness leaves both ends open.
- **Review 13, location-scale Student and standardized Student** · The remaining all-free kurtosis and shape-two screens, joint escape exhaustion and replicated exact crossings require additional analysis. The fixed-location and fixed-moment crossings need their certified height and exterior inequalities.

[Review 7](2026-11-28-atlas-coverage7-report.md) · [Review 8](2026-11-28-atlas-coverage8-report.md) · [Review 9](2026-11-28-atlas-coverage9-report.md) · [Review 10](2026-11-28-atlas-coverage10-report.md) · [Review 11](2026-11-28-atlas-coverage11-report.md) · [Review 12](2026-11-28-atlas-coverage12-report.md) · [Review 13](2026-11-28-atlas-coverage13-report.md)

## Verification

All thirteen module files passed `lake env lean` individually on the workstation. The final `lake build` with the temporary imports passed with **8,742 jobs** and style linter warnings. The preceding cold build before adding the final CMB and GEV joins passed with 8,738 jobs. Both builds used the local slot lock and the cached Mathlib dependencies. The temporary imports were removed, and `git diff --exit-code dev/lean/UnivariateML.lean` and `python3 dev/tools/existence_atlas.py --check` passed. The declarations contain no proof placeholders.

## Public Lean statements

### `UnivariateML.J2HalfStudent.ht_sigma_joined`

`ht` · `sigma` · uniqueness. On each fixed-count stratum, attained winners are unique almost everywhere. At one residual magnitude the exact moment test applies, and every attained threshold is the sample minimum pointwise. [J2HalfStudent.lean](../../lean/UnivariateML/Family/J2HalfStudent.lean#L17)

```lean
theorem ht_sigma_joined {s : ℝ} (hs : 0 < s) (j : Fin (n + 1))
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) (hk : 0 < k) :
    (∀ᵐ x : Fin (n+1) → ℝ ∂volume, (∀ i, x j ≤ x i) →
      let y := withCenter w (fun i ↦ x (j.succAbove i)) (x j) k
      let D := {p : ℝ × ℝ | (∀ i, p.1 ≤ y i) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      (∃ p ∈ D, IsMaxOn L D p) →
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
      ∀ p ∈ D, IsMaxOn L D p → p.1 = x j ∧
        (2 : ℝ)^(Fintype.card (Σ i, Fin (w i)) + k) *
          (∏ i, TDist.normalDensity (x j) s (y i)) < L p) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ), 0 < N → ∀ i, (∀ j, y i ≤ y j) →
      ∀ d : ℝ, (∀ j, y j = y i ∨ y j = y i+d) →
      let Q := d^2/s^2
      let W := ((Finset.univ.filter (fun j ↦ y j ≠ y i)).card : ℝ)/N
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      Set.Subsingleton {p ∈ D | IsMaxOn L D p} ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 < W*(Q^2-2*Q))) ∧
    (∀ {N : ℕ} (y : Fin N → ℝ) (i : Fin N), (∀ j, y i ≤ y j) →
      let D := {p : ℝ × ℝ | (∀ j, p.1 ≤ y j) ∧ 1 ≤ p.2}
      let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood y p.1 p.2 s
      let P := fun v ↦ SkewLSHalfT.likelihood y (y i) v s
      let G := ∏ j, 2 * SkewLSGaussian.φ ((y j-y i)/s)/s
      (∀ p ∈ D, IsMaxOn L D p → p.1 = y i) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ v ≥ 1, (v = 1 ∨ HasDerivAt P 0 v) ∧ G ≤ P v))
```

### `UnivariateML.J2SGEDUniform.heldMean_failure_joined`

`sged` · `mean+xi` · failure. All-zero residuals give unbounded inverse width. In the other branch an unpenalized uniform recovery approaches the tight inverse width, and every maximizing sequence under nonattainment converges to that point. [J2SGEDUniform.lean](../../lean/UnivariateML/Family/J2SGEDUniform.lean#L284)

```lean
theorem heldMean_failure_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    let F := heldMeanHeight x μ z
    let E := Ioi (0 : ℝ) ×ˢ Ioc (0 : ℝ) 1
    ((∀ i, x i = μ) ∧ Tendsto (fun u ↦ F (u, 1)) atTop atTop ∧
      (∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ E) →
        Tendsto (F ∘ y) atTop atTop → Tendsto (fun j ↦ (y j).1) atTop atTop) ∧
      ¬ ∃ y ∈ E, IsMaxOn F E y) ∨
    (∃ i : Fin n, 0 < |x i - μ| ∧ (∀ j, |x j - μ| ≤ |x i - μ|) ∧
      let U := 1 / (2 * |x i - μ|)
      let H := U ^ n
      ((∃ y ∈ E, IsMaxOn F E y) ↔ ∃ y ∈ E, H ≤ F y) ∧
      (∃ y : ℕ → ℝ × ℝ, (∀ j, y j ∈ E) ∧
        Tendsto y atTop (𝓝 (U, 0)) ∧
        Tendsto (fun j ↦ (y j).2⁻¹) atTop atTop ∧ Tendsto (F ∘ y) atTop (𝓝 H)) ∧
      ((¬ ∃ y ∈ E, IsMaxOn F E y) →
        sSup (F '' E) = H ∧ ∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ E) →
          Tendsto (F ∘ y) atTop (𝓝 H) → Tendsto y atTop (𝓝 (U, 0))))
```

### `UnivariateML.J2SGEDFixedMoments.freeMean_failure_joined`

`sged` · `nu+sd` · failure. Both half paths reach their extrema without contact loss. Constants lose at every finite fit, and on nonattainment each maximizing sequence has a convergent subsequence at a winning extreme. Tied paths can alternate. [J2SGEDFixedMoments.lean](../../lean/UnivariateML/Family/J2SGEDFixedMoments.lean#L252)

```lean
theorem freeMean_failure_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      let M := max L R
      (Tendsto (fun z ↦ F (x h, z)) (𝓝[>] (-1 : ℝ)) (𝓝 L) ∧
       Tendsto (fun z ↦ F (x l, z)) (𝓝[<] (1 : ℝ)) (𝓝 R)) ∧
      ((∀ i, x i = x l) → L = R ∧ ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      (L = R → ∃ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ D) ∧
        Tendsto (F ∘ y) atTop (𝓝 M) ∧
        Tendsto (fun j ↦ y (2*j)) atTop (𝓝 (x h,-1)) ∧
        Tendsto (fun j ↦ y (2*j+1)) atTop (𝓝 (x l,1))) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) →
        sSup (F '' D) = M ∧
        (∀ y : ℕ → ℝ × ℝ, (∀ᶠ j in atTop, y j ∈ D) →
          Tendsto (F ∘ y) atTop (𝓝 M) →
          ∃ b : ℝ × ℝ, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (y ∘ φ) atTop (𝓝 b)) ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ), (∀ᶠ j in atTop, y j ∈ D) →
          Tendsto (F ∘ y) atTop (𝓝 M) → Tendsto y atTop (𝓝 b) →
          (b = (x h, -1) ∧ F b = M ∧ L = M) ∨
          (b = (x l, 1) ∧ F b = M ∧ R = M))
```

### `UnivariateML.J2BetaPrime.held_shape1_joined`

`betapr` · `shape1` · uniqueness. Joins fixed-count generic uniqueness from three levels and the exact two-winner example at unit lower shape. [J2BetaPrime.lean](../../lean/UnivariateML/Family/J2BetaPrime.lean#L35)

```lean
theorem held_shape1_joined :
    (∀ {n : ℕ} (a : ℝ) (w : Fin n → ℕ), (∀ i, 0 < w i) →
      let param : ℝ × ℝ → AE2BetaPrime.Parameters := fun z ↦ (a,z.1,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE2BetaPrime.domain param)
          (AE2BetaPrime.likelihood param w) x p →
          UniqueAE.Winner (AE2BetaPrime.domain param)
            (AE2BetaPrime.likelihood param w) x q → p = q) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹, ∃ p q : ℝ × ℝ, q.2 < p.2 ∧
      {v ∈ Lomax.domain | IsMaxOn (fun v ↦ AE2BetaPrime.likelihood
        (fun z : ℝ × ℝ ↦ (1,z.1,z.2)) (fun _ ↦ 1) v (crossingSample a))
        Lomax.domain v} = {p,q})
```

### `UnivariateML.J2BetaPrime.held_shape2_joined`

`betapr` · `shape2` · uniqueness. Joins fixed-count generic uniqueness from three levels and the exact two-winner reciprocal example at unit upper shape. [J2BetaPrime.lean](../../lean/UnivariateML/Family/J2BetaPrime.lean#L73)

```lean
theorem held_shape2_joined :
    (∀ {n : ℕ} (b : ℝ) (w : Fin n → ℕ), (∀ i, 0 < w i) →
      let param : ℝ × ℝ → AE2BetaPrime.Parameters := fun z ↦ (z.1,b,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
        ∀ p q, UniqueAE.Winner (AE2BetaPrime.domain param)
          (AE2BetaPrime.likelihood param w) x p →
          UniqueAE.Winner (AE2BetaPrime.domain param)
            (AE2BetaPrime.likelihood param w) x q → p = q) ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹, ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
      {v ∈ Lomax.domain | IsMaxOn (fun v ↦ AE2BetaPrime.likelihood
        (fun z : ℝ × ℝ ↦ (z.1,1,z.2)) (fun _ ↦ 1) v (fun i ↦ (crossingSample a i)⁻¹))
        Lomax.domain v} = {p,q})
```

### `UnivariateML.J2InverseBurr.held_power_joined`

`invburr` · `shape2` · uniqueness. Joins fixed-count generic uniqueness, the pointwise attained two-level singleton, and the exact two-winner reciprocal crossing at unit power. [J2InverseBurr.lean](../../lean/UnivariateML/Family/J2InverseBurr.lean#L52)

```lean
theorem held_power_joined :
    (∀ {n : ℕ} {c : ℝ}, 0 < c → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
          ShapeFacesInverseBurr.logDensity p.1 c p.2 (x i)
        Set.Subsingleton {p ∈ Lomax.domain | IsMaxOn L Lomax.domain p}) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {x : Fin n → ℝ}, (∀ i, 0 < x i) → ∀ {c : ℝ}, 0 < c →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      let L := fun p : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x p.1 c p.2
      (∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) →
        ∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ∧
    (∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let x : Fin 21 → ℝ :=
        fun i ↦ (if i.val = 0 then a else if i.val ≤ 10 then (1 : ℝ) else 100)⁻¹
      (∀ i, 0 < x i) ∧ ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
        {v ∈ Lomax.domain | IsMaxOn (fun r : ℝ × ℝ ↦
          ShapeFacesInverseBurr.logLik x r.1 1 r.2) Lomax.domain v} = {p,q} ∧
        Transfer.InvPareto.bestInvExp x < ShapeFacesInverseBurr.logLik x p.1 1 p.2)
```

### `UnivariateML.J2ParetoIV.held_min_power_joined`

`pareto4` · `min+shape2` · uniqueness. For positive excesses, joins fixed-count generic uniqueness, pointwise attained two-level uniqueness, and the exact two-winner unit-power sample. [J2ParetoIV.lean](../../lean/UnivariateML/Family/J2ParetoIV.lean#L56)

```lean
theorem held_min_power_joined :
    (∀ {n : ℕ} (m : ℝ) {c : ℝ}, 0 < c → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
        let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) * (
          log p.1 + log c - log (x i - m) - c * log (p.2 / (x i - m)) -
          (p.1 + 1) * log (1 + ((x i - m) / p.2) ^ c))
        Set.Subsingleton {p ∈ Lomax.domain | IsMaxOn L Lomax.domain p}) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {m : ℝ} {x : Fin n → ℝ}, (∀ i, m < x i) → ∀ {c : ℝ}, 0 < c →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      let L := fun p : ℝ × ℝ ↦ ShapeFacesParetoIV.logLik x m p.1 c p.2
      (∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) →
        ∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ∧
    (∀ m : ℝ, ∃ a ∈ Ioo ((2 : ℝ) ^ 512)⁻¹ ((2 : ℝ) ^ 32)⁻¹,
      let x := fun i ↦ AE3LomaxTies.crossingSample a i + m
      ∃ p q : ℝ × ℝ, p.2 < q.2 ∧
        {v ∈ Lomax.domain | IsMaxOn (fun r : ℝ × ℝ ↦
          ShapeFacesParetoIV.logLik x m r.1 1 r.2) Lomax.domain v} = {p,q})
```

### `UnivariateML.J2LomaxCriteria.lomax_criterion_joined`

`lomax` · `all free` · criterion. The fixed-count conditional singleton test is joined to the pointwise Lomax sign criterion, including constant samples. [J2LomaxCriteria.lean](../../lean/UnivariateML/Family/J2LomaxCriteria.lean#L16)

```lean
theorem lomax_criterion_joined :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let L := fun p : ℝ × ℝ ↦ Lomax.logLik y p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar y), Lomax.psi y u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ}, 0 < n → ∀ {x : Fin n → ℝ}, (∀ i, 0 < x i) →
    ((∃ p ∈ domain, IsMaxOn (fun p : ℝ × ℝ ↦ logLik x p.1 p.2) domain p) ↔
      ∃ u ∈ Ioo 0 (uBar x), psi x u ≤ 0))
```

### `UnivariateML.J2LomaxCriteria.invpareto_criterion_joined`

`invpareto` · `all free` · criterion. The fixed-count comparison is joined to the pointwise reciprocal sign criterion, including constant samples. [J2LomaxCriteria.lean](../../lean/UnivariateML/Family/J2LomaxCriteria.lean#L31)

```lean
theorem invpareto_criterion_joined :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let z := Transfer.reciprocal y
        let L := fun p : ℝ × ℝ ↦ Transfer.InvPareto.logLik y p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ} {x : Fin n → ℝ}, 0 < n → (∀ i, 0 < x i) →
      let z := Transfer.reciprocal x
      ((∃ p ∈ Lomax.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        Transfer.InvPareto.logLik x q.1 q.2) Lomax.domain p) ↔
        ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0))
```

### `UnivariateML.J2LomaxCriteria.pareto2_criterion_joined`

`pareto2` · `min` · criterion. The fixed-count comparison is joined to the pointwise threshold criterion, including threshold ties and constants. [J2LomaxCriteria.lean](../../lean/UnivariateML/Family/J2LomaxCriteria.lean#L49)

```lean
theorem pareto2_criterion_joined (m : ℝ) :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
        let y := expanded w x
        let z := Transfer.ParetoII.excess y m
        let L := fun p : ℝ × ℝ ↦ Transfer.ParetoII.logLik y m p.1 p.2
        let test := ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0
        ((∃! p, p ∈ Lomax.domain ∧ IsMaxOn L Lomax.domain p) ↔ test) ∧
        ((∃ p ∈ Lomax.domain, IsMaxOn L Lomax.domain p) ↔ test)) ∧
    (∀ {n : ℕ} {x : Fin n → ℝ}, 0 < n → (∀ i, m ≤ x i) →
      let z := Transfer.ParetoII.excess x m
      ((∃ p ∈ Lomax.domain, IsMaxOn (fun q : ℝ × ℝ ↦
        Transfer.ParetoII.logLik x m q.1 q.2) Lomax.domain p) ↔
        (∀ i, m < x i) ∧ ∃ u ∈ Ioo 0 (Lomax.uBar z), Lomax.psi z u ≤ 0))
```

### `UnivariateML.J2GenBeta.held_scale_shape2_joined`

`genbeta` · `scale+shape2` · uniqueness. The nonunit generic comparison is joined to the full unit-shape ridge and the exact two-observation ridge rate. [J2GenBeta.lean](../../lean/UnivariateML/Family/J2GenBeta.lean#L74)

```lean
theorem held_scale_shape2_joined :
    (∀ {n : ℕ} (s u : ℝ), u ≠ 1 → ∀ w : Fin n → ℕ, (∀ i, 0 < w i) →
      let param : ℝ × ℝ → Parameters := fun z ↦ (z.1,u,z.2)
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
        ∀ p q, UniqueAE.Winner (domain (support s param))
          (likelihood (kernel s param) (normalizer s param) w) x p →
          UniqueAE.Winner (domain (support s param))
            (likelihood (kernel s param) (normalizer s param) w) x q → p = q) ∧
    (∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ) (s : ℝ), (∀ i, x i ∈ Ioo 0 s) →
      let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
      let L := fun p ↦ likelihood (kernel s param) (normalizer s param) (fun _ ↦ 1) p x
      let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
      ∀ p ∈ D, IsMaxOn L D p ↔ p.1 * p.2 = (n : ℝ) / ∑ i, log (s / x i)) ∧
    (let param : ℝ × ℝ → Parameters := fun q ↦ (q.1,1,q.2)
     let x : Fin 2 → ℝ := ![1/2,1/4]
     let L := fun p ↦ likelihood (kernel 1 param) (normalizer 1 param) (fun _ ↦ 1) p x
     let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
     ∀ p ∈ D, IsMaxOn L D p ↔ p.1 * p.2 = 2 / (3 * log 2))
```

### `UnivariateML.J2PGW.held_shape_joined`

`pgw` · `shape` · uniqueness. The finite retained list recovers all physical co-winners by a bijection, allowing equality with the optimized Gompertz height. Joins the fixed-count generic comparison. [J2PGW.lean](../../lean/UnivariateML/Family/J2PGW.lean#L63)

```lean
theorem held_shape_joined (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {b : ℝ} (hb : 0 < b) :
    (∀ x : Fin n → ℝ, ∀ hx : ∀ i, 0 < x i,
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let hN := AE6Counts.expanded_card_pos hw hn
      let hy : ∀ i, 0 < y i := fun _i ↦ hx _
      let fit := fun h ↦ (exp (-(log h + nuisance hN hy hb h) / b), h⁻¹)
      ∃ (F : ℝ → ℝ) (ε H : ℝ) (R : Set ℝ) (r : ℝ),
        AnalyticOnNhd ℝ F (Ici 0) ∧ EqOn F (profile hN hy hb) (Ici 0) ∧
        0 < ε ∧ ε ≤ H ∧ R = Icc ε H ∩ {h | deriv F h = 0} ∧ R.Finite ∧
        r ∈ Ioi 0 ∧ IsMaxOn (AllFreePGW.gompertzLogLik y b) (Ioi 0) r ∧
        F 0 = AllFreePGW.gompertzLogLik y b r + ∑ i, log (y i) ∧
        ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
          (∃ i j, x i ≠ x j) ∧ ∃ h ∈ R, F 0 ≤ F h) ∧
        BijOn fit {h ∈ R | F 0 ≤ F h ∧ IsMaxOn F R h}
          {p ∈ Weibull.domain | IsMaxOn ell Weibull.domain p}) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      ((∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        ∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ∧
      (∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p →
        ∀ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r → G r < ell p))
```

### `UnivariateML.J2SkewNormal.held_scale_joined`

`sn` · `omega` · criterion and failure. The finite-witness and joint stationary-witness comparisons are joined to both realized moving half-normal heights and the constant-sample tie and strict loss. [J2SkewNormal.lean](../../lean/UnivariateML/Family/J2SkewNormal.lean#L17)

```lean
theorem held_scale_joined {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s) :
    let z := expanded w x
    let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
    ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
      let A := SkewLSSN.halfNormalEnvelope z (z i) s
      let B := SkewLSSN.halfNormalEnvelope z (z j) s
      let F := max (log A) (log B)
      ((∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
      ((∃ p, IsMaxOn L univ p) ↔ ∃ p : ℝ × ℝ, F ≤ L p ∧
        deriv (fun m ↦ L (m,p.2)) p.1 = 0 ∧
        deriv (fun a ↦ L (p.1,a)) p.2 = 0) ∧
      ((¬ ∃ p, IsMaxOn L univ p) ↔ (∀ p, L p < F) ∧ IsLUB (range L) F) ∧
      Tendsto (fun t : ℝ ↦ ∏ k, SkewLSSN.density (t^2) (z i - t⁻¹) s (z k))
        atTop (𝓝 A) ∧
      Tendsto (fun t : ℝ ↦ ∏ k, SkewLSSN.density (-(t^2)) (z j + t⁻¹) s (z k))
        atTop (𝓝 B) ∧
      ((∀ k, z k = z i) → A = B ∧ ¬ ∃ p, IsMaxOn L univ p)
```

### `UnivariateML.J2EMG.held_location_joined`

`emg` · `mu` · criterion and failure. The RMS normal and compatible contact-penalized exponential comparison is joined to both realized traces and the zero-residual collapse. [J2EMG.lean](../../lean/UnivariateML/Family/J2EMG.lean#L16)

```lean
theorem held_location_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (x j)
    let N := normalTrace x m (Normal.sd x m)
    let E := if ∀ j, m ≤ x j then
      exponentialTrace x (Exponential.rate (fun j ↦ x j - m)) m else 0
    ((∀ j, x j = m) ∧ Tendsto (fun s : ℝ ↦ L (s⁻¹,s)) (𝓝[>] 0) atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn L D p) ∨
    ((∃ j, x j ≠ m) ∧
      Tendsto (fun r : ℝ ↦ L (r,Normal.sd x m)) atTop (𝓝 N) ∧
      (∃ r > 0, Tendsto (fun s : ℝ ↦ L (r,s)) (𝓝[>] 0) (𝓝 E)) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D, max N E ≤ L p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ (∀ p ∈ D, L p < max N E) ∧
        IsLUB (L '' D) (max N E)))
```

### `UnivariateML.J2CMB.held_probability_failure_joined`

`cmb` · `prob` · failure. When excluded heights strictly win there is a winning excluded size. Every excluded size at the global height has a realized limiting likelihood and its pointwise center or endpoint mass law. [J2CMB.lean](../../lean/UnivariateML/Family/J2CMB.lean#L48)

```lean
theorem held_probability_failure_joined {n B : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) {p : ℝ} (hp : p ∈ Icc 0 1) :
    let D : Set ℕ := {N | N ≤ B ∧ Discrete4CMB.Compatible x N p}
    let L := fun q : ℕ × ℝ ↦ Discrete4CMB.sizeLikelihood x q.1 p q.2
    let Att := fun N : ℕ ↦ ∃ t, IsMaxOn (fun u ↦ L (N,u)) univ t
    D.Nonempty →
    ∃ H : ℕ → ℝ, ∃ V : ℝ,
      (∀ N ∈ D, IsLUB (range (fun t ↦ L (N,t))) (H N)) ∧
      IsLUB (L '' (D ×ˢ univ)) V ∧
      (∀ q ∈ D ×ˢ univ, IsMaxOn L (D ×ˢ univ) q ↔ L q = H q.1 ∧ H q.1 = V) ∧
      ((∀ N ∈ D, Att N → H N < V) → ∃ N ∈ D, H N = V ∧ ¬ Att N) ∧
      (∀ N ∈ D, H N = V → ¬ Att N → p ∈ Ioo 0 1 ∧ 2 ≤ N ∧
          ∃ F : Finset (Fin (N+1)), F.Nonempty ∧
          let η := log (p/(1-p))
          let M := fun (t : ℝ) (k : Fin (N+1)) ↦
            weight N η t k / ∑ j, weight N η t j
          let G := fun k ↦ if k ∈ F then exp (η*k.val) / ∑ j ∈ F, exp (η*j.val) else 0
          ((∀ k, k ∈ F ↔ k.val = N/2 ∨ k.val = N-N/2) ∧
            Tendsto (fun t ↦ L (N,t)) atTop (𝓝 V) ∧
            ∀ k, Tendsto (fun t ↦ M t k) atTop (𝓝 (G k))) ∨
          ((∀ k, k ∈ F ↔ k.val = 0 ∨ k.val = N) ∧
            Tendsto (fun t ↦ L (N,-t)) atTop (𝓝 V) ∧
            ∀ k, Tendsto (fun t ↦ M (-t) k) atTop (𝓝 (G k))))
```

### `UnivariateML.J2GEV.all_free_shape_one_path`

`gev` · `all free` · path:2. The feasible shape-one collapse has endpoint exactly the sample minimum minus a positive gap, with scale decreasing to zero. The equal-count trace is finite and the supercritical trace diverges. [J2GEV.lean](../../lean/UnivariateML/Family/J2GEV.lean#L16)

```lean
theorem all_free_shape_one_path {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hm : ∀ i, m ≤ x i) (hz : ∃ i, x i = m) :
    let path := GEV.collapsePath x m 1
    let g := GEV.lowerGaps x m
    (∀ e > 0, path e ∈ GEV.domain x 1 ∧ (path e).1 - (path e).2 = m - e ∧
      m - e < m ∧ (path e).2 = Frechet.scale g 1 e) ∧
    StrictMonoOn (fun e ↦ (path e).2) (Ioi 0) ∧
    Tendsto path (𝓝[>] (0 : ℝ)) (𝓝 (m,0)) ∧
    (n = 2 * Frechet.minimumCount g →
      Tendsto (fun e ↦ GEV.logLik x 1 (path e)) (𝓝[>] (0 : ℝ))
        (𝓝 ((n : ℝ) * (log 2 - 1) - 2 * ∑ i, log (x i - m)))) ∧
    (n < 2 * Frechet.minimumCount g →
      Tendsto (fun e ↦ GEV.logLik x 1 (path e)) (𝓝[>] (0 : ℝ)) atTop)
```
