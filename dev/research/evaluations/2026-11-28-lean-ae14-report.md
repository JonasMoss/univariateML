# Direct almost-everywhere uniqueness in Lean

TASK-564 · 2026-11-28 · baseline `dcfa682a`

Five new public joins passed Lean. Generalized gamma at held scale and both held-scale transformed-gamma orientations cover their atlas uniqueness statements. The all-free generalized-gamma join adds ordinary-sample uniqueness, arbitrary-count two-level nonattainment and the named reflected witness. The EMG join adds the constant-positive-residual singleton. Those two joins still have open stationary-list clauses. Seventeen other targets have no new checked declaration. The atlas fragment leaves every coverage cell empty for review. [Atlas fragment](../existence-atlas/lean-map.d/lean-ae14.csv)

## Scope discrepancies

The atlas describes a “twelve-level” transformed-gamma finite/power equality. The cited path has twelve observations with replication and at most four distinct occupied levels. The target in this report refers to that replicated sample. [Twelve-observation path](2026-11-25-trgamma-math-report.md#exact-finitepower-equality-over-the-reals)

The fixed-endpoint generalized-beta proof gives finite-to-finite uniqueness at four occupied levels. Its separate comparison with the optimized free-shape gamma face uses six. The four-level uniqueness result therefore supplies no six-level face proof, and the latter comparison cannot be credited at four levels. [Fixed-endpoint comparison](2026-11-27-uniq-shape-math-report.md#genbeta-held-scale) · [AE8 review](2026-11-28-atlas-coverage14-report.md)

The fixed-count theorems use Lebesgue measure on the observed-level chart after omitting zero counts, as specified by the atlas. Repeated coordinates within a chart are allowed. Thresholds count distinct observed levels. Ordinary-sample generalized gamma uses positive sample sizes and handles sizes one and two directly.

## Results and open proof obligations

The table records proof effort by target. Entries without a new declaration describe the reductions investigated and the obligations left at that stopping point.

| Family and hold | Proof work and remaining obligations |
| --- | --- |
| Beta prime, all free | **Open.** Reduced the witness to the compact symmetric path at `T = 10^6`, its two reflected collars and the common gamma height. Reflection identifies the two face values. The missing Lean bounds are the optimized gamma comparisons at the two ends, the exclusion outside the collars, and the gamma-ratio curvature bounds that count one finite winner per collar. The checked held-unit Lomax witness has a different parameter regime. [Four-way crossing](2026-11-25-betapr-math-report.md#exactly-two-finite-maxima-tied-with-both-faces) |
| Bhattacharjee, mu+sigma | **Open.** The AE9 pinned-chart and all-center branches cover the existing uniqueness statements. At `d ∈ [332,333]` the witness needs rigorous normal-interval-mass bounds for the opposite height comparisons and exclusion of widths outside the two maximizing regions. The second-moment rule also needs the tilted truncated-normal variance bound for sufficiency and the signed expansion at zero width for necessity. An exp/log interval bound alone does not supply either Gaussian integral calculation. [Exact crossing](2026-11-25-bhatt-math-report.md#held-sigma-with-exactly-two-widths-proved) · [Normal domination](2026-11-09-bhatt-allfree-report.md#proved-normal-domination-with-sigma-held) |
| Burr, all free | **Open.** Traced the exact construction to the lower and upper first-shape intervals with bulk replication `2^90` and one log observation at `-1`. The existing dual-cover lemma can consume strict certificates, but its checked reference sample proves a power-dominance screen. The new sample needs a uniform lower-band witness above both faces, the two tail exclusions, a strict separator-band loss and both endpoint height orders. For a separate strict Weibull comparison off a null set, clearing the logistic denominator gives exponential rates `0,c,a,c+a`. The physical sample-score bridge and the indexed moving-cutoff comparison remain open. [Replicated crossing](2026-11-25-burr2-math-report.md#two-finite-global-maximizers-above-both-faces) |
| Burr, shape2 | **Open.** The held-power transfer already proves the unit-power three-level tie and two-level uniqueness. The named four-level sample reduces to the Lomax log-rate profile on the interval `5.99 ≤ r ≤ 6.02`. The report's compact exclusion and curvature checks cover 15,318 cells. The missing Lean certificate must verify those exclusions and the opposite band-height signs using the explicit exp/log intervals. [Four-level crossing](2026-11-25-burr-math-report.md#held-power-has-an-exact-global-tie) |
| EMG, mu+sigma | **Checked singleton and a.e. join.** For a normalized observation at residual `d`, subtract a proposed height `H` after multiplying by a positive factor. The derivative of the transformed residual vanishes exactly when `H (1 + k⁻² - d/k) = φ(d)`. Two maximizing rates would give two derivative zeros and a third between them by Rolle. A quadratic in reciprocal rate precludes this. A differentiated Gaussian lower-tail bound gives a rate beating the normal for every positive residual, and the existing threshold criterion gives attainment. Replication and the change `k = r*s` preserve the maximizer. **Open:** finiteness of the stationary-rate list for heterogeneous data requires the Pfaffian definability step or a strict score sign on the unbounded rate end. The optional mixed pinned/free offset extension was not added. [Written comparisons](2026-11-27-lsheld-atlas-math-report.md#emg-held-musigma) |
| Fatigue, alpha+beta | **Open.** The checked rational gap-score inventory already contains all winners, including constants and the small-alpha case. The remaining algebraic task is root isolation over the algebraic observation and hold field and an exact equality test for the squared-height factors. The bundled Lindemann directory contains the analytic portion of Lindemann–Weierstrass and supplies no Hermite–Lindemann conclusion for a nonzero algebraic exponent difference. [Exact height comparison](2026-11-27-lsheld-atlas-math-report.md#fatigue-held-alphabeta) |
| Fatigue, alpha+mu | **Open.** The reciprocal witness, constant split and positive stationary polynomial roots are checked in AE9. The equal-height reduction compares the algebraic exponent and rational factor of the squared likelihood, with the product of distinct scales constrained by the arithmetic and harmonic means when the exponents agree. The equality direction still requires Hermite–Lindemann and a verified effective real-algebraic comparison. [Two-scale comparison](2026-11-25-fatigue-math-report.md#number-of-local-maxima) |
| Feller–Pareto, min | **Open.** The conditional power and scale are already unique at each positive shape pair on nonconstants. Checked the proposed reduction to the two remaining beta-shape scores. Their stationary set needs the positive-gamma o-minimal definability theorem or a replacement finite-component proof. Local analyticity and conditional uniqueness alone allow noncompact component behavior. A full face inventory would also need the moving cutoff and other optimized faces on the strict positive-excess chart. [Stationary components](2026-11-27-lsheld-atlas-math-report.md#feller-pareto) |
| Feller–Pareto, min+shape1 | **Open.** Subtraction of the held minimum reduces the positive-excess regime to GB2 with upper shape held. At zero minimum and unit upper shape the missing witness is the reciprocal of the replicated Burr sample. The transfer requires the physical parameter change and its data-only log Jacobian once the Burr certificate is available. A finite stationary-component proof for the free lower shape also remains. [Held upper shape](2026-11-27-uniq-shape-math-report.md#fpareto-held-minshape1) |
| Feller–Pareto, min+shape3 | **Open.** At zero minimum and unit lower shape the positive-excess kernel reduces to Burr XII. The replicated Burr witness is therefore the missing numerical certificate in this orientation, together with finiteness of stationary components as the upper shape varies. An observed threshold is on the separate density-closure boundary. [Held lower shape](2026-11-27-uniq-shape-math-report.md#fpareto-held-minshape3) |
| GB2, shape1 | **Open.** At unit upper shape, swap the beta shapes and reciprocate the data and scale. The Jacobian adds a data-only constant, so the source's reciprocal tie needs the replicated Burr global comparison before this reduction can give its two winners. [GB2 upper shape](2026-11-27-uniq-shape-math-report.md#gb2-held-shape1) |
| GB2, shape3 | **Open.** At unit lower shape, the beta normalizer becomes the elementary Burr normalization. Neither a new shape optimization nor a gamma evaluation is required for that specialization. The missing step is the exact two-band replicated Burr comparison above both faces. [GB2 lower shape](2026-11-27-uniq-shape-math-report.md#gb2-held-shape3) |
| Generalized beta, scale | **Open.** The existing conditional fit and the unit-upper-shape exclusion handle the pointwise product degeneracy. To count maximizing powers under a strict witness, the missing bridge is from the optimized faces to a compact competitive power set, followed by analyticity and nonconstancy of the beta-shape-profiled height on that set. Strict convexity of the normalizer gives conditional uniqueness. Analytic profiling would additionally use a nonsingular beta-shape Hessian, or another argument for isolated power maxima. [Fixed endpoint](2026-11-27-genbeta-atlas-math-report.md#genbeta-held-scale) |
| Generalized gamma, all free | **Checked nonattainment, a.e. uniqueness and exact witness.** Standardized arbitrary two-level samples, used the existing signed weight bound and bounded the normal seam by the weighted variance, then used the reachable better cutoff to exclude all finite maxima. The ordinary result removes the three coordinate diagonals at sizes at least three and uses the small-sample case otherwise. For the named outlier sample, exact bounds on `log 3`, `π` and `exp 1` put a shape-one proposal above the fitted normal and the fitted normal above both cutoffs. The existing compactification gives attainment and the reflected sample preserves height while reversing nonzero shape. **Open:** the signed stationary lists still require the near-normal digamma remainder and isolated-zero argument valid at zero skewness and in the balanced case. [Written witness and weight bound](2026-11-27-uniq-generic-math-report.md#pilot-3-prentice-generalized-gamma-all-free) |
| Generalized gamma, mu | **Open.** The old join has the normal singleton on sign-symmetric nonzero log residuals and a trace-height criterion. The held-location signed stationary equation uses the centered exponential loss and a nuisance gamma shape score. A finite list needs analyticity of the resulting signed heights and strict eventual score signs near the normal seam and supported trace ends, including the zero leading-coefficient cases. Comparing the trace heights only at winners does not exclude stationary accumulation. [Held-location scope](2026-11-27-uniq-shape-math-report.md#gengamma-held-mu) |
| Generalized gamma, sigma | **Checked.** For a log pair centered at its midpoint, the shape-one proposal has height `-1 - log(cosh d)` before the data-only shift, with `d` the half log gap. At `(1/4,4)`, `cosh d = 17/8`. Exact elementary bounds make that proposal strictly better than the optimized normal. Continuity extends the gap to an open neighborhood. Attainment and reflection there yield distinct global maximizers with opposite shape. The fixed-count three-level clause is imported. [Written held-scale claim](2026-11-27-uniq-shape-math-report.md#gengamma-held-sigma) |
| Inverse Burr, all free | **Open.** Reciprocation preserves the global maximizer comparison and transports the faces, flipping the cutoff orientation. The verified inverse-Weibull screens in the existing library do not give the two finite winners for the reciprocal of the specific replicated Burr crossing. The witness certificate and strict moving-face comparison remain. [Reciprocal construction](2026-11-27-uniq-shape-math-report.md#invburr-held-all-free) |
| Inverse transformed gamma, all free | **Open.** Traced the witness choices to the first strict finite/power crossing path, one extra log observation at 100, and the required uniform comparisons at the separator and the two branch endpoints. The formalization still needs uniform nuisance-profile convergence up to zero power and quantitative gamma-score or log-gamma bounds for the branch comparisons. The existing ordinary-size and fixed-count conclusions supply the uniqueness statements without the witness. The moving Pareto comparison also needs the derivative through the active sample endpoint. [Replicated outlier proof](2026-11-27-uniq-atlas-math-report.md#invtrgamma-held-all-free) |
| Inverse transformed gamma, scale | **Checked.** Applied the same finite-root proof in the oriented log excess `log a - log x`. The exact existence cutoff excludes constants at or below the held scale, so bounded constants above it enter the negative-mean argument. Joined the centered singleton, the unique conditional shape and the fixed-count three-level result. [Written held-scale criterion](2026-11-25-trgamma-math-report.md#held-scale-and-both-shapes-free) |
| Pareto IV, min | **Open.** Subtracting the held minimum transfers the positive-excess likelihood and both faces. At zero minimum the missing exact sample is the original replicated Burr crossing. Strict off-null cutoff separation would differentiate the selected minimum and compare the noncontact scores. This is distinct from the held-power Lomax witness already checked. [Positive-excess transfer](2026-11-27-uniq-shape-math-report.md#pareto4-held-min) |
| Transformed gamma, all free | **Open.** The existing large-power derivative bound gives a uniform exterior when the endpoint gap has a positive lower bound. For the named twelve-observation path, the remaining signed seam estimate and compact-profile continuity are needed to obtain the first finite/power equality. The reciprocal finite/finite construction additionally needs the outlier-profile comparisons described above. Off-null moving power equality needs the active-endpoint derivative in the level chart. [Finite/power equality](2026-11-25-trgamma-math-report.md#exact-finitepower-equality-over-the-reals) |
| Transformed gamma, scale | **Checked.** Eliminated the power through the digamma shape score at nonzero oriented mean. For positive means a larger residual makes its exponential term dominate the large-shape exterior. For negative means digamma recurrence reduces the small-shape exterior to the negative value at one plus a vanishing exponential error. Each other exterior is infeasible. On the remaining compact interval the analytic score has isolated zeros. At zero mean the reciprocal-power score decreases while the exponential moment increases. Joined the exact attainment cutoff, unique conditional shape, centered singleton and fixed-count a.e. result. [Written finite-root criterion](2026-11-25-trgamma-math-report.md#held-scale-and-both-shapes-free) |

## Verification

- The three new modules passed `lake env lean` on the workstation under the single-slot wrapper with `LEAN_NUM_THREADS=1`.
- The integrated workstation `lake build` passed **9,076 jobs** with the temporary imports. The build reported two line-length warnings in the new modules. The imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- The workstation `python3 dev/tools/existence_atlas.py --check` passed with the five new ungraded entries.
- The checked declarations use no `sorry`, `admit`, `axiom` or `native_decide`.

## Public Lean statements

### `UnivariateML.AE14GenGamma.all_free_ordinary_and_strata`

One- and two-level nonattainment at arbitrary counts, ordinary and fixed-count almost-everywhere uniqueness, and the exact reflected outlier fit. [Lean declaration](../../lean/UnivariateML/Family/AE14GenGamma.lean#L534)

```lean
theorem all_free_ordinary_and_strata :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      ¬ ∃ p ∈ GenGammaTwoPoint.domain,
        IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p) ∧
    (∀ n : ℕ, 0 < n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D := GenGammaTwoPoint.domain
      let L := GenGammaTwoPoint.sampleLogLik x
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j k, x i < x j ∧ x j < x k) →
        let D := GenGammaTwoPoint.domain
        let L := GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (let x := AE5Lomax.expanded (![1, 10000, 10000, 1] : Fin 4 → ℕ)
       (![1/4, 1/2, 2, 4] : Fin 4 → ℝ)
     let D := GenGammaTwoPoint.domain
     let F := GenGammaTwoPoint.sampleLogLik x
     ∃ p ∈ D, p.2.2 ≠ 0 ∧ IsMaxOn F D p ∧ IsMaxOn F D (-p.1, p.2.1, -p.2.2))
```

### `UnivariateML.AE14GenGamma.held_sigma`

Three-level uniqueness almost everywhere and reflected global winners in an open neighborhood of (1/4, 4) at scale one. [Lean declaration](../../lean/UnivariateML/Family/AE14GenGamma.lean#L714)

```lean
theorem held_sigma :
    (∀ σ : ℝ, 0 < σ → ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        ∃! p : ℝ × ℝ, IsMaxOn
          (fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik (AE5Lomax.expanded w x)
            (q.1, σ, q.2)) univ p) ∧
    (∃ U : Set (Fin 2 → ℝ), IsOpen U ∧ (![1 / 4, 4] : Fin 2 → ℝ) ∈ U ∧
      ∀ x ∈ U, (∀ i, 0 < x i) ∧
        let L := fun q : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (q.1, 1, q.2)
        let m := (log (x 0) + log (x 1)) / 2
        ∃ p : ℝ × ℝ, p.2 ≠ 0 ∧ IsMaxOn L univ p ∧ IsMaxOn L univ (2 * m - p.1, -p.2))
```

### `UnivariateML.AE14EMG.held_mu_sigma`

Pointwise singleton for constant positive residuals and almost-everywhere uniqueness on nonempty fixed-count charts. [Lean declaration](../../lean/UnivariateML/Family/AE14EMG.lean#L225)

```lean
theorem held_mu_sigma (m s : ℝ) (hs : 0 < s) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → ∀ a > m, (∀ i, x i = a) →
      ∃! r, r ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ ∏ i, density t m s (x i)) (Ioi 0) r) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) → 0 < n →
      ∀ᵐ x : Fin n → ℝ ∂volume,
        let z := AE5Lomax.expanded w x
        let L := fun t ↦ ∏ i, density t m s (z i)
        (∃ r ∈ Ioi (0 : ℝ), IsMaxOn L (Ioi 0) r) →
          ∃! r, r ∈ Ioi (0 : ℝ) ∧ IsMaxOn L (Ioi 0) r)
```

### `UnivariateML.AE14TrGammaScale.trgamma_held_scale`

Exact held-scale attainment, centered singleton, unique conditional shape, finite stationary powers, and three-level almost-everywhere uniqueness. [Lean declaration](../../lean/UnivariateML/Family/AE14TrGammaScale.lean#L466)

```lean
theorem trgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≥ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log (x i) - log a) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) ∧
      ((¬ ∃ v ≥ a, ∀ i, x i = v) →
        ({t : ℝ | 0 < t ∧ ∃ k > 0,
          deriv (fun q ↦ L (q, t)) k = 0 ∧ deriv (fun q ↦ L (k, q)) t = 0} : Set ℝ).Finite)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ TransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)
```

### `UnivariateML.AE14TrGammaScale.invtrgamma_held_scale`

Exact inverse held-scale attainment, centered singleton, unique conditional shape, finite stationary powers, and three-level almost-everywhere uniqueness. [Lean declaration](../../lean/UnivariateML/Family/AE14TrGammaScale.lean#L501)

```lean
theorem invtrgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≤ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log a - log (x i)) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) ∧
      ((¬ ∃ v ≤ a, ∀ i, x i = v) →
        ({t : ℝ | 0 < t ∧ ∃ k > 0,
          deriv (fun q ↦ L (q, t)) k = 0 ∧ deriv (fun q ↦ L (k, q)) t = 0} : Set ℝ).Finite)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p)
```
