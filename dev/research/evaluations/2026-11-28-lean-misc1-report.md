# TASK-550 · Lean coverage for Burr screens and held-parameter failures

Seven public declarations address the seven atlas targets. They state the joined cases in one theorem per target. Review grades are blank in the atlas fragment. [Atlas fragment](../existence-atlas/lean-map.d/lean-misc1.csv) · [Coverage standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged)

## Source scope and verification

- I found no discrepancy in the seven atlas claims at their stated fitted scope. GED compares exact real widths, so its rational exclusion makes no floating-point rounding claim. The GPD real-reference branch below shape minus one is outside this fitted claim.
- The Huber written proof uses Pfaffian-closure definability. The Lean proof uses finitely many residual partitions and real analyticity. The real part of a complex primitive of the Gaussian kernel gives the analytic integral, so the stationary equations extend across cutoff zero. Their strict positivity for sufficiently large cutoffs and the analytic identity theorem exclude infinitely many roots.
- The Burr source tests use exact objective inequalities and finite certificates. Effective isolation of Huber roots and numerical resolution of exact likelihood ties are outside these seven existence and failure claims.
- Individual checks of the five new Lean modules passed on the workstation. The final workstation `lake build` with temporary imports passed all **8,982 jobs**. The build log contains lint warnings, including spacing and tactic-style warnings in the new modules. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed.
- `python3 dev/tools/existence_atlas.py --check` passed on the workstation. No proof holes or additional axioms were added. No target remains open.

The effort estimates below cover active proof work and file-level diagnosis. The initial cold build took about an hour and was shared across all targets.

## Burr, all free, criterion

`UnivariateML.MC1Burr.all_free_criterion` · ~10 minutes of active proof work. [MC1Burr.lean](../../lean/UnivariateML/Family/MC1Burr.lean#L228)

A varying positive sample has a finite maximum exactly when a finite Burr point reaches the larger optimized Pareto or Weibull height. A constant sample has no finite maximum. Each attainment screen is a separate implication. The Weibull screen allows a tie with Pareto, and the finite proposal screen requires a strict comparison with both faces. [Burr two-face proof](2026-11-25-burr-math-report.md#all-free-burr-xii) · [Checkable conditions](2026-11-27-checkable-math-report.md#burr-held-all-free)

For the inward screen put \(v_i=e^{c_W y_i}/\overline{e^{c_W y}}\) and \(A=\overline{v^2}/2-1\), where the bar denotes the sample mean. Lean bounds \(\log(1+u)\) above by its cubic Taylor polynomial for \(u\ge0\) and constructs a finite first shape at which the chart likelihood reaches the Weibull height. For a proposed power and intercept it evaluates the likelihood at the profiled first shape \(1/S\), with \(S\) the mean softplus. Comparing with the exact Weibull height also permits any certified upper enclosure used in the written screen.

The statement uses the module’s local notation. `P` and `W` are the Pareto and Weibull chart values, `L` is the Burr chart likelihood, `avg` is the sample mean, `sp` is softplus, `excess` is log excess, and `dom` is the positive physical parameter domain.

```lean
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2
    let Attains := ∃ p ∈ dom, IsMaxOn F dom p
    ((∀ i j, x i = x j) → ¬ Attains) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x j ≤ x i) ∧
      let y := excess x j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        (Attains ↔ ∃ p ∈ dom, B - avg (fun i ↦ log (x i)) ≤ F p) ∧
        (P y ≤ W y cW bW →
          2 < avg (fun i ↦ (exp (cW*y i) / avg (fun j ↦ exp (cW*y j)))^2) → Attains) ∧
        ((∃ c > 0, ∃ b, B < log (c / avg (fun i ↦ sp (c*y i+b))) -
          1 - avg (fun i ↦ sp (-(c*y i+b)))) → Attains))
```

## Burr, all free, failure

`UnivariateML.MC1Burr.all_free_failure` · ~8 minutes of active proof work. [MC1Burr.lean](../../lean/UnivariateML/Family/MC1Burr.lean#L355)

Constant positive data give an unbounded likelihood. On varying data, failure is equivalent to every finite point lying strictly below the two-face maximum. Its least upper bound is that maximum, including when the faces tie. The finite normalized convex-order test proves strict Pareto dominance. The Weibull test combines a strict face comparison, the minimum-count entropy cutoff, the signed seam and the finite dual cover. [Burr failure proof](2026-11-25-burr-math-report.md#all-free-burr-xii) · [Convex-order and Weibull conditions](2026-11-27-checkable-math-report.md#burr-held-all-free) · [Existing inverse failure theorem](../../lean/UnivariateML/Family/BPInverseBurr.lean#L1572)

The proof applies the existing inverse-Burr screen theorem to the reciprocal sample. It carries back the least upper bound and each strict inequality under reciprocal scale and a positive affine change of objective. The entropy cutoff in the dual-cover interval uses exactly the number of zero log excesses, counting every observation tied at the minimum.

The statement uses the module’s local notation. `P` and `W` are the Pareto and Weibull chart values, `L` is the Burr chart likelihood, `avg` is the sample mean, `sp` is softplus, `excess` is log excess, and `dom` is the positive physical parameter domain.

```lean
theorem all_free_failure (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ BurrHeld.logLik x p.1 p.2.1 p.2.2
    let J := avg (fun i ↦ log (x i))
    let StrictFace := fun V ↦ IsLUB (F '' dom) (V-J) ∧ ∀ p ∈ dom, F p < V-J
    ((∀ i j, x i = x j) → ¬ BddAbove (F '' dom)) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x j ≤ x i) ∧
      let y := excess x j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        ((¬ ∃ p ∈ dom, IsMaxOn F dom p) ↔ (∀ p ∈ dom, F p < B-J)) ∧
        ((¬ ∃ p ∈ dom, IsMaxOn F dom p) → StrictFace B) ∧
        (BPInverseBurr.FiniteNormalizedOrder y BPInverseBurr.powerReference →
          W y cW bW < P y ∧ StrictFace (P y)) ∧
        (∀ h > 0, P y < W y cW bW → BPInverseBurr.SourceSignedSeam y cW bW h →
          BPInverseBurr.DualCover y (BPInverseBurr.zeroCutoff y) (1/h) (W y cW bW) →
          StrictFace (W y cW bW)))
```

## Inverse Burr, all free, criterion

`UnivariateML.MC1Burr.inverse_all_free_criterion` · ~6 minutes of active proof work. [MC1Burr.lean](../../lean/UnivariateML/Family/MC1Burr.lean#L264)

With varying data a finite inverse Burr fit exists exactly when a finite point reaches the larger optimized power or inverse-Weibull height. Constants do not attain. The inward and finite proposal screens use reciprocal log excesses from the sample maximum. [Reciprocity proof](2026-11-25-burr-math-report.md#inverse-and-shifted-burr) · [Reciprocal sample tests](2026-11-27-checkable-math-report.md#invburr-held-all-free)

Reciprocity inverts scale and gives the fixed log Jacobian in the sum likelihood. The two screen proofs operate in the mean log-data chart. The statement multiplies the chart heights by the sample size and subtracts the sum of the original log observations to match the inverse Burr sum likelihood.

The statement uses the module’s local notation. `P` and `W` are the Pareto and Weibull chart values, `L` is the Burr chart likelihood, `avg` is the sample mean, `sp` is softplus, `excess` is log excess, and `dom` is the positive physical parameter domain.

```lean
theorem inverse_all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let F := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x p.1 p.2.1 p.2.2
    let Attains := ∃ p ∈ dom, IsMaxOn F dom p
    ((∀ i j, x i = x j) → ¬ Attains) ∧
    ((∃ i j, x i ≠ x j) → ∃ j, (∀ i, x i ≤ x j) ∧
      let y := excess (Transfer.reciprocal x) j
      ∃ cW > 0, ∃ bW, (∀ c > 0, ∀ b, W y c b ≤ W y cW bW) ∧
        let B := max (P y) (W y cW bW)
        (Attains ↔ ∃ p ∈ dom, n * B - ∑ i, log (x i) ≤ F p) ∧
        (P y ≤ W y cW bW →
          2 < avg (fun i ↦ (exp (cW*y i) / avg (fun j ↦ exp (cW*y j)))^2) → Attains) ∧
        ((∃ c > 0, ∃ b, B < log (c / avg (fun i ↦ sp (c*y i+b))) -
          1 - avg (fun i ↦ sp (-(c*y i+b)))) → Attains))
```

## Huber, all free, criterion

`UnivariateML.MC1Huber.all_free_criterion` · ~27 minutes of active proof work. [MC1Huber.lean](../../lean/UnivariateML/Family/MC1Huber.lean#L486)

The stationary cutoff set is finite on every varying sample. A finite joint fit exists exactly when a stationary conditional location-scale fit reaches both fitted face heights. Normal and Laplace are compared at their sample optima, and equality with either or both is allowed. Constant samples give an unbounded likelihood. [Written all-free criterion](2026-11-27-crit-open-math-report.md#huber-held-all-free) · [Written stationary count](2026-11-27-lsheld-atlas-math-report.md#huber) · [Prior Lean review](2026-11-28-lean-robust-report.md)

The proof uses the existing Huber comparison for attainment and proves finiteness by eliminating location and scale separately on each finite assignment of observations to the quadratic core or one of the two tails. The clipped location and inverse-scale scores give the elimination, and the shape score follows by differentiating at a contact between the profile and its fixed-nuisance slice. With a nonempty core, let \(Q\) be its centered sum of squares, \(A\) the signed centered tail sum, \(B\) the tail count plus the squared signed tail count divided by the core count, and \(q\) the standardized tail probability. Each stationary cutoff \(c\) satisfies \(QK^2 + A^2 c^2(K-n)=0\), with \(K=c^2B+nq(c)\). The scores imply \(A\ne0\) and \(B>0\), even when \(Q=0\). The empty-core equation is \(q(c)+c^2-1=0\). The derivative of the squared positive part handles observations at the joins.

```lean
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ LocationScale.domain
    let L := fun p : ℝ × (ℝ × ℝ) ↦ logLikelihood x p.1 p.2.1 p.2.2
    let N := Normal.logLik x (Normal.mean x) (Normal.sd x (Normal.mean x))
    let mE := Laplace.lowerMedian x hn
    let E := Laplace.logLik x mE (Laplace.meanAbsDev x mE)
    let Stationary := fun c m s : ℝ ↦ 0 < s ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLikelihood x c q.1 q.2) LocationScale.domain (m,s) ∧
      HasDerivAt (fun t ↦ sSup ((fun q : ℝ × ℝ ↦ logLikelihood x t q.1 q.2) ''
        LocationScale.domain)) 0 c
    let Varies := ∃ i j, x i ≠ x j
    ((∃ p ∈ D, IsMaxOn L D p) ↔ Varies ∧
      ∃ c > 0, ∃ m s : ℝ, Stationary c m s ∧ max N E ≤ L (c,m,s)) ∧
    (Varies → {c ∈ Ioi (0 : ℝ) | ∃ m s, Stationary c m s}.Finite) ∧
    (¬ Varies → ¬ BddAbove (L '' D))
```

## Skew-normal, held xi, failure

`UnivariateML.MC1SN.held_location_failure` · ~6 minutes of active proof work. [MC1SN.lean](../../lean/UnivariateML/Family/MC1SN.lean#L83)

Failure occurs exactly with one strict residual sign or all-zero residuals. On the single-sign branches the slant tends to the corresponding infinity at the residual RMS. The limit product is the supremum, with half density at every zero residual, and all finite points lose strictly. All-zero residuals give unbounded log likelihood as scale goes to zero at any fixed finite slant. [Written held-location classification](2026-11-25-sn-math-report.md#existence-under-all-holds)

The single-sign strict comparison and the mixed-sign attainment criterion come from the existing held-location results. The new statement includes both signed limits. The left path follows by exact reflection, and the collapse path follows from the log density at a zero residual.

```lean
theorem held_location_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (ξ : ℝ) :
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 ξ p.2 (x j)
    let ω := Normal.sd x ξ
    let B := LocScaleSN.oneSidedEnvelope x ξ ω
    let M := fun p : ℝ × ℝ ↦ logLik p.1 x (ξ,p.2)
    let Right := (∀ j, ξ ≤ x j) ∧ ∃ j, ξ < x j
    let Left := (∀ j, x j ≤ ξ) ∧ ∃ j, x j < ξ
    ((¬ ∃ p ∈ D, IsMaxOn M D p) ↔ Right ∨ Left ∨ ∀ j, x j = ξ) ∧
    ((Right ∨ Left) → IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B) ∧
    (Right → Tendsto (fun α : ℝ ↦ L (α,ω)) atTop (𝓝 B)) ∧
    (Left → Tendsto (fun α : ℝ ↦ L (α,ω)) atBot (𝓝 B)) ∧
    ((∀ j, x j = ξ) → (¬ BddAbove (M '' D)) ∧
      ∀ α, Tendsto (fun s ↦ M (α,s)) (𝓝[>] 0) atTop)
```

## Generalized Pareto, held mu+xi, failure

`UnivariateML.MC1GPD.held_location_shape_failure` · ~3 minutes of active proof work. [MC1GPD.lean](../../lean/UnivariateML/Family/MC1GPD.lean#L17)

For fitted shape at least minus one, a negative excess is infeasible. On compatible data, all-zero excesses diverge at scale zero. For a positive maximum excess, exact failure requires positive shape and a nonpositive collapse exponent. A negative exponent gives divergence at zero and the zero exponent gives a finite least upper bound strictly above every admissible finite likelihood. [Written fixed-threshold, fixed-shape proof](2026-11-27-crit-open-math-report.md#gpd-held-muxi) · [Prior coverage review](2026-11-28-atlas-coverage22-report.md)

The statement works in excess coordinates. The exponent represented by the existing sum is the positive count divided by shape minus the zero count. The proof joins the three boundary outcomes to the converse from the existing criterion, including the fitted uniform at shape minus one.

```lean
theorem held_location_shape_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {ξ : ℝ} (hξ : -1 ≤ ξ) :
    let D := scaleDomain y ξ
    let f := fun σ ↦ logLik y σ ξ
    let A := collapseExponent y ξ
    let H := ∑ i, if y i = 0 then (0 : ℝ) else -(1 + 1 / ξ) * Real.log (ξ * y i)
    ((∃ i, y i < 0) → D = ∅) ∧
    ((∀ i, 0 ≤ y i) →
    ((¬ ∃ σ ∈ D, IsMaxOn f D σ) ↔
      (∀ i, y i = 0) ∨ ((∃ i, 0 < y i) ∧ 0 < ξ ∧ A ≤ 0)) ∧
    ((∀ i, y i = 0) → (∀ σ > 0, σ ∈ D) ∧ Tendsto f (𝓝[>] 0) atTop) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A = 0 →
      Tendsto f (𝓝[>] 0) (𝓝 H) ∧ IsLUB (f '' D) H ∧ ∀ σ ∈ D, f σ < H) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A < 0 → Tendsto f (𝓝[>] 0) atTop))
```

## GED, held sd, failure

`UnivariateML.MC1Ged.held_sd_failure` · ~6 minutes of active proof work. [MC1Ged.lean](../../lean/UnivariateML/Family/MC1Ged.lean#L22)

Failure of a finite fit requires the exact half-range to equal \(r=\sqrt3\,\sigma\). The log supremum is \(-n\log(2r)-2e^{-\gamma}\sqrt{kl}\), where \(k,l\) count the observed extrema, and every finite fit lies strictly below it. Rational observations and rational positive held sd exclude exact contact and guarantee finite attainment. This includes finite binary64 inputs interpreted as real dyadics. [Written held-sd proof](2026-11-25-ged-math-report.md#held-standard-deviation) · [Prior coverage review](2026-11-28-atlas-coverage19-report.md)

The shape domain uses reciprocal shape \(t\in(0,1]\), which is exactly the fitted shape restriction \(\nu\ge1\). The proof takes logs of the positive contact height and combines the least-upper-bound result with the rational exclusion. The finite log-likelihood chart agrees with the GED log likelihood by the public exponential-height identity. The proof accesses the body of the public contact-height definition for the explicit formula.

```lean
theorem held_sd_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := fun p : ℝ × ℝ ↦ log (TP3GEDSd.height x σ p)
    let r := sqrt 3 * σ
    ((¬ ∃ p ∈ D, IsMaxOn F D p) →
      ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
        (b - a) / 2 = r ∧
        let k : ℝ := ((Finset.univ.filter fun i ↦ x i = a).card : ℕ)
        let l : ℝ := ((Finset.univ.filter fun i ↦ x i = b).card : ℕ)
        let B := -(n : ℝ) * log (2 * r) -
          2 * exp (-eulerMascheroniConstant) * sqrt (k * l)
        IsLUB (F '' D) B ∧ ∀ p ∈ D, F p < B) ∧
    ((∃ q : Fin n → ℚ, ∀ i, x i = q i) → (∃ s : ℚ, σ = s) →
      (∀ i j, (x j - x i) / 2 ≠ r) ∧ ∃ p ∈ D, IsMaxOn F D p)
```
