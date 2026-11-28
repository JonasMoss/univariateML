# TASK-556 · All-free skew likelihoods

## Atlas claims

| Family and regime | Question | Lean result | Approximate focused effort |
|---|---|---|---|
| sstd, all free | Criterion | The envelope equivalence and the general strict-mass screen are proved. The named twenty-observation certificate is open. | 35 minutes |
| sstd, all free | Failure | A joined theorem gives exhaustion, divergence, the critical extreme-atom path, and the exact three-way two-level decision. The corner comparison includes equality. | 60 minutes |
| sged, all free | Criterion | A joined theorem gives the constant collapse, nonconstant witness equivalence, sufficient screen and exact six-observation equality. | 25 minutes |
| sged, mean+nu+sd | Uniqueness | The maximizing-set comparison, finite join knots and reciprocal pair are proved. Off-knot root finiteness is open. | 15 minutes |
| snorm, all free | Failure | One theorem gives the optimizing half-normal trace for endpoint-only minimizers and the equal-width collapse for constant data. | 10 minutes |

Effort estimates include source reading, proof development and iteration. Build bootstrap and queue waits overlapped the mathematical work.

### Skew Student attainment

`AF3StudentCriterion.allFree_criterion` uses the unrestricted join, total width, shape and left-width fraction chart. Its first clause compares a finite score zero with the proved boundary envelope. Its second clause uses concrete covers of the join interval for the normal and shape-two faces and covers of shape for both half orientations. The normal bound uses minimum separated residual sums of squares. The shape-two bound uses feasible entropy weights whose sum cancels the log-width term. The half bounds use the monotone peak, a monotone width score and an explicit terminal cell including the normal corner.

**Open.** The exact twenty-observation sample is defined by translating the written integer sample and dividing by 152. Lean checks its maximum multiplicity is at most three and verifies the prescribed rational join, shape and two widths. The attempted lift of the source certificate got through the general cell inequalities and the exact sample feasibility. It still needs a verified lower interval for the witness, the finite covers specialized to this sample, and the comparison showing that every pilot stencil point stays below an excluded-face lower bound. The recorded replay has 697 accepted shape-two cells and 49 half cells. Its least reported shape-two margin is about \(2.13\times10^{-7}\) in mean log likelihood. Lean has yet to check the rational weights, interval log and peak bounds, and full interval coverage against this margin. Likewise, the source replay's pilot gap of about \(1.02\times10^{-5}\) remains external evidence. [Written bounds and the exact replay](2026-11-27-checkable-math-report.md) · [Stored replay output](2026-11-27-checkable-math-data/exact.txt)

### Skew Student failure

`AF3StudentFailure.allFree_failure` takes a nonempty sample with no restriction on multiplicities. The boundary predicate names the two-piece normal and shape-two traces, both oriented halves including the corners, and critical atom collapse, with zero as the remaining boundary height. Negative shape-two exponent at an atom is equivalent to unboundedness. With no negative exponent, a finite maximum fails to exist exactly when the boundary supremum bounds every finite value strictly and is the joint supremum.

The two-level branch also handles a zero count. Below one third the supremum is unbounded. At equality the finite likelihood stays below the inverse gap to the sample-size power, and the critical half path reaches it. Above one third the exact two optimized half heights determine the supremum, with both labelled endpoints kept when the heights agree. The separately stated width theorem applies to each majority orientation, so both spatial orientations are included for equal counts. The exact rational comparisons select shape two at minority mass \(3/8\) and the normal at \(1/2\) and \(4/9\). The above-threshold theorem expresses boundary selection by least-upper-bound identities and limits of the optimized shape profile. Reachability in the all-free chart uses the existing extreme-skew trace with the supporting endpoint and optimized half width.

The critical extreme-atom theorem constructs the path explicitly. With path variable \(t\), shape is \(2+1/t\), total width is \(1/(t\sqrt{2+1/t})\), and the narrow-side fraction is \(1/t\). On each triple containing two copies of the extreme atom, this yields strict domination and the inverse gap cubed. The same path works on every triple because all non-ties lie on the broad side. [Written boundary and collapse analysis](2026-11-27-sstd-atlas-math-report.md) · [Written two-level comparison](2026-11-27-checkable-math-report.md)

### SGED attainment

`AF3GEDCriterion.allFree_criterion` works in the fitted shape domain \(\nu\ge1\). Constant observations collapse along positive widths at the common observation. For a nonconstant sample the finite witness may equal the larger of the range-uniform and optimized half values. The sufficient screen allows any feasible witness, so it includes the interior-join witness. Its cells cover reciprocal shape on \([m,1]\) and its analytic tail handles \(0<1/\nu<m\).

The six observations follow the written deformation. The proof uses an exact starting witness, the high-shape cutoff, and the monotonicity of power means. On the remaining reciprocal-shape interval it uses analytic bounds from two Gamma tangents and rational inequalities for their constants. This replaces the source's finite interval subdivision. A common compact level set gives a maximizing finite parameter at the crossing, where the value is exactly one. Both half values stay strictly below one throughout the deformation. [Written criterion and deformation](2026-11-27-sged-atlas-math-report.md) · [Written screen](2026-11-27-checkable-math-report.md)

### Held SGED maximizing set

`AF3GEDCandidates.fixed_moments_candidates` compares every feasible knot or score root with both penalized half traces and every other candidate. The exact sample \((-11/10,11/10)\) at the specified holds has the two opposite nonzero signed skews, which give reciprocal skews in the original chart. The joined statement also proves that candidate finiteness is equivalent to finiteness of the off-knot score roots.

**Open.** The attempted endpoint proof establishes general one-sided fractional-power isolation, isolation of the derivative of a fractional contact, and finiteness from punctured-neighborhood exclusions on a compact closure. The missing family-specific step is to factor the signed residual and width terms on each open cell and instantiate the isolation result at all join knots and both outer endpoints. In particular, a tied contact needs its repeated positive coefficient accounted for, and a thin-side observation needs its leading exponent separated from any contact at the end of the swept join interval. For integer shapes, the power argument alone allows a flat cell. The written proof excludes this by complex monodromy of the log-width term. I examined the rational parametrization of the width conic as a possible real-variable replacement. It still needs the argument that a derivative with a nonzero simple-pole residue cannot be the derivative of the rational penalty on an open interval. Those steps are needed to conclude finiteness at arbitrary positive held shape. [Written root-finiteness argument](2026-11-27-uniq-skew2-math-report.md#sged-held-meannusd)

### Two-piece normal failure

`AF3Normal.allFree_failure` includes both endpoint orientations and ties of the profiled losses. When every minimizing join is an endpoint, finite parameters lie strictly below the supremum. A translated half-normal at each minimizing endpoint reaches it along the extreme-skew limit. At a constant sample the path centers at the common observation with equal side widths shrinking to zero. [Dossier claim](../../../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md#existencereason)

## Verification

The final workstation `lake build` passed with **9,058 jobs** and emitted linter warnings. It included all 18 AF3 modules through temporary imports in the umbrella module. After removing those imports, `git diff --exit-code dev/lean/UnivariateML.lean` passed. The build ran through the single-slot wrapper with `LEAN_NUM_THREADS=1`. The 32 family theorem entries passed `python3 dev/tools/existence_atlas.py --check`. Coverage is left for independent review. There are no admitted declarations in the AF3 modules.

I found no mathematical discrepancy in the portions of the atlas and source proofs checked here. The two open entries describe where the Lean statements still fall short of the written scope.

## Public family theorem statements

### `UnivariateML.AF3GEDCandidates.fixed_moments_candidates`

The maximizing-set comparison includes the exact reflected pair and reduces finiteness to off-knot roots. [Lean source](../../lean/UnivariateML/Family/AF3GEDCandidates.lean#L18)

```lean
theorem fixed_moments_candidates {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    let I := Ioo (-1 : ℝ) 1
    let H := height x μ p σ
    let C := candidates x μ p σ
    let K := {z ∈ I | ∃ i, join μ p σ z = x i}
    let R := rightHalfHeight x μ p σ
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    (∀ z, (z ∈ I ∧ IsMaxOn H I z) ↔
      z ∈ C ∧ R ≤ H z ∧ L ≤ H z ∧ IsMaxOn H C z) ∧
    K.Finite ∧
    (C.Finite ↔ {z ∈ I | (∀ i, join μ p σ z ≠ x i) ∧ deriv H z = 0}.Finite) ∧
    (let sample : Fin 2 → ℝ := fun i ↦ if i = 0 then -11/10 else 11/10
     ∃ a ∈ Ioo (0 : ℝ) 1, ∀ z ∈ I,
       IsMaxOn (height sample 0 1 1) I z ↔ z = a ∨ z = -a)
```

### `UnivariateML.AF3GEDCriterion.allFree_criterion`

Constant data collapse. Nonconstant data attain exactly when a finite witness reaches the uniform and both half profiles. The cell screen and six-point equality are included. [Lean source](../../lean/UnivariateML/Family/AF3GEDCriterion.lean#L279)

```lean
theorem allFree_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ((∃ c, (∀ i, x i = c) ∧
      Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ finite, IsMaxOn (value x) finite p) ∨
    (∃ i j, x i < x j ∧ (∀ k, x k ∈ Icc (x i) (x j)) ∧
      ((∃ p ∈ finite, IsMaxOn (value x) finite p) ↔
        ∃ p ∈ finite, max ((x j-x i)⁻¹^n) (sSup (halfHeights x i j)) ≤ value x p))) ∧
    (let a := sSup {a ∈ Icc (0 : ℝ) 1 |
      ∃ p ∈ finite, 1 < value (SG4Deformation.sample a) p}
     a ∈ Ioo (0 : ℝ) 1 ∧
        ∃ p ∈ finite, IsMaxOn (value (SG4Deformation.sample a)) finite p ∧
          value (SG4Deformation.sample a) p = 1) ∧
    (∀ (i j : Fin n), x i < x j → (∀ k, x k ∈ Icc (x i) (x j)) →
      ∀ p ∈ finite, ∀ cells : Set (ℝ × ℝ),
      let m := min (SG4HeldSdSkew.count x (x i)) (SG4HeldSdSkew.count x (x j))/(n : ℝ)
      ((x j-x i)⁻¹^n < value x p) →
      (∀ t ∈ Icc m 1, ∃ c ∈ cells, 0 < c.1 ∧ t ∈ Icc c.1 c.2) →
      (∀ c ∈ cells,
        cellBound (fun k ↦ x k-x i) c.1 c.2 < value x p ∧
        cellBound (fun k ↦ x j-x k) c.1 c.2 < value x p) →
      ∃ q ∈ finite, IsMaxOn (value x) finite q)
```

### `UnivariateML.AF3GEDEquality.half_below_uniform`

Both optimized half-GED values stay strictly below the uniform throughout the six-point deformation. [Lean source](../../lean/UnivariateML/Family/AF3GEDEquality.lean#L71)

```lean
theorem half_below_uniform {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1)
    {S t : ℝ} (hS : 0 < S) (ht : t ∈ Ioc (0 : ℝ) 1) (c : ℝ) :
    rightHalf (sample a) c S t < 1 ∧ leftHalf (sample a) c S t < 1
```

### `UnivariateML.AF3GEDEquality.equality_example`

The six-point deformation has a finite maximum equal to the uniform value at its crossing. [Lean source](../../lean/UnivariateML/Family/AF3GEDEquality.lean#L282)

```lean
theorem equality_example :
    let a := sSup {a ∈ Icc (0 : ℝ) 1 | ∃ p ∈ finite, 1 < value (sample a) p}
    a ∈ Ioo (0 : ℝ) 1 ∧
      (∃ p ∈ finite, IsMaxOn (value (sample a)) finite p ∧ value (sample a) p = 1) ∧
      (∀ S > 0, ∀ t ∈ Ioc (0 : ℝ) 1, ∀ c,
        rightHalf (sample a) c S t < 1 ∧ leftHalf (sample a) c S t < 1)
```

### `UnivariateML.AF3Normal.allFree_failure`

The optimizing endpoint gives the half-normal supremum when all minimizers are endpoints. Constants diverge along equal shrinking widths. [Lean source](../../lean/UnivariateML/Family/AF3Normal.lean#L14)

```lean
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (¬ LocationScale.Nonconstant x →
      ¬ BddAbove (allFreeValues x) ∧
      ∃ i : Fin n, Tendsto (fun u : ℝ ↦
        logLik x (x i) ((1 / 2) / u) ((1 / 2) / u)) atTop atTop) ∧
    (LocationScale.Nonconstant x →
      (¬ ∃ c : ℝ, (∃ i, x i < c) ∧ (∃ j, c < x j) ∧
        IsMinOn (modeProfile x) univ c) →
      (¬ ∃ L, IsGreatest (allFreeValues x) L) ∧
      ∃ (i : Fin n) (left : Bool),
        (if left then ∀ j, x j ≤ x i else ∀ j, x i ≤ x j) ∧
        IsMinOn (modeProfile x) univ (x i)) ∧
    (LocationScale.Nonconstant x → ∀ (c : ℝ) (left : Bool),
      (if left then ∀ j, x j ≤ c else ∀ j, c ≤ x j) →
      let b := sqrt (endpointSquares x c / n)
      Tendsto (fun w ↦ heldSkew x w (c,b)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfLogLik x c b)) ∧
      (IsLUB (allFreeValues x) (halfLogLik x c b) ↔ IsMinOn (modeProfile x) univ c))
```

### `UnivariateML.AF3StudentBounds.shape_two_cell`

Feasible dual weights give an upper bound on a shape-two join cell. [Lean source](../../lean/UnivariateML/Family/AF3StudentBounds.lean#L49)

```lean
theorem shape_two_cell {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l c r s w : ℝ} (hl : l ≤ c) (hr : c ≤ r) (hs : 0 < s) (hw : w ∈ Ioo 0 1)
    (p : Fin n → ℝ) (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1)
    (hz : ∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → p i = 0)
    (hm : ∑ i, p i = (n : ℝ)/3) :
    let d := fun i ↦ if x i < l then l-x i else max (x i-r) 0
    let ω := 3 / (n : ℝ) * ∑ i, if x i < l then p i else 0
    objective x (c,s,2,w) ≤ exp ((n : ℝ) *
      (log 2+TDist.logNormalizer 2-binEntropy ω) -
      (3/2) * ∑ i, (p i * log ((d i)^2/2)+binEntropy (p i)))
```

### `UnivariateML.AF3StudentBounds.normal_cell`

Separated sums of squares give an upper bound on a normal join cell. [Lean source](../../lean/UnivariateML/Family/AF3StudentBounds.lean#L113)

```lean
theorem normal_cell {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l c r s w : ℝ} (hl : l ≤ c) (hr : c ≤ r) (hs : 0 < s) (hw : w ∈ Ioo 0 1)
    (hsep : (∃ i, x i < l) ∨ (∃ i, r < x i)) :
    let a := ((∑ i, (max (l-x i) 0)^2)/(n : ℝ))^(1/3 : ℝ)
    let b := ((∑ i, (max (x i-r) 0)^2)/(n : ℝ))^(1/3 : ℝ)
    normalValue x w c (1/s) ≤ exp ((n : ℝ) *
      (log 2 - log (2*π)/2 - 1/2 - (3/2)*log (a+b)))
```

### `UnivariateML.AF3StudentBounds.finite_half_cell`

A verified width bracket bounds a half profile over a finite shape interval. [Lean source](../../lean/UnivariateML/Family/AF3StudentBounds.lean#L224)

```lean
theorem finite_half_cell {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (left : Bool) {a b q L U s : ℝ} (ha : 2 ≤ a) (haq : a ≤ q) (hqb : q ≤ b)
    (hs : 0 < s) (hL : 0 < L) (hLU : L ≤ U)
    (hpos : 0 ≤ AF3HalfWidth.widthScore (halfDistances x hn left)
      a (a*(1+1/b)/2) L)
    (hneg : AF3HalfWidth.widthScore (halfDistances x hn left)
      a (a*(1+1/b)/2) U ≤ 0) :
    SS3VariableHalf.halfHeight x hn s (some q) left ≤
      exp (halfCellLogBound (halfDistances x hn left)
        a (a*(1+1/b)/2) (log 2+TDist.logNormalizer b) L U)
```

### `UnivariateML.AF3StudentBounds.terminal_half_cell`

A verified width bracket controls the remaining shape tail and its normal endpoint. [Lean source](../../lean/UnivariateML/Family/AF3StudentBounds.lean#L254)

```lean
theorem terminal_half_cell {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (left : Bool) {a L U s : ℝ} (ha : 2 ≤ a) (hs : 0 < s) (hL : 0 < L) (hLU : L ≤ U)
    (hpos : 0 ≤ AF3HalfWidth.widthScore (halfDistances x hn left) a (a/2) L)
    (hneg : AF3HalfWidth.widthScore (halfDistances x hn left) a (a/2) U ≤ 0)
    (q : Option ℝ) (hq : ∀ b, q = some b → a ≤ b) :
    SS3VariableHalf.halfHeight x hn s q left ≤
      exp (halfCellLogBound (halfDistances x hn left) a (a/2) (log 2-log (2*π)/2) L U)
```

### `UnivariateML.AF3StudentCriterion.allFree_criterion`

A finite score zero reaching the bounded envelope is equivalent to attainment. The strict-mass cell screen suffices. [Lean source](../../lean/UnivariateML/Family/AF3StudentCriterion.lean#L141)

```lean
theorem allFree_criterion {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    ((∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p) ∧
    (∀ (lo hi : ℝ), (∀ i, x i ∈ Icc lo hi) →
      (∀ y, 0 < TDist.exponent x y 2) →
      ∀ p ∈ domain, ∀ N D H : ℝ, max N (max D H) < objective x p →
      (∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧
        ((∃ i, x i < l) ∨ (∃ i, r < x i)) ∧ normalCellUpper x l r ≤ N) →
      (∀ c ∈ Icc lo hi, ∃ l r, c ∈ Icc l r ∧ ∃ v : Fin n → ℝ,
        (∀ i, v i ∈ Icc 0 1) ∧
        (∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → v i = 0) ∧
        (∑ i, v i) = (n : ℝ)/3 ∧ dualCellUpper x l r v ≤ D) →
      (∀ (q : Option ℝ), (∀ q₀, q = some q₀ → 2 ≤ q₀) → ∀ left : Bool,
        ∃ a b L U, inHalfCell q a b ∧ halfCellCertified (halfDistances x hn left) a b L U H) →
      ∃ z ∈ domain, IsMaxOn (objective x) domain z)
```

### `UnivariateML.AF3StudentCriterion.exact_sample_feasible`

The exact normalized twenty-point sample has strict subcritical mass and the prescribed witness is feasible. [Lean source](../../lean/UnivariateML/Family/AF3StudentCriterion.lean#L179)

```lean
theorem exact_sample_feasible :
    (∀ y, 0 < TDist.exponent normalizedSample y 2) ∧ sampleWitness ∈ domain
```

### `UnivariateML.AF3StudentCritical.logPeak_two`

The symmetric shape-two log peak in the stated chart is zero. [Lean source](../../lean/UnivariateML/Family/AF3StudentCritical.lean#L25)

```lean
theorem logPeak_two : TwoPieceStudent.logPeak 2 = 0
```

### `UnivariateML.AF3StudentCritical.profile_deriv`

The optimized half profile has the stated derivative as a function of shape. [Lean source](../../lean/UnivariateML/Family/AF3StudentCritical.lean#L76)

```lean
theorem profile_deriv {h d q : ℝ} (hq : 0 < q) (hr : 0 < h*(q+1)-1) :
    HasDerivAt (profiledHalf h d)
      ((∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u))) +
        h/2*(log (h*(q+1)-1)-log (h*(q+1)))) q
```

### `UnivariateML.AF3StudentCritical.critical_profile`

At minority mass one third the optimized half profile decreases strictly from the critical endpoint. [Lean source](../../lean/UnivariateML/Family/AF3StudentCritical.lean#L128)

```lean
theorem critical_profile {d q : ℝ} (hq : 2 < q) :
    profiledHalf (1/3) d q < -log d
```

### `UnivariateML.AF3StudentCritical.optimized_endpoints`

The optimized shape-two and normal half widths and values are explicit and admit a direct comparison. [Lean source](../../lean/UnivariateML/Family/AF3StudentCritical.lean#L156)

```lean
theorem optimized_endpoints {h d : ℝ} (hd : 0 < d) (hh : 1/3 < h) :
    let a := d*sqrt (3*h-1)
    let b := d*sqrt h
    IsMaxOn (AF3StudentEndpoints.half (TwoPieceStudent.logPeak 2) h d 2) (Ioi 0) a ∧
    IsMaxOn (normalHalf h d) (Ioi 0) b ∧
    2*(AF3StudentEndpoints.half (TwoPieceStudent.logPeak 2) h d 2 a-normalHalf h d b) =
      AF3StudentEndpoints.endpointDifference h
```

### `UnivariateML.AF3StudentEndpoints.student_width_profile`

The half-Student width profile has its maximum at the explicit positive width. [Lean source](../../lean/UnivariateML/Family/AF3StudentEndpoints.lean#L26)

```lean
theorem student_width_profile {h d q C : ℝ} (hd : 0 < d) (hr : 0 < h*(q+1)-1) :
    let r := h*(q+1)-1
    let a := d*sqrt r
    a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (half C h d q) (Ioi 0) a ∧
      half C h d q a =
        C-log d+(r*log r-(r+1)*log (1+r))/2
```

### `UnivariateML.AF3StudentEndpoints.student_critical_width`

The critical half-Student width profile is strictly below its collapse endpoint at every positive width. [Lean source](../../lean/UnivariateML/Family/AF3StudentEndpoints.lean#L59)

```lean
theorem student_critical_width {h d q C a : ℝ} (hd : 0 < d) (ha : 0 < a)
    (hr : h*(q+1)=1) : half C h d q a < C-log d
```

### `UnivariateML.AF3StudentEndpoints.endpoint_rational_comparison`

An exact integer-power comparison determines the optimized endpoint ordering for rational minority mass. [Lean source](../../lean/UnivariateML/Family/AF3StudentEndpoints.lean#L78)

```lean
theorem endpoint_rational_comparison {A B M : ℕ} (hB : 0 < B) (hM : 0 < M)
    (hAB : M+B=3*A) :
    let h := (A : ℝ)/B
    let R := ((π*h/2)*exp 1)^B * ((M : ℝ)/B)^M / ((3*(A : ℝ))/B)^(3*A)
    ((0 < endpointDifference h) ↔ 1 < R) ∧
    ((endpointDifference h = 0) ↔ R = 1) ∧
    ((endpointDifference h < 0) ↔ R < 1)
```

### `UnivariateML.AF3StudentEndpoints.exact_endpoint_examples`

Exact rational bounds select shape two at mass 3/8 and the normal at 1/2 and 4/9. [Lean source](../../lean/UnivariateML/Family/AF3StudentEndpoints.lean#L128)

```lean
theorem exact_endpoint_examples :
    0 < endpointDifference (3/8) ∧ endpointDifference (1/2) < 0 ∧
      endpointDifference (4/9) < 0
```

### `UnivariateML.AF3StudentFailure.allFree_failure`

Boundary exhaustion and nonattainment combine with divergence and the exact classification at and above minority mass one third. [Lean source](../../lean/UnivariateML/Family/AF3StudentFailure.lean#L19)

```lean
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let V := objective x '' domain
    let F := {B | boundaryValue x hn B}
    let A := ∃ p ∈ domain, IsMaxOn (objective x) domain p
    ((¬ BddAbove V) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      SS3Sequence.Exhausts domain (objective x) (boundaryValue x hn) ∧
      IsLUB F (sSup F) ∧ ((¬ A) ↔ IsLUB V (sSup F) ∧
        ∀ p ∈ domain, objective x p < sSup F)) ∧
    (∀ y (left : Bool), (if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i) →
      TDist.exponent x y 2 = 0 →
      let B := exp (-3 * ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i - y|)
      (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
      Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
      IsLUB V B ∧ ∀ p ∈ domain, objective x p < B) ∧
    (∀ l r, l < r → (∀ i, x i = l ∨ x i = r) →
      let m := min (TDist.multiplicity x l) (TDist.multiplicity x r)
      let d := r - l
      let h := min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ) / n
      let B₂ := exp ((n : ℝ) * AF3StudentCritical.profiledHalf h d 2)
      let Bn := exp ((n : ℝ) * (log 2 - log (2 * π) / 2 - log d - (log h + 1) / 2))
      ((¬ BddAbove V) ↔ 3 * m < n) ∧ (¬ A) ∧
      (3 * m = n →
        let left := decide (TDist.multiplicity x l ≤ TDist.multiplicity x r)
        let y := if left then r else l
        let B := d⁻¹ ^ n
        (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
        Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
        IsLUB V B ∧ ∀ p ∈ domain, objective x p < B) ∧
      (n < 3 * m → IsLUB V (max B₂ Bn) ∧
        (∀ p ∈ domain, objective x p < max B₂ Bn) ∧
        (IsLUB V B₂ ↔ Bn ≤ B₂) ∧ (IsLUB V Bn ↔ B₂ ≤ Bn)))
```

### `UnivariateML.AF3StudentGamma.denominator_peak_derivative`

The derivative of the log peak in denominator widths is a Laplace integral. [Lean source](../../lean/UnivariateML/Family/AF3StudentGamma.lean#L129)

```lean
theorem denominator_peak_derivative {q : ℝ} (hq : 0 < q) :
    HasDerivAt TwoPieceStudent.logPeak
      (∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u))) q
```

### `UnivariateML.AF3StudentGamma.normalizer_mono_bound`

The standardized Student peak increases in shape and is bounded by the normal peak. [Lean source](../../lean/UnivariateML/Family/AF3StudentGamma.lean#L156)

```lean
theorem normalizer_mono_bound :
    MonotoneOn TDist.logNormalizer (Ioi (0 : ℝ)) ∧
      ∀ q > 0, TDist.logNormalizer q ≤ -(log (2*π)/2)
```

### `UnivariateML.AF3StudentShape.profile_continuous`

The optimized half profile extends continuously to positive-width shape two. [Lean source](../../lean/UnivariateML/Family/AF3StudentShape.lean#L260)

```lean
theorem profile_continuous {h d : ℝ} :
    ContinuousOn (profiledHalf h d) (Ici 2)
```

### `UnivariateML.AF3StudentShape.profile_limit`

The optimized half profile converges to the optimized normal value at infinite shape. [Lean source](../../lean/UnivariateML/Family/AF3StudentShape.lean#L274)

```lean
theorem profile_limit {h d : ℝ} (hh : 0 < h) :
    Tendsto (profiledHalf h d) atTop
      (𝓝 (log 2-log (2*π)/2-log d-(log h+1)/2))
```

### `UnivariateML.AF3StudentShape.finite_profile_below_corners`

Above minority mass one third, every intermediate optimized half profile is strictly below the larger corner. [Lean source](../../lean/UnivariateML/Family/AF3StudentShape.lean#L312)

```lean
theorem finite_profile_below_corners {h d q : ℝ} (hh : 1/3 < h) (hq : 2 < q) :
    profiledHalf h d q < max (profiledHalf h d 2)
      (log 2-log (2*π)/2-log d-(log h+1)/2)
```

### `UnivariateML.AF3StudentTriple.critical_extreme_collapse`

A critical extreme atom selects collapse via a common explicit parameter path with the exact product limit. [Lean source](../../lean/UnivariateML/Family/AF3StudentTriple.lean#L149)

```lean
theorem critical_extreme_collapse {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (y : ℝ)
    (left : Bool) (he : if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i)
    (hc : TDist.exponent x y 2 = 0) :
    let B := exp (-3*∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i-y|)
    (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
    Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
    IsLUB (objective x '' domain) B ∧ ∀ p ∈ domain, objective x p < B
```

### `UnivariateML.AF3StudentTriple.critical_two_level`

At minority mass one third, the majority endpoint gives the exact unattained collapse value. [Lean source](../../lean/UnivariateML/Family/AF3StudentTriple.lean#L207)

```lean
theorem critical_two_level {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hm : 3*min (TDist.multiplicity x l) (TDist.multiplicity x r)=n) :
    let left := decide (TDist.multiplicity x l ≤ TDist.multiplicity x r)
    let y := if left then r else l
    let B := (r-l)⁻¹^n
    (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
    Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
    IsLUB (objective x '' domain) B ∧ ∀ p ∈ domain, objective x p < B
```

### `UnivariateML.AF3StudentTwoLevel.finite_dominated`

The majority-oriented half at the same width and shape strictly dominates every finite fit. [Lean source](../../lean/UnivariateML/Family/AF3StudentTwoLevel.lean#L36)

```lean
theorem finite_dominated {n : ℕ} (x : Fin n → ℝ) {l r : ℝ} (hlr : l < r)
    (hx : ∀ i, x i = l ∨ x i = r) (hL : 0 < TDist.multiplicity x l)
    (hR : 0 < TDist.multiplicity x r) {c s q w : ℝ}
    (hs : 0 < s) (hq : 0 < q) (hw : w ∈ Ioo 0 1) :
    objective x (c,s,q,w) <
      exp ((n : ℝ) * (log 2+TDist.logNormalizer q-log s)
        - (q+1)/2 * min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ)
          * log (1+(r-l)^2/(q*s^2)))
```

### `UnivariateML.AF3StudentTwoLevel.two_level_nonattainment`

On at most two levels there is no finite maximum, with divergence exactly below one-third minority mass. [Lean source](../../lean/UnivariateML/Family/AF3StudentTwoLevel.lean#L208)

```lean
theorem two_level_nonattainment {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r) :
    ((¬ BddAbove (objective x '' domain)) ↔
      3 * min (TDist.multiplicity x l) (TDist.multiplicity x r) < n) ∧
    ¬ ∃ p ∈ domain, IsMaxOn (objective x) domain p
```

### `UnivariateML.AF3StudentTwoLevel.critical_two_level_upper`

At critical minority mass every finite fit is strictly below the inverse gap to the sample-size power. [Lean source](../../lean/UnivariateML/Family/AF3StudentTwoLevel.lean#L244)

```lean
theorem critical_two_level_upper {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {l r : ℝ} (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hmass : 3 * min (TDist.multiplicity x l) (TDist.multiplicity x r) = n)
    {p : ℝ × ℝ × ℝ × ℝ} (hp : p ∈ domain) :
    objective x p < (r-l)⁻¹^n
```

### `UnivariateML.AF3StudentTwoLevel.oriented_half_profile`

At each admissible majority endpoint the explicit width optimizes the half profile, including both orientations for tied counts. [Lean source](../../lean/UnivariateML/Family/AF3StudentTwoLevel.lean#L317)

```lean
theorem oriented_half_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hL : 0 < TDist.multiplicity x l) (hR : 0 < TDist.multiplicity x r)
    (left : Bool)
    (hor : (if left then TDist.multiplicity x l else TDist.multiplicity x r) =
      min (TDist.multiplicity x l) (TDist.multiplicity x r))
    {q : ℝ} (hq : 0 < q) :
    let h := (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)/n
    0 < h*(q+1)-1 →
    let s := (r-l)*sqrt (h*(q+1)-1)/sqrt q
    0 < s ∧ SS3VariableHalf.halfHeight x hn s (some q) left =
      exp ((n : ℝ)*AF3StudentCritical.profiledHalf h (r-l) q)
```

### `UnivariateML.AF3StudentTwoLevel.above_one_third`

Above one third the two exact corner values determine the supremum. Each wins exactly when it is at least the other. [Lean source](../../lean/UnivariateML/Family/AF3StudentTwoLevel.lean#L355)

```lean
theorem above_one_third {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {l r : ℝ}
    (hlr : l < r) (hx : ∀ i, x i = l ∨ x i = r)
    (hm : n < 3*min (TDist.multiplicity x l) (TDist.multiplicity x r)) :
    let h := (min (TDist.multiplicity x l) (TDist.multiplicity x r) : ℝ)/n
    let d := r-l
    let B₂ := exp ((n : ℝ)*AF3StudentCritical.profiledHalf h d 2)
    let Bn := exp ((n : ℝ)*(log 2-log (2*π)/2-log d-(log h+1)/2))
    let V := objective x '' domain
    IsLUB V (max B₂ Bn) ∧
      (∀ p ∈ domain, objective x p < max B₂ Bn) ∧
      (IsLUB V B₂ ↔ Bn ≤ B₂) ∧ (IsLUB V Bn ↔ B₂ ≤ Bn)
```

## Root-isolation lemmas

### `UnivariateML.AF3RootIsolation.separated_powers`

Two different leading real powers cannot cancel arbitrarily near a one-sided endpoint. [Lean source](../../lean/UnivariateML/Generic/AF3RootIsolation.lean#L22)

```lean
theorem separated_powers {A B : ℝ → ℝ} (hA : ContinuousAt A 0)
    (hB : ContinuousAt B 0) (hA₀ : A 0 ≠ 0) (hB₀ : B 0 ≠ 0)
    {r s : ℝ} (hrs : r ≠ s) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), x^r*A x+x^s*B x ≠ 0
```

### `UnivariateML.AF3RootIsolation.fractional_contact`

An analytic term cannot cancel a nonzero fractional leading term near the endpoint. [Lean source](../../lean/UnivariateML/Generic/AF3RootIsolation.lean#L42)

```lean
theorem fractional_contact {A B : ℝ → ℝ} (hA : ContinuousAt A 0)
    (hA₀ : A 0 ≠ 0) (hB : AnalyticAt ℝ B 0) {r : ℝ}
    (hr : ∀ n : ℕ, r ≠ (n : ℝ)) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), x^r*A x+B x ≠ 0
```

### `UnivariateML.AF3RootIsolation.fractional_contact_score`

A fractional contact with nonzero leading coefficient excludes accumulating stationary points. [Lean source](../../lean/UnivariateML/Generic/AF3RootIsolation.lean#L58)

```lean
theorem fractional_contact_score {A B : ℝ → ℝ} (hA : AnalyticAt ℝ A 0)
    (hB : AnalyticAt ℝ B 0) (hA₀ : A 0 ≠ 0) {p : ℝ}
    (hp : p ≠ 0) (hne : ∀ n : ℕ, p-1 ≠ (n : ℝ)) :
    ∀ᶠ x in 𝓝[>] (0 : ℝ), deriv (fun y ↦ y^p*A y+B y) x ≠ 0
```

### `UnivariateML.AF3RootIsolation.finite_of_local_exclusion`

Punctured-neighborhood exclusion on a compact closure implies finiteness. [Lean source](../../lean/UnivariateML/Generic/AF3RootIsolation.lean#L85)

```lean
theorem finite_of_local_exclusion {s : Set ℝ} {K : Set ℝ} (hK : IsCompact K)
    (hs : s ⊆ K) (hlocal : ∀ x ∈ K, ∀ᶠ y in 𝓝[≠] x, y ∉ s) : s.Finite
```

