# Joined Lean statements for atlas audit 2

TASK-536 · 2026-11-28 · Base `2021da1d7694ce2636f858f4f9e4bcaf2fcc47a4`

31 checked public declarations cover the 58 distinct claim keys in the 115 regrades. The starting atlas listed 21 as unproved, 19 as written, 1 as cited and 17 as Lean.
Every new public declaration has an ungraded row for independent review.

[Audit ledger](2026-11-28-atlas-audit2-data/regrades.csv) · [Audit report](2026-11-28-atlas-audit2-report.md) · [Atlas fragment](../existence-atlas/lean-map.d/lean-joins5.csv)

## Source qualifications

- The held-probability binomial failure wording “No escape on compatible data” refers to finite attainment. At probability zero on all-zero data, every size attains, so an unbounded sequence of maximizing sizes is possible. The audit makes the same distinction. [Audit report](2026-11-28-atlas-audit2-report.md#scope-and-judgment)
- The discrete Laplace uniqueness sentence suppresses the nonconstant-data condition supplied by its attainment clause. A constant sample has a singleton median interval and an empty argmax. The joined statement makes the sample distinction explicit. [Discrete Laplace dossier](../../../univariateML-cpp/include/cppunivariate/distributions/dlaplace/README.md)

## Verification

- Workstation baseline `lake build` passed with 8,870 jobs. The worktree initially lacked compiled project modules.
- Workstation final `lake build` passed with 8,902 jobs and all new modules temporarily imported.
- Each new file passed the requested standalone Lean check. All Lean commands used the single-slot wrapper, `nice -n 10` and `LEAN_NUM_THREADS=1`.
- The root import file passed `git diff --exit-code dev/lean/UnivariateML.lean` after restoration.
- Workstation `python3 dev/tools/existence_atlas.py --check` passed with the new fragment.

## Open

All target keys have checked statements. Independent coverage grading remains pending.

## Statements and proof work

Times are elapsed seconds for the last standalone module check, including any slot wait. Claims sharing a declaration also share its proof work and module check.

### `UnivariateML.Beta.j5_exists_iff`

**Claims** beta / all free / criterion.

- **Criterion** Exists exactly for nonconstant interior data.

A finite optimizer exists exactly when two interior observations differ.

**Scope** The reverse implication excludes every finite maximizer on constants.

**Proof work** Joined nonconstant existence to the independent exclusion for constants. Standalone check 11 s. [J5Beta.lean](../../lean/UnivariateML/Family/J5Beta.lean#L17)

```lean
theorem j5_exists_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) 1) :
    (∃ p ∈ domain, IsMaxOn (logLik x) domain p) ↔ ∃ i j, x i ≠ x j
```

### `UnivariateML.BetaPrime.j5_heldScale_classification`

**Claims** betapr / scale / criterion, failure.

- **Criterion** Exactly nonconstant positive data when both beta shapes are free.
- **Failure** Constant positive data give unbounded beta concentration after the fixed logistic transform.

Nonconstant positive data attain. Constants give divergence along the beta concentration ray after the fixed logistic transform.

**Scope** The ray adds the fixed log Jacobian to the beta likelihood.

**Proof work** Combined unique existence and constant exclusion. Transferred the entire divergence path through the transformed data and constant Jacobian. Standalone check 16 s. [J5BetaPrime.lean](../../lean/UnivariateML/Family/J5BetaPrime.lean#L18)

```lean
theorem j5_heldScale_classification {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    {σ : ℝ} (hσ : 0 < σ) (hx : ∀ i, 0 < x i) :
    ((∃ p ∈ Beta.domain, IsMaxOn (logLik x σ) Beta.domain p) ↔ ∃ i j, x i ≠ x j) ∧
    (∀ i : Fin n, (∀ j, x j = x i) →
      let u := unitData x σ i
      (∀ᶠ t : ℝ in atTop, (t * u, t * (1 - u)) ∈ Beta.domain) ∧
      Tendsto (fun t ↦ logLik x σ (t * u, t * (1 - u))) atTop atTop)
```

### `UnivariateML.Discrete.Binomial.j5_heldSize_classification`

**Claims** binom / size / criterion, uniqueness.

- **Criterion** Always on counts compatible with the held size.
- **Uniqueness** Unique empirical proportion for positive size; at size 0 all probabilities maximize.

At compatible held size a fit exists. Size zero allows every probability and positive size gives exactly the empirical proportion.

**Scope** The theorem is about the full product of binomial masses.

**Proof work** Reduced the full probability product to success and failure exponents, preserving both endpoints, then separated the zero-size branch. Standalone check 2 s. [J5Binomial.lean](../../lean/UnivariateML/Family/J5Binomial.lean#L46)

```lean
theorem j5_heldSize_classification {n m : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) :
    let L := sampleLikelihood x m
    (∃ p ∈ Icc (0 : ℝ) 1, IsMaxOn L (Icc 0 1) p) ∧
    ∀ p ∈ Icc (0 : ℝ) 1, IsMaxOn L (Icc 0 1) p ↔ m = 0 ∨ p = avg x / m
```

### `UnivariateML.Discrete.Binomial.j5_heldProbability_classification`

**Claims** binom / prob / criterion, failure, uniqueness.

- **Criterion** A finite maximum exists at interior probability; at p=0 only zeros are compatible, and at p=1 only constant data are compatible.
- **Failure** No escape on compatible data.
- **Uniqueness** One or two adjacent sizes at interior probability; at p=1 the common count is the size, and at p=0 all sizes fit zeros.

An interior hold gives a maximizing size and at most one adjacent tie. Probability zero fits every size on zeros, and probability one fits the common count on constant data.

**Scope** At the endpoints, the theorem includes compatibility and finite attainment. A maximizing size can diverge along the flat probability-zero ray.

**Proof work** Identified the compatible lower size and transferred the interior score result back through log monotonicity. Computed both endpoint argmax sets. Standalone check 2 s. [J5Binomial.lean](../../lean/UnivariateML/Family/J5Binomial.lean#L95)

```lean
theorem j5_heldProbability_classification {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (p : ℝ) :
    (p ∈ Ioo 0 1 → ∃ r, compatible x r p ∧
      ∀ m, compatible x m p →
        (IsMaxOn (fun k ↦ sampleLikelihood x k p) {k | compatible x k p} m ↔
          m = r ∨ (m = r + 1 ∧ sizeIncrement x p r = 0))) ∧
    ((∀ i, x i = 0) ↔ ∃ m, compatible x m 0) ∧
    (∀ m, (∀ i, x i = 0) → compatible x m 0 ∧
      IsMaxOn (fun k ↦ sampleLikelihood x k 0) {k | compatible x k 0} m) ∧
    ((∃ c, ∀ i, x i = c) ↔ ∃ m, compatible x m 1) ∧
    (∀ c, (∀ i, x i = c) → ∀ m,
      (compatible x m 1 ∧
        IsMaxOn (fun k ↦ sampleLikelihood x k 1) {k | compatible x k 1} m) ↔ m = c)
```

### `UnivariateML.BinomialSize.j5_joint_exists_iff`

**Claims** binom / all free / criterion.

- **Criterion** For positive mean, exactly when mean exceeds variance with sample-size divisor. All zeros attain with p=0 or size zero.

For a positive-mean sample, the joint fit exists exactly under strict underdispersion. The two feasible axes give all maximizers on zeros.

**Scope** This is the existing joined classification restated in the family namespace.

**Proof work** Reused the existing joined statement that already covers both mean branches. Standalone check 2 s. [J5Binomial.lean](../../lean/UnivariateML/Family/J5Binomial.lean#L168)

```lean
theorem j5_joint_exists_iff {m : ℕ} (x : Fin m → ℕ) (hm : 0 < m) :
    let L := fun q : ℕ × ℝ ↦ Discrete.Binomial.sampleLikelihood x q.1 q.2
    ({q ∈ parameterDomain | IsMaxOn L parameterDomain q}.Nonempty ↔
      (∀ i, x i = 0) ∨ variance x < mean x) ∧
    ((∀ i, x i = 0) → ∀ q ∈ parameterDomain,
      IsMaxOn L parameterDomain q ↔ q.1 = 0 ∨ q.2 = 0)
```

### `UnivariateML.BinomialSize.j5_joint_poisson_failure`

**Claims** binom / all free / failure.

- **Failure** Poisson supremum is unattained at positive mean with variance at least mean.

At positive mean, equidispersion or overdispersion gives the Poisson supremum strictly above every finite joint likelihood.

**Scope** The maximizing-probability path at growing size converges in likelihood to the exponentiated fitted Poisson log likelihood.

**Proof work** Lifted the strict profile comparison to the full probability product, using the conditional maximizing probability and the limit along feasible sizes. Standalone check 2 s. [J5Binomial.lean](../../lean/UnivariateML/Family/J5Binomial.lean#L179)

```lean
theorem j5_joint_poisson_failure {m : ℕ} (x : Fin m → ℕ) (hm : 0 < m)
    (hmean : 0 < mean x) (hv : mean x ≤ variance x) :
    let L := fun q : ℕ × ℝ ↦ Discrete.Binomial.sampleLikelihood x q.1 q.2
    Tendsto (fun N : ℕ ↦ L (N, mean x / N)) atTop (𝓝 (exp (poissonLogLik x))) ∧
    IsLUB (L '' parameterDomain) (exp (poissonLogLik x)) ∧
    ∀ q ∈ parameterDomain, L q < exp (poissonLogLik x)
```

### `UnivariateML.BurrHeld.j5_first_classification`

**Claims** burr / shape1 / criterion, failure, uniqueness.

- **Criterion** Exactly for nonconstant positive data.
- **Failure** Constant samples give unbounded likelihood.
- **Uniqueness** Unique.

With the first shape held, nonconstant data have a unique finite optimizer and constant data give unbounded likelihood.

**Scope** The input is the real log of positive data and the free coordinates are the tail shape and the negative tail shape times log scale.

**Proof work** Joined attained and constant branches and used an upper bound from any hypothetical maximizer. Standalone check 13 s. [J5BurrHeld.lean](../../lean/UnivariateML/Family/J5BurrHeld.lean#L27)

```lean
theorem j5_first_classification (hn : 0 < n) {k : ℝ} (hk : 0 < k)
    (y : Fin n → ℝ) :
    ((∃ p ∈ firstDomain, IsMaxOn (firstLik y k) firstDomain p) ↔
      ∃ i j, y i ≠ y j) ∧
    ((∃ i j, y i ≠ y j) → ∃! p, p ∈ firstDomain ∧
      IsMaxOn (firstLik y k) firstDomain p) ∧
    ((∀ i j, y i = y j) → ¬ BddAbove (firstLik y k '' firstDomain))
```

### `UnivariateML.BurrHeld.j5_scale_classification`

**Claims** burr / scale / failure, criterion.

- **Failure** Constants at or below scale give divergence; with all observations at or above scale and some strictly above, Pareto is the unattained supremum.
- **Criterion** Exactly when the sample is nonconstant and at least one observation lies below scale.

An optimizer requires nonconstant data and an observation below scale. Constants at or below scale diverge. At or above scale with a strict exceedance, every finite point loses to Pareto.

**Scope** The data are expressed as log ratios from the held scale. The theorem identifies the Pareto height as a least upper bound.

**Proof work** Split the complement by sign and constancy, using the strict Pareto supremum on the exceedance branch. Standalone check 13 s. [J5BurrHeld.lean](../../lean/UnivariateML/Family/J5BurrHeld.lean#L48)

```lean
theorem j5_scale_classification (hn : 0 < n) (z : Fin n → ℝ) :
    ((∃ p ∈ shapeDomain, IsMaxOn (scaleLik z) shapeDomain p) ↔
      (∃ i j, z i ≠ z j) ∧ (∃ i, z i < 0)) ∧
    (∀ c ≤ 0, (∀ i, z i = c) → ¬ BddAbove (scaleLik z '' shapeDomain)) ∧
    ((∀ i, 0 ≤ z i) → (∃ i, 0 < z i) →
      IsLUB (scaleLik z '' shapeDomain) (paretoValue z) ∧
        ∀ p ∈ shapeDomain, scaleLik z p < paretoValue z)
```

### `UnivariateML.Cauchy.j5_joint_failure`

**Claims** cauchy / all free / failure.

- **Failure** Strict majority gives divergence; exact half outside the balanced two-value case gives a finite unattained collapse.

Collapse at a majority atom diverges. At a half atom with two distinct other values it approaches the global finite supremum, which is unattained.

**Scope** The two distinct observations outside the half atom identify exactly the unbalanced half-mass case of a nonempty sample.

**Proof work** Joined majority divergence and exclusion to the half-mass path, supremum and exclusion. Standalone check 3 s. [J5Cauchy.lean](../../lean/UnivariateML/Family/J5Cauchy.lean#L20)

```lean
theorem j5_joint_failure (x : Fin n → ℝ) :
    (∀ a, n < 2 * multiplicity x a →
      Tendsto (fun s ↦ logLik x a s) (𝓝[>] 0) atTop ∧
      ¬ ∃ p ∈ domain, IsMaxOn (fun p ↦ logLik x p.1 p.2) domain p) ∧
    (∀ a, 2 * multiplicity x a = n →
      (∃ i j, x i ≠ a ∧ x j ≠ a ∧ x i ≠ x j) →
      Tendsto (fun s ↦ logLik x a s) (𝓝[>] 0) (𝓝 (collapseValue x a)) ∧
      sSup ((fun p ↦ logLik x p.1 p.2) '' domain) = collapseValue x a ∧
      ¬ ∃ p ∈ domain, IsMaxOn (fun p ↦ logLik x p.1 p.2) domain p)
```

### `UnivariateML.Cauchy.j5_joint_uniqueness`

**Claims** cauchy / all free / uniqueness.

- **Uniqueness** Unique in strict regime; full semicircle in the balanced two-value case.

Strict half masses give exactly one optimum. The balanced two-level argmax is the open upper semicircle through the levels.

**Scope** The pair is ordered by its lower and upper levels.

**Proof work** Joined the exact singleton test to the semicircle equality. Standalone check 3 s. [J5Cauchy.lean](../../lean/UnivariateML/Family/J5Cauchy.lean#L35)

```lean
theorem j5_joint_uniqueness (hn : 0 < n) (x : Fin n → ℝ) :
    ((∃! p : ℝ × ℝ, p ∈ domain ∧ IsMaxOn (fun w ↦ logLik x w.1 w.2) domain p) ↔
      ∀ a, 2 * multiplicity x a < n) ∧
    (∀ a b : ℝ, a < b → 2 * multiplicity x a = n → (∀ i, x i = a ∨ x i = b) →
      {p ∈ domain | IsMaxOn (fun w ↦ logLik x w.1 w.2) domain p} =
        {p : ℝ × ℝ | a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧
          p.2 ^ 2 = (p.1 - a) * (b - p.1)})
```

### `UnivariateML.Cauchy.j5_heldLocation_classification`

**Claims** cauchy / location / criterion, failure.

- **Criterion** Exactly when fewer than half the observations equal the held location.
- **Failure** At half ties the scale-zero supremum is finite; above half it is unbounded.

Fewer than half the observations at the held location gives attainment. Exactly half gives a finite unattained scale-zero limit, and more than half gives divergence.

**Scope** The supremum clause is on the held-location slice.

**Proof work** Joined scale attainment to collapse, and proved the least upper bound on the held slice from the half bound and limit. Standalone check 3 s. [J5Cauchy.lean](../../lean/UnivariateML/Family/J5Cauchy.lean#L47)

```lean
theorem j5_heldLocation_classification (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) :
    ((∃ s ∈ Ioi (0 : ℝ), IsMaxOn (logLik x m) (Ioi 0) s) ↔
      2 * multiplicity x m < n) ∧
    (2 * multiplicity x m = n →
      Tendsto (logLik x m) (𝓝[>] 0) (𝓝 (collapseValue x m)) ∧
      sSup ((logLik x m) '' Ioi 0) = collapseValue x m ∧
      ¬ ∃ s ∈ Ioi (0 : ℝ), IsMaxOn (logLik x m) (Ioi 0) s) ∧
    (n < 2 * multiplicity x m → Tendsto (logLik x m) (𝓝[>] 0) atTop)
```

### `UnivariateML.Cauchy.j5_heldScale_argmax`

**Claims** cauchy / scale / uniqueness.

- **Uniqueness** Unique for almost every sample on each fixed-count stratum with at least three levels. The maximizing set is computable by a finite cleared-score polynomial root and product comparison. A balanced pair with half-gap h above scale has the midpoint plus or minus sqrt(h^2-scale^2); every other one- or two-level sample has a singleton. Two equally frequent points can give multiple maximizers.

Fixed-count charts with at least three levels have almost-everywhere uniqueness. Finite cleared-score roots and product comparison give the exact set. One- and two-level configurations have a singleton or the reflected pair specified by the threshold.

**Scope** The sample repeats each coordinate by its positive count. The two-maximizer witness uses scale three.

**Proof work** Proved the additive location-independent likelihood transfer at Student df one and applied it to all four clauses of the weighted result. Standalone check 10 s. [J5CauchyScale.lean](../../lean/UnivariateML/Family/J5CauchyScale.lean#L45)

```lean
theorem j5_heldScale_argmax {n : ℕ} (hn : 0 < n) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ logLik (AE7Student.expanded w x) u s) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.expanded w x
      let P := Student2LocationScore.locationNumerator y (s^2)
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m - y i)^2 + s^2)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ logLik y u s) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := AE7Student.expanded w x
      let h := (c - b) / 2
      let k := multiplicity y b
      let l := multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ logLik y u s) univ m
      ((k = l ∧ s^2 < h^2) →
        ∀ m, best m ↔ m = b + h + sqrt (h^2 - s^2) ∨ m = b + h - sqrt (h^2 - s^2)) ∧
      (¬ (k = l ∧ s^2 < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ logLik ![-5, 5] u 3) univ m ↔
      m = 4 ∨ m = -4)
```

### `UnivariateML.DiscreteLaplace.j5_joint_argmax`

**Claims** dlaplace / all free / uniqueness.

- **Uniqueness** All integer medians with the same scale and unique iff the median interval is a singleton.

On nonconstant data the joint maximizing set consists of all integer medians with the same scale. Its cardinality is one exactly when both median endpoints agree.

**Scope** The uniqueness claim concerns attained fits.

**Proof work** Joined exact median membership, common scale and singleton equivalence, using the attainment theorem to exclude constants. Standalone check 4 s. [J5DiscreteLaplace.lean](../../lean/UnivariateML/Family/J5DiscreteLaplace.lean#L16)

```lean
theorem j5_joint_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℤ) :
    let y := fun i ↦ (x i : ℝ)
    let vary := ∃ i j, x i ≠ x j
    (∀ p ∈ domain, IsMaxOn (jointLogLik x) domain p ↔
      vary ∧ (p.1 : ℝ) ∈ Laplace.medianSet y hn ∧ p.2 = scale (deviation x p.1)) ∧
    (∀ μ ν : ℤ, (μ : ℝ) ∈ Laplace.medianSet y hn →
      (ν : ℝ) ∈ Laplace.medianSet y hn → scale (deviation x μ) = scale (deviation x ν)) ∧
    ((∃! p, p ∈ domain ∧ IsMaxOn (jointLogLik x) domain p) ↔
      vary ∧ Laplace.lowerMedian y hn = Laplace.upperMedian y hn)
```

### `UnivariateML.DiscreteWeibull.j5_heldProbability_classification`

**Claims** dweibull / shape1 / criterion, uniqueness.

- **Criterion** With q held, attained iff all counts are zero or some count is at least two.
- **Uniqueness** Free beta unidentified on zeros and otherwise unique when attained.

All zeros leave the shape unidentified. A count of at least two makes the finite fit unique. The remaining positive zero-one samples have no maximizer.

**Scope** The held probability is specified by its unconstrained log-minus-log coordinate.

**Proof work** Used convexity on the held fiber to promote any finite maximizer with positive counts to unique existence. Joined the exact range test to the all-zero ray. Standalone check 12 s. [J5DiscreteWeibull.lean](../../lean/UnivariateML/Family/J5DiscreteWeibull.lean#L23)

```lean
theorem j5_heldProbability_classification (x : Fin n → ℕ) (α : ℝ) :
    ((∃ p ∈ fixedProbability α, IsMaxOn (logLik x) (fixedProbability α) p) ↔
      (∀ i, x i = 0) ∨ ∃ i, 2 ≤ x i) ∧
    ((∀ i, x i = 0) → ∀ p ∈ fixedProbability α,
      IsMaxOn (logLik x) (fixedProbability α) p) ∧
    ((∃ i, 2 ≤ x i) → ∃! p, p ∈ fixedProbability α ∧
      IsMaxOn (logLik x) (fixedProbability α) p)
```

### `UnivariateML.DiscreteWeibull.j5_heldShape_exists_iff`

**Claims** dweibull / shape2 / criterion.

- **Criterion** With beta held, iff at least one observation is positive.

With positive shape held, a finite fit exists exactly when at least one count is positive.

**Scope** A strict increase in the mass of zero excludes every candidate on zeros.

**Proof work** Used the public positive-count fit and directly ruled out an all-zero fit by increasing the point mass at zero. Standalone check 12 s. [J5DiscreteWeibull.lean](../../lean/UnivariateML/Family/J5DiscreteWeibull.lean#L57)

```lean
theorem j5_heldShape_exists_iff (hn : 0 < n) (x : Fin n → ℕ) {β : ℝ} (hβ : 0 < β) :
    (∃ p ∈ fixedShape β, IsMaxOn (logLik x) (fixedShape β) p) ↔ ∃ i, 0 < x i
```

### `UnivariateML.DiscreteWeibull.j5_joint_classification`

**Claims** dweibull / all free / criterion, failure.

- **Criterion** Exactly when count range is at least two.
- **Failure** Constant or two adjacent counts approach an excluded saturated law.

A count range of at least two gives attainment. Constants or adjacent occupied counts instead approach the unattained point mass or fitted two-cell law.

**Scope** The statement includes pointwise convergence of every count mass along a feasible path.

**Proof work** Reused the count-gap split and attained and unattained heights. Proved pointwise convergence of the mass functions by explicit survival limits. Standalone check 12 s. [J5DiscreteWeibull.lean](../../lean/UnivariateML/Family/J5DiscreteWeibull.lean#L186)

```lean
theorem j5_joint_classification (hn : 0 < n) (x : Fin n → ℕ) :
    let M := ∃ p ∈ domain, IsMaxOn (logLik x) domain p
    (M ↔ ∃ i j, x i + 2 ≤ x j) ∧
    (¬ (∃ i j, x i + 2 ≤ x j) →
      ((∃ m, (∀ i, x i = m) ∧ sSup (logLik x '' domain) = 0 ∧
          ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
            ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop (𝓝 (if k = m then 1 else 0))) ∨
        ∃ m, (∀ i, x i = m ∨ x i = m + 1) ∧ (∃ i, x i = m) ∧ (∃ i, x i = m + 1) ∧
          sSup (logLik x '' domain) =
            (∑ i, log (if x i = m + 1 then upperFraction x m else 1 - upperFraction x m)) ∧
          ∃ f : ℝ → ℝ × ℝ, (∀ᶠ b in atTop, f b ∈ domain) ∧
            ∀ k, Tendsto (fun b ↦ mass k (f b)) atTop
              (𝓝 (if k = m then 1 - upperFraction x m
                else if k = m + 1 then upperFraction x m else 0))))
```

### `UnivariateML.DoublePareto.j5_heldRates_argmax`

**Claims** dblpareto / left_rate+right_rate / uniqueness.

- **Uniqueness** All weighted log-data medians at the specified quantile, including possible interval.

The exact weighted sample quantile inequalities describe the full kink argmax, including the interval between levels at exact balance.

**Scope** Observations and the kink are in log coordinates.

**Proof work** Joined the two exact quantile inequalities to the flat-gap equality. Standalone check 31 s. [J5DoublePareto.lean](../../lean/UnivariateML/Family/J5DoublePareto.lean#L22)

```lean
theorem j5_heldRates_argmax (hn : 0 < n) (z : Fin n → ℝ) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) :
    (∀ c, IsMaxOn (fun d ↦ logLik z d a b) univ c ↔
      (a + b) * (countBelow z c : ℝ) ≤ b * n ∧
        b * n ≤ (a + b) * (countAtOrBelow z c : ℝ)) ∧
    (∀ lo hi, lo < hi → lo ∈ range z → hi ∈ range z →
      (∀ i, z i ≤ lo ∨ hi ≤ z i) →
      (a + b) * (countAtOrBelow z lo : ℝ) = b * n →
      {c | IsMaxOn (fun d ↦ logLik z d a b) univ c} = Icc lo hi)
```

### `UnivariateML.DoublePareto.j5_joint_classification`

**Claims** dblpareto / all free / criterion, failure.

- **Criterion** Exactly when an interior knot reaches the envelope of endpoint and knot profile values; constants do not attain.
- **Failure** Nonconstant samples with no winning interior knot select excluded Pareto or power. Constants diverge.

A finite fit exists exactly when an interior knot reaches the profile envelope. Constants diverge. Otherwise a maximizing endpoint gives the unattained Pareto or power limit.

**Scope** An endpoint witness gives the joint least upper bound and the rate path attaining it in the limit.

**Proof work** Excluded constants by unboundedness. Selected a maximal finite knot and used the absence of a winning interior knot to exhibit the endpoint limit. Standalone check 31 s. [J5DoublePareto.lean](../../lean/UnivariateML/Family/J5DoublePareto.lean#L43)

```lean
theorem j5_joint_classification (hn : 0 < n) (z : Fin n → ℝ) :
    let wins := fun j : Fin n ↦ ∀ i, profile z (z i) ≤ profile z (z j)
    let interior := fun j : Fin n ↦ (∃ i, z i < z j) ∧ (∃ i, z j < z i)
    ((∃ p ∈ domain, IsMaxOn (jointLik z) domain p) ↔
      ∃ j, interior j ∧ wins j) ∧
    (∀ c, (∀ i, z i = c) → ∀ M, ∃ p ∈ domain, M < jointLik z p) ∧
    (Nonconstant z → (¬ ∃ j, interior j ∧ wins j) →
      ∃ j, IsLUB (jointLik z '' domain) (profile z (z j)) ∧
        (¬ ∃ p ∈ domain, IsMaxOn (jointLik z) domain p) ∧
        (((∀ i, z j ≤ z i) ∧
          profile z (z j) = log (right z (z j))⁻¹ - 1 ∧
          Tendsto (fun a : ℝ ↦ logLik z (z j) a (right z (z j))⁻¹)
            atTop (𝓝 (profile z (z j)))) ∨
        ((∀ i, z i ≤ z j) ∧
          profile z (z j) = log (left z (z j))⁻¹ - 1 ∧
          Tendsto (fun b : ℝ ↦ logLik z (z j) (left z (z j))⁻¹ b)
            atTop (𝓝 (profile z (z j))))))
```

### `UnivariateML.DoublePareto.j5_heldKink_classification`

**Claims** dblpareto / scale / criterion, failure.

- **Criterion** Exactly when the total deviation is positive on each side whose rate is free.
- **Failure** Two zero deviations give divergence; exactly one zero deviation gives the corresponding finite unattained one-sided face.

Both free rates attain only with positive deviations on both sides. Two zero deviations give divergence, while one zero deviation gives the appropriate strict finite face.

**Scope** The theorem uses the normalized left and right deviations in the two-rate objective.

**Proof work** Joined the two-rate attainment equivalence and the three one-sided or divergent cases. Standalone check 31 s. [J5DoublePareto.lean](../../lean/UnivariateML/Family/J5DoublePareto.lean#L99)

```lean
theorem j5_heldKink_classification {L R : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R) :
    ((∃ p ∈ rates, IsMaxOn (rateLik L R) rates p) ↔ 0 < L ∧ 0 < R) ∧
    (L = 0 → R = 0 → ∀ M, ∃ a b : ℝ, 0 < a ∧ 0 < b ∧ M < objective L R a b) ∧
    (L = 0 → 0 < R →
      (∀ a b : ℝ, 0 < a → 0 < b → objective L R a b < height L R) ∧
      height L R = log R⁻¹ - 1 ∧
      Tendsto (fun a : ℝ ↦ objective L R a R⁻¹) atTop (𝓝 (height L R))) ∧
    (R = 0 → 0 < L →
      (∀ a b : ℝ, 0 < a → 0 < b → objective L R a b < height L R) ∧
      height L R = log L⁻¹ - 1 ∧
      Tendsto (fun b : ℝ ↦ objective L R L⁻¹ b) atTop (𝓝 (height L R)))
```

### `UnivariateML.Fatigue.j5_heldScale_classification`

**Claims** fatigue / beta+mu / criterion, failure, uniqueness.

- **Criterion** Exactly when some strictly positive excess differs from held beta.
- **Failure** At zero residual shape concentration diverges.
- **Uniqueness** Unique.

A positive shifted sample gives a unique shape fit if any excess differs from the held scale. If all excesses equal it, shape collapse diverges.

**Scope** The excesses already incorporate the held threshold.

**Proof work** Used the positive squared-residual test and converted the strict profile comparison into a unique maximizer. The zero branch is excluded by its limit. Standalone check 27 s. [J5Fatigue.lean](../../lean/UnivariateML/Family/J5Fatigue.lean#L21)

```lean
theorem j5_heldScale_classification (hn : 0 < n) {t : Fin n → ℝ}
    (ht : ∀ i, 0 < t i) {b : ℝ} (hb : 0 < b) :
    ((∃ a ∈ Ioi (0 : ℝ), IsMaxOn (fun u ↦ logLik t u b) (Ioi 0) a) ↔
      ∃ i, t i ≠ b) ∧
    ((∃ i, t i ≠ b) → ∃! a, a ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun u ↦ logLik t u b) (Ioi 0) a) ∧
    ((∀ i, t i = b) → Tendsto (fun a ↦ logLik t a b) (𝓝[>] 0) atTop)
```

### `UnivariateML.Fatigue.j5_joint_classification`

**Claims** fatigue / mu / criterion, failure, uniqueness.

- **Criterion** Exactly when the strictly positive shifted sample is nonconstant.
- **Failure** Constant shifted samples collapse.
- **Uniqueness** Unique on nonconstant data.

Nonconstant positive excesses have exactly one joint fit, and constant excesses have an unbounded likelihood as shape tends to zero.

**Scope** The excesses already incorporate the held threshold.

**Proof work** Joined the positive-excess joint fit and its uniqueness to the constant ray. The ray produces a better feasible point than any proposed maximizer. Standalone check 27 s. [J5Fatigue.lean](../../lean/UnivariateML/Family/J5Fatigue.lean#L53)

```lean
theorem j5_joint_classification (hn : 0 < n) {t : Fin n → ℝ}
    (ht : ∀ i, 0 < t i) :
    ((∃ p ∈ domain, IsMaxOn (fun q ↦ logLik t q.2 q.1) domain p) ↔
      ∃ i j, t i ≠ t j) ∧
    ((∃ i j, t i ≠ t j) → ∃! p, p ∈ domain ∧
      IsMaxOn (fun q ↦ logLik t q.2 q.1) domain p) ∧
    (∀ c, (∀ i, t i = c) → Tendsto (fun a ↦ logLik t a c) (𝓝[>] 0) atTop)
```

### `UnivariateML.FoldedNormal.j5_heldScale_classification`

**Claims** foldnorm / sigma / criterion, failure, uniqueness.

- **Criterion** Always for positive held scale.
- **Failure** No failure.
- **Uniqueness** Unique, at zero iff empirical second moment does not exceed held variance.

A held positive scale gives one maximizing nonnegative location. Zero is the optimizer exactly when the second moment does not exceed the held variance.

**Scope** The held scale is expressed as its square.

**Proof work** Combined the two strict comparisons at the second-moment threshold to obtain one maximizer in the full location domain. Standalone check 2 s. [J5FoldedNormal.lean](../../lean/UnivariateML/Family/J5FoldedNormal.lean#L22)

```lean
theorem j5_heldScale_classification (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 ≤ x i) {t : ℝ} (ht : 0 < t) :
    (∃! μ, μ ∈ Ici (0 : ℝ) ∧ IsMaxOn (fun m ↦ logLik x m t) (Ici 0) μ) ∧
    (IsMaxOn (fun m ↦ logLik x m t) (Ici 0) 0 ↔ m₂ x ≤ t)
```

### `UnivariateML.FoldedNormal.j5_heldLocation_exists_iff`

**Claims** foldnorm / mu / criterion.

- **Criterion** Exactly when the residual second moment about held location is positive.

A finite scale maximizer exists exactly at a positive residual second moment about the held location.

**Scope** The free variable is the variance, which is bijective with positive scale.

**Proof work** Combined the scalar fit and zero-residual collapse, using nonnegativity of the empirical squared residual. Standalone check 2 s. [J5FoldedNormal.lean](../../lean/UnivariateML/Family/J5FoldedNormal.lean#L53)

```lean
theorem j5_heldLocation_exists_iff (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    {μ : ℝ} (hμ : 0 ≤ μ) :
    (∃ t ∈ Ioi (0 : ℝ), IsMaxOn (logLik x μ) (Ioi 0) t) ↔ 0 < D x μ
```

### `UnivariateML.Frechet.j5_heldShape_classification`

**Claims** frechet / lambda / failure, criterion.

- **Failure** Negative exponent gives divergence; zero gives an unattained collapse face.
- **Criterion** Exactly when lambda times the number above minimum exceeds the minimum multiplicity.

The count exponent decides attainment, divergence or an unattained finite collapse limit by its sign.

**Scope** The observation coordinates are gaps from an attained sample minimum.

**Proof work** Joined the three signs and used strict loss at every finite point at the equality face. Standalone check 2 s. [J5Frechet.lean](../../lean/UnivariateML/Family/J5Frechet.lean#L21)

```lean
theorem j5_heldShape_classification (hn : 0 < n) {g : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ g i) (hz : ∃ i, g i = 0) {lam : ℝ} (hl : 0 < lam) :
    ((∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik g lam q.1 q.2) domain p) ↔
      0 < collapseExponent g lam) ∧
    (collapseExponent g lam < 0 →
      Tendsto (profile g lam) (𝓝[>] 0) atTop ∧
      ∀ B : ℝ, ∃ p ∈ domain, B < logLik g lam p.1 p.2) ∧
    (collapseExponent g lam = 0 →
      Tendsto (profile g lam) (𝓝[>] 0) (𝓝 (collapseValue g lam)) ∧
      IsLUB ((fun p : ℝ × ℝ ↦ logLik g lam p.1 p.2) '' domain) (collapseValue g lam) ∧
      ∀ p ∈ domain, logLik g lam p.1 p.2 < collapseValue g lam)
```

### `UnivariateML.GEV.j5_fixedShape_classification`

**Claims** gev / xi / criterion, failure, uniqueness.

- **Criterion** For nonconstant samples, held xi from −1 to zero always attains. For positive xi, attainment iff (n−k)/xi>k. Constant data or xi below −1 do not attain.
- **Failure** At positive held shape, a negative collapse exponent gives divergence and equality gives finite nonattainment. Constants and held xi below −1 give divergence.
- **Uniqueness** A singleton in every attained branch.

A nonconstant sample has a singleton fit from shape minus one through zero, and at positive shape exactly when the minimum-count test is strict. Constants and shapes below minus one diverge. Positive-shape collapse at exponent zero gives finite nonattainment.

**Scope** The positive count test is multiplied by the positive shape.

**Proof work** Chose attained sample extrema and joined the exact nonconstant criterion and uniqueness to constant, negative-endpoint and positive-collapse failures. Standalone check 2 s. [J5GEV.lean](../../lean/UnivariateML/Family/J5GEV.lean#L22)

```lean
theorem j5_fixedShape_classification (hn : 0 < n) (x : Fin n → ℝ) (xi : ℝ) :
    ∃ m, (∀ i, m ≤ x i) ∧ (∃ i, x i = m) ∧
      ((∃ p, IsMLE x xi p) ↔ LocationScale.Nonconstant x ∧ -1 ≤ xi ∧
        (0 < xi → xi * Frechet.minimumCount (lowerGaps x m) <
          n - Frechet.minimumCount (lowerGaps x m))) ∧
      (∀ p q, IsMLE x xi p → IsMLE x xi q → p = q) ∧
      ((¬ LocationScale.Nonconstant x ∨ xi < -1) →
        ¬ BddAbove (logLik x xi '' domain x xi)) ∧
      (0 < xi → Frechet.collapseExponent (lowerGaps x m) xi⁻¹ < 0 →
        ¬ BddAbove (logLik x xi '' domain x xi)) ∧
      (0 < xi → Frechet.collapseExponent (lowerGaps x m) xi⁻¹ = 0 →
        let A := n * (log (1 + xi⁻¹) - 1) - (1 + xi⁻¹) * ∑ i, log (x i - m)
        IsLUB (logLik x xi '' domain x xi) A ∧ ∀ p ∈ domain x xi, logLik x xi p < A)
```

### `UnivariateML.Gamma.j5_joint_exists_iff`

**Claims** gamma / all free / criterion.

- **Criterion** Exactly nonconstant positive samples.

A positive sample has a finite joint fit exactly when it is nonconstant.

**Scope** The maximization is over positive shape and rate.

**Proof work** Joined the unique fit on nonconstant data to the public constant nonattainment theorem. Standalone check 14 s. [J5Gamma.lean](../../lean/UnivariateML/Family/J5Gamma.lean#L17)

```lean
theorem j5_joint_exists_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.Ged.j5_heldLocation_classification`

**Claims** ged / mean+nu / criterion, uniqueness, failure.

- **Criterion** Exactly when residuals are not all zero.
- **Uniqueness** Unique.
- **Failure** All residuals zero give unbounded scale collapse.

A nonzero residual is necessary and sufficient for a unique scale maximizer. Otherwise scale collapse makes the likelihood unbounded.

**Scope** All positive held shapes are included.

**Proof work** Joined conditional best-scale existence and uniqueness to the all-zero-residual collapse path. Standalone check 7 s. [J5Ged.lean](../../lean/UnivariateML/Family/J5Ged.lean#L21)

```lean
theorem j5_heldLocation_classification {ν : ℝ} (hν : 0 < ν) (hn : 0 < n)
    (x : Fin n → ℝ) (μ : ℝ) :
    ((∃ σ ∈ Ioi (0 : ℝ), IsMaxOn (fun s ↦ logLik ν x (μ, s)) (Ioi 0) σ) ↔
      ∃ i, x i ≠ μ) ∧
    ((∃ i, x i ≠ μ) → ∃! σ, σ ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun s ↦ logLik ν x (μ, s)) (Ioi 0) σ) ∧
    ((∀ i, x i = μ) → Tendsto (fun σ ↦ logLik ν x (μ, σ)) (𝓝[>] 0) atTop)
```

### `UnivariateML.Ged.j5_heldShape_exists_iff`

**Claims** ged / nu / criterion.

- **Criterion** Exactly for nonconstant data at positive held shape on the fitted domain.

With any positive held shape, joint location and scale attain exactly for nonconstant data.

**Scope** Subunit shape is included by using the best knot and its profiled scale.

**Proof work** Used the existing at-least-one theorem and turned the subunit knot rule into nonempty argmax by choosing a finite minimizing knot. Standalone check 7 s. [J5Ged.lean](../../lean/UnivariateML/Family/J5Ged.lean#L45)

```lean
theorem j5_heldShape_exists_iff {ν : ℝ} (hν : 0 < ν) (hn : 0 < n)
    (x : Fin n → ℝ) :
    (jointMaximizers ν x).Nonempty ↔ LocationScale.Nonconstant x
```

### `UnivariateML.Gompertz.j5_heldHazard_classification`

**Claims** gompertz / a / criterion, failure, uniqueness.

- **Criterion** With positive sum, iff sum x exceeds held a times sum of squares divided by two; zeros always attain.
- **Failure** With positive sum and a nonpositive score at b=0, the supremum is at b=0.
- **Uniqueness** Unique on the positive-sum attained branch; the zero sample has every b as a maximizer.

All-zero data give the whole positive rate ray. Positive-sum data give one fit at positive boundary score and the unattained exponential limit otherwise.

**Scope** The boundary score is stated as the exact sum versus squared-sum inequality.

**Proof work** Joined the positive-score singleton, flat zero sample and finite boundary limit, proving exclusion from the strict face comparison. Standalone check 5 s. [J5Gompertz.lean](../../lean/UnivariateML/Family/J5Gompertz.lean#L29)

```lean
theorem j5_heldHazard_classification (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    {a : ℝ} (ha : 0 < a) :
    ((∃ b ∈ Ioi (0 : ℝ), IsMaxOn (logLik x a) (Ioi 0) b) ↔
      (∀ i, x i = 0) ∨ a * squareSum x / 2 < sampleSum x) ∧
    ((∀ i, x i = 0) → ∀ b ∈ Ioi (0 : ℝ), IsMaxOn (logLik x a) (Ioi 0) b) ∧
    (0 < sampleSum x → a * squareSum x / 2 < sampleSum x →
      ∃! b, b ∈ Ioi (0 : ℝ) ∧ IsMaxOn (logLik x a) (Ioi 0) b) ∧
    (0 < sampleSum x → sampleSum x ≤ a * squareSum x / 2 →
      Tendsto (logLik x a) (𝓝[>] 0) (𝓝 (logLik x a 0)) ∧
      (∀ b > 0, logLik x a b < logLik x a 0) ∧
      sSup (logLik x a '' Ioi 0) = logLik x a 0)
```

### `UnivariateML.Gompertz.j5_heldRate_exists_iff`

**Claims** gompertz / b / criterion.

- **Criterion** Exactly when sample sum is positive.

At positive held rate a finite hazard fit exists exactly when the sample sum is positive.

**Scope** Nonnegative observations with zero sum exhaust the excluded branch.

**Proof work** Joined positive-sum existence to the all-zero divergence exclusion. Standalone check 5 s. [J5Gompertz.lean](../../lean/UnivariateML/Family/J5Gompertz.lean#L62)

```lean
theorem j5_heldRate_exists_iff (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    {b : ℝ} (_hb : 0 < b) :
    (∃ a ∈ Ioi (0 : ℝ), IsMaxOn (fun u ↦ logLik x u b) (Ioi 0) a) ↔
      0 < sampleSum x
```

### `UnivariateML.Gompertz.j5_joint_classification`

**Claims** gompertz / all free / failure, criterion, uniqueness.

- **Failure** Nonconstant data failing the criterion select the exponential face; constant data diverge.
- **Criterion** Exactly for nonconstant nonnegative data with second moment below twice mean squared.
- **Uniqueness** Unique when attained.

Joint attainment requires nonconstant data and a second moment below twice the squared mean. The fit is then unique. Nonconstant failures approach the exponential face, and constants diverge.

**Scope** The moment test is cleared of the common sample-size denominators.

**Proof work** Joined the nonconstant criterion and unique fit to the strict exponential supremum and constant divergence. Standalone check 5 s. [J5Gompertz.lean](../../lean/UnivariateML/Family/J5Gompertz.lean#L80)

```lean
theorem j5_joint_classification (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) :
    let vary := ∃ i j, x i ≠ x j
    let wins := (n : ℝ) * squareSum x < 2 * sampleSum x ^ 2
    ((∃ p ∈ domain, IsMaxOn (joint x) domain p) ↔ vary ∧ wins) ∧
    (vary ∧ wins → ∃! p, p ∈ domain ∧ IsMaxOn (joint x) domain p) ∧
    (¬ vary → ¬ BddAbove (joint x '' domain)) ∧
    (vary → ¬ wins →
      Tendsto (fun b ↦ joint x (b, hazard x b)) (𝓝[>] 0)
        (𝓝 (logLik x (n / sampleSum x) 0)) ∧
      (∀ p ∈ domain, joint x p < logLik x (n / sampleSum x) 0) ∧
      sSup (joint x '' domain) = logLik x (n / sampleSum x) 0)
```
