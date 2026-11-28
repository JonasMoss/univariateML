# Finite stationary lists for the all-free gamma criteria

TASK-560 proves the three all-free atlas criteria. The joined theorems cover every nonempty positive sample, including singletons, repeated observations, and ties at an excluded face height. A level with zero count contributes no index to the sample `Fin n → ℝ`. The theorems choose their sample extrema internally.

| Atlas target | Result and proof effort |
| --- | --- |
| `trgamma / all free / criterion` | **Proved.** The complete list of positive stationary powers is finite. Attainment is equivalent to a fitted entry reaching the larger of the lognormal and power heights. Constants are unbounded. The main work was the normal-end expansion through degree six, the analytic scalar comparison, and the compact zero-set argument. [Written proof](2026-11-25-trgamma-math-report.md#signed-exteriors-and-finite-root-count) |
| `invtrgamma / all free / criterion` | **Proved.** Reciprocity transfers the entire stationary list through scale inversion and the data-only Jacobian. The joined result replaces the power height with the Pareto height and includes constant divergence. [Written proof](2026-11-25-trgamma-math-report.md#existence-on-all-eight-masks) |
| `gengamma / all free / criterion` | **Proved.** The two scalar lists give exactly the nonzero-shape stationary points in Prentice coordinates. The maximum over those points and the fitted lognormal seam must reach both the power and Pareto heights. Constants are unbounded. The chart proof uses both smooth coordinate maps and recovers the fitted nuisance parameters from the zero rate and shape scores. [Written proof](2026-11-27-crit-open-math-report.md#gengamma-held-all-free) |

## Proof and scope

For transformed gamma, write \(K(t)\) for the log mean exponential of the centered log observations and \(w=tK'(t)>0\). The shape equation is \(f(k)=K(t)\), where \(f(k)=\log k-\psi(k)\). At fixed fitted nuisance parameters the power derivative is \(1/t-kK'(t)\). The score vanishes exactly when \(K(t)-f(1/w)=0\), so the zero count uses the analyticity of the scalar comparison on all positive powers. Holomorphy of Gamma on the right half-plane gives real analyticity of the shape score gap.

The digamma recurrence gives the closed enclosure
\[
w/2+w^2/12-w^4/120\le f(1/w)\le w/2+w^2/12
\]
by comparing one-step increments and taking the limit along positive integer shifts. This supplies the written remainder estimate in the form needed by the Taylor argument. With unstandardized centered log moments \(m_j\), the first surviving terms in the comparison are \(-m_3t^3/12\), \((m_2^2-m_4)t^4/24\), and \(m_2^3t^6/90\) in the three respective cases. Equality \(m_4=m_2^2\) forces every centered log square to equal \(m_2\). Centering then gives \(m_5=0\) and \(m_6=m_2^3\), closing the balanced two-level case. The remainder from the digamma enclosure enters at order eight. The large-power sign already proved in GT3 excludes the other exterior and supplies a nonzero value of the analytic comparison. Isolated zeros and compactness give finiteness, including degenerate roots. [GT3 report](2026-11-28-lean-gbtree3-report.md)

The criteria use mean log likelihoods in the original observation units. The written standardized or oriented-log heights differ by data-only additive constants, so the weak height comparisons agree. The finite sets in the scalar theorems list powers with unique fitted nuisance coefficients. The generalized-gamma theorem lists parameter triples and inserts the fitted zero-shape normal point. The three results agree with the cited atlas claims, and all three targets are closed.

## Validation

All six individual Lean file checks passed on the workstation. The final `lake build` with temporary imports passed with **9,060 jobs**. After the final whitespace cleanup, the generalized-gamma file check and the aggregate build passed again. Every Lean invocation used the workstation single-slot wrapper, `nice -n 10`, and `LEAN_NUM_THREADS=1`. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed.

The atlas checker passed. The fragment contains eight public family theorem rows with coverage blank for independent review. The new proof files contain no admitted results. [Atlas fragment](../existence-atlas/lean-map.d/lean-gamma4.csv)

## Public Lean statements

### `GG4FiniteZeros.finite_on_compact`

A real-analytic function with a nonzero value on a preconnected domain has finitely many zeros on every compact subset. Supporting lemma for the finite root count. [Lean source](../../lean/UnivariateML/Generic/GG4FiniteZeros.lean#L19)

```lean
theorem finite_on_compact {f : ℝ → ℝ} {U K : Set ℝ}
    (ha : AnalyticOnNhd ℝ f U) (hc : IsPreconnected U)
    (hK : IsCompact K) (hKU : K ⊆ U) (hn : ∃ x ∈ U, f x ≠ 0) :
    {x ∈ K | f x = 0}.Finite
```

### `GG4NormalEnd.E_hasDeriv`

Differentiation of a finite exponential moment advances the moment order by one. Supporting lemma for the finite root count. [Lean source](../../lean/UnivariateML/Generic/GG4NormalEnd.lean#L35)

```lean
theorem E_hasDeriv (u : Fin n → ℝ) (j : ℕ) (t : ℝ) :
    HasDerivAt (E u j) (E u (j + 1) t) t
```

### `GG4NormalEnd.eventually_comparison_ne`

The scalar comparison has a root-free collar at zero for every nonzero centered sample. Supporting lemma for the finite root count. [Lean source](../../lean/UnivariateML/Generic/GG4NormalEnd.lean#L164)

```lean
theorem eventually_comparison_ne (hn : 0 < n) {u : Fin n → ℝ}
    (hc : Gamma.avg u = 0) (hne : ∃ i, u i ≠ 0) :
    ∀ᶠ t : ℝ in 𝓝[>] 0,
      0 < t * E u 1 t / E u 0 t →
      log (E u 0 t) - Gamma.scoreGap (t * E u 1 t / E u 0 t)⁻¹ ≠ 0
```

### `GG4ScoreGap.analyticAt_gap`

The log-shape minus digamma score gap is real analytic at positive shapes. Supporting lemma for the finite root count. [Lean source](../../lean/UnivariateML/Generic/GG4ScoreGap.lean#L39)

```lean
theorem analyticAt_gap {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ Gamma.scoreGap k
```

### `GG4ScoreGap.gap_bounds`

The reciprocal-shape quadratic approximates the score gap with a one-sided fourth-order error. Supporting lemma for the finite root count. [Lean source](../../lean/UnivariateML/Generic/GG4ScoreGap.lean#L132)

```lean
theorem gap_bounds {k : ℝ} (hk : 0 < k) :
    k⁻¹ / 2 + (k⁻¹)^2 / 12 - (k⁻¹)^4 / 120 ≤ Gamma.scoreGap k ∧
    Gamma.scoreGap k ≤ k⁻¹ / 2 + (k⁻¹)^2 / 12
```

### `GG4GeneralizedGamma.finite_signed_candidates`

The union of the two signed lists of fitted stationary points is finite. Supports the `gengamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4GeneralizedGamma.lean#L49)

```lean
theorem finite_signed_candidates (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    (SignedCandidates x).Finite
```

### `GG4GeneralizedGamma.signed_stationary_iff`

The signed lists consist exactly of the nonzero-shape zeros of the Fréchet derivative in the Prentice domain. Supports the `gengamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4GeneralizedGamma.lean#L437)

```lean
theorem signed_stationary_iff (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j) (q : ℝ × ℝ × ℝ) :
    q ∈ SignedCandidates x ↔ q ∈ GenGammaTwoPoint.domain ∧ q.2.2 ≠ 0 ∧
      HasFDerivAt (𝕜 := ℝ) (GenGammaTwoPoint.sampleLogLik x) 0 q
```

### `GG4GeneralizedGamma.all_free_criterion`

A finite MLE exists exactly when the fitted lognormal seam or an entry of the complete signed lists reaches both fitted power and Pareto heights. Constant samples have unbounded likelihood. Supports the `gengamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4GeneralizedGamma.lean#L460)

```lean
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ lo hi : Fin n, (∀ i, x lo ≤ x i) ∧ (∀ i, x i ≤ x hi) ∧
      let F := GenGammaTwoPoint.sampleLogLik x
      let μ := Gamma.avgLog x
      let V := Gamma.avg (fun i ↦ (log (x i) - μ) ^ 2)
      let P := log (log (x hi) - μ)⁻¹ - μ - 1
      let R := log (μ - log (x lo))⁻¹ - μ - 1
      ((∀ i j, x i = x j) → ∀ C : ℝ, ∃ p ∈ GenGammaTwoPoint.domain, C < F p) ∧
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset (ℝ × ℝ × ℝ), (∀ p, p ∈ S ↔ p ∈ SignedCandidates x) ∧
          ((∃ p ∈ GenGammaTwoPoint.domain, IsMaxOn F GenGammaTwoPoint.domain p) ↔
            ∃ p ∈ insert (μ, sqrt V, 0) S, max P R ≤ F p))
```

### `GG4InverseTransformedGamma.stationary_iff_reciprocal`

Reciprocity preserves stationary powers and reciprocates their conditional scales. Supports the `invtrgamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4InverseTransformedGamma.lean#L28)

```lean
theorem stationary_iff_reciprocal (x : Fin n → ℝ) (p : ℝ) :
    Stationary x p ↔ GG4TransformedGamma.Stationary (InverseTransformedGamma.reciprocal x) p
```

### `GG4InverseTransformedGamma.finite_stationary`

The conditionally fitted inverse stationary powers form a finite set for every positive nonconstant sample. Supports the `invtrgamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4InverseTransformedGamma.lean#L48)

```lean
theorem finite_stationary (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    {p | Stationary x p}.Finite
```

### `GG4InverseTransformedGamma.all_free_criterion`

A finite MLE exists exactly when an entry of the complete stationary list reaches the larger of the fitted lognormal and Pareto heights. Constant samples have unbounded likelihood. Supports the `invtrgamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4InverseTransformedGamma.lean#L61)

```lean
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ j : Fin n, (∀ i, x j ≤ x i) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
                InverseTransformedGamma.logLik x k t a) ∧
              max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a)
```

### `GG4TransformedGamma.finite_stationary`

The conditionally fitted stationary powers form a finite set for every positive nonconstant sample. Supports the `trgamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4TransformedGamma.lean#L314)

```lean
theorem finite_stationary (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    {p | Stationary x p}.Finite
```

### `GG4TransformedGamma.all_free_criterion`

A finite MLE exists exactly when an entry of the complete stationary list reaches the larger of the fitted lognormal and power heights. Constant samples have unbounded likelihood. Supports the `trgamma` all-free criterion. [Lean source](../../lean/UnivariateML/Family/GG4TransformedGamma.lean#L322)

```lean
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ j : Fin n, (∀ i, log (x i) ≤ log (x j)) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, TransformedGamma.logLik x k' t a' ≤
                TransformedGamma.logLik x k t a) ∧
              max N P ≤ TransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a)
```

