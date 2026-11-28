# GB2-tree descendants in Lean

TASK-544 proves the held-threshold Feller–Pareto criterion and failure claims when either beta shape is held. It also proves joint escape classifications for the three all-free gamma cases. The all-free gamma criteria are exact stationary-height comparisons, including equality with a boundary height. Their finite stationary-list assertions remain open. The threshold-only Feller–Pareto results establish the exponential cutoff optimization and several large-power escape branches.

**Dossier and atlas discrepancy.** The Feller–Pareto dossier still says the joint existence criterion with threshold held is unestablished. The written atlas gives the criterion in terms of stationary components and the exterior envelope. The Lean results below establish specific parts of that criterion. [Dossier](../../../univariateML-cpp/include/cppunivariate/distributions/fpareto/README.md#details) · [Written threshold-only criterion](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min)

## Results and proof effort by target

| Family and hold mask | Question | Result and effort |
| --- | --- | --- |
| Feller–Pareto `min+shape1` | Criterion | **Proved.** Subtract the threshold, take logs, and reflect to carry the GB2C held-upper comparison. The chart includes the optimized inverse transformed-gamma and upper-cutoff power heights, all ties at the maximum excess, and divergence on constants. |
| Feller–Pareto `min+shape1` | Failure | **Proved.** Transport the joined GB2C positive-superlevel classification and both realizing paths through reflection of log excesses. A single contact factor applies to every copy of the cutoff. The constant branch includes divergence and concentration in the oriented log coordinate. |
| Feller–Pareto `min+shape3` | Criterion | **Proved.** Transfer the GB2C held-lower stationary comparison on log excesses. The fitted transformed-gamma and lower-cutoff Pareto heights enter with weak inequalities and the constant branch is unbounded. |
| Feller–Pareto `min+shape3` | Failure | **Proved.** Apply held-lower joint exhaustion on positive excesses. The theorem transfers the finite, transformed-gamma, and lower-cutoff alternatives, realizing paths, repeated contacts, and constant concentration. |
| Feller–Pareto `min` | Criterion | **Open.** Showed that the two mean deviations are affine between adjacent sample log excesses and that their square roots therefore minimize at a sample knot. The argument includes both one-sided extremes and tied knots. The criterion still needs a joint upper envelope over all the faces, its greatest fitted height, and a finiteness argument for the stationary components. The written discussion uses tame stationary components in the GB2 chart. This pass does not formalize gamma definability or a substitute finiteness argument. |
| Feller–Pareto `min` | Failure | **Open.** Verified constant divergence, realization and convergence for two positive finite rates, exclusion of two infinite rates, and the support condition with one infinite rate. The last two proofs bound every observed modal loss by the nonconstant superlevel peak estimate and use the reciprocal slope at a positive distance. At bounded power, the uniform modal-curvature comparison still needs to be turned into upper and positive lower bounds on curvature and then into normalized normal and gamma traces. In the one-infinite-rate case the support result still needs normalized off-contact convergence, a common contact trace, and closure of the full-contact comparison. |
| Transformed gamma `all free` | Criterion | **Open at the finite-list scope.** Established the iff using a zero power derivative at fitted nuisance coefficients and the two fitted face heights. At large power, a digamma recurrence bound and the Jensen-gap lower bound force the fitted shape below the reciprocal scaled log gap. The resulting strict power score excludes all stationary candidates in that collar. The normal-end Taylor comparison remains, including the fourth-order zero-skew case and the balanced sixth-order case. A real-analytic inverse-score argument and compact zero-set proof are also needed to count the roots. |
| Transformed gamma `all free` | Failure | **Proved.** Restricted the generalized-gamma exhaustion to the positive signed chart. The finite-parameter alternative extends continuously to the excluded lognormal seam. The infinite-shape alternative can only be the supported upper-cutoff power trace. Both are reachable and constants collapse. The separate power-coordinate theorem gives uniform bounds by the fitted face heights. |
| Inverse transformed gamma `all free` | Criterion | **Open at the finite-list scope.** Applied the reciprocal likelihood identity and the earlier witness criterion, then imposed the zero power derivative at fitted nuisance coefficients. The strict large-power argument transfers on reciprocated observations. The normal-end score expansion, analytic profile, and finite zero set remain to be formalized as in transformed gamma. |
| Inverse transformed gamma `all free` | Failure | **Proved.** Identified the negative signed chart with the reciprocal objective. This leaves the excluded lognormal limit and the supported lower-cutoff Pareto trace. The joined theorem includes constant collapse and paths attaining the full contact height. The power-coordinate bounds compare against the fitted lognormal and Pareto heights. |
| Generalized gamma `all free` | Criterion | **Open at the finite-list scope.** Proved an iff with the fitted lognormal seam or an actual nonzero-shape stationary point reaching both fitted endpoint heights. The proof identifies both signed likelihoods, imports their exact witness comparisons, and combines their maxima with the included normal seam. It allows equality at either or both endpoints. It still needs identification with the finite signed scalar lists and their finite cardinality, which depends on the transformed-gamma root argument. |
| Generalized gamma `all free` | Failure | **Proved.** On bounded signed-shape strips a sample gap gives a uniform positive lower scale bound and a bounded mode, including at the normal seam. At small gamma shape, the normalized peak and the linear lower loss confine the effective rate and mode. An unsupported residual forces a divergent exponential penalty. At a supported contact a common nonnegative penalty survives after subsequence extraction, and fixing the mode at the cutoff makes that penalty zero. Constants diverge by scale collapse for every fixed signed shape. |

[Held-threshold Feller–Pareto proofs](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min) · [Transformed-gamma criterion and root count](2026-11-25-trgamma-math-report.md#signed-exteriors-and-finite-root-count) · [Generalized-gamma criterion and failure](2026-11-27-crit-open-math-report.md#gengamma-held-all-free)

## Scope

Each sample is a nonempty finite multiset represented by `Fin n → ℝ`. A level with zero count contributes no index, and repeated levels contribute one index per occurrence. The statements allow any number of observations at a cutoff and do not require strict height separation. The Feller–Pareto threshold regimes use strictly positive excesses. The translation preserves support, and the log-excess objective differs from the physical objective by a sample-only Jacobian. The shape1 orientation negates log excesses, so upper support contacts in physical coordinates are lower contacts in the oriented chart.

`GB2CJoined.HeldFailure` combines the constant divergence and integrated tail bounds with the nonconstant joint classification and realizing paths. `GT3GeneralizedGamma.OrientedFailure` combines constant collapse, convergence in the finite signed chart or to its normal seam, the supported one-sided escape, and full-height realizing paths. Positive orientation produces power and negative orientation produces Pareto. The escape comparisons concern sample log likelihoods. The new results make no claim about the number of finite global maximizers.

## Validation

All three individual Lean checks passed on the workstation. The aggregate build with temporary imports passed with **8,902 jobs**. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed. Every Lean command used the single-slot wrapper, `nice -n 10`, and `LEAN_NUM_THREADS=1`. The atlas checker passed. The 25 family theorem rows have empty coverage fields for independent review. The new modules contain no admitted proofs. [Atlas fragment](../existence-atlas/lean-map.d/lean-gbtree3.csv)

## Public Lean statements

### `GT3FellerPareto`

#### `likelihood_chart`

`fpareto / min` · Coordinate chart. The physical likelihood is the log-excess likelihood with its sample Jacobian. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L44)

```lean
theorem likelihood_chart {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (v a p q : ℝ) :
    ShapeFacesFellerPareto.logLikelihood x threshold a (exp v) (p, q) +
        ∑ i, log (x i - threshold) =
      ∑ i, GBTGB2.logDensity v a p q (log (x i - threshold))
```

#### `shape1_criterion`

`fpareto / min+shape1` · Criterion. A finite stationary value reaching both optimized faces is equivalent to attainment. Constant excesses are unbounded. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L54)

```lean
theorem shape1_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {q : ℝ}
    (hq : 0 < q) :
    let y := fun i ↦ log (x i - threshold)
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y i ≤ y j) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y' q b t ≤ gammaFace y' q a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (y j - Gamma.avg y) ≤ F z ∧ gammaFace y' q a m ≤ F z))
```

#### `shape1_failure`

`fpareto / min+shape1` · Failure. Joint limits on positive likelihood superlevels give the inverse transformed-gamma and upper-cutoff power faces. Constant excesses concentrate. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L70)

```lean
theorem shape1_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {q : ℝ} (hq : 0 < q) :
    GB2CJoined.HeldFailure (fun i ↦ -(log (x i - threshold))) q
```

#### `shape3_criterion`

`fpareto / min+shape3` · Criterion. A finite stationary value reaching both optimized faces is equivalent to attainment. Constant excesses are unbounded. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L76)

```lean
theorem shape3_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {p : ℝ}
    (hp : 0 < p) :
    let y := fun i ↦ log (x i - threshold)
    let F := heldObjective y p
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y j ≤ y i) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (Gamma.avg y - y j) ≤ F z ∧ gammaFace y p a m ≤ F z))
```

#### `shape3_failure`

`fpareto / min+shape3` · Failure. Joint limits on positive likelihood superlevels give the transformed-gamma and lower-cutoff Pareto faces. Constant excesses concentrate. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L91)

```lean
theorem shape3_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (_hx : ∀ i, threshold < x i) {p : ℝ} (hp : 0 < p) :
    GB2CJoined.HeldFailure (fun i ↦ log (x i - threshold)) p
```

#### `min_exponential_cost_at_observation`

`fpareto / min` · Criterion, exponential face optimization. The square-root cost for optimized exponential faces on logs reaches its minimum at a sample log excess. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L227)

```lean
theorem min_exponential_cost_at_observation {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (_hx : ∀ i, threshold < x i) :
    let y := fun i ↦ log (x i - threshold)
    let C := fun m ↦ sqrt ((∑ i, max (m - y i) 0) / n) +
      sqrt ((∑ i, max (y i - m) 0) / n)
    ∃ j, ∀ m, C (y j) ≤ C m
```

#### `min_constant_and_two_rates`

`fpareto / min` · Failure, constant and two-finite-rate paths. Constant excesses diverge at fixed beta shapes. All two-positive-rate asymmetric-Laplace log traces are reachable. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L246)

```lean
theorem min_constant_and_two_rates {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) :
    let L := ShapeFacesFellerPareto.logLikelihood x threshold
    let y := fun i ↦ log (x i - threshold)
    ((∀ i j, x i = x j) → ∀ i p q,
      Tendsto (fun a : ℝ ↦ L a (x i - threshold) (p, q)) atTop atTop) ∧
    (∀ A > 0, ∀ D > 0, ∀ μ : ℝ,
      Tendsto (fun a : ℝ ↦ L a (exp μ) (A / a, D / a)) atTop
        (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (μ - y i) 0 -
          D * max (y i - μ) 0 - y i))))
```

#### `min_no_two_infinite_rates`

`fpareto / min` · Failure, double-infinite-rate exclusion. The two log-tail rates cannot both diverge at large power on a nonconstant likelihood superlevel. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L413)

```lean
theorem min_no_two_infinite_rates {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j)
    (c : ℝ) {a p q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hA : Tendsto (fun j ↦ a j * p j) atTop atTop)
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop) :
    ¬ ∀ j, c ≤ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j) / n
```

#### `min_one_infinite_support`

`fpareto / min` · Failure, supported one-sided cutoffs. When one log-tail rate diverges, every log excess must be on the surviving side of the limiting mode. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L501)

```lean
theorem min_one_infinite_support {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (threshold : ℝ) (hx : ∀ i, threshold < x i) (hne : ∃ i j, x i ≠ x j)
    (c : ℝ) {a p q v : ℕ → ℝ} {m : ℝ} (ha : Tendsto a atTop atTop)
    (hp : ∀ j, 0 < p j) (hq : ∀ j, 0 < q j)
    (hm : Tendsto (fun j ↦ v j + log (p j / q j) / a j) atTop (𝓝 m))
    (hL : ∀ j, c ≤ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j) / n) :
    ((∃ A > 0, Tendsto (fun j ↦ a j * p j) atTop (𝓝 A)) →
        Tendsto (fun j ↦ a j * q j) atTop atTop → ∀ i, log (x i - threshold) ≤ m) ∧
    ((∃ D > 0, Tendsto (fun j ↦ a j * q j) atTop (𝓝 D)) →
        Tendsto (fun j ↦ a j * p j) atTop atTop → ∀ i, m ≤ log (x i - threshold))
```

#### `min_two_finite_rates_trace`

`fpareto / min` · Failure, two-finite-rate trace. Two convergent positive rates and a convergent mode give the asymmetric-Laplace trace, including all contacts. [Lean source](../../lean/UnivariateML/Family/GT3FellerPareto.lean#L535)

```lean
theorem min_two_finite_rates_trace {n : ℕ} {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) {a p q v : ℕ → ℝ} {A D m : ℝ}
    (hA : 0 < A) (hD : 0 < D) (ha : Tendsto a atTop atTop)
    (hp : Tendsto (fun j ↦ a j * p j) atTop (𝓝 A))
    (hq : Tendsto (fun j ↦ a j * q j) atTop (𝓝 D))
    (hm : Tendsto (fun j ↦ v j + log (p j / q j) / a j) atTop (𝓝 m)) :
    let y := fun i ↦ log (x i - threshold)
    Tendsto (fun j ↦ ShapeFacesFellerPareto.logLikelihood x threshold
      (a j) (exp (v j)) (p j, q j)) atTop
      (𝓝 (∑ i, (log (A * D / (A + D)) - A * max (m - y i) 0 -
        D * max (y i - m) 0 - y i)))
```

### `GT3TransformedGamma`

#### `criterion`

`trgamma / all free` · Criterion without a stationary root count. Attainment is equivalent to a stationary witness with fitted nuisance coefficients reaching both fitted faces. Constant samples diverge. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L60)

```lean
theorem criterion (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (j : Fin n) (hj : ∀ i, log (x i) ≤ log (x j)) :
    let V := UnivariateML.Gamma.avg (fun i ↦ (log (x i) - UnivariateML.Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - UnivariateML.Gamma.avgLog x
    let P := log (log (x j) - UnivariateML.Gamma.avgLog x)⁻¹ -
      UnivariateML.Gamma.avgLog x - 1
    ((∃ i j, x i ≠ x j) →
      ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ↔
        ∃ k > 0, ∃ t > 0, ∃ a > 0,
          (∀ k' > 0, ∀ a' > 0, TransformedGamma.logLik x k' t a' ≤
              TransformedGamma.logLik x k t a) ∧
          HasDerivAt (fun p ↦ TransformedGamma.logLik x k p a) 0 t ∧
          max N P ≤ TransformedGamma.logLik x k t a)) ∧
    ((∀ i j, x i = x j) →
      ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < TransformedGamma.logLik x k t a)
```

#### `inverse_criterion`

`invtrgamma / all free` · Criterion without a stationary root count. Reciprocity gives an attainment iff for stationary witnesses reaching the fitted lognormal and Pareto heights. Constant samples diverge. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L93)

```lean
theorem inverse_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (j : Fin n) (hj : ∀ i, x j ≤ x i) :
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
    ((∃ i j, x i ≠ x j) →
      ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
          InverseTransformedGamma.logLik x k' t' a' ≤
            InverseTransformedGamma.logLik x k t a) ↔
        ∃ k > 0, ∃ t > 0, ∃ a > 0,
          (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
              InverseTransformedGamma.logLik x k t a) ∧
          HasDerivAt (fun p ↦ InverseTransformedGamma.logLik x k p a) 0 t ∧
          max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
    ((∀ i j, x i = x j) →
      ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a)
```

#### `failure`

`trgamma / all free` · Failure, power exteriors and realizing paths. Constant likelihood diverges. The two uniform power-end bounds accompany the lognormal and upper-cutoff power paths. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L125)

```lean
theorem failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    let L := TransformedGamma.logLik x
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    ((∀ i j, x i = x j) → ∀ i,
      Tendsto (fun t : ℝ ↦ L 1 t (x i)) atTop atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ ε > 0, ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ k > 0, ∀ a > 0, L k t a < N + ε) ∧
      (∀ j : Fin n, (∀ i, x i ≤ x j) →
        ∀ ε > 0, ∀ᶠ t : ℝ in atTop, ∀ k > 0, ∀ a > 0,
          L k t a < log (log (x j) - Gamma.avgLog x)⁻¹ - Gamma.avgLog x - 1 + ε) ∧
      (∀ μ σ : ℝ, 0 < σ →
        Tendsto (fun j : ℕ ↦ L j (1 / (σ * sqrt j))
          (exp (μ - log j * (σ * sqrt j)))) atTop
          (𝓝 (Gamma.avg (fun i ↦ -log σ - log (2 * π) / 2 - log (x i) -
            ((log (x i) - μ) / σ)^2 / 2)))) ∧
      (∀ A d : ℝ, 0 < A → 0 < d → (∀ i, x i ≤ A) →
        Tendsto (fun q : ℝ ↦ L (d * q) q⁻¹ (exp (log A - q * log q))) (𝓝[>] 0)
          (𝓝 (log d - Gamma.avgLog x + Gamma.avg (fun i ↦ d * (log (x i) - log A))))))
```

#### `inverse_failure`

`invtrgamma / all free` · Failure, power exteriors and realizing paths. Constant likelihood diverges. The reciprocal power-end bounds accompany the lognormal and lower-cutoff Pareto paths. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L161)

```lean
theorem inverse_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    let L := InverseTransformedGamma.logLik x
    let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
    let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
    ((∀ i j, x i = x j) → ∀ i,
      Tendsto (fun t : ℝ ↦ L 1 t (x i)) atTop atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ ε > 0, ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ k > 0, ∀ a > 0, L k t a < N + ε) ∧
      (∀ j : Fin n, (∀ i, x j ≤ x i) →
        ∀ ε > 0, ∀ᶠ t : ℝ in atTop, ∀ k > 0, ∀ a > 0,
          L k t a < log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1 + ε) ∧
      (∀ μ σ : ℝ, 0 < σ →
        Tendsto (fun j : ℕ ↦ L j (1 / (σ * sqrt j))
          (exp (-μ - log j * (σ * sqrt j)))⁻¹) atTop
          (𝓝 (Gamma.avg (fun i ↦ -log σ - log (2 * π) / 2 - log (x i) -
            ((log (x i) - μ) / σ)^2 / 2)))) ∧
      (∀ A d : ℝ, 0 < A → 0 < d → (∀ i, A ≤ x i) →
        Tendsto (fun q : ℝ ↦ L (d * q) q⁻¹ (exp (log A⁻¹ - q * log q))⁻¹) (𝓝[>] 0)
          (𝓝 (log d - Gamma.avgLog x + Gamma.avg (fun i ↦ d * (log A - log (x i)))))))
```

#### `tail_shape_bound`

`trgamma / all free` · Criterion, large-power shape bound. For sufficiently large power, power times fitted shape is strictly below the best cutoff rate. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L233)

```lean
theorem tail_shape_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (j : Fin n) {t k : ℝ} (_ht : 0 < t) (hk : 0 < k)
    (hs : Gamma.scoreGap k = Gamma.jensenGap (TransformedGamma.powerSample x t))
    (hlarge : (n : ℝ) * exp (-Gamma.digamma 1) < t * (log (x j) - Gamma.avgLog x)) :
    k < (t * (log (x j) - Gamma.avgLog x))⁻¹
```

#### `tail_score_positive`

`trgamma / all free` · Criterion, stationary-root exclusion. At fitted nuisance parameters the power derivative is strictly positive in the large-power exterior. [Lean source](../../lean/UnivariateML/Family/GT3TransformedGamma.lean#L256)

```lean
theorem tail_score_positive {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (j : Fin n) (hj : ∀ i, log (x i) ≤ log (x j)) {t k : ℝ} (ht : 0 < t) (hk : 0 < k)
    (hs : Gamma.scoreGap k = Gamma.jensenGap (TransformedGamma.powerSample x t))
    (hlarge : (n : ℝ) * exp (-Gamma.digamma 1) < t * (log (x j) - Gamma.avgLog x)) :
    0 < deriv (fun p ↦ TransformedGamma.logLik x k p (TransformedGamma.scale x k t)) t
```

### `GT3GeneralizedGamma`

#### `small_shape_competitive_box`

`gengamma / all free` · Failure, small-shape compactness. Nonconstant superlevels confine the effective rate and the moving cutoff jointly when gamma shape is small. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L274)

```lean
theorem small_shape_competitive_box {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (c : ℝ) :
    ∃ a₀ > 0, ∃ a₁ M : ℝ, ∀ (k A μ ε : ℝ), 0 < k → k ≤ 1 →
      k * log k - log (Real.Gamma (k + 1)) - k ≤ 1 → 0 < A → |ε| = 1 →
      c ≤ GenGammaTwoPoint.sampleLogLik x (μ, sqrt k / A, ε / sqrt k) →
      A ∈ Icc a₀ a₁ ∧ |μ| ≤ M
```

#### `small_shape_exhaustion`

`gengamma / all free` · Failure, joint small-shape escape. Every positive superlevel sequence at small gamma shape has a supported subsequence trace with a common nonnegative contact penalty. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L365)

```lean
theorem small_shape_exhaustion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (C ε : ℝ) (hε : |ε| = 1)
    {k A μ : ℕ → ℝ} (hk : Tendsto k atTop (𝓝[>] 0)) (hA : ∀ j, 0 < A j)
    (hlevel : ∀ j, C ≤ GenGammaTwoPoint.sampleLogLik x
      (μ j, sqrt (k j) / A j, ε / sqrt (k j))) :
    ∃ (φ : ℕ → ℕ) (a m c : ℝ), StrictMono φ ∧ 0 < a ∧ 0 ≤ c ∧
      Tendsto (A ∘ φ) atTop (𝓝 a) ∧ Tendsto (μ ∘ φ) atTop (𝓝 m) ∧
      (∀ i, ε * (log (x i) - m) ≤ 0) ∧
      Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x
        (μ (φ j), sqrt (k (φ j)) / A (φ j), ε / sqrt (k (φ j)))) atTop
        (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
          (if ε * (log (x i) - m) = 0 then c else 0))) / n))
```

#### `bounded_shape_competitive_box`

`gengamma / all free` · Failure, compactness through the normal seam. Nonconstant superlevels confine location and positive scale on every bounded signed-shape strip. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L627)

```lean
theorem bounded_shape_competitive_box {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) {R : ℝ} (hR : 0 ≤ R) (b : ℝ) :
    ∃ lo hi M : ℝ, 0 < lo ∧ ∀ μ σ Q : ℝ, 0 < σ → |Q| ≤ R →
      b ≤ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q) → σ ∈ Icc lo hi ∧ |μ| ≤ M
```

#### `joint_exhaustion`

`gengamma / all free` · Failure, joint exhaustion. Every nonconstant superlevel sequence admits a finite parameter subsequence or a supported power or Pareto trace. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L767)

```lean
theorem joint_exhaustion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) (B : ℝ)
    {μ σ Q : ℕ → ℝ} (hσ : ∀ j, 0 < σ j)
    (hB : ∀ j, B ≤ GenGammaTwoPoint.sampleLogLik x (μ j, σ j, Q j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ m s q : ℝ, 0 < s ∧
          Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (m, s, q))) ∨
        (∃ ε a m c : ℝ, |ε| = 1 ∧ 0 < a ∧ 0 ≤ c ∧
          Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
          (∀ i, ε * (log (x i) - m) ≤ 0) ∧
          Tendsto (fun j ↦ GenGammaTwoPoint.sampleLogLik x (μ (φ j), σ (φ j), Q (φ j)))
            atTop (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
              (if ε * (log (x i) - m) = 0 then c else 0))) / n))))
```

#### `failure`

`gengamma / all free` · Failure. Constants collapse at any fixed shape. Every nonconstant escape has a supported endpoint trace with a nonnegative contact penalty. Fixing the cutoff realizes the full trace. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L822)

```lean
theorem failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    let L := GenGammaTwoPoint.sampleLogLik x
    ((∀ i j, x i = x j) → ∀ i Q,
      Tendsto (fun σ : ℝ ↦ L (log (x i), σ, Q)) (𝓝[>] 0) atTop) ∧
    ((∃ i j, x i ≠ x j) →
      (∀ (μ d ε : ℝ), 0 < d → |ε| = 1 → (∀ i, ε * (log (x i) - μ) ≤ 0) →
        Tendsto (fun q : ℝ ↦ L (μ, d * sqrt q, ε / sqrt q)) (𝓝[>] 0)
          (𝓝 ((∑ i, (-log d + ε * (log (x i) - μ) / d - log (x i))) / n))) ∧
      (∀ (μ₀ ε : ℝ), |ε| = 1 → (∀ i, ε * (log (x i) - μ₀) ≤ 0) →
        ∀ (k A μ : ℕ → ℝ) (a c : ℝ), 0 < a →
          Tendsto k atTop (𝓝[>] 0) → Tendsto A atTop (𝓝 a) → Tendsto μ atTop (𝓝 μ₀) →
          Tendsto (fun j ↦ k j * exp (A j * (ε * (μ₀ - μ j)) / k j)) atTop (𝓝 c) →
          0 ≤ c ∧ Tendsto (fun j ↦ L (μ j, sqrt (k j) / A j, ε / sqrt (k j))) atTop
            (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - μ₀)) - log (x i) -
              (if ε * (log (x i) - μ₀) = 0 then c else 0))) / n))) ∧
      (∀ (B : ℝ) (μ σ Q : ℕ → ℝ), (∀ j, 0 < σ j) →
        (∀ j, B ≤ L (μ j, σ j, Q j)) →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ m s q : ℝ, 0 < s ∧
              Tendsto (fun j ↦ (μ (φ j), σ (φ j), Q (φ j))) atTop (𝓝 (m, s, q))) ∨
            (∃ ε a m c : ℝ, |ε| = 1 ∧ 0 < a ∧ 0 ≤ c ∧
              Tendsto (fun j ↦ ε * Q (φ j)) atTop atTop ∧
              (∀ i, ε * (log (x i) - m) ≤ 0) ∧
              Tendsto (fun j ↦ L (μ (φ j), σ (φ j), Q (φ j))) atTop
                (𝓝 (log a + (∑ i, (a * (ε * (log (x i) - m)) - log (x i) -
                  (if ε * (log (x i) - m) = 0 then c else 0))) / n))))))
```

#### `face_bound_of_max`

`gengamma / all free` · Criterion, necessary endpoint comparison. Every maximizer reaches the optimized full-contact face height at each supported cutoff and orientation. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L865)

```lean
theorem face_bound_of_max {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hne : ∃ i j, x i ≠ x j)
    {p : ℝ × ℝ × ℝ} (hm : IsMaxOn (GenGammaTwoPoint.sampleLogLik x) GenGammaTwoPoint.domain p)
    (μ ε : ℝ) (hε : |ε| = 1) (hs : ∀ i, ε * (log (x i) - μ) ≤ 0) :
    let D := -(∑ i, ε * (log (x i) - μ)) / n
    (-1 - log D - Gamma.avgLog x ≤ GenGammaTwoPoint.sampleLogLik x p)
```

#### `stationary_criterion`

`gengamma / all free` · Criterion without a stationary root count. Finite attainment is equivalent to a fitted normal height or signed stationary height reaching both endpoint values. Constants are unbounded. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L948)

```lean
theorem stationary_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (lo hi : Fin n) (hlo : ∀ i, x lo ≤ x i) (hhi : ∀ i, x i ≤ x hi) :
    let F := GenGammaTwoPoint.sampleLogLik x
    let μ := Gamma.avgLog x
    let V := Gamma.avg (fun i ↦ (log (x i) - μ)^2)
    let P := log (log (x hi) - μ)⁻¹ - μ - 1
    let R := log (μ - log (x lo))⁻¹ - μ - 1
    ((∀ i j, x i = x j) → ∀ C : ℝ, ∃ p ∈ GenGammaTwoPoint.domain, C < F p) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ p ∈ GenGammaTwoPoint.domain, IsMaxOn F GenGammaTwoPoint.domain p) ↔
        ∃ p ∈ GenGammaTwoPoint.domain, max P R ≤ F p ∧
          (p = (μ, sqrt V, 0) ∨ (p.2.2 ≠ 0 ∧ HasFDerivAt (𝕜 := ℝ) F 0 p))))
```

#### `trgamma_failure`

`trgamma / all free` · Failure. The positive signed chart exhausts at the excluded normal seam or a supported upper-cutoff power face. Constants collapse. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L1168)

```lean
theorem trgamma_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∀ k t a : ℝ, 0 < k → 0 < t →
      GenGammaTwoPoint.sampleLogLik x
        (log a + log k / t, (sqrt k)⁻¹ / t, (sqrt k)⁻¹) =
        TransformedGamma.logLik x k t a) ∧ OrientedFailure x 1
```

#### `invtrgamma_failure`

`invtrgamma / all free` · Failure. The negative signed chart exhausts at the excluded normal seam or a supported lower-cutoff Pareto face. Constants collapse. [Lean source](../../lean/UnivariateML/Family/GT3GeneralizedGamma.lean#L1184)

```lean
theorem invtrgamma_failure {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∀ k t a : ℝ, 0 < k → 0 < t →
      GenGammaTwoPoint.sampleLogLik x
        (log a - log k / t, (sqrt k)⁻¹ / t, -(sqrt k)⁻¹) =
        InverseTransformedGamma.logLik x k t a) ∧ OrientedFailure x (-1)
```
