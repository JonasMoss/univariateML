# TASK-620 — Moving-endpoint asymptotics

The generic jump limit, the joint all-free Pareto, power, and uniform MLE limits,
and the power-law extreme-value stretch target are formalized in
[`Asymptotics/Threshold`](../../lean/Asymptotics/Threshold). The mathematical
observations and likelihoods are in the dossier parametrizations.

| Model | Estimates | Scaled errors | Joint limit |
| --- | --- | --- | --- |
| Pareto `(a, b)` | $\hat b=X_{(1)}$, $\hat a=n/\sum_i\log(X_i/\hat b)$ | $(n(\hat b-b),\sqrt n(\hat a-a))$ | $\operatorname{Exp}(a/b)\otimes N(0,a^2)$ |
| Power `(alpha, beta)` | $\hat\alpha=X_{(n)}$, $\hat\beta=n/\sum_i\log(\hat\alpha/X_i)$ | $(n(\alpha-\hat\alpha),\sqrt n(\hat\beta-\beta))$ | $\operatorname{Exp}(\beta/\alpha)\otimes N(0,\beta^2)$ |
| Uniform `(min, max)` | $\hat a=X_{(1)}$, $\hat b=X_{(n)}$ | $(n(\hat a-a),n(b-\hat b))$ | $\operatorname{Exp}(1/(b-a))\otimes\operatorname{Exp}(1/(b-a))$ |

`TendstoInDistribution` takes the explicitly scaled errors and the identity
random variable on the limit measure. `expMeasure` is indexed by rate,
`gaussianReal` by mean and variance, and `Measure.prod` expresses independent
limit coordinates. These statements replace `Efficient` for the moving-support
fits. The joint error vectors put the inward endpoint error first in Pareto and
power. The finite fits themselves use dossier parameter order.

## Public statements

The statements below are in namespace `Asymptotics.Threshold`, with the
surrounding sample-space and probability-measure variables of their modules.

### Generic extremes

[`Extreme.lean`](../../lean/Asymptotics/Threshold/Extreme.lean)

```lean
theorem lower_endpoint_limit (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (h : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f)) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (sampleMin sample n ω - θ))
      atTop id (fun _ ↦ P) (expMeasure f)
```

```lean
theorem upper_endpoint_limit (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (h : Tendsto (fun s : ℝ ↦ ν.real (Ici (θ - s)) / s) (𝓝[>] 0) (𝓝 f)) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (θ - sampleMax sample n ω))
      atTop id (fun _ ↦ P) (expMeasure f)
```

```lean
theorem lower_endpoint_power_limit (sample : IIDSample P ν) {θ c α : ℝ}
    (hc : 0 < c) (hα : 0 < α)
    (h : Tendsto (fun s ↦ cdf ν (θ + s) / s ^ α) (𝓝[>] (0 : ℝ)) (𝓝 c)) :
    let := weibullExtremeLaw_probability (α := α) hc
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) ^ α⁻¹ * (sampleMin sample n ω - θ))
      atTop id (fun _ ↦ P) (weibullExtremeLaw c α)
```

```lean
theorem weibullExtremeLaw_tail {c α : ℝ} (hc : 0 < c) (hα : 0 < α) (t : ℝ) :
    (weibullExtremeLaw c α).real (Ioi t) =
      if 0 ≤ t then Real.exp (-(c * t ^ α)) else 1
```

### Pareto and power fits

[`ParetoPower.lean`](../../lean/Asymptotics/Threshold/ParetoPower.lean)

```lean
theorem pareto_joint_limit {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (s : IIDSample P (paretoLaw a b)) :
    let := isProbabilityMeasure_expMeasure (div_pos ha hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * ((paretoFit s n ω).2 - b),
      Real.sqrt n * ((paretoFit s n ω).1 - a))) atTop id (fun _ ↦ P)
      ((expMeasure (a / b)).prod (gaussianReal 0 (a ^ 2).toNNReal))
```

```lean
theorem power_joint_limit {alpha beta : ℝ} (ha : 0 < alpha) (hb : 0 < beta)
    (s : IIDSample P (powerLaw alpha beta)) :
    let := isProbabilityMeasure_expMeasure (div_pos hb ha)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * (alpha - (powerFit s n ω).1),
      Real.sqrt n * ((powerFit s n ω).2 - beta))) atTop id (fun _ ↦ P)
      ((expMeasure (beta / alpha)).prod (gaussianReal 0 (beta ^ 2).toNNReal))
```

```lean
theorem pareto_fit_unique_ae {a b : ℝ} (hb : 0 < b) (s : IIDSample P (paretoLaw a b))
    {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p.swap ∈ ParetoPower.domain none none ∧ IsMaxOn
        (ParetoPower.likelihood .pareto (fun i : Fin n ↦ s.obs i ω))
        (ParetoPower.domain none none) p.swap) ↔ p = paretoFit s n ω
```

```lean
theorem power_fit_unique_ae {alpha beta : ℝ} (ha : 0 < alpha)
    (s : IIDSample P (powerLaw alpha beta)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p ∈ ParetoPower.domain none none ∧ IsMaxOn
        (ParetoPower.likelihood .power (fun i : Fin n ↦ s.obs i ω))
        (ParetoPower.domain none none) p) ↔ p = powerFit s n ω
```

### Exponential shape and independence

[`Exponential.lean`](../../lean/Asymptotics/Threshold/Exponential.lean)

```lean
theorem exponential_shape_limit {a : ℝ} (ha : 0 < a) (sample : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (exponentialShape sample) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a ^ 2).toNNReal)
```

```lean
theorem exponential_indep_min_shape {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0 < n) :
    sampleMin sample n ⟂ᵢ[P] rootNError (exponentialShape sample) a n
```

### Uniform fit

[`Uniform.lean`](../../lean/Asymptotics/Threshold/Uniform.lean)

```lean
theorem uniform_joint_limit {a b : ℝ} (hab : a < b) (sample : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin sample n ω - a),
        (n : ℝ) * (b - sampleMax sample n ω))) atTop id (fun _ ↦ P)
      ((expMeasure (1 / (b - a))).prod (expMeasure (1 / (b - a))))
```

```lean
theorem uniform_fit_unique_ae {a b : ℝ} (_hab : a < b) (s : IIDSample P (uniformLaw a b))
    {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p ∈ Uniform.domain none none ∧ IsMaxOn
        (Uniform.likelihood (fun i : Fin n ↦ s.obs i ω)) (Uniform.domain none none) p) ↔
      p = (sampleMin s n ω, sampleMax s n ω)
```

## Proofs and estimator scope

- The CDF ratio assumption and monotonicity give zero endpoint mass. Independence gives the exact survival power
  $(1-F(\theta+t/n))^n$. Convergence of survival probabilities implies weak
  convergence by the Portmanteau theorem on half-open intervals. Reflection
  gives the upper endpoint, using the inclusive upper tail in the original
  coordinates. The power-law result gives survival
  $\exp(-ct^\alpha)$ at $t\ge 0$, for every $\alpha>0$.
- The Pareto and power observation laws are exponential pushforwards under
  $y\mapsto b e^y$ and $y\mapsto\alpha e^{-y}$. These are the log-ratio
  transformations in the existing held-endpoint models. The CDF slope in
  real observation coordinates follows by differentiating the inverse
  transformation. The shape proof obtains the exponential mean, variance,
  and square integrability from the existing log-partition moment theorem.
  Subtracting the sample minimum has vanishing effect on the
  $\sqrt n$ scale. The reciprocal delta method yields the shape variance.
- Exponential memorylessness identifies the restriction of the finite sample
  law above a common cutoff with a positively weighted shift of its original
  law. The mean excess, and therefore the fitted shape, is invariant under
  that shift. This gives exact independence of the minimum and the shape
  statistic for positive sample sizes in the exponential coordinates.
  The monotone endpoint transformations preserve independence. The
  product limit follows from the marginal limits on upper-right quadrants.
- The uniform quadrant survival probability is the $n$th power of the
  probability that one observation belongs to the interval between the two
  inward cutoffs. Eventually this probability is
  $1-(\max(s,0)+\max(t,0))/(n(b-a))$. The limiting quadrant probabilities
  factorize and determine the joint weak limit.
- The named limits use the closed forms. The uniqueness statements use the
  existing likelihood proofs in `UnivariateML.Family.Endpoint` and show
  that the closed forms are almost surely the unique maximizers at each
  $n\ge2$. Thus every sequence that maximizes almost surely at those sample
  sizes agrees with the closed forms almost surely. A separate transfer
  theorem for sequences that maximize with probability tending to one was
  outside the stated closed-form scope.

## Remaining scope

All requested limits, including the stretch target, have closed proofs.
The Weibull theorem analyses the sample extreme. An MLE theorem for a
general moving-support family with $1<\alpha<2$ would also need control of the
local likelihood process on the feasible side of the sample extreme,
localization of maximizing sequences, and an argmax result. With nuisance
parameters, it would also need their joint likelihood expansion and any
independence claim justified by that expansion. The CDF expansion alone
specifies the extreme's rate and distribution.

No shared proof changes are required. The finite likelihoods use the existing
closed support at the endpoints. The uniform observation measure uses the
open interval for its restriction of Lebesgue measure, since its endpoints
have zero probability mass.

## Verification

Each module passed the standalone Lean check with one Lean thread and the
CPU-slot wrapper. GNU time measures wall time including any wait for the slot
and reports maximum resident set size.

| Module | Elapsed | Peak RSS |
| --- | ---: | ---: |
| `Extreme` | 18.81 s | 1,821,120 KB |
| `Joint` | 7.71 s | 1,800,276 KB |
| `Exponential` | 54.52 s | 1,832,732 KB |
| `ParetoPower` | 9.49 s | 2,055,192 KB |
| `Uniform` | 7.16 s | 2,048,276 KB |

`Exponential` and `Extreme` had the longest wall times. `ParetoPower` had the
highest standalone peak RSS.

The final `lake build Asymptotics` succeeded with the threshold imports
temporarily present. Lake reported 8,262 jobs. GNU time reported 21.82 s and
1,759,272 KB peak RSS. The temporary imports were removed, and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
