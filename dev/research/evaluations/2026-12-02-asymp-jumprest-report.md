# TASK-646 — held-shape scale equations at jump endpoints

## Result

**All three requested joint-limit statements are proved**, in
[JumpScaleLimits.lean](../../lean/Asymptotics/Threshold/JumpScaleLimits.lean),
using the common deterministic and joint-transfer results in
[JumpScale.lean](../../lean/Asymptotics/Threshold/JumpScale.lean).

For each family, the reported scale is consistent, and the endpoint and
scale errors (scaled by $n$ and $\sqrt n$, respectively) converge jointly
to the product of an exponential and a centered Gaussian:

| Family | Exponential rate | Gaussian variance |
|---|---|---|
| hcauchy (all free) | $2/(\pi\sigma)$ | $2\sigma^2$ |
| ht (held $\nu>0$) | $2\Gamma((\nu+1)/2)/(\Gamma(\nu/2)\sqrt{\nu\pi}\,\sigma)$ | $\sigma^2(\nu+3)/(2\nu)$ |
| pareto2 (held $\alpha>0$) | $\alpha/\sigma$ | $\sigma^2(\alpha+2)/\alpha$ |

The exact statements from the preceding report are now named
`hcauchy_joint_limit`, `ht_held_shape_joint_limit` and
`pareto2_held_shape_joint_limit`. The old open placeholders have been
removed. The known-endpoint scale consistency, influence expansion and
Gaussian limit are also proved in each family, as is the root-n
equivalence between known- and free-endpoint maximizing scales.

There are 18 public theorem declarations in JumpScale and 24 in
JumpScaleLimits. The axiom audit of each public declaration gives
exactly `[propext, Classical.choice, Quot.sound]`; no completed theorem
depends on `sorryAx`. Neither new module contains a sorry, admit, axiom
declaration or native_decide.

## Shared route

Write $U=z/(at+z)$ with $t$ a chart for the positive scale. The
first-order condition $kp\sum_iU_i=n$ follows from the maximizer
hypothesis for the per-observation log likelihood
$-\log s-k\log(1+z/(as^p))$, with $t=s^p$. The squared-scale families
use $z=y^2$, $p=2$; Pareto II uses $z=y$, $p=1$ (clamped to nonnegative
off support).

1. **High-probability root.** The theorem `scaleFraction_max_root`
   is the exact finite-sample first-order condition. The family root
   reductions bound the probability of root failure by the failure
   probability in the maximizing-sequence hypothesis, plus the null
   support failure in the Pareto II case.
2. **Consistency.** The fixed-scale rational fraction is bounded in
   $[0,1]$, hence integrable even for heavy-tailed observations.
   At a positive residual it is strictly decreasing in scale. Its
   population mean therefore crosses the target strictly at every
   fixed lower and upper bracket. The strong LLN and a uniform
   endpoint Lipschitz bound give convergence in probability of the
   empirical plug-in fraction at these two fixed scales.
   `scale_root_consistency_of_signs` traps the root; a continuous
   inverse chart and the negligible maximization failure event
   transfer consistency to the reported scale.
3. **Secant linearization.** The identity used for the random
   denominator, including the value at equal scales, is
   $$
   U(t)-U(u)=(u-t)\,\frac{U(u)(1-U(t))}{t}.
   $$
   Its coefficient differs from $U(t)(1-U(t))/t$ by at most
   $|u-t|/t^2$. This deterministic bound and scale consistency
   reduce empirical secant convergence to a fixed-scale LLN.
   The product $U(1-U)$ is 1-Lipschitz on $[0,1]$, so replacing the
   true endpoint by the consistent endpoint is negligible in this
   LLN as well. The coefficient limit is $d/t$, where
   $d=E[U(1-U)]>0$. The chart factor for the squared-scale cases is
   $s+\sigma$ and for Pareto II is 1.
4. **Influence expansion.** The fixed-scale normalized score sum
   changes by $o_P(1)$ under any rate-$n$ tight endpoint, using
   `jump_score_perturbation` and the proved residual-independent
   Lipschitz constants. The centered known-endpoint score has
   finite variance and a scalar iid CLT. Multiplying the tight
   score by the vanishing reciprocal-denominator error gives the
   desired $o_P(1)$ remainder. The maximizer may take arbitrary
   values on vanishing-probability failure events.
5. **Joint reduction.** `jump_scalar_influence_joint` applies the
   iid CLT, the proved right CDF slopes and `jump_score_joint`,
   then the joint Slutsky transfer. The variance in the reported
   scale coordinate is calculated explicitly. The constant endpoint
   sequence satisfies the same rate-tightness condition, and
   `jump_scale_expansions_equivalent` subtracts the common
   influence expansion to prove actual fitted-scale stability.

The central generic result is `scale_chart_root_linearization`.
It is a proved implication with general chart/score hypotheses; all
such hypotheses are supplied by the three family instantiations.
The narrower `squared_scale_root_linearization` provides the two
half-t instantiations.

## Per-family moment route

The following mean, derivative and variance identities are **proved
in Lean** (not assumed):

| Family | $(z,a,p,k)$ | $E U$ | $d=E[U(1-U)]$ | $\operatorname{Var}(U)$ |
|---|---|---|---|---|
| hcauchy | $(y^2,1,2,1)$ | $1/2$ | $1/8$ | $1/8$ |
| ht, held shape | $(y^2,\nu,2,(\nu+1)/2)$ | $1/(\nu+1)$ | $\nu/((\nu+1)(\nu+3))$ | $2\nu/((\nu+1)^2(\nu+3))$ |
| pareto2, held shape | $(y,1,1,\alpha+1)$ | $1/(\alpha+1)$ | $\alpha/((\alpha+1)(\alpha+2))$ | $\alpha/((\alpha+1)^2(\alpha+2))$ |

- **hcauchy:** for an even residual function, integration against the
  half-Cauchy law equals integration against the full Cauchy law.
  The existing full-Cauchy scale score mean and second moment then
  give the moments of $U$, because the scale score equals
  $(2U-1)/\sigma$. The reported-scale influence is
  $4\sigma(U-1/2)$.
- **ht:** write $D$ for the inside-support density. The two improper
  integrals of the derivatives of $yD$ and $yDU$ vanish by the
  verified boundary values (zero at the endpoint and zero at
  infinity). Their derivatives are $D(1-(\nu+1)U)$ and
  $D(3U-(\nu+3)U^2)$, respectively. This directly establishes
  the first two moments, without needing a residual moment or a
  Beta-law pushforward theorem. The influence is
  $\sigma(\nu+1)(\nu+3)/(2\nu)\,(U-1/(\nu+1))$.
- **pareto2:** the law is the pushforward of an exponential
  $Y\sim\mathrm{Exp}(\alpha)$ under
  $x=\mu+\sigma(e^Y-1)$. Almost surely $x>\mu$ and
  $U=1-e^{-Y}$. Direct exponential integrals give
  $E e^{-kY}=\alpha/(\alpha+k)$ for $k>0$; taking $k=1,2$
  gives both moments. The influence is
  $\sigma(\alpha+1)(\alpha+2)/\alpha\,(U-1/(\alpha+1))$.
  Known-endpoint support is proved a.s.; at the sample minimum
  all residuals are nonnegative deterministically for positive
  sample size. Thus the clamped score used in the common theorem
  agrees with the original likelihood score on the relevant events.

## Scope, coverage, and open items

No requested target or family moment/remainder obligation remains open.
As in the exact target statements, maximization is the stated
`JumpMaximizes` or `MaximizesInProbability` hypothesis for a measurable
estimator sequence; no claim is made here to construct that sequence
or to prove a separate finite-sample global existence theorem.
The prior dossier/finite-sample endpoint argmax results identify the
free endpoint with the sample minimum. The half-t all-free (shape
unknown) and other regimes are out of scope and unchanged.

Updated exactly six coverage rows in
[coverage.csv](../asymptotics-coverage/coverage.csv):

- hcauchy: all free, endpoint held;
- ht: shape held, endpoint and shape held;
- pareto2: shape held, threshold and shape held.

All six are marked `lean` with the exact variances and theorem
references. No other rows were edited. No board edits or commits.

## Statements proved

The public statements below are copied from the checked modules,
without their proof bodies. Sampling measure and observation-law
variables are as declared in each module.


### JumpScale

#### scaleFraction_bounds

```lean
theorem scaleFraction_bounds {a z t : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) : 0 ≤ scaleFraction a z t ∧ scaleFraction a z t ≤ 1
```

#### scaleFraction_secant

```lean
theorem scaleFraction_secant {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (hu : 0 < u) :
    scaleFraction a z t - scaleFraction a z u =
      (u-t) * (a*z/((a*t+z)*(a*u+z)))
```

#### scaleFraction_antitone

```lean
theorem scaleFraction_antitone {a z t u : ℝ} (ha : 0 < a) (hz : 0 ≤ z)
    (ht : 0 < t) (htu : t ≤ u) :
    scaleFraction a z u ≤ scaleFraction a z t
```

#### scaleFraction_strict

```lean
theorem scaleFraction_strict {a z t u : ℝ} (ha : 0 < a) (hz : 0 < z)
    (ht : 0 < t) (htu : t < u) :
    scaleFraction a z u < scaleFraction a z t
```

#### scaleFraction_sum_expansion

```lean
theorem scaleFraction_sum_expansion {ι : Type*} (I : Finset ι)
    (z : ι → ℝ) {a t u c : ℝ} (ha : 0 < a) (hz : ∀ i ∈ I, 0 ≤ z i)
    (ht : 0 < t) (hu : 0 < u)
    (hroot : ∑ i ∈ I, scaleFraction a (z i) u = c) :
    (∑ i ∈ I, scaleFraction a (z i) t) - c =
      (u-t) * ∑ i ∈ I, a*z i/((a*t+z i)*(a*u+z i))
```

#### scaleFraction_secant_squeeze

```lean
theorem scaleFraction_secant_squeeze {a z t u l r : ℝ}
    (ha : 0 < a) (hz : 0 ≤ z) (ht : 0 < t) (hl : 0 < l)
    (hlu : l ≤ u) (hur : u ≤ r) :
    a*z/((a*t+z)*(a*r+z)) ≤ a*z/((a*t+z)*(a*u+z)) ∧
    a*z/((a*t+z)*(a*u+z)) ≤ a*z/((a*t+z)*(a*l+z))
```

#### scaleFraction_root_bracket

```lean
theorem scaleFraction_root_bracket {ι : Type*} (I : Finset ι)
    (z : ι → ℝ) {a l r u c : ℝ} (ha : 0 < a)
    (hz : ∀ i ∈ I, 0 ≤ z i) (_hl : 0 < l) (hr : 0 < r)
    (hu : 0 < u)
    (hroot : ∑ i ∈ I, scaleFraction a (z i) u = c)
    (hleft : c < ∑ i ∈ I, scaleFraction a (z i) l)
    (hright : (∑ i ∈ I, scaleFraction a (z i) r) < c) :
    l < u ∧ u < r
```

#### scaleFraction_residual_lipschitz

```lean
theorem scaleFraction_residual_lipschitz {a t y v : ℝ}
    (ha : 0 < a) (ht : 0 < t) (hy : 0 ≤ y) (hv : 0 ≤ v) :
    |scaleFraction a y t - scaleFraction a v t| ≤ |y-v|/(a*t)
```

#### scaleFraction_squared_lipschitz

```lean
theorem scaleFraction_squared_lipschitz {a t y v : ℝ}
    (ha : 0 < a) (ht : 0 < t) :
    |scaleFraction a (y^2) t - scaleFraction a (v^2) t| ≤
      |y-v| * (2*(1+(a*t)⁻¹))
```

#### scaleFraction_max_root

```lean
theorem scaleFraction_max_root {ι : Type*} (I : Finset ι) (z : ι → ℝ)
    {a k s : ℝ} (p : ℕ) (ha : 0 < a) (hs : 0 < s)
    (hz : ∀ i ∈ I, 0 ≤ z i)
    (hm : IsMaxOn (fun q : ℝ ↦ ∑ i ∈ I,
      (-Real.log q - k * Real.log (1+z i/(a*q^p)))) (Ioi 0) s) :
    k*(p:ℝ)*(∑ i ∈ I, scaleFraction a (z i) (s^p)) = I.card
```

#### squared_scale_endpoint_perturbation

```lean
theorem squared_scale_endpoint_perturbation (sample : IIDSample P ν)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t) (b : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ)*(b n ω-θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction a ((sample.obs i ω-b n ω)^2) t -
         scaleFraction a ((sample.obs i ω-θ)^2) t)) atTop (fun _ ↦ 0)
```

#### linear_scale_endpoint_perturbation

```lean
theorem linear_scale_endpoint_perturbation (sample : IIDSample P ν)
    {a t θ : ℝ} (ha : 0 < a) (ht : 0 < t) (b : ℕ → Ω → ℝ)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ)*(b n ω-θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction a (max 0 (sample.obs i ω-b n ω)) t -
         scaleFraction a (max 0 (sample.obs i ω-θ)) t)) atTop (fun _ ↦ 0)
```

#### scale_root_consistency

```lean
theorem scale_root_consistency {u : ℕ → Ω → ℝ} {t : ℝ}
    (h : ∀ ε > 0, Tendsto (fun n ↦ P {ω | ¬ (t-ε < u n ω ∧ u n ω < t+ε)})
      atTop (𝓝 0)) : Consistent P u t
```

#### scale_root_consistency_of_signs

```lean
theorem scale_root_consistency_of_signs
    (z : (n : ℕ) → Ω → Fin n → ℝ) (u : ℕ → Ω → ℝ)
    {a t c : ℝ} (ha : 0 < a) (ht : 0 < t)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < u n ω ∧
      (∀ i, 0 ≤ z n ω i) ∧
      (∑ i, scaleFraction a (z n ω i) (u n ω)) = (n:ℝ)*c)}) atTop (𝓝 0))
    (hleft : ∀ l, 0 < l → l < t → ∃ L > c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) l)/(n:ℝ))
        atTop (fun _ ↦ L))
    (hright : ∀ r, t < r → ∃ R < c,
      TendstoInMeasure P (fun n ω ↦ (∑ i, scaleFraction a (z n ω i) r)/(n:ℝ))
        atTop (fun _ ↦ R)) :
    Consistent P u t
```

#### jump_scalar_influence_joint

```lean
theorem jump_scalar_influence_joint (sample : IIDSample P ν) {θ f σ : ℝ}
    (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f))
    (g : ℝ → ℝ) (hg : Measurable g) (h2 : MemLp g 2 ν)
    (hm : ∫ x, g x ∂ν = 0)
    (m : EstimatorSequence Ω ℝ)
    (hexp : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    let := isProbabilityMeasure_expMeasure hf
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-θ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 Var[g; ν].toNNReal))
```

#### hcauchy_scale_score_plugin

```lean
theorem hcauchy_scale_score_plugin {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction 1 ((sample.obs i ω-sampleMin sample n ω)^2) (σ^2) -
         scaleFraction 1 ((sample.obs i ω-μ)^2) (σ^2))) atTop (fun _ ↦ 0)
```

#### ht_scale_score_plugin

```lean
theorem ht_scale_score_plugin {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction ν ((sample.obs i ω-sampleMin sample n ω)^2) (σ^2) -
         scaleFraction ν ((sample.obs i ω-μ)^2) (σ^2))) atTop (fun _ ↦ 0)
```

#### pareto2_scale_score_plugin

```lean
theorem pareto2_scale_score_plugin {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (scaleFraction 1 (max 0 (sample.obs i ω-sampleMin sample n ω)) σ -
         scaleFraction 1 (max 0 (sample.obs i ω-μ)) σ)) atTop (fun _ ↦ 0)
```

### JumpScaleLimits

#### hcauchy_fraction_moments

```lean
theorem hcauchy_fraction_moments {μ σ : ℝ} (hσ : 0 < σ)
    [IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ))] :
    let U := fun x : ℝ ↦ scaleFraction 1 ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/2 ∧
    (∫ x, U x * (1-U x) ∂jumpLaw μ (hcauchyDensity μ σ)) = 1/8 ∧
    Var[U; jumpLaw μ (hcauchyDensity μ σ)] = 1/8
```

#### scale_chart_root_linearization

```lean
theorem scale_chart_root_linearization (sample : IIDSample P Q)
    (res : ℝ → ℝ) (hres : Measurable res) (hres0 : ∀ x, 0 ≤ res x)
    (chart invchart factor : ℝ → ℝ)
    (hcchart : Continuous chart) (hc_inv : Continuous invchart) (hfactor : Continuous factor)
    (hchart0 : ∀ s, 0 ≤ chart s) (hchart_pos : ∀ s > 0, 0 < chart s)
    (hinv : ∀ s > 0, invchart (chart s) = s)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (hfactor_pos : 0 < factor σ)
    (hchart_diff : ∀ s > 0, chart s-chart σ = (s-σ)*factor s)
    (hLip : ∀ t > 0, ∃ L ≥ 0, ∀ e x,
      |scaleFraction a (res (x-e)) t-scaleFraction a (res (x-θ)) t| ≤ L*|e-θ|)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, 0 < res (x-θ))
    (hmean : (∫ x, scaleFraction a (res (x-θ)) (chart σ) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a (res (x-θ)) (chart σ) *
      (1-scaleFraction a (res (x-θ)) (chart σ)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a (res (sample.obs i ω-b n ω))
        (chart (m.estimate n ω))) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ ((d/(chart σ))*factor σ)⁻¹ *
        (scaleFraction a (res (x-θ)) (chart σ)-c)) n ω) atTop (fun _ ↦ 0)
```

#### squared_scale_root_linearization

```lean
theorem squared_scale_root_linearization (sample : IIDSample P Q)
    {a σ θ c d : ℝ} (ha : 0 < a) (hσ : 0 < σ) (hd : 0 < d)
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-θ)))
    (m : EstimatorSequence Ω ℝ)
    (hpos : ∀ᵐ x ∂Q, x ≠ θ)
    (hmean : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) ∂Q) = c)
    (hmom : (∫ x, scaleFraction a ((x-θ)^2) (σ^2) *
      (1-scaleFraction a ((x-θ)^2) (σ^2)) ∂Q) = d)
    (hroot : Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*c)}) atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ/(2*d)) *
        (scaleFraction a ((x-θ)^2) (σ^2)-c)) n ω) atTop (fun _ ↦ 0)
```

#### squared_scale_root_of_max

```lean
theorem squared_scale_root_of_max {a k : ℝ} (ha : 0 < a) (hk : 0 < k)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        k*Real.log (1+(sample.obs i ω-b n ω)^2/(a*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction a ((sample.obs i ω-b n ω)^2)
        ((m.estimate n ω)^2)) = (n:ℝ)*(1/(2*k)))}) atTop (𝓝 0)
```

#### hcauchy_scale_linearization

```lean
theorem hcauchy_scale_linearization {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        Real.log (1+(sample.obs i ω-b n ω)^2/s^2))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω)
      atTop (fun _ ↦ 0)
```

#### hcauchy_joint_limit

```lean
theorem hcauchy_joint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - Real.log (1+y^2/s^2)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2/(Real.pi*σ) by positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (2/(Real.pi*σ))).prod (gaussianReal 0 (2*σ^2).toNNReal))
```

#### ht_fraction_moments

```lean
theorem ht_fraction_moments {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    [IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν))] :
    let U := fun x : ℝ ↦ scaleFraction ν ((x-μ)^2) (σ^2)
    (∫ x, U x ∂jumpLaw μ (htDensity μ σ ν)) = 1/(ν+1) ∧
    (∫ x, U x*(1-U x) ∂jumpLaw μ (htDensity μ σ ν)) = ν/((ν+1)*(ν+3)) ∧
    Var[U; jumpLaw μ (htDensity μ σ ν)] = 2*ν/((ν+1)^2*(ν+3))
```

#### ht_scale_linearization

```lean
theorem ht_scale_linearization {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (ν+1)/2*Real.log (1+(sample.obs i ω-b n ω)^2/(ν*s^2)))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*
        (scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0)
```

#### ht_held_shape_joint_limit

```lean
theorem ht_held_shape_joint_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν)))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (ν+1)/2 * Real.log (1+y^2/(ν*s^2))) (Ioi 0) m) :
    let f := 2*Real.Gamma ((ν+1)/2)/(Real.Gamma (ν/2)*Real.sqrt (ν*Real.pi)*σ)
    let := isProbabilityMeasure_expMeasure (show 0 < f by dsimp [f]; positivity)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure f).prod (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal))
```

#### pareto2_fraction_moments

```lean
theorem pareto2_fraction_moments {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    let U := fun x : ℝ ↦ scaleFraction 1 (max 0 (x-μ)) σ
    (∫ x, U x ∂pareto2Law μ σ α) = 1/(α+1) ∧
    (∫ x, U x*(1-U x) ∂pareto2Law μ σ α) = α/((α+1)*(α+2)) ∧
    Var[U;pareto2Law μ σ α] = α/((α+1)^2*(α+2))
```

#### pareto2_scale_root_of_max

```lean
theorem pareto2_scale_root_of_max {α : ℝ} (hα : 0 < α)
    (sample : IIDSample P Q) (b : ℕ → Ω → ℝ) (m : EstimatorSequence Ω ℝ)
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (0 < m.estimate n ω ∧
      (∑ i ∈ Finset.range n, scaleFraction 1 (max 0 (sample.obs i ω-b n ω))
        (max 0 (m.estimate n ω))) = (n:ℝ)*(1/(α+1)))}) atTop (𝓝 0)
```

#### pareto2_scale_linearization

```lean
theorem pareto2_scale_linearization {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (b : ℕ → Ω → ℝ) (hbm : ∀ n, AEMeasurable (b n) P)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n:ℝ)*(b n ω-μ)))
    (hsupport : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ∀ i < n, b n ω ≤ sample.obs i ω)
    (m : EstimatorSequence Ω ℝ)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ ∑ i ∈ Finset.range n, (-Real.log s -
        (α+1)*Real.log (1+(sample.obs i ω-b n ω)/s))) (Ioi 0) (m.estimate n ω))})
      atTop (𝓝 0)) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*
        (scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0)
```

#### pareto2_held_shape_joint_limit

```lean
theorem pareto2_held_shape_joint_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y s ↦ -Real.log s - (α+1)*Real.log (1+y/s)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate σ ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate σ n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (σ^2*(α+2)/α).toNNReal))
```

#### jump_scale_expansions_equivalent

```lean
theorem jump_scale_expansions_equivalent (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (m₀ m₁ : EstimatorSequence Ω ℝ) (σ : ℝ)
    (h₀ : TendstoInMeasure P (fun n ω ↦ rootNError m₀.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0))
    (h₁ : TendstoInMeasure P (fun n ω ↦ rootNError m₁.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0)
```

#### hcauchy_known_scale_expansion

```lean
theorem hcauchy_known_scale_expansion {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ 4*σ*(scaleFraction 1 ((x-μ)^2) (σ^2)-1/2)) n ω) atTop (fun _ ↦ 0)
```

#### hcauchy_scale_plugin_stability

```lean
theorem hcauchy_scale_plugin_stability {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-Real.log (1+y^2/s^2)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0)
```

#### ht_known_scale_expansion

```lean
theorem ht_known_scale_expansion {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(ν+1)*(ν+3)/(2*ν))*(scaleFraction ν ((x-μ)^2) (σ^2)-1/(ν+1))) n ω) atTop (fun _ ↦ 0)
```

#### ht_scale_plugin_stability

```lean
theorem ht_scale_plugin_stability {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(ν+1)/2*Real.log (1+y^2/(ν*s^2))) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0)
```

#### pareto2_known_scale_expansion

```lean
theorem pareto2_known_scale_expansion {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧ TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample (fun x ↦ (σ*(α+1)*(α+2)/α)*(scaleFraction 1 (max 0 (x-μ)) σ-1/(α+1))) n ω) atTop (fun _ ↦ 0)
```

#### pareto2_scale_plugin_stability

```lean
theorem pareto2_scale_plugin_stability {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m₀ m₁ : EstimatorSequence Ω ℝ)
    (h₀ : MaximizesInProbability sample (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m₀)
    (h₁ : JumpMaximizes sample (fun y s ↦ -Real.log s-(α+1)*Real.log (1+y/s)) (Ioi 0) m₁) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (m₁.estimate n ω-m₀.estimate n ω)) atTop (fun _ ↦ 0)
```

#### jump_scale_influence_marginal

```lean
theorem jump_scale_influence_marginal (sample : IIDSample P Q) (g : ℝ → ℝ)
    (hg : Measurable g) (h2 : MemLp g 2 Q) (hm : ∫ x, g x ∂Q = 0)
    (m : EstimatorSequence Ω ℝ) (σ : ℝ)
    (hexp : TendstoInMeasure P (fun n ω ↦ rootNError m.estimate σ n ω -
      normalizedScore sample g n ω) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;Q].toNNReal)
```

#### hcauchy_known_scale_limit

```lean
theorem hcauchy_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-Real.log (1+(x-μ)^2/s^2)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^2).toNNReal)
```

#### ht_known_scale_limit

```lean
theorem ht_known_scale_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (sample : IIDSample P (jumpLaw μ (htDensity μ σ ν))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(ν+1)/2*Real.log (1+(x-μ)^2/(ν*s^2))) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(ν+3)/(2*ν)).toNNReal)
```

#### pareto2_known_scale_limit

```lean
theorem pareto2_known_scale_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample
      (fun x s ↦ -Real.log s-(α+1)*Real.log (1+(x-μ)/s)) (Ioi 0) m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(α+2)/α).toNNReal)
```

## Lean validation and timings

All standalone checks were run from `dev/lean/` with
`/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>`.
Only one Lean process was active at a time.

| Check | Time | Peak RSS |
|---|---:|---:|
| JumpScale final standalone check | 4.43 s | 1,747,984 KB |
| JumpScaleLimits final standalone check and 24-declaration axiom audit | 5.86 s | 2,141,792 KB |
| Slowest successful JumpScaleLimits iteration (then named JumpCauchy) | 11.73 s | 2,112,024 KB |
| Final aggregate build | 10.67 s | 1,914,600 KB |

The final command was
`/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`
(with the two modules temporarily imported by Asymptotics.lean, and
the same time wrapper). Exit code 0: **Build completed successfully
(8468 jobs)**. There are style warnings, but no sorry declarations in
the new modules. No Mathlib rebuild was requested. The temporary
imports were removed and `git diff --exit-code dev/lean/Asymptotics.lean`
succeeded.
