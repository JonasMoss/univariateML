# TASK-634 — Student t at the normal face

2026-12-02 · branch `codex/asymp-tface` · working-copy report (no commit)

## Result

**Discharged all four previously open mathematical obligations and assembled
the unconditional normal-face theorem.** The new module
`Asymptotics/Face/StudentTUnconditional.lean` contains the global, local,
exact-membership, and equivariance arguments. It has no `sorry`, `admit`,
added axioms, or `native_decide`. The theorem assumes IID sampling from
the normal truth and a measurable estimator sequence maximizing the closed
model likelihood with probability tending to one, not an assumed
consistency, asymptotic linear expansion, or face classifier.

The model is the closed location/ordinary-scale Student model in coordinates
(location, log ordinary scale, inverse degrees of freedom), with
τ in [0,1]. In standard coordinates the truth is zero. The limit is the
existing projected score law
$$
  (Z_0, Z_1/2-T,T),\qquad
  T=\max(0,(2/3)(Z_2-Z_1)),\qquad Z\sim N(0,I),
$$
where the information matrix is
$$
I=\begin{pmatrix}1&0&0\\0&2&2\\0&2&7/2\end{pmatrix}.
$$
In particular the scalar shape limit is max(0,W) with W distributed as
N(0,2/3), and the probability of **exactly** τ̂=0 tends to 1/2. The
general-truth theorem transports the location component by the true
ordinary scale exp(η), leaving log scale and τ unchanged. The shape
coordinate does not need any numerical degree-of-freedom cutoff. The
existing ordinary-scale and location limit lemmas can be applied to the
unconditional standardized joint limit.

Nothing here establishes that the numerical mllst/mlstd routines always
return a global maximizer or correctly classify the normal face. The
face-simulation report's counterexamples to those implementation claims
remain relevant. Nor does this theorem assert the existence of a measurable
global maximizing selection for every finite sample.

## How the conditional hypotheses were discharged

### 1. Global compact localization

The pointwise common upper bound proved in the first pass is
$$
  \ell(x,p) \le B-\eta-\log(1+z^2/2),\quad z=(x-m)e^{-\eta}.
$$
It holds uniformly for the closed shape interval. A distance d from the
proposed location gives the lower penalty log(d²/2)−2η. If c>1/2 of the
empirical mass is away, then the coefficient 2c−1 rules out small scales.
A bounded observation bulk gives the separate location bound after scale
has been confined.

The continuation implements those statements without assuming a uniform
empirical fraction. The bulk weight is max(0,1−x²/16), with normal
expectation at least 15/16. The away weight is
max(0,min(1,16|x−m|−1)); it vanishes within distance 1/16, is one outside
distance 1/8, and has normal expectation at least 3/4 uniformly in m. The
last inequality follows from the normal density bound by one and interval
length 1/4. On the compact center interval [−5,5] the family of away
weights is a measurable integrably bounded random continuous map. Its
Banach-space strong law controls the entire interval at once. Outside
that interval the bulk weight also certifies distance at least 1/16.
The ordinary bulk and truth log-likelihood strong laws supply the other
two event coordinates.

On a common null-measurable event, the relevant weighted fractions are
at least c=2/3. The deterministic `confinement_from_penalties` argument
then bounds log scale above and below and location in absolute value,
with fixed constants. The new merged `Confine.Basic` machinery
(`Excludes`, `nullEvent_failure`, `Excludes.confines`) gives
`compact_exclusion` with margin one per observation, stronger than
merely confining a particular exact maximizer. `compact_localization`
is its immediate application to maximizers in probability. The existing
compact Wald comparison in StudentTClosure supplies the final consistency
step once the population gap is proved.

### 2. Density normalization and strict population separation

`student_kernel_integral` proves for a>1/2 and t>0 that
$$
  \int_{\mathbb R}(1+t x^2)^{-a}\,dx
    =\sqrt{\pi/t}\,\Gamma(a-1/2)/\Gamma(a).
$$
The proof uses the nonnegative Gamma mixture
s^(a−1) exp(−(1+t x²)s). Integration in s gives Γ(a) times the kernel;
swapping the order by Tonelli and integrating the Gaussian in x gives
the displayed answer. Measurability, slice integrability and finiteness
of the nonnegative integral are proved inside Lean. In the Student
case a=(1/τ+1)/2; cancellation of the exact Gamma and square-root
normalizer gives integral one. The τ=0 case is the genuine Gaussian
density. Affine change of variables yields `density_integral` for
every location and log scale, and `likelihood_ratio_normalized` under
the normal sampling law follows using its Lebesgue density.

For f=log likelihood ratio, exp(f)−1−f≥0 with equality only for f=0,
and its normal expectation is zero only for equality almost everywhere.
Normal and Lebesgue null sets agree; continuity upgrades equality to
pointwise equality. The existing identifiability theorem forces p=0.
The already established compact polynomial envelope supplies integrability
and dominated continuity. A maximizer of the population criterion on
the compact set separated from zero supplies a strictly positive gap.
Thus `population_strict`, `population_gap` and `consistent` are now
unconditional.

### 3. Joint stochastic remainder, including gradient control

The Hessian route was tractable without any second derivative envelope
away from the truth, so the shell/chaining route was not needed. The
explicit joint gradient uses the Binet seam. With u=τz², q=logQuot,
and r=tRatioExt, its three coordinates are
$$
\begin{aligned}
g_0&=(1+\tau)z e^{-\eta}/(1+u),\\
g_1&=-1+(1+\tau)z^2/(1+u),\\
g_2&=r'(\tau)-z^2q(u)/2-(1+\tau)z^4q'(u)/2.
\end{aligned}
$$
The identity q(u)+u q'(u)=1/(1+u) removes the nuisance-coordinate
derivative cancellation. `logDensity_gradient_within` proves these
formulas on the entire feasible domain. Differentiating each ambient
gradient at zero gives the three explicit continuous linear Hessian
rows:
$$
\begin{pmatrix}
-1 & -2x & x-x^3\\
-2x & -2x^2 & x^2-x^4\\
x-x^3 & x^2-x^4 & x^4/2-x^6/3
\end{pmatrix}.
$$
Their expectations are the corresponding rows of −I, proved by
polarization from the previously established directional Hessian mean.
Their integrability and measurability are proved from polynomial
Gaussian moments.

For the radial envelope, compact boundedness of the removable slope
dslope f 0 proves a linear increment bound for exponential on [−1,1]
and r′ on [0,1]. For q and q′ the same argument on [0,1] is extended
globally on u≥0 by q∈[0,1] and the product derivative identity. An
elementary algebra of polynomial radial bounds propagates these bounds
through all products and sums in the gradient, with an integrable
envelope C(1+x²)^k whose exponent and coefficient need not be optimized.
The normalized first-order gradient remainder
$$
   G_i(x,p)=\frac{g_i(x,p)-g_i(x,0)-H_i(x)p}{\|p\|}
$$
has its value assigned zero at p=0. Differentiability at zero proves
continuity there, and the other feasible points are continuous. It
has the global polynomial envelope on the feasible unit ball. Thus
the random continuous map on the compact feasible ball is integrable.
Its Banach-space strong law and that of the Hessian row imply that for
any ε>0 there exists r>0 and a common event with failure probability
tending to zero on which, simultaneously in every coordinate and every
feasible p in that ball,
$$
 |\bar g_i(p)-\bar g_i(0)+(Ip)_i|\le\varepsilon\|p\|.
$$
This is `gradient_uniform_event`; importantly the error is relative to
the displacement, including arbitrarily small positive shape.

The deterministic mean value bound applied along the feasible segment
from zero to p yields the joint quadratic likelihood remainder
$$
 |\bar\ell(p)-\bar\ell(0)-\langle\bar S,p\rangle+
                   \tfrac12\langle Ip,p\rangle|
                \le 3\varepsilon\|p\|^2.
$$
After multiplying by n and using p=h/√n it gives the same relative
bound for the sample contrast. Choosing ε small relative to the
bounded root-n radius gives `UniformExpansion`; choosing it small
relative to curvature gives `RelativeExpansion`. Both are supplied
by `joint_expansions`, using no assumed moment or remainder identities.

### 4. Exact face membership

For every exact constrained maximizer with τ<1,
`maximizer_gradient_signs` proves ḡ₁=0 and ḡ₂≤0, with ḡ₂=0
whenever τ>0 (the upper shape endpoint is inactive). These are feasible
direction first-order conditions, proved using the positive tangent
cone and the within-domain Fréchet derivative. No global likelihood
concavity or monotone root equation is assumed; the merged monotone
crossing route is therefore unnecessary.

The deterministic membership lemma from the first pass compares these
conditions with the linearized KKT equations. Outside
|Z₂−Z₁|≤2ε, errors at most ε in the two scaled gradients force exact
membership h₂=0 iff Z₂−Z₁≤0. Tightness from the now-unconditional
joint cone limit and `gradient_uniform_event` make these scaled
gradient errors arbitrarily small in probability. A shrinking closed
score strip has Gaussian probability tending to zero by continuity
from above and atomlessness. Portmanteau transfers a fixed sufficiently
small strip to an eventual probability bound. The union of the four
bad events (root-n tail, score strip, gradient event failure, and
maximization failure) proves the bridge.

`efficientScoreStat` is explicitly (2/3)(Z₂−Z₁) and has the exact
N(0,2/3) CLT. The original `efficientStatistic` in StudentT.lean has
the same source expression but is non-exposed across the Lean module
boundary; neither its body nor an equation theorem could be used here
without an existing-file edit. This module therefore states the bridge
for the explicit exposed definition and invokes the existing *generic*
`escape_probability` theorem directly. No equality of those two opaque
symbols is assumed; the requested mathematical sign comparison and
exact probability are proved. At integration the coordinator can
expose the original definition and eliminate the duplicate name if
desired.

### 5. Assembly and general normal truth

`mle_unconditional` combines consistency, both local expansions and
the exact bridge. `shape_unconditional` writes the shape limit
directly as the pushforward of N(0,2/3) under the positive part.

`mle_unconditional_normal` applies the existing standardization
identities for observations and parameters. The log-density shift is
constant in the transformed parameter, and the domain is invariant.
The newly merged `Equivariance.maxOn_equiv` transfers every global
maximizer in both directions and hence the maximization-in-probability
assumption. The sample law and independence are transported exactly.
`Equivariance.consistent_affine` and `Equivariance.affine_limit`
transport the standardized estimator's consistency and root-n limit
back to the original normal truth. The shape is unchanged pointwise,
so the exact face probability and censored-normal limit transfer as
well.

## Open items

None of the four mathematical obligations from the original TASK-634
brief remains open. The old opaque-name equality mentioned above is
an integration/interface issue, not an analytic or stochastic
hypothesis in the new theorems. The usual assumption of a measurable
maximizing sequence is retained, as in the generic MLE theory; numerical
fitter correctness and finite-sample existence are distinct tasks.

## Checks

All Lean checks used the CPU wrapper, nice 10, LEAN_NUM_THREADS=1,
and one Lean invocation at a time. No C++/R/JS builds, commits, or board
edits. No Mathlib rebuild or Lake dependency update.

| Check | Result | Wall time | Max RSS (KB) |
|---|---|---:|---:|
| Preliminary merged umbrella rebuild | success, 8648 jobs | 20.46 s | 1,738,976 |
| Final direct module check with temporary axiom audit | success | 13.30 s | 2,040,748 |
| Slowest iterative invocation (including failed proof attempts) | one module | 14.60 s | 2,028,320 |
| Final umbrella build with temporary import | success, 8650 jobs | 17.24 s | 1,853,364 |

The sole new module was also the slowest new module; Lake built it in
12 s. Both the merged umbrella build and the final build succeeded.
The final temporary umbrella import was removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The direct audit
printed:

```
'Asymptotics.Face.StudentT.mle_unconditional' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Face.StudentT.shape_unconditional' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Face.StudentT.mle_unconditional_normal' depends on axioms: [propext, Classical.choice, Quot.sound]
```

There is no `sorryAx` or added axiom dependency. The temporary audit
commands were removed.

## Exact public theorem statements

Copied from the new Lean module, omitting proof bodies only.
The namespace is `Asymptotics.Face.StudentT` and V is
`EuclideanSpace ℝ (Fin 3)`. All statements below are proved.

### global_logDensity_upper

```lean
theorem global_logDensity_upper :
    ∃ B : ℝ, ∀ x : ℝ, ∀ p : V, p ∈ domain →
      logDensity x p ≤ B - p 1 -
        Real.log (1 + ((x-p 0)*Real.exp (-p 1))^2/2)
```

### tail_penalty_lower

```lean
theorem tail_penalty_lower {x m η δ : ℝ} (hδ : 0 < δ)
    (hx : δ ≤ |x-m|) :
    Real.log (δ^2/2) - 2*η ≤
      Real.log (1 + ((x-m)*Real.exp (-η))^2/2)
```

### confinement_from_penalties

```lean
theorem confinement_from_penalties {p : V}
    {B L A c d K : ℝ} (hc : 1/2 < c)
    (hA : 0 ≤ A)
    (hcomp : L ≤ B - p 1 - A)
    (hscale : c*(Real.log (d^2/2)-2*p 1) ≤ A)
    (hloc : c*Real.log (1 + (max 0 (|p 0|-K)*Real.exp (-p 1))^2/2) ≤ A) :
    p 1 ≤ B-L ∧
    (L-B+c*Real.log (d^2/2))/(2*c-1) ≤ p 1 ∧
    |p 0| ≤ K + Real.sqrt (2*Real.exp ((B-L-
        (L-B+c*Real.log (d^2/2))/(2*c-1))/c)) * Real.exp (B-L)
```

### logDensity_integrable

```lean
theorem logDensity_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (gaussianReal 0 1)
```

### compact_exclusion

```lean
theorem compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    ∃ R : ℝ, 0 ≤ R ∧ Excludes P (meanGap sample logDensity (0 : V))
      (domain \ Metric.closedBall 0 R) 1
```

### compact_localization

```lean
theorem compact_localization {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    ∃ R : ℝ, 0 ≤ R ∧
      Tendsto (fun n ↦ P {ω | R < ‖m.estimate n ω‖}) atTop (𝓝 0)
```

### student_kernel_integral

```lean
theorem student_kernel_integral {a t : ℝ} (ha : 1/2 < a) (ht : 0 < t) :
    (∫ x : ℝ, (1+t*x^2)^(-a)) =
      Real.sqrt (Real.pi/t)*Real.Gamma (a-1/2)/Real.Gamma a
```

### truth_density

```lean
theorem truth_density (x : ℝ) :
    Real.exp (logDensity x (0 : V)) = gaussianPDFReal 0 1 x
```

### density_integral

```lean
theorem density_integral {p : V} (hp : p ∈ domain) :
    (∫ x, Real.exp (logDensity x p)) = 1
```

### likelihood_ratio_normalized

```lean
theorem likelihood_ratio_normalized {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ Real.exp (logDensity x p-logDensity x 0)) (gaussianReal 0 1) ∧
    (∫ x, Real.exp (logDensity x p-logDensity x 0) ∂gaussianReal 0 1) = 1
```

### population_strict

```lean
theorem population_strict {p : V} (hp : p ∈ domain) (hne : p ≠ 0) :
    (∫ x, logDensity x p ∂gaussianReal 0 1) <
      (∫ x, logDensity x 0 ∂gaussianReal 0 1)
```

### population_continuousOn

```lean
theorem population_continuousOn (R : ℝ) (hR : 0 ≤ R) :
    ContinuousOn (fun p : V ↦ ∫ x, logDensity x p ∂gaussianReal 0 1)
      (domain ∩ Metric.closedBall 0 R)
```

### population_gap

```lean
theorem population_gap (R : ℝ) (hR : 0 ≤ R) :
    ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ p : V, p ∈ domain → ‖p‖ ≤ R → ε ≤ ‖p‖ →
      (∫ x, logDensity x p ∂gaussianReal 0 1)+δ ≤ (∫ x, logDensity x 0 ∂gaussianReal 0 1)
```

### consistent

```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate 0
```

### directional_hessian_lln

```lean
theorem directional_hessian_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) (h : V) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean sample (fun x ↦ hessianQuadratic x h) n ω)
      atTop (𝓝 (-⟪information h,h⟫))
```

### logDensity_gradient_within

```lean
theorem logDensity_gradient_within (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivWithinAt (logDensity x)
      (∑ i : Fin 3, gradientCoord x p i • coordCLM i) domain p
```

### gradientCoord_zero

```lean
theorem gradientCoord_zero (x : ℝ) (i : Fin 3) : gradientCoord x 0 i = score x i
```

### gradientCoord_deriv_zero

```lean
theorem gradientCoord_deriv_zero (x : ℝ) (i : Fin 3) :
    HasFDerivAt (fun p ↦ gradientCoord x p i) (hessianRow x i) (0 : V)
```

### hessianRow_mean

```lean
theorem hessianRow_mean (i : Fin 3) :
    (∫ x, hessianRow x i ∂gaussianReal 0 1) = -(coordCLM i).comp information
```

### gradient_uniform_event

```lean
theorem gradient_uniform_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ r > (0:ℝ), r ≤ 1 ∧ ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → ∀ p : V, p ∈ domain → ‖p‖ ≤ r → ∀ i : Fin 3,
        |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
          empiricalMean sample (fun x ↦ score x i) n w + information p i| ≤ ε*‖p‖
```

### mean_likelihood_remainder

```lean
theorem mean_likelihood_remainder {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω)
    {p : V} (hp : p ∈ domain) {ε : ℝ} (hε : 0 ≤ ε)
    (hgrad : ∀ t ∈ Icc (0:ℝ) 1, ∀ i : Fin 3,
      |empiricalMean sample (fun x ↦ gradientCoord x (t • p) i) n w -
        empiricalMean sample (fun x ↦ score x i) n w + information (t • p) i| ≤ ε*‖t • p‖) :
    |empiricalMean sample (fun x ↦ logDensity x p) n w -
      empiricalMean sample (fun x ↦ logDensity x 0) n w -
      ⟪empiricalMean sample score n w,p⟫ + ⟪information p,p⟫/2| ≤ 3*ε*‖p‖^2
```

### contrast_remainder_on_event

```lean
theorem contrast_remainder_on_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) {n : ℕ} (hn : 0 < n) (w : Ω)
    {ε r : ℝ} (hε : 0 ≤ ε) {h : V} (hh : h ∈ localDomain domain 0 n)
    (hsmall : ‖h‖ ≤ scale n*r)
    (hgrad : ∀ p : V, p ∈ domain → ‖p‖ ≤ r → ∀ i : Fin 3,
      |empiricalMean sample (fun x ↦ gradientCoord x p i) n w -
        empiricalMean sample (fun x ↦ score x i) n w + information p i| ≤ ε*‖p‖) :
    |contrast sample logDensity 0 n w h -
      criterion information (normalizedScore sample score n w) h| ≤ 3*ε*‖h‖^2
```

### joint_expansions

```lean
theorem joint_expansions {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    UniformExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) ∧
    RelativeExpansion P (localDomain domain 0) (contrast sample logDensity 0)
      information (normalizedScore sample score) positiveInformation.curvature
```

### membership_of_gradient_error

```lean
theorem membership_of_gradient_error (h z g : V) {ε : ℝ}
    (hh : 0 ≤ h 2) (_hε : 0 ≤ ε)
    (hnuis : g 1 = 0) (hshape : g 2 ≤ 0)
    (hinterior : 0 < h 2 → g 2 = 0)
    (he1 : |g 1 - (z 1 - (2*h 1+2*h 2))| ≤ ε)
    (he2 : |g 2 - (z 2 - (2*h 1+7/2*h 2))| ≤ ε)
    (haway : 2*ε < |z 2-z 1|) :
    h 2 = 0 ↔ z 2-z 1 ≤ 0
```

### maximizer_gradient_signs

```lean
theorem maximizer_gradient_signs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (gaussianReal 0 1)) (n : ℕ) (w : Ω)
    {p : V} (hp : p ∈ domain) (ht : p 2 < 1)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n w) domain p) :
    empiricalMean sample (fun x ↦ gradientCoord x p 1) n w = 0 ∧
    empiricalMean sample (fun x ↦ gradientCoord x p 2) n w ≤ 0 ∧
    (0 < p 2 → empiricalMean sample (fun x ↦ gradientCoord x p 2) n w = 0)
```

### efficientScoreStat_clt

```lean
theorem efficientScoreStat_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (efficientScoreStat sample) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2/3))
```

### efficient_bridge

```lean
theorem efficient_bridge {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦
        P {ω | ¬ (m.estimate n ω 2 = 0 ↔ efficientScoreStat sample n ω ≤ 0)})
      atTop (𝓝 0)
```

### mle_unconditional

```lean
theorem mle_unconditional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop projected (fun _ ↦ P)
      gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1/2))
```

### shape_unconditional

```lean
theorem shape_unconditional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P (gaussianReal 0 1))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (n:ℝ)*m.estimate n w 2) atTop
      (fun z : ℝ ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 (2/3))
```

### mle_unconditional_normal

```lean
theorem mle_unconditional_normal {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain est) :
    Consistent P est.estimate (normalTruth m η) ∧
    TendstoInDistribution (rootNError est.estimate (normalTruth m η)) atTop
      (fun z ↦ normalJacobian (-η) (projected z)) (fun _ ↦ P) gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {w | est.estimate n w 2 = 0}) atTop (𝓝 (1/2)) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (n:ℝ)*est.estimate n w 2) atTop
      (fun z : ℝ ↦ max 0 z) (fun _ ↦ P) (gaussianReal 0 (2/3))
```

