# TASK-684 — support-change continuation

Date: 2026-12-05. Worktree `codex/asymp-supp2`. Two of the 24 targeted coverage rows are now closed. This is a partial
research result, not a claim that all targeted rows have been completed. In particular, a local likelihood experiment, a score CLT, a
population contrast, or a marginal endpoint law is not a joint global
estimator theorem. No coverage status was edited.

The earlier TASK-675 source files and eighth-continuation ledger were used as
the starting point. The worktree had the sources but lacked a number of their
compiled objects; rebuilding the existing umbrella restored these prerequisites
(see verification). The new modules are independent namespaces under
`Asymptotics/Families/`.

## Tukey lambda

### Fractional location and endpoints

`TukeyFractionalMarkSplit.folded_mark_split` proves the complete exact
one-observation sign/nearest-distance splitting, on **all measurable distance
sets**, not only on fixed asymptotic rare cells. It reuses
`subuniform_reflect_law`, the folded distance map and the actual density
measure. Each mark has half the folded probability, and the midpoint has
zero mass. Thus the mark factorization needed to construct the two
compensated Poisson sums is now available without a separate assumption of
mark independence.

For held scale and shape, the earlier actual root crossing and
`fractionalLocation_tight` already give the rate (n^\lambda);
they do not give the law. To finish the row, the two marks' **joint
compensated shifted inverse sums** must converge with opposite signs and
their simultaneous feasibility event. The residual estimates and fixed
finite-cell Poisson theorem in the preceding modules do not by themselves
give that convergence. A two-endpoint fit also needs simultaneous
localization and selection in the two-dimensional moving domain.

For varying shape, the previous actual truth score CLT at the critical
shape and fixed-endpoint shape score at fractional shapes remain the
appropriate starting points. The missing uniform mixed-rate likelihood
expansion is not replaced by those CLTs. In the normalized coordinates,
outward endpoint errors (q_L,q_R) give radius
(1+(q_L+q_R)/2) and location (1+(q_R-q_L)/2).
The shape score has information (I_\lambda) given by its variance in
the fixed-endpoint chart; the critical edge scores have independent
unit Gaussian limits at their specified normalization. In the fractional
case the endpoint experiment is not Gaussian, so a Fisher matrix for
those coordinates is inappropriate. With scale held, the exact relation
\(\sigma=\lambda\,\text{radius}\) couples the shape to the endpoint
sum; with centre held the endpoint shifts coincide. Neither constraint
is addressed by an unconstrained three-score CLT.

The existing held jump-shape contact theorem covers every `lambda>2`;
for `1<lambda<2` exact endpoint-contact selection and the rate are known,
but the relative heights are not. In particular the previous bounded
variation argument for the smooth branch cannot be used for the
singular-score branch at or below 3/2.

### Uniform aliases

`TukeyPrincipalAlias.uniform_alias_law` proves equality of the two
quantile-pushforward laws for shape 1 at scale (s) and shape 2 at
scale (2s). The actual free-shape domain caps shape at 1 even when
location is held. The new `alias_two_incompatible` proves that a
sequence reporting shape in this branch with probability tending to one
cannot be consistent for the shape-2 representation. This resolves the
**incompatible shape-2 subcase** in both combined coverage rows. It does not
resolve the shape-1 subcase. The latter still needs localization of the
one-sided shape direction and endpoint-profile competition; unrestricted
alias nonidentifiability is not an argument against inference on the
principal branch selected by the fitter.

Escapes/envelopes: the established Tukey confinement and bounded-cap
arguments use the scale/peak bounds, control negative-shape collapse,
and exploit the actual supported quantile graph. The freely fitted
([-1,1]) branch with location free excludes the unrestricted
large-positive-shape central spike; the lower shape restriction is
removed when location is held. At the uniform law shape two is not a
free-shape escape on the fitted branch. The remaining work concerns
local escape/contact selection and, in the held-location wider shape
domain, the relevant global confinement. No additional uniform
boundary envelope for variable shape is proved here.

## Double Pareto

The actual log-observation profile from the existence library is reused.
Translate the sample so its minimum is zero, put (M=\bar x), and write
(L(c),R(c)) for the mean left and right deviations. Then
(R=M-c+L). The left face is (\log(1/M)-1), approached by an infinite
left rate. The other face follows by exact reflection. The profile on
finite knots uses (-1-2\log(\sqrt L+\sqrt R)).

`DoubleParetoFaceCompetition.compare_left_face` proves the *exact*
competition criterion
$$
 H(0,M)\leq H(L,R)
 \quad\Longleftrightarrow\quad L\leq M,\quad
 2\sqrt{ML}\leq c.
$$
Consequently any finite global joint maximizer at a knot satisfies
(4 M T_n(v)\leq v^2), with (v=nc) relative to the sample
minimum and (T_n(v)=\sum_i(v-nx_i)_+).
In fact it must have (4M\leq v\) and (c\leq2M).
The strict reverse inequality at every interior knot is a finite-sample
nonattainment certificate. Equality is intentionally not excluded:
an interior knot tying a face attains the supremum. For held surviving
rate (b), the actual finite fit necessarily satisfies
(4T_n(v)\leq b v^2). The proof uses the existence library's held-rate
maximizer characterization and the logarithmic inequality
\(-\log(a/(a+b))\geq b/(a+b)\), followed by AM–GM.

`exponential_population_gap` proves the strict profile comparison
for the population deviations (L=c-M+Me^{-c/M},R=Me^{-c/M})
at every (c>0). This is the algebraic population gap, not yet the
uniform empirical confinement theorem. The exact finite-sample compact
bound and population gap reduce the required outer localization to a
uniform law for the empirical deviations. Near the edge the remaining
rate-localization problem is to exclude competitive knots with
(nc\to\infty), by a uniform lower bound on their integrated empirical
counts; neither the pointwise Poisson law nor the compact bound does this.

`DoubleParetoBoundaryLaplace` establishes the actual one-point integral
change of variables and the Laplace transform of (T_n(v)) under
exponential log data with rate (b), with limit
$$
 \exp\left\{-b\int_0^v [1-e^{-t(v-y)_+}]\,dy\right\},\qquad t,v\geq0.
$$
It also proves the joint rare-cell counts on the (n)-scaled physical
log edge with rates (b\) times the cell lengths, by the existing
rare-box theorem. These facts move beyond the prior deterministic
sequential profile limit. They do not prove a functional contrast
limit globally, a unique limiting winner against the attained/escaping
face, or its selection probability. At (T=0) the leaving-rate
coordinate is infinite, not a finite MLE. Selection/nonattainment must
be represented explicitly; conditioning a priori on almost-sure
existence of a finite MLE would be inappropriate.

Escapes/envelopes: the exact conditional profile and its knot maximum
bound all positive rates; the two zero-deviation end knots represent
the two escaping faces. The new comparison and compact bounds exploit
that envelope rather than introducing a guessed compact scale range.
A stochastic outer and inner localization still remains. On the
original observation scale the log-threshold must be multiplied by
the true physical threshold in its derivative transfer. The surviving
exponent, when free, has candidate root-(n) bulk variance (b^2)
(rate parametrization); the joint bulk/edge limit and estimator
transfer are not proved. Reflection exchanges left and right for
the two power-member rows.

## Half-t

`HalfTEndpointPerturbation.endpoint_shift_bound` is a whole-likelihood
deterministic inequality on the actual restricted fitted branch
`nu>=1`. Increasing the feasible lower endpoint from `mu` to `m`
improves likelihood by at most
(2(m-\mu)\sum_i(x_i-\mu)/\sigma^2),
uniformly in `nu`, including along the half-normal escape.
This applies where a first moment is useful; at `nu=1` one cannot
assume that population first moment is finite. The earlier theorem
exactly identifies every attained global fit endpoint as the sample
minimum and establishes the marginal exponential limit. The endpoint
rate and density parameter are as in TASK-675.

The fitting restriction is real, not merely a regularity convention:
`below_one_incompatible` proves inconsistency for nominal interior
truths with `nu<1` if the reported degrees of freedom satisfy
`nu>=1` with probability tending to one. At `nu=1` the nuisance
shape direction is constrained and not an interior Gaussian.

`HalfTNormalInformation` reuses `hnorm_even_moment` and establishes
the recurrence and moments (1,3,15,105) at orders 2,4,6,8
under the standard half-normal member. The StudentT normal-member
log-scale and reciprocal-df scores are (S_s=x^2-1) and
(S_t=(x^4-2x^2-1)/4). Their checked covariance matrix is
$$
 \begin{pmatrix}2&2\\2&7/2\end{pmatrix}.
$$
The efficient reciprocal-df score after projecting out scale is
(S_t-S_s), with information (3/2). In reported scale rather
than log-scale the usual Jacobian divides the scale row and column
by the true scale. The checked `normal_shape_score_joint`
is an actual marginal inverse-df truth score CLT (variance (7/2))
joint with the endpoint exponential limit at unit scale; they are
independent. It is not the projected estimator law.

Escapes/envelopes: the existence library provides exact endpoint
improvement, scale collapse criterion, and the half-normal limit.
The endpoint perturbation bound is uniform in the degrees of freedom.
The previous half-t held-shape scale equation plug-in results and
Student nuisance machinery can be reused, but the two-dimensional
varying-df global nuisance profile separation and local random-shift
uniform Hessian expansion have not been filled in. At the normal face
one must admit the face coordinate and establish the joint constrained
projection and attainment/escape rule. Thus all three rows remain
open as joint estimator rows.

## Bhattacharjee

### Uniform member

`BhattUniformLayer` establishes the physical endpoint/smoothing
chart `localParam L R l r tau n`, with endpoints shifted by
(l/n,r/n) and smoothing scale (	au/n). Its exact density is
the difference of the two actual Gaussian CDFs divided by the
moving support width. For a left inward distance (y/n) the density
tends to
(Phi((y-l)/\tau)/(R-L)); on the right it tends to
((1-\Phi((-y-r)/\tau))/(R-L)). The sample-size width drift is
(-(r-l)/(R-L)).

The new log-mass separation inequality quantifies the interaction of
the two leakage tails. Using the existing Gaussian Mills asymptotics
and a uniform bound across the true interval, `whole_log_mass_separation`
proves the sum of interactions tends to zero for **every deterministic
data sequence inside the uniform support**, at each fixed local
displacement and positive `tau`. Consequently
`local_likelihood_drift` gives the actual log-likelihood contrast
relative to the uniform law minus its left and right log-CDF sums;
it converges to the width drift. This supplies a family-specific
boundary layer and a whole-sample remainder, not merely the normalizing
density at a single observation.

The old strict finite-fit width upper bound against the empirical
uniform cover is retained. A lower width bound, global tightness of
both endpoints and scaled smoothing, the two-sided stochastic
log-CDF functional limit (including `tau=0`), and finite-vs-face
argmax selection are still missing. The held-location constraint is
the tangent (l+r=0), not independent free endpoint movement.
The uniform face benchmark law from TASK-675 is not the finite-fit
law. There is no ordinary Fisher matrix for the boundary endpoint
experiment. The held-width uniform nonattainment theorems from the
previous task are unaffected and are not among the present six
open Bhatt rows.

Escapes/envelopes: the strict density cap (1/(2a)) and scaled
Gaussian peak cap bound diverging half-width and smoothing scale,
respectively. The existing compact confinement at positive
smoothing uses Gaussian tail and linear location bounds; these are
not automatically sufficient to exclude shrinking smoothing at
uniform truth. The present log-mass separation is valid on the fixed
local chart and controls the overlap, not the escaping chart itself.

### Normal member

`BhattNormalContrast.normal_ratio_integral` proves the exact
density ratio to the normal member:
$$
 \frac{f(x;a,m,s)}{f(x;0,m,s)}
 =\frac12\int_{-1}^1
   \exp\{-z t u-t^2u^2/2\}\,du,\quad z=(x-m)/s,\ t=a/s.
$$
It includes zero width. Differentiation under the fixed interval
integral is justified by compact bounds on continuous integrand
derivatives. The first derivative is zero, the second is
((z^2-1)/3), and the fourth is ((z^4-6z^2+3)/5).
The checked pointwise squared physical width **log-likelihood**
coefficient is
(S_{a^2}=(((x-m)/s)^2-1)/(6s^2)).
The normal truth at `(0,0,1)` is precisely the standard Gaussian
measure; its squared-width score has zero mean, variance (1/18),
and an actual score CLT. With held scale (s), information for
squared width is (1/(18s^4)); with free scale the score is a multiple
of the ordinary Gaussian scale score, so the second-order chart
is rank deficient. The fourth derivative identifies the Hermite-4
direction in the density ratio; the variance-matched chart and its
full local expansion, not that derivative alone, are needed for
the free-scale `a^4` seam.

The existing `BhattNormalConsistency.held_consistent` gives
consistency in every held slice. To obtain the actual MLE law one still
needs integrably dominated local remainder bounds uniform in the
squared-width chart (held scale), or in the variance-matched quartic
chart (free scale), followed by the constrained argmax and square/fourth
root transfer. The initial pointwise derivative results were not sufficient by themselves.
The subsequent held-scale closure below supplies the uniform expansion and
actual estimator transfer for the two held-scale regimes. The free-scale
quartic chart remains open.

## Principal new theorem statements (copied from sources)

### TukeyPrincipalAlias

```lean
theorem uniform_alias_law (m s : ℝ) :
    boundedQuantileLaw m s 1 = boundedQuantileLaw m (2*s) 2
```

```lean
theorem alias_two_incompatible {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (m : EstimatorSequence Ω ℝ)
    (hm : Tendsto (fun n ↦ P {ω | m.estimate n ω≤1}) atTop (𝓝 1)) :
    ¬ Consistent P m.estimate 2
```

### TukeyFractionalMarkSplit

```lean
theorem folded_mark_split {l : ℝ} (hl : 0<l) (h1 : l<1) {T : Set ℝ}
    (hT : MeasurableSet T) :
    let μ := law (subuniformParam l)
    μ (nearestEdge ⁻¹' T ∩ Iio 1) = (1/2:ℝ≥0∞)*μ (nearestEdge ⁻¹' T) ∧
    μ (nearestEdge ⁻¹' T ∩ Ioi 1) = (1/2:ℝ≥0∞)*μ (nearestEdge ⁻¹' T)
```

### DoubleParetoFaceCompetition

```lean
theorem compare_left_face {L R M c : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R)
    (hM : 0 < M) (hLR : 0 < L+R) (he : R=M-c+L) :
    height 0 M ≤ height L R ↔
    L ≤ M ∧ 2*sqrt M*sqrt L ≤ c
```

```lean
theorem competitive_knot_bound {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i, x i=0) (hx : ∀ i, 0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    4*mean x*edgeSum x ((n:ℝ)*p.1) ≤ ((n:ℝ)*p.1)^2
```

```lean
theorem no_finite_fit_of_strict_edge_penalty {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i, x i=0) (hx : ∀ i, 0≤x i)
    (hpen : ∀ j : Fin n, (∃ i,x i<x j) → (∃ i,x j<x i) →
      ((n:ℝ)*x j)^2 < 4*mean x*edgeSum x ((n:ℝ)*x j)) :
    ¬ ∃ p∈domain, IsMaxOn (jointLik x) domain p
```

```lean
theorem held_right_fit_bound {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    {a b c : ℝ} (ha : 0<a) (hb : 0<b)
    (hm : ∀ d r,0<r → logLik x d r b≤logLik x c a b) :
    4*edgeSum x ((n:ℝ)*c)≤b*((n:ℝ)*c)^2
```

```lean
theorem finite_fit_minimum_separation {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    4*mean x ≤ (n:ℝ)*p.1
```

```lean
theorem finite_fit_upper_location {n : ℕ} (hn : 0<n) {x : Fin n→ℝ}
    (hz : Nonconstant x) (hzero : ∃ i,x i=0) (hx : ∀ i,0≤x i)
    (p : ℝ×ℝ×ℝ) (hp : p∈domain) (hm : IsMaxOn (jointLik x) domain p) :
    p.1≤2*mean x
```

```lean
theorem exponential_population_gap {M c : ℝ} (hM : 0<M) (hc : 0<c) :
    height (c-M+M*exp (-c/M)) (M*exp (-c/M)) < height 0 M
```

### DoubleParetoBoundaryLaplace

```lean
theorem edge_sum_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b v t : ℝ} (hb : 0<b) (hv : 0≤v) (ht : 0≤t)
    (s : IIDSample P (expMeasure b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-t*edgeSum (fun i : Fin n ↦ s.obs i w) v) ∂P)
      atTop (𝓝 (exp (-exponent b v t)))
```

```lean
theorem exponential_box_counts {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {b : ℝ} (hb : 0<b) (s : IIDSample P (expMeasure b))
    {J : Type*} [Fintype J] (a d : J→ℝ) (ha : ∀ j,0≤a j) (had : ∀ j,a j≤d j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (d j)) (Ioc (a k) (d k))))
    (k : J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈Ioc (a j/n) (d j/n))).card=k j})
      atTop (𝓝 (∏ j : J,(poissonMeasure (b*(d j-a j)).toNNReal).real {k j}))
```

### HalfTEndpointPerturbation

```lean
theorem endpoint_shift_bound {n : ℕ} (x : Fin n → ℝ)
    {μ m ν s : ℝ} (hν : 1≤ν) (hs : 0<s) (hm : μ≤m)
    (hx : ∀ i,m≤x i) :
    0 ≤ UnivariateML.SkewLSHalfT.logLik x m ν s -
        UnivariateML.SkewLSHalfT.logLik x μ ν s ∧
    UnivariateML.SkewLSHalfT.logLik x m ν s -
        UnivariateML.SkewLSHalfT.logLik x μ ν s ≤
      2*(m-μ)/(s^2) * ∑ i,(x i-μ)
```

```lean
theorem below_one_incompatible {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : ℝ} (hν : ν<1)
    (m : EstimatorSequence Ω ℝ)
    (hm : Tendsto (fun n ↦ P {w | 1≤m.estimate n w}) atTop (𝓝 1)) :
    ¬ Consistent P m.estimate ν
```

### HalfTNormalInformation

```lean
theorem normal_even_moments [IsProbabilityMeasure Q] :
    (∫ x, x^2 ∂Q)=1 ∧ (∫ x, x^4 ∂Q)=3 ∧
    (∫ x, x^6 ∂Q)=15 ∧ (∫ x, x^8 ∂Q)=105
```

```lean
theorem score_products [IsProbabilityMeasure Q] :
    (∫ x, scaleScore x ∂Q)=0 ∧ (∫ x, shapeScore x ∂Q)=0 ∧
    (∫ x, (scaleScore x)^2 ∂Q)=2 ∧
    (∫ x, scaleScore x*shapeScore x ∂Q)=2 ∧
    (∫ x, (shapeScore x)^2 ∂Q)=7/2
```

```lean
theorem normal_shape_score_joint {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0<sqrt (2/Real.pi) by positivity)
    TendstoInDistribution (fun (n:ℕ) ω ↦ ((n:ℝ)*sampleMin s n ω,
      normalizedScore s shapeScore n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (sqrt (2/Real.pi))).prod (gaussianReal 0 ((7/2:ℝ).toNNReal)))
```

### BhattUniformLayer

```lean
theorem left_layer_limit {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ) (y : ℝ) :
    Tendsto (fun n : ℕ ↦ density (L+y/n) (localParam L R l r τ n))
      atTop (𝓝 (Φ ((y-l)/τ)/(R-L)))
```

```lean
theorem right_layer_limit {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ) (y : ℝ) :
    Tendsto (fun n : ℕ ↦ density (R-y/n) (localParam L R l r τ n))
      atTop (𝓝 ((1-Φ ((-y-r)/τ))/(R-L)))
```

```lean
theorem width_drift_limit {L R l r : ℝ} (hLR : L<R) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(log (R-L)-log (width L R l r n)))
      atTop (𝓝 (-(r-l)/(R-L)))
```

```lean
theorem whole_log_mass_separation {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ)
    (X : (n : ℕ)→Fin n→ℝ) (hX : ∀ n i,X n i∈Icc L R) :
    Tendsto (fun n : ℕ ↦ ∑ i : Fin n,
      (log (leftMass L l τ n (X n i)) + log (rightMass R r τ n (X n i)) -
        log (leftMass L l τ n (X n i)+rightMass R r τ n (X n i)-1)))
      atTop (𝓝 0)
```

```lean
theorem local_likelihood_drift {L R l r τ : ℝ} (hLR : L<R) (hτ : 0<τ)
    (X : (n : ℕ)→Fin n→ℝ) (hX : ∀ n i,X n i∈Icc L R) :
    Tendsto (fun n : ℕ ↦
      (∑ i : Fin n, (fitLog (X n i) (localParam L R l r τ n)+log (R-L))) -
      ∑ i : Fin n,(log (leftMass L l τ n (X n i))+log (rightMass R r τ n (X n i))))
      atTop (𝓝 (-(r-l)/(R-L)))
```

### BhattNormalContrast

```lean
theorem normal_ratio_integral {a m s : ℝ} (ha : 0≤a) (hs : 0<s) (x : ℝ) :
    fitDensity x (a,m,s) / fitDensity x (0,m,s) =
      (∫ u in (-1:ℝ)..1,
        exp (-((x-m)/s)*(a/s)*u-(a/s)^2*u^2/2))/2
```

```lean
theorem average_normal_derivatives (z : ℝ) :
    HasDerivAt (average z) 0 0 ∧
    HasDerivAt (averageD z) ((z^2-1)/3) 0
```

```lean
theorem average_fourth_at_normal (z : ℝ) :
    HasDerivAt (averageDDD z) ((z^4-6*z^2+3)/5) 0
```

```lean
theorem reported_squared_width_log_coefficient {s : ℝ} (hs : 0<s) (m x : ℝ) :
    Tendsto (fun a : ℝ ↦ (fitLog x (a,m,s)-fitLog x (0,m,s))/a^2)
      (𝓝[>] 0) (𝓝 ((((x-m)/s)^2-1)/(6*s^2)))
```

```lean
theorem widthSq_moments :
    MemLp widthSqScore 2 (law (0,0,1)) ∧
    (∫ x,widthSqScore x ∂law (0,0,1))=0 ∧
    Var[widthSqScore;law (0,0,1)]=1/18
```

```lean
theorem widthSq_score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (law (0,0,1))) :
    TendstoInDistribution (normalizedScore s widthSqScore)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal))
```


## Continuation: closure of the held-scale normal Bhatt rows

The remaining held-scale question was addressed by continuing beyond the
pointwise derivative pass. Four additional new modules now supply the
uniform expansion and genuine global maximizer transfers.

### Explicit uniform local envelope

BhattNormalLogTaylor differentiates the actual fixed-interval Gaussian
ratio through the logarithm to fifth order. If A is the dimensionless
density ratio, R_k=A^(k)/A, and B(z)=1+|z|, the exact derivative
recurrence and polynomial integrands imply, for |t|<=1,

* |R_1| <= B, |R_2| <= 2 B^2, |R_3| <= 4 B^3,
  |R_4| <= 10 B^4, |R_5| <= 26 B^5;
* the fifth derivative of H=log A is bounded by 500 B^5
  uniformly for every real observation and all such t.

This bound uses the ratio of integrals against the positive kernel:
the possibly large exponential factors cancel, leaving a polynomial
Gaussian-integrable envelope. The fourth-order expansion proved by
log_taylor_bound is, for 0<=t<=1,

$$
|H(z,t)-t^2 S(z)-t^4 C(z)|\le 500(1+|z|)^5t^5,
$$

where S(z)=(z^2-1)/6 and C(z)=(-z^4-4z^2+2)/180.
At standard Gaussian truth, E[S]=0, Var[S]=1/18,
E[C]=-1/36. The envelope is integrable (dominated by
16000(1+z^6)). The uniform deterministic bound therefore supplies
the relative and compact-window expansion directly after the LLN,
without a hypothetical stochastic process hypothesis.

### Held mu and sigma: actual quartic-root half-width

BhattHeldNormalWidth first applies the old global exclusion theorem
to the isometric held-nuisance slice. The log contrast is then written,
with w=sqrt(n)*a^2 in standard coordinates, as
w S_n + w^2 C_n plus an error bounded by a w^2 E_n.
Comparison with the actual feasible zero-width truth bounds w
by the tight score on high-probability events. Comparison with the
exact positive-part Gaussian trial proves the projected linearization
W_n - max(0,18 S_n) -> 0 in probability. No rate for the estimator
was assumed. The square-root continuous mapping and the actual
global feasibility event transfer back to reported width; affine
equivariance transfers to arbitrary held mu and sigma.

For Z~N(0,1/18), the reported limit at physical scale sigma is

$$
n^{1/4}\hat a \Rightarrow
\sigma\sqrt{\max(0,18Z)}.
$$

The squared physical width information is 1/(18 sigma^4). The atom
at zero in the limiting distribution is inherent in the
one-sided seam. This is a completed row in the README's sense:
consistency and the actual estimator limit for every measurable
sequence maximizing with probability tending to one.

In addition, BhattHeldNormalExistence proves a jointly continuous
clipped likelihood, a measurable finite maximizer on a
data-dependent compact interval (using the strict width cap),
and lifts it to a measurable exact maximizing estimator sequence.
This establishes existence separately, including the zero-width seam.

### Held sigma, free mu and a: actual joint mixed-rate law

BhattHeldScaleNormalJoint reuses the same expansion with residual
x-m. It proves a uniform polynomial bound on the shifted quartic
coefficient and the shifted envelope, and keeps the exact mixed terms
-a^2 u L_n/3 + a^2 u^2/6, where u=sqrt(n)*m and
L_n is the normalized location score. The remainder is bounded on
a neighborhood in terms of the reported mixed chart by

$$
\delta(3+33M)(u^2+v^2),\quad v=\sqrt n\,a^2,
$$

on explicit empirical LLN/score events. The global consistency
theorem is again applied to the actual held slice; comparison with
truth and with the exact feasible two-coordinate trial proves
localization and projected linearization. The Gaussian joint score
CLT is taken from the vendored/previous StudentT normal score theorem
by projecting its first two coordinates (location and scale score,
the latter divided by six). Its covariance in the standard
(location, squared-width) chart is diag(1,1/18), so the coordinates
are independent. The constrained quadratic projection gives
(u,v)=(L_n,max(0,18 S_n)) up to a vanishing error.

In reported physical coordinates, with independent G~N(0,1) and
Z~N(0,1/18), the checked law is

$$
(\sqrt n(\hat\mu-\mu),\ n^{1/4}\hat a)
\Rightarrow (\sigma G,\ \sigma\sqrt{\max(0,18Z)}).
$$

The information for (mu,a^2) is diag(1/sigma^2,1/(18 sigma^4)).
As in the width-only row, the proof handles failure events with
probability tending to zero. The theorem is for every measurable
sequence maximizing in probability. A separate measurable
two-dimensional selector was not formalized in this continuation.

These two rows are closed. The two free-scale normal rows still need
the variance-matched quartic-width chart and an eighth-order
uniform expansion/argmax transfer; the held-scale argument is
not a proof for free sigma. All other remaining rows retain the
specific mathematical gaps above.

### Principal closure theorem statements (copied)

**BhattNormalLogTaylor**

```lean
theorem log_taylor_bound {z t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    |H z t - t^2*widthSqScore z - t^4*quartic z|≤
      500*(B z)^5*t^5
```

**BhattHeldNormalWidth**

```lean
theorem reported_width_fit_limit {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (a : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample (fun x t ↦ fitLog x (t,m,s)) (Ici 0) a) :
    Consistent P a.estimate 0 ∧
    TendstoInDistribution (fun (n:ℕ) w ↦ sqrt (sqrt (n:ℝ))*a.estimate n w)
      atTop (fun z ↦ s*sqrt (proj z)) (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal))
```

**BhattHeldNormalExistence**

```lean
theorem measurable_width_estimator {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {m s : ℝ} (hs : 0<s)
    (sample : IIDSample P (law (0,m,s))) :
    ∃ a : EstimatorSequence Ω ℝ, ∀ n,∀ᵐ w ∂P,
      a.estimate n w∈Ici 0 ∧
      IsMaxOn (sampleLogLikelihood sample (fun y t ↦ fitLog y (t,m,s)) n w)
        (Ici 0) (a.estimate n w)
```

**BhattHeldScaleNormalJoint**

```lean
theorem joint_criterion_bound (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω)
    {a m : ℝ} (ha : a∈Icc (0:ℝ) 1) (hm : |m|≤1) :
    |contrast s n w (a,m)-
      (U n m*LS s n w-(U n m)^2/2+
       W n a*S s n w+(W n a)^2*C s n w -
       a^2*U n m*LS s n w/3+a^2*(U n m)^2/6)| ≤
      (32*a+|m|)*(W n a)^2*E s n w
```

```lean
theorem physical_joint_fit_limit {m s : ℝ} (hs : 0<s) (sample : IIDSample P (law (0,m,s)))
    (e : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability sample (fun x p ↦ fitLog x (p.1,p.2,s)) D e) :
    Consistent P e.estimate (0,m) ∧
    TendstoInDistribution (fun (n:ℕ) w ↦ (sqrt (n:ℝ)*((e.estimate n w).2-m),
      sqrt (sqrt (n:ℝ))*(e.estimate n w).1))
      atTop (fun z : V ↦ (s*z 0,s*sqrt (proj (z 1/6)))) (fun _ ↦ P)
      (multivariateGaussian (0:V) Face.StudentT.informationMatrix)
```

## Coverage ledger

Target rows are the 24 estimable rows still marked none in the input CSV.
Rate records an already-proved whole-estimator rate without the full target law; it is not credited as a newly closed row. The incompatible subcases of combined rows are noted in the theorem column rather than closing the entire combined row.

| family | regime | point | status | theorem / outstanding obligation |
|---|---|---|---|---|
| bhatt | all free | a=0 normal member | open | BhattNormalContrast.average_fourth_at_normal; variance-matched quartic chart, uniform expansion and projected fit law open |
| bhatt | all free | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast, rate localization and finite/face argmax open |
| bhatt | mu | a=0 normal member | open | BhattNormalContrast.average_fourth_at_normal; variance-matched quartic chart, uniform expansion and projected fit law open |
| bhatt | mu | unif [atlas limit 1] | open | BhattUniformLayer.local_likelihood_drift; two-sided stochastic contrast, rate localization and finite/face argmax open |
| bhatt | mu+sigma | a=0 normal member | lean | BhattHeldNormalWidth.reported_width_fit_limit; BhattHeldNormalExistence.measurable_width_estimator |
| bhatt | sigma | a=0 normal member | lean | BhattHeldScaleNormalJoint.physical_joint_fit_limit |
| dblpareto | all free | pareto [atlas limit 1] | open | DoubleParetoFaceCompetition.competitive_knot_bound; DoubleParetoBoundaryLaplace.edge_sum_laplace, exponential_box_counts; reflection for power; global rate localization and winner law open |
| dblpareto | all free | power [atlas limit 2] | open | DoubleParetoFaceCompetition.competitive_knot_bound; DoubleParetoBoundaryLaplace.edge_sum_laplace, exponential_box_counts; reflection for power; global rate localization and winner law open |
| dblpareto | left_rate | power [atlas limit 2] | open | DoubleParetoFaceCompetition.held_right_fit_bound; DoubleParetoBoundaryLaplace.edge_sum_laplace, exponential_box_counts; reflection for power; global rate localization and winner law open |
| dblpareto | right_rate | pareto [atlas limit 1] | open | DoubleParetoFaceCompetition.held_right_fit_bound; DoubleParetoBoundaryLaplace.edge_sum_laplace, exponential_box_counts; reflection for power; global rate localization and winner law open |
| ht | all free | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below_one_incompatible for nu<1; nuisance global/local transfer at nu>=1 open |
| ht | all free | hnorm [atlas limit 1] | open | HalfTNormalInformation.normal_shape_score_joint; full nuisance projection and fit/face selection open |
| ht | sigma | interior | open | HalfTEndpointPerturbation.endpoint_shift_bound; below_one_incompatible for nu<1; nuisance global/local transfer at nu>=1 open |
| tlambda | all free | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible closes shape-2 subcase; shape-1 principal branch local mixed-rate argmax open |
| tlambda | all free | lambda=1/2 | open | Prior TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and held-coordinate tangent fit selection open |
| tlambda | all free | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated score experiment, varying-shape expansion and tangent localization open |
| tlambda | lambda | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated shifted endpoint scores and 2D fit selection open |
| tlambda | lambda+sigma | 1/2<lambda<1 | rate | Prior TukeyFractionalLocation.fractionalLocation_tight; new folded_mark_split; signed shifted compensated crossing and root distribution open |
| tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | rate | Prior held_scale_location_interval_limit and heldScale_bv_contact_limit for lambda>2; remaining 1<lambda<2 contact height comparison open |
| tlambda | mu | lambda=1 or 2 (uniform representations) | open | TukeyPrincipalAlias.alias_two_incompatible closes shape-2 subcase; shape-1 principal branch local mixed-rate argmax open |
| tlambda | mu | lambda=1/2 | open | Prior TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and held-coordinate tangent fit selection open |
| tlambda | mu | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated score experiment, varying-shape expansion and tangent localization open |
| tlambda | sigma | lambda=1/2 | open | Prior TukeyCriticalShapeJoint.subuniform_critical_shape_joint; uniform mixed-rate expansion and held-coordinate tangent fit selection open |
| tlambda | sigma | 1/2<lambda<1 | open | TukeyFractionalMarkSplit.folded_mark_split; joint compensated score experiment, varying-shape expansion and tangent localization open |

**Accounting:** two newly closed full rows, two rate-only rows (prior evidence), 20 open rows. Two incompatible shape-2 subcases, and the below-one df subcases in the two half-t interior rows, are settled explicitly. No new nonexistence row is claimed; the double-Pareto nonattainment certificate is finite-sample and has no proved limiting probability. These are mathematical gaps, not a claim of impossibility or a tool failure.

## Verification

The existing umbrella prerequisite rebuild passed (11362 jobs, 378.23 s wall, 1980016 KiB peak RSS). It restored missing compiled prior-task objects; no Mathlib rebuild or cache update was requested.

| Direct Lean module | Wall seconds | Peak RSS KiB | Exit code |
|---|---:|---:|---:|
| TukeyPrincipalAlias | 2.40 | 2110208 | 0 |
| TukeyFractionalMarkSplit | 2.38 | 2192728 | 0 |
| DoubleParetoFaceCompetition | 4.02 | 2089500 | 0 |
| DoubleParetoBoundaryLaplace | 2.67 | 2135196 | 0 |
| HalfTEndpointPerturbation | 3.39 | 1822556 | 0 |
| HalfTNormalInformation | 3.72 | 2106820 | 0 |
| BhattNormalContrast | 3.97 | 1897344 | 0 |
| BhattUniformLayer | 4.56 | 1873572 | 0 |

All direct commands used timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <module>, serially. #print axioms for every new theorem reports only propext, Classical.choice, Quot.sound. No proof escapes are present.

The first temporary umbrella attempt appended imports after the existing
public section, which Lean correctly rejected. On retry imports were inserted
in the import block, and that intermediate integrated command passed:
11382 jobs, status 0, 28.78 s wall, 1801668 KiB peak RSS. The later
Bhatt closure modules are included in a further integrated check below.
The original umbrella was restored byte-for-byte; `git diff --exit-code
dev/lean/Asymptotics.lean` passed. Only the new family modules and this report
remain in the worktree. No board edit, coverage edit, commit, push, C++/R/JS
build, or Mathlib update was performed.

Late held-scale normal closure modules, after the first integrated check:

| Direct Lean module | Wall seconds | Peak RSS KiB | Exit code |
|---|---:|---:|---:|
| BhattNormalLogTaylor | 5.02 | 1925788 | 0 |
| BhattHeldNormalWidth | 11.84 | 1923476 | 0 |
| BhattHeldNormalExistence | 3.50 | 1835772 | 0 |
| BhattHeldScaleNormalJoint | 29.25 | 1986980 | 0 |

All four late modules also print only the standard Lean axioms
(propext, Classical.choice, Quot.sound). The ultimate integration with
all twelve new module imports inserted temporarily in the import block
passed **11390 jobs**, exit status 0, **37.36 s wall, 1677272 KiB peak RSS**.
The umbrella was restored and the requested git diff --exit-code check
passed again. No proof escapes or changes to existing source files remain.
The four late modules are within the 1500-line cap; the slowest whole
direct-module check was 29.25 seconds. No board edits or commits were made.
