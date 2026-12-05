# NIG boundary experiments — TASK-685

## Scope and result

Partial formalization across ten new modules. No full global-MLE coverage
row is claimed closed. The work proves a uniform second-order Bessel seam,
the actual normal and IG boundary score derivatives, normal-apex score
moments and positive definite information, held-chart attainability,
boundary block separation in rational-density coordinates (with an
unconditional Cauchy-law instance), and exact submodel likelihood
contrasts and optimizers on the heavy-tailed faces. These are distinct
from global MLE limits. The 12 ledger rows remain open as whole strata;
the nonzero-held-tilt part of the doubly held Cauchy row is incompatible.
The work was performed in successive checked passes, without editing
existing sources or the coverage map.

## Inverse Gaussian face

Use right-oriented coordinates (r=1/alpha), (h=alpha delta^2),
(t=alpha-beta), and threshold mu; reflect for the other orientation.
The existence theorem `NIGFaces.regular_ig_face` proves the density limit,
including the zero-density side. On y>0, the limiting log likelihood is
one half log(h/(2 pi y^3)) + sqrt(2ht) - h/(2y) - ty.
The proved normal-direction score in r at zero is
3/(8y) - 3h/(4y²) + h²/(8y³) - ht²/(2 sqrt(2ht)).
`NIGBoundaryIGSeam.noise_score_limit` proves this as a one-sided
difference quotient of the **actual NIG density** for every y>0. The
rationalized exponent uses Q=sqrt(y²+hr) and
h/(Q+y)+ty-sqrt(2ht-ht²r). The smooth proxy remainder is bounded by
33 r²/(128 Q²), a uniform deterministic bound in the positive support.
The second-order Bessel pass also proves error ≤r³/y³ on y≥r>0
after retaining the term −3r²/(16Q²); this is suitable for an inverse
moment envelope. Positive h and t give exponential tails at both zero and infinity and
hence finite candidate score moments; the moment proofs are still
outstanding. The missing uniform *second-order* expansion includes moving
threshold and leakage across the support. Still needed: covariance
identity, positive definite four-coordinate information, boundary
consistency on the IG support, global root-n localization, and quadratic
cone projection. No cone limit or information matrix is claimed.

## Normal apex

Reuse `moment_chart_onto`, `scaled_interior_accessible`,
`scaled_axis_accessible`, and the held inverse charts in
`NIGNormalChartInverse`. In mean, variance, A, B coordinates, the
all-free shape domain is B>0; equivalently T=A²+B>A².
The scaled domain approaches a half-plane. For held physical location,
the new theorem gives (c₀-mu) z = sqrt(v₀) x for every finite simultaneous
scaled shape limit (x,z), assuming A tends to zero. Thus the held
shape cone cannot be treated as the two-dimensional all-free cone.
Held tilt additionally imposes x=beta sqrt(v₀) z. The doubly held
center at the apex is mu+beta*v₀ by `held_normal_center`.
The new small-root formula in `NIGBoundaryHeldChart` is
2(c-mu)B/(sqrt(v)+sqrt(v-4(c-mu)²B)); it realizes the held-location
constraint whenever the discriminant is nonnegative, including c=mu.
The doubly held chart has exactly free v,B, with A=beta sqrt(v) B and
c=mu+beta v/(1+beta²vB). These are actual feasible parameters.

For standardized x, put D=(1+Ax)²+Bx². The exact standardized log density
from `NIGBoundaryNormalSeam.log_density_chart` is
```
-log(2 pi)/2 - 3 log(D)/4 - x²/(sqrt(D)+1+Ax)
    + log normalized(sqrt(D)/B).
```
The Bessel seam is bounded globally:
1+3/(8z)-15/(128z²) ≤ normalized(z) ≤ 1+3/(8z);
3/(8z)-33/(128z²) ≤ log normalized(z) ≤ 3/(8z).
Replacing the last term by 3B/(8 sqrt(D)) therefore gives error between
-33 B²/(128D) and zero. The actual first-order inward-ray derivative
is proved, with shape scores H3/2 and H4/8 (T and B agree to first
order). The regular normal mean and variance nuisance scores are x and
(x²-1)/2 in standardized displacement and relative variance. Together
these give the proved `ScoreMoments` identity
diag(1,1/2,3/2,3/8). In physical (c,v,A,B) coordinates the first two
entries are 1/v and 1/(2v²), respectively. Shape scores are orthogonal
to both nuisance scores, and the full quotient direction covariance is
positive definite. Held regimes restrict this form to their actual
tangent subspaces; they cannot inherit the all-free shape cone.

A further pass proves the second-order normalized expansion with
remainder ≤105/(1024 z³) and the **cubic log-Bessel** bound
|log normalized(z)−(3/(8z)−3/(16z²))|≤1/z³ for z≥1.
In the normal chart completing the square gives sqrt(D)/B≥1/T,
T=A²+B, uniformly in the observation. Consequently replacing the
Bessel term by 3B/(8 sqrt(D))−3B²/(16D) gives error ≤T³ for T≤1,
*for every real observation*. The new theorem `sample_log_cubic`
bounds the full summed error by nT³ for every sample vector. This
discharges the Bessel-specific obstruction to a root-n bounded local
window, not just a pointwise expansion.

What remains for LAN is the ordinary smooth second-order likelihood
calculus (including joint center and variance variation, uniform
remainder in the elementary log/sqrt/rational terms, and the expected
Hessian identity). What remains for global MLE limits is boundary
trace consistency in the reported coordinates, rate localization across
shrinking shells, and feasible joint Gaussian projection. No LR mixture
or full MLE rate is certified.

## Cauchy top edge

`cauchy_held_tilt` excludes nonzero held beta from this face.
At beta=0 the path remains accessible, with held mu fixing the Cauchy
center. `NIGFaces.cauchy_likelihood_improves` gives strict finite-sample
improvement in all three compatible regimes by varying alpha alone.
It is not a rate theorem. The required extreme-value experiment must
retain the Bessel factor at observations of order n; Taylor expanding
it uniformly in the sample is invalid. `NIGBoundaryCauchy.log_ratio` gives the exact contrast in the full
tilt cone, log scaled(alpha*q)-alpha*q+beta*y+delta*gamma.
`tail_penalty_bounds` uniformly brackets the first two terms between
-z and log(1+z)-z. `cauchy_boundary_exclusion` supplies a positive
mean-likelihood margin for *every compact set of traces* distinguished
from the truth by rational density values, under the actual Cauchy
location-scale law. This is global fixed-distance confinement in
that density chart, without a finite NIG representation. The remaining
local rate problem needs the two-sided Poisson tail limit, compensated
contrast, nuisance transfer and shrinking-window localization. Fisher
information for the indicated extreme experiment is not asserted.

## Skew-Cauchy side and Levy corner

For fixed a=alpha, d=delta, and location, with t=a-beta,
the exact contrast is d sqrt(t(2a-t))-ty. The summed contrast
at t=k/n² is d sqrt(k(2a-k/n²))-k S_n, with
S_n=sum(y_i)/n². This establishes the deterministic normalization
without a Bessel remainder. The fixed-nuisance tilt optimizer is
a S/sqrt(C²+S²), C=n d, S=sum(y_i). The exact inward-rate formula
`skew_rate_identity` rationalizes n²(a-beta_hat); `skew_rate_limit`
proves convergence to a₀d₀²/(2S²) along any path with positive
limit S of the normalized sum and convergent nuisance coordinates.
It is not a stochastic stable law. For negative orientation use
`NIGCollapse.density_reflect`. Held beta requires varying alpha,
so the Bessel term no longer cancels. The existing
`skew_cauchy_improves_fixed_tilt` gives strict improvement but
not the required uniform rate estimate. Missing stable convergence
of the oriented sums, tightness/transfer for fitted a,d,mu, and
control of all competing traces. Finite tangent-coordinate information
and independence of the bulk and stable limit are not proved.

For Levy, the exact IG-subface contrast at fixed h,mu is
sqrt(2ht)-ty; hence at t=k/n² it is sqrt(2hk)-k S_n.
The unique maximizing k is h/(2 S_n²) for positive S_n.
This is a deterministic subface optimizer, not the NIG estimator.
A full result would need the stable law of S_n and control of the
moving scale, threshold, and finite-alpha direction. The strict
inward improvement `NIGFaces.levy_likelihood_improves` rules out
the rate-zero trace as a sample maximum, not a truth. Held tilt
incompatibility with Levy was already proved in TASK-679 and is
not among the 12 target rows.

## Escapes and envelopes

The inherited compactification and block bounds cover normal, oriented
IG, Cauchy/skew-Cauchy, Levy, critical half/third contact traces, collapse
and zero-density loss. The existence classifier
`NIG3Failure.failure_classification` and criterion
`NIG3Criterion.attainment_iff_reduced_face_sup` yield finite-sample
trace comparison, including strict inward improvement on Cauchy,
skew-Cauchy and Levy. At an absolutely continuous truth the critical
contact multiplicities disappear for sufficiently large distinct
samples; this is not itself a uniform stochastic envelope at the
true face. The interior Wald proof cannot be reused unchanged:
separation from every boundary law would fail at boundary truth.
The new `NIGBoundaryConfinement.competitor_upper_trace` generalizes
the trace dichotomy without selecting a finite reference parameter.
It associates each trace with zero or a continuous subprobability
upper density agreeing at rational evaluations. The Hellinger/log-floor
argument then yields `boundary_block_separation` for a positive
continuous normalized bounded truth with integrable log density.
`compact_boundary_exclusion` combines these four-block envelopes
into uniform positive margins on compact trace sets distinguished
from the truth. The Cauchy location-scale law supplies all the
hypotheses in `cauchy_boundary_exclusion`. The same generic theorem
can be applied to positive normal/skew-Cauchy laws once the actual
normalization, log integrability and translation to reported parameter
chart are established. For IG and Levy the log-floor argument must also
allow zero truth density outside the oriented support. The exact
profile results bypass the local remainder only when nuisance
coordinates are fixed. No shrinking-window confinement theorem is
claimed.

## Checked statements

All declarations are in `Asymptotics.NIGBoundaryProfiles`.

```lean
theorem cauchy_held_tilt {a : ℕ → ℝ} {b : ℝ}
    (ha : Tendsto a atTop (𝓝 0)) (hc : ∀ n, |b| < a n) : b = 0
```


```lean
theorem levy_log_ratio {h y t : ℝ} (hh : 0 < h) (hy : 0 < y) (_ht : 0 ≤ t) :
    log (igDensity h t y) - log (igDensity h 0 y) =
      sqrt (2*h*t)-t*y
```


```lean
theorem levy_profile_unique {c S : ℝ} (hc : 0 < c) (hS : 0 < S)
    {t : ℝ} (ht : 0 ≤ t) :
    c*sqrt t-S*t ≤ c^2/(4*S) ∧
    (c*sqrt t-S*t = c^2/(4*S) ↔ t=(c/(2*S))^2)
```


```lean
theorem levy_scaled_contrast {n : ℕ} (hn : 0 < n) {h k : ℝ}
    (hh : 0 < h) (hk : 0 ≤ k) (y : Fin n → ℝ) (hy : ∀ i, 0 < y i) :
    (∑ i, (log (igDensity h (k/(n:ℝ)^2) (y i)) -
      log (igDensity h 0 (y i)))) =
      sqrt (2*h*k) - k*((∑ i, y i)/(n:ℝ)^2)
```


```lean
theorem skew_log_ratio {a d t y : ℝ} (ha : 0 < a) (hd : 0 < d)
    (_ht : 0 ≤ t) (_ht' : t ≤ 2*a) :
    log (density a (a-t) d y)-log (density a a d y) =
      d*sqrt (t*(2*a-t))-t*y
```


```lean
theorem held_mu_tangent {a b c v r : ℕ → ℝ} {μ c₀ v₀ x z : ℝ}
    (hv : Tendsto v atTop (𝓝 v₀)) (hc : Tendsto c atTop (𝓝 c₀))
    (ha : Tendsto a atTop (𝓝 0))
    (hx : Tendsto (fun n ↦ r n*a n) atTop (𝓝 x))
    (hz : Tendsto (fun n ↦ r n*b n) atTop (𝓝 z))
    (he : ∀ n, (c n-μ)*((a n)^2+b n)=sqrt (v n)*a n) :
    (c₀-μ)*z=sqrt v₀*x
```


```lean
theorem held_beta_tangent {a b v r : ℕ → ℝ} {β v₀ x z : ℝ}
    (hv : Tendsto v atTop (𝓝 v₀))
    (hx : Tendsto (fun n ↦ r n*a n) atTop (𝓝 x))
    (hz : Tendsto (fun n ↦ r n*b n) atTop (𝓝 z))
    (he : ∀ n, a n=β*sqrt (v n)*b n) :
    x=β*sqrt v₀*z
```


```lean
theorem skew_scaled_contrast {n : ℕ} (hn : 0 < n) {a d k : ℝ}
    (ha : 0 < a) (hd : 0 < d) (hk : 0 ≤ k)
    (hka : k/(n:ℝ)^2 ≤ 2*a) (y : Fin n → ℝ) :
    (∑ i, (log (density a (a-k/(n:ℝ)^2) d (y i)) -
      log (density a a d (y i)))) =
      d*sqrt (k*(2*a-k/(n:ℝ)^2)) - k*((∑ i, y i)/(n:ℝ)^2)
```


```lean
theorem skew_tilt_profile {a C S b : ℝ} (ha : 0<a) (hC : 0<C)
    (hb : |b| ≤ a) :
    C*sqrt (a^2-b^2)+S*b ≤ a*sqrt (C^2+S^2)
```


```lean
theorem skew_tilt_attains {a C S : ℝ} (ha : 0<a) (hC : 0<C) :
    let b := a*S/sqrt (C^2+S^2)
    |b| < a ∧ C*sqrt (a^2-b^2)+S*b=a*sqrt (C^2+S^2)
```


## Additional checked statements

### NIGBoundaryBessel


```lean
theorem sqrt_remainder {x : ℝ} (hx : 0 ≤ x) :
    1+x/2-x^2/8 ≤ sqrt (1+x) ∧ sqrt (1+x) ≤ 1+x/2
```


```lean
theorem normalized_first_order {z : ℝ} (hz : 0<z) :
    1+3/(8*z)-15/(128*z^2) ≤ normalized z ∧
      normalized z ≤ 1+3/(8*z)
```


```lean
theorem log_normalized_first_order {z : ℝ} (hz : 0<z) :
    3/(8*z)-33/(128*z^2) ≤ log (normalized z) ∧
    log (normalized z) ≤ 3/(8*z)
```

### NIGBoundaryCauchy


```lean
theorem log_ratio {a b d y : ℝ} (ha : 0≤a) (hd : 0<d) :
    log (density a b d y) - log (cauchyDensity d y) =
      log (scaled (a*q d y))-a*q d y+b*y+d*sqrt (a^2-b^2)
```


```lean
theorem tail_penalty_bounds {z : ℝ} (hz : 0≤z) :
    -z ≤ log (scaled z)-z ∧ log (scaled z)-z ≤ log (1+z)-z
```

### NIGBoundaryConfinement


```lean
theorem subprobability_log_floor {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0<d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {f : ℝ→ℝ} (hf : Continuous f) (hn : ∀ x,0≤f x)
    (hm : (∫⁻ x,ENNReal.ofReal (f x))≤1) (hne : f≠d) :
    ∃ g : ℝ→ℝ, Measurable g ∧ Integrable g ((volume.withDensity fun x ↦ ENNReal.ofReal (d x))) ∧
      (∀ x,f x≤exp (g x)) ∧
      (∫ x,g x ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x)))<∫ x,log (d x) ∂(volume.withDensity fun x ↦ ENNReal.ofReal (d x))
```


```lean
theorem competitor_upper_trace {z : TraceSpace} :
    ∃ f : ℝ→ℝ, Continuous f ∧ (∀ y,0≤f y) ∧
      (∫⁻ y,ENNReal.ofReal (f y))≤1 ∧ (f = (fun _ ↦ 0) ∨ ∀ r : ℚ, z.2 r=(f r : EReal)) ∧
      ∀ (x : Fin 4→ℝ), Function.Injective x → ∀ ε>0,
        ∃ U : Set TraceSpace, IsOpen U ∧ z∈U ∧
          ∀ p∈feasible, traceEmbed p∈U → joint x p≤(∏ i,f (x i))+ε
```


```lean
theorem ae_distinct_block {d : ℝ→ℝ} (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1) :
    ∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ (volume.withDensity fun x ↦ ENNReal.ofReal (d x))), Function.Injective x
```


```lean
theorem block_sum_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν] {g : ℝ→ℝ}
    (hg : Integrable g (ν)) :
    Integrable (fun x : Fin 4→ℝ ↦ ∑ i,g (x i)) (Measure.pi fun _ : Fin 4 ↦ ν)
```


```lean
theorem block_sum_integral {ν : Measure ℝ} [IsProbabilityMeasure ν] {g : ℝ→ℝ}
    (hg : Integrable g (ν)) :
    (∫ x : Fin 4→ℝ, ∑ i,g (x i) ∂(Measure.pi fun _ : Fin 4 ↦ ν))=
      4*(∫ x,g x ∂ν)
```


```lean
theorem boundary_block_separation {d : ℝ → ℝ} (hd : Continuous d)
    (hdp : ∀ x,0<d x) (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    {K : ℝ} (hK : ∀ x,d x≤K)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {z : TraceSpace} (hz : ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    let ν := volume.withDensity fun x ↦ ENNReal.ofReal (d x)
    ∃ (U : Set TraceSpace) (g : (Fin 4 → ℝ) → ℝ), IsOpen U ∧ z∈U ∧
      Measurable g ∧ Integrable g (Measure.pi fun _ : Fin 4 ↦ ν) ∧
      (∀ᵐ x ∂(Measure.pi fun _ : Fin 4 ↦ ν), ∀ p ∈ feasible,
        traceEmbed p∈U → finLogLikelihood nigLog x p ≤ g x) ∧
      (∫ x,g x ∂(Measure.pi fun _ : Fin 4 ↦ ν)) < 4*(∫ x,log (d x) ∂ν)
```


```lean
theorem compact_boundary_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {d : ℝ → ℝ}
    (hd : Continuous d) (hdp : ∀ x,0<d x)
    (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    {K : ℝ} (hK : ∀ x,d x≤K)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    (sample : IIDSample P (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog d) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ
```


```lean
theorem cauchy_density_eq {p : CauchyLocScale.Parameter} (hp : p∈CauchyLocScale.domain)
    (x : ℝ) :
    UnivariateML.NIGFaces.cauchyDensity (p 1) (x-p 0) =
      cauchyPDFReal (p 0) (Real.toNNReal (p 1)) x
```


```lean
theorem cauchy_boundary_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {p : CauchyLocScale.Parameter} (hp : p∈CauchyLocScale.domain)
    (sample : IIDSample P (CauchyLocScale.law p))
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠
      (UnivariateML.NIGFaces.cauchyDensity (p 1) (r-p 0) : EReal)) :
    ∃ δ>0, Excludes P
      (meanGap sample (boundaryLog (fun x ↦
        UnivariateML.NIGFaces.cauchyDensity (p 1) (x-p 0))) none)
      {q : Option Param | ∃ u∈feasible, q=some u ∧ traceEmbed u∈A} δ
```

### NIGBoundaryHeldChart


```lean
theorem smallRoot_relation {D v b : ℝ} (hv : 0<v)
    (hb : 0≤b) (hdisc : 0≤v-4*D^2*b) :
    D*((smallRoot D v b)^2+b)=sqrt v*smallRoot D v b
```


```lean
theorem held_mu_small_root_onto (c v b μ : ℝ) (hv : 0<v) (hb : 0<b)
    (hdisc : 0≤v-4*(c-μ)^2*b) :
    ∃ α β δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      A α β δ γ=smallRoot (c-μ) v b ∧ B α δ γ=b
```


```lean
theorem held_both_onto (β μ v b : ℝ) (hv : 0<v) (hb : 0<b) :
    ∃ α δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=μ+β*v/(1+β^2*v*b) ∧
      A α β δ γ=β*sqrt v*b ∧ B α δ γ=b
```

### NIGBoundaryIGSeam


```lean
theorem log_density_error {h t r y : ℝ} (hh : 0<h) (ht : 0<t) (hr : 0<r)
    (hy : 0<y) (htr : t*r<2) :
    smoothLog h t r y-33*r^2/(128*(Q h r y)^2) ≤
      log (density (1/r) (1/r-t) (sqrt (h*r)) y) ∧
      log (density (1/r) (1/r-t) (sqrt (h*r)) y) ≤ smoothLog h t r y
```


```lean
theorem smooth_zero {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    smoothLog h t 0 y=log (igDensity h t y)
```


```lean
theorem smooth_eq {h t r y : ℝ} (hh : 0<h) (hy : 0<y) (hr : 0≤r) :
    smoothNoise h t r y=smoothLog h t r y
```


```lean
theorem smooth_noise_derivative {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    HasDerivAt (fun r ↦ smoothNoise h t r y)
      (3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t))) 0
```


```lean
theorem noise_score_limit {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    Tendsto (fun r : ℝ ↦
      (log (density (1/r) (1/r-t) (sqrt (h*r)) y)-log (igDensity h t y))/r)
      (𝓝[>] 0) (𝓝 (3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t))))
```

### NIGBoundaryNormalInformation


```lean
theorem projection_mean (m v a b : ℝ) :
    (∫ x,projection m v a b x ∂gaussianReal 0 1)=0
```


```lean
theorem projection_memLp (m v a b : ℝ) :
    MemLp (projection m v a b) 2 (gaussianReal 0 1)
```


```lean
theorem projection_second (m v a b : ℝ) :
    (∫ x,(projection m v a b x)^2 ∂gaussianReal 0 1)=
      m^2+v^2/2+3*a^2/2+3*b^2/8
```


```lean
theorem information_posDef : information.PosDef
```


```lean
theorem projection_eq (v : V) (x : ℝ) :
    ⟪score x,v⟫ = projection (v 0) (v 1) (v 2) (v 3) x
```


```lean
theorem score_continuous : Continuous score
```


```lean
theorem scoreMoments : ScoreMoments (gaussianReal 0 1) score information
```

### NIGBoundaryNormalSeam


```lean
theorem D_pos {a b x : ℝ} (hb : 0<b) : 0<D a b x
```


```lean
theorem denominator_pos {a b x : ℝ} (hb : 0<b) : 0<sqrt (D a b x)+1+a*x
```


```lean
theorem exponent_chart {a b x : ℝ} (hb : 0<b) :
    exponent (alpha a b) (beta a b) (delta a b) (y a b x) =
      x^2/(sqrt (D a b x)+1+a*x)
```


```lean
theorem q_chart {a b x : ℝ} (hb : 0<b) :
    q (delta a b) (y a b x)=sqrt (D a b x)/sqrt (T a b)
```


```lean
theorem log_density_chart {a b x : ℝ} (hb : 0<b) :
    log (density (alpha a b) (beta a b) (delta a b) (y a b x)) =
      -log (2*π)/2-3*log (D a b x)/4 -
      x^2/(sqrt (D a b x)+1+a*x)+log (normalized (sqrt (D a b x)/b))
```


```lean
theorem log_density_error {a b x : ℝ} (hb : 0<b) :
    smoothLog a b x - 33*b^2/(128*D a b x) ≤
      log (density (alpha a b) (beta a b) (delta a b) (y a b x)) ∧
    log (density (alpha a b) (beta a b) (delta a b) (y a b x)) ≤ smoothLog a b x
```


```lean
theorem smooth_ray_derivative (p q x : ℝ) :
    HasDerivAt (fun r : ℝ ↦ smoothLog (p*r) (q*r) x)
      (p*(x^3-3*x)/2+q*(x^4-6*x^2+3)/8) 0
```


```lean
theorem ray_score_limit (p q x : ℝ) (hq : 0<q) :
    Tendsto (fun r : ℝ ↦
      (log (density (alpha (p*r) (q*r)) (beta (p*r) (q*r))
        (delta (p*r) (q*r)) (y (p*r) (q*r) x)) -
        (-log (2*π)/2-x^2/2))/r) (𝓝[>] 0)
      (𝓝 (p*(x^3-3*x)/2+q*(x^4-6*x^2+3)/8))
```

### NIGBoundaryRateTransfer


```lean
theorem skew_rate_identity {a d s e : ℝ} (hd : 0<d) (he : 0<e) :
    (a-a*s/sqrt (s^2+d^2*e^2))/e^2 =
      a*d^2/(sqrt (s^2+d^2*e^2)*(sqrt (s^2+d^2*e^2)+s))
```


```lean
theorem skew_rate_limit {a d s e : ℕ → ℝ} {a₀ d₀ S : ℝ}
    (ha : Tendsto a atTop (𝓝 a₀)) (hd : Tendsto d atTop (𝓝 d₀))
    (hs : Tendsto s atTop (𝓝 S)) (hS : 0<S)
    (he : Tendsto e atTop (𝓝 0))
    (hdp : ∀ n, 0<d n) (hep : ∀ n, 0<e n) :
    Tendsto (fun n ↦ (a n-a n*s n/sqrt ((s n)^2+(d n)^2*(e n)^2))/(e n)^2)
      atTop (𝓝 (a₀*d₀^2/(2*S^2)))
```

## Later-pass statements

### NIGBoundaryBesselSecond


```lean
theorem sqrt_second_upper {x : ℝ} (hx : 0≤x) :
    sqrt (1+x) ≤ 1+x/2-x^2/8+x^3/16
```


```lean
theorem normalized_second_order {z : ℝ} (hz : 0<z) :
    1+3/(8*z)-15/(128*z^2)≤normalized z ∧
    normalized z≤1+3/(8*z)-15/(128*z^2)+105/(1024*z^3)
```


```lean
theorem log_second_error {x : ℝ} (hx : 0≤x) (hx1 : x≤1) :
    |log (1+x)-(x-x^2/2)|≤x^3
```


```lean
theorem log_normalized_second_order {z : ℝ} (hz : 1≤z) :
    |log (normalized z)-(3/(8*z)-3/(16*z^2))|≤1/z^3
```

### NIGBoundaryNormalSeam


```lean
theorem bessel_argument_lower {a b x : ℝ} (hb : 0<b) :
    1/T a b≤sqrt (D a b x)/b
```


```lean
theorem bessel_uniform_cubic {a b x : ℝ} (hb : 0<b) (ht1 : T a b≤1) :
    |log (normalized (sqrt (D a b x)/b)) -
      (3*b/(8*sqrt (D a b x))-3*b^2/(16*D a b x))|≤(T a b)^3
```


```lean
theorem log_density_cubic {a b x : ℝ} (hb : 0<b) (ht1 : T a b≤1) :
    |log (density (alpha a b) (beta a b) (delta a b) (y a b x)) -
      smoothSecond a b x|≤(T a b)^3
```


```lean
theorem sample_log_cubic {n : ℕ} {a b : ℝ} (hb : 0<b) (ht1 : T a b≤1)
    (x : Fin n → ℝ) :
    |(∑ i,log (density (alpha a b) (beta a b) (delta a b) (y a b (x i))))-
      (∑ i,smoothSecond a b (x i))|≤(n:ℝ)*(T a b)^3
```

### NIGBoundaryIGSeam


```lean
theorem bessel_cubic {h r y : ℝ} (hh : 0<h) (hr : 0<r) (hy : r≤y) :
    |log (normalized ((1/r)*Q h r y))-
      (3*r/(8*Q h r y)-3*r^2/(16*(Q h r y)^2))|≤r^3/y^3
```

## Verification

The prescribed per-file Lean checks ran with `LEAN_NUM_THREADS=1`,
`nice -n 10` and the CPU wrapper. Successful final per-file runs:

| module | elapsed | peak RSS (KiB) | exit |
|---|---:|---:|---:|
| NIGBoundaryBessel | 0:04.04 | 2075384 | 0 |
| NIGBoundaryBesselSecond | 0:04.76 | 2101140 | 0 |
| NIGBoundaryCauchy | 0:02.61 | 2024828 | 0 |
| NIGBoundaryConfinement | 0:04.49 | 2137576 | 0 |
| NIGBoundaryHeldChart | 0:03.38 | 2107244 | 0 |
| NIGBoundaryIGSeam | 0:03.04 | 2074220 | 0 |
| NIGBoundaryNormalInformation | 0:03.15 | 2121184 | 0 |
| NIGBoundaryNormalSeam | 0:04.45 | 2096900 | 0 |
| NIGBoundaryProfiles | 3.13 | 2153160 | 0 |
| NIGBoundaryRateTransfer | 0:03.15 | 2098616 | 0 |

The main statements were checked with `#print axioms`; their transitive
axioms are only `propext`, `Classical.choice`, `Quot.sound`. No
`sorry`, `admit`, added axiom, or `native_decide` occurs in the final
new Lean sources. An initial full build replayed/built many previously
uncached baseline modules (8:36.19) and failed because the temporary
import was appended after the import section. This was corrected by
placing all temporary imports immediately after `module`. Subsequent
full builds passed. The final build with all ten new modules temporarily imported passed:
11536 jobs; 12.83 s elapsed; 1767924 KiB peak RSS; exit 0.
The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.

No board or Git write commands, no commits, no coverage-map edits.


## Ledger

| family | regime | point | status | theorem / outstanding |
|---|---|---|---|---|
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | open | noise_score_limit; joint LAN, information and confinement |
| nig | all free | norm [atlas limit 2] | open | ray_score_limit, scoreMoments; second-order LAN and localization |
| nig | beta+mu | normal with held tilt and location [atlas limit 5] | open | held_both_onto, held_beta_tangent, scoreMoments; LAN |
| nig | mu | norm [atlas limit 4] | open | held_mu_small_root_onto, held_mu_tangent, scoreMoments; LAN |
| nig | all free | Cauchy top edge | open | log_ratio, cauchy_boundary_exclusion; Poisson contrast and shrinking-window localization |
| nig | beta+mu | Cauchy top edge | open | cauchy_held_tilt (nonzero beta incompatible); zero tilt: log_ratio, cauchy_boundary_exclusion; extreme limit open |
| nig | mu | Cauchy top edge | open | log_ratio, cauchy_boundary_exclusion; Poisson contrast and shrinking-window localization |
| nig | all free | skew-Cauchy sides | open | skew_scaled_contrast, skew_tilt_attains, skew_rate_limit; stable law and joint transfer |
| nig | beta+mu | skew-Cauchy sides | open | fixed-tilt Bessel contrast and stable joint limit |
| nig | mu | skew-Cauchy sides | open | skew_scaled_contrast; nuisance transfer |
| nig | all free | oriented Levy rate-zero corner | open | levy_scaled_contrast, levy_profile_unique; stable law and global transfer |
| nig | mu | oriented Levy rate-zero corner | open | levy_scaled_contrast, levy_profile_unique; stable law and global transfer |

## Continuation

The continuation establishes the actual joint pointwise quadratic expansions and
information at both finite-information faces. It does not yet establish a
global maximizer limit. No coverage status is promoted on the strength of a
pointwise expansion alone.

### Oriented inverse Gaussian (positive rate)

Work is in the translated/reflected positive-side coordinate, with shape
(h>0), rate (t>0), location shift and inward noise. The joint score is
a Laurent polynomial in the positive observation. The leading inverse cube
in the noise score, inverse square in the shift score, inverse first power
in the shape score and positive first power in the rate score establish
linear independence modulo constants. The actual probability law is
normalized and has all integer positive and reciprocal moments, a bounded
density and integrable log density. Exact mgfs are proved by tilting the
density; reciprocal moments follow from differentiation and a polynomial
recurrence. All four scores are centered. Their covariance is positive
definite; the expected second derivative equals minus the score variance
in every affine ray direction.

The following modules are new:

- NIGContinuationIGInformation: Laurent independence and genuine four-score independence.
- NIGContinuationIGLaw: normalization, moment domination and log integrability.
- NIGContinuationIGMgf: exact mgfs, mean, second and reciprocal moments and score centering.
- NIGContinuationIGConfinement and IGScoreMoments: actual projection L²,
  strictly positive variance, information and ScoreMoments.
- NIGContinuationIGJointScore, IGQuadratic and IGHessianMean: actual joint
  first and second-order expansions and expected Hessian identity.
- NIGContinuationIGWindow: sample Bessel remainder bounded by the inward
  noise cubed times the sum of reciprocal cubes of shifted observations.
- NIGContinuationIGIdentify: identifiability within the oriented IG trace
  class, including the zero-rate endpoint, by support and three positive log-density evaluations.
- NIGContinuationSupportConfine: support-sensitive Hellinger strict
  log-floor, block separation and compact exclusion for continuous
  nonnegative truth densities, thus removing the positivity-on-all-R
  restriction of the previous general confinement result.

The substantive unresolved steps are the following.

1. Actual global confinement: compact exclusion applies to any compact trace
   set known not to contain the true rational density. It is not yet proved
   that the closure of the complement of a small IG chart neighborhood has
   this property. Within the IG class identifiability is now proved; the
   competitive escape classification must additionally be connected to the
   closure of the bad-chart trace image and discrete/infinite traces excluded.
2. Uniform joint LAN and relative expansion: the joint Taylor jet is proved
   at every fixed positive observation; the expected Hessian is determined.
   Neither implies the uniform empirical remainder on expanding
   root-n shells. The moving threshold is significant: the existing
   real-valued log criterion has `Real.log 0 = 0`, so simply adjoining the
   translated face to the interior objective does not give the true
   extended log-likelihood outside support. The theorem
   `shifted_face_zero_log` exhibits this exact problem. A safe shrinking
   window has been attacked with reciprocal moment and sample maximum
   control and a uniform Bessel remainder bound, but a joint smooth proxy
   Taylor remainder and exclusion of the threshold-crossing maximizers
   are still needed. The generic cone limit and RateupGlobalMLE cannot
   be invoked just with the pointwise jets.

### Gaussian apex (all free and two held slices)

The actual standard Gaussian probability law is installed in the compact
trace exclusion machinery. The detailed normal escape chart can be
recovered from its limiting center and radius/curvature. The joint
quadratic expansion uses the full smooth proxy in center, relative
variance, and shape coordinates, with the cubic Bessel remainder
transferred onto inward affine rays. The mean quadratic equals
minus one half the actual information quadratic. This is not a
conditional assertion about an unspecified Hessian.

The relevant new modules are NIGContinuationNormalConfine, NormalTrace,
NormalJointScore, NormalQuadratic, NormalWindow and HeldInformation.
NIGContinuationJet supplies the second-order Taylor calculus shared by
IG and Gaussian jets. NIGContinuationSampleWindow gives an a.s. shrinking
sample maximum bound under a fourth moment.

For the doubly held chart, writing k = beta sqrt(v0), q = relative
variance direction and z = inward shape direction, the limiting center
direction is k q - k^3 z and the shape direction A is k z. The
information quadratic is
`(k*q-k^3*z)^2 + q^2/2 + (3*k^2/2+3/8)*z^2`.
For location only held the remaining m and v directions are free, with
information `m^2+v^2/2+(3*k^2/2+3/8)*z^2`.
These are pullbacks of the genuine four-coordinate information, not
assertions of asymptotic normality in the original singular parameters.

The precisely unresolved steps are:

- All free: ordinary fixed-radius chart neighborhoods have a denominator
  pole for arbitrarily large observations, as proved by
  `ordinary_ball_pole`. Thus a regular fixed-ball derivative envelope
  cannot be used as is. The attempted alternative proves a denominator
  lower bound on |A x| <= 1/2 and an eventual root-n sample maximum
  bound. It supplies compact shrinking-window control but not the
  relative expansion on all localization shells. The all-free chart
  is also curved at finite sample size; cone membership of the limiting
  chart does not by itself give the required uniform feasible-set transfer.
- Held tilt and location: the held identity bounds A by a constant
  times B, and the held denominator bounds remove the fixed-ball pole
  obstruction. Still missing is a uniform polynomial derivative
  remainder along the actual curved held chart, the consistency bridge
  from trace exclusion to chart consistency, and the cone maximizer
  theorem applied to that chart.
- Held location: the same A/B bound and safe denominator estimates
  apply, and the distinct pulled-back information is established.
  The small-root chart and tangent map do not yet supply a uniform
  empirical relative expansion or the chart consistency bridge. These
  are distinct from the already proved raywise second-order expansion.

The assumptions `Consistent`, `UniformExpansion` and
`RelativeExpansion` employed by the existing local-MLE theorem remain
unproved here. In particular this continuation does not close these rows
by importing a theorem with those assumptions left as family-specific
hypotheses.

### Other edges

The previous exact Cauchy contrast, skew-Cauchy profile and Levy
profile results remain valid. The nonzero-held-tilt Cauchy edge is
incompatible; the literal coverage row includes zero tilt, so it is
still open. No new Poisson or stable experiment limit has been proved
in this continuation. The new support-aware confinement lemma is
also relevant to the Levy corner, but does not establish its rate or
joint nuisance transfer.

### Checked theorem statements

**NIGContinuationHeldInformation**

```lean
theorem held_mu_information (k m v z : ℝ) :
    (∫ x,(projection m v (k*z) z x)^2 ∂gaussianReal 0 1)=
      m^2+v^2/2+(3*k^2/2+3/8)*z^2
```

**NIGContinuationHeldInformation**

```lean
theorem held_both_information (k q z : ℝ) :
    (∫ x,(projection (k*q-k^3*z) q (k*z) z x)^2 ∂gaussianReal 0 1)=
      (k*q-k^3*z)^2+q^2/2+(3*k^2/2+3/8)*z^2
```

**NIGContinuationIGConfinement**

```lean
theorem ig_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ} (hh : 0<h) (ht : 0<t)
    (sample : IIDSample P (law h t)) {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (igDensity h t r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog (igDensity h t)) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ
```

**NIGContinuationIGHessianMean**

```lean
theorem mean_second_plus_score_sq {h t : ℝ} (hh : 0<h) (ht : 0<t) (a b c d : ℝ) :
    (∫ x, (projection h t a b c d x)^2+second h t a b c d x ∂law h t)=0
```

**NIGContinuationIGIdentify**

```lean
theorem identify {h t m s h' t' m' s' : ℝ} (hh : 0<h) (hh' : 0<h')
    (hs : s=1 ∨ s= -1) (hs' : s'=1 ∨ s'= -1)
    (he : ∀ x,igDensity h t (s*(x-m))=igDensity h' t' (s'*(x-m'))) :
    h=h' ∧ t=t' ∧ m=m' ∧ s=s'
```

**NIGContinuationIGQuadratic**

```lean
theorem actual_joint_expansion {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) (hd : 0<d) :
    (fun s ↦ log (density (1/(d*s)) (1/(d*s)-(t+b*s))
        (sqrt ((h+a*s)*(d*s))) (x-c*s))-
      log (UnivariateML.NIGFaces.igDensity h t x)-
      (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x)*s-
      second h t a b c d x/2*s^2) =o[𝓝[>] (0:ℝ)] (fun s ↦ s^2)
```

**NIGContinuationNormalQuadratic**

```lean
theorem actual_joint_expansion (m v a b x : ℝ) (hb : 0<b) :
    (fun s ↦
      log (UnivariateML.NIGCollapse.density (alpha (a*s) (b*s)) (beta (a*s) (b*s))
        (delta (a*s) (b*s)) (y (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))))-
      log (1+v*s)/2-(-log (2*π)/2-x^2/2)-
      projection m v a b x*s-quadratic m v a b x*s^2)
      =o[𝓝[>] (0:ℝ)] (fun s ↦ s^2)
```

**NIGContinuationNormalQuadratic**

```lean
theorem quadratic_mean (m v a b : ℝ) :
    (∫ x,quadratic m v a b x ∂gaussianReal 0 1)=
      -(m^2+v^2/2+3*a^2/2+3*b^2/8)/2
```

**NIGContinuationNormalWindow**

```lean
theorem ordinary_ball_pole {x ε M : ℝ} (hx : x≠0)
    (hε : |x⁻¹|<ε) (hM : 0<M) :
    ∃ a b : ℝ, |a|<ε ∧ 0<b ∧ b<ε ∧
      M<(sqrt (D a b x)+1+a*x)⁻¹
```

**NIGContinuationSampleWindow**

```lean
theorem maximum_rootN_small {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {f : X→ℝ} (hm : Measurable f) (hi : Integrable (fun x ↦ (f x)^4) ν)
    {ε : ℝ} (hε : 0<ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ i<n, |f (sample.obs i ω)|≤ε*sqrt (n:ℝ)
```

**NIGContinuationSupportConfine**

```lean
theorem support_compact_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {d : ℝ → ℝ}
    (hd : Continuous d) (hdp : ∀ x,0≤d x)
    (hdm : (∫⁻ x,ENNReal.ofReal (d x))=1)
    {K : ℝ} (hK : ∀ x,d x≤K)
    (hli : Integrable (fun x ↦ log (d x))
      (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    (sample : IIDSample P (volume.withDensity fun x ↦ ENNReal.ofReal (d x)))
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog d) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ
```

### Verification

All nineteen new modules passed Lean through the CPU wrapper with
LEAN_NUM_THREADS=1. The printed axioms of the principal statements are
propext, Classical.choice and Quot.sound only. The integrated builds
during iteration passed; the final build temporarily importing all
nineteen modules passed (11604 jobs, 15.01 seconds wall time, 1889604 KiB
peak RSS, exit 0). Imports were reverted and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.

### Updated ledger

| family | regime | point | status | theorem / outstanding |
|---|---|---|---|---|
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | open | actual_joint_expansion, scoreMoments, mean_second_plus_score_sq, ig_exclusion, identify; uniform relative LAN and global chart consistency |
| nig | all free | norm [atlas limit 2] | open | actual_joint_expansion, quadratic_mean, chart_recovery; localization across shells and chart consistency |
| nig | beta+mu | normal with held tilt and location [atlas limit 5] | open | held_both_information, held_center_scaled, held_denominator_lower; uniform held-chart expansion and consistency |
| nig | mu | norm [atlas limit 4] | open | held_mu_information, held_A_bound, held_denominator_lower; uniform held-chart expansion and consistency |
| nig | all free | Cauchy top edge | open | preceding log_ratio and cauchy_boundary_exclusion; Poisson limit and localization |
| nig | beta+mu | Cauchy top edge | open | cauchy_held_tilt: nonzero tilt incompatible; zero tilt open |
| nig | mu | Cauchy top edge | open | preceding log_ratio; Poisson limit and localization |
| nig | all free | skew-Cauchy sides | open | preceding skew_scaled_contrast; stable law and joint transfer |
| nig | beta+mu | skew-Cauchy sides | open | fixed-tilt contrast and stable joint limit |
| nig | mu | skew-Cauchy sides | open | preceding skew_scaled_contrast; nuisance transfer |
| nig | all free | oriented Levy rate-zero corner | open | preceding levy_scaled_contrast, levy_profile_unique; stable law and global transfer |
| nig | mu | oriented Levy rate-zero corner | open | preceding levy_scaled_contrast, levy_profile_unique; stable law and global transfer |

No commits, board changes, or coverage edits.
