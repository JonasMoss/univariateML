# GEV and GPD at the critical negative shape — TASK-658

2026-12-03 · **Both all-free coverage targets closed.**

The mixed-rate independent-product limit, the negligible ordinary-rate endpoint
error, and the reported-coordinate limit are proved for both families, for every
measurable sequence of exact global maximizers on its full fitted domain. No
model-specific moment, remainder, localization or independence hypothesis is
left outstanding. The work resumed after a machine suspend/reboot; the final
standalone checks and aggregate build below validate the final source.

## 1. Results, model coordinates and constants

Write \(r_n=\sqrt{n\log n}\), \(N_n=\sqrt n\), and
\(\alpha_0=-1/\xi_0=2\). The generic critical score result in
`Asymptotics.Edge.critical_score` is normalized by the **CDF coefficient**
\(c_0\), not the linear density slope \(k=2c_0\):
the centered inverse-distance score at a fixed displacement \(v/r_n\)
converges to \(N(-c_0v,c_0)\). The inverse-square sum divided by
\(r_n^2\) converges in probability to \(c_0\). The endpoint estimator
variance is consequently \(1/c_0=2/k\). No extra factor of two enters
the normalizing rate.

### GEV, all free, \(\xi_0=-1/2\)

In the chart of `GEVModel.lean`,
\[
(e,a,\alpha)=(\mu-\sigma/\xi,-\sigma/\xi,-1/\xi),\qquad
(\mu,\sigma,\xi)=(e-a,a/\alpha,-1/\alpha).
\]
For arbitrary \(e_0\in\mathbb R\) and \(a_0>0\), the true distances
\(D=e_0-X\) have density
\[
p(d)=2a_0^{-2}d\exp[-(d/a_0)^2],\quad d>0.
\]
Thus \(k=2/a_0^2\), \(c_0=1/a_0^2\), and \(v_0=a_0^2\).
The exact density slope limit is checked in `critical_density_slope`.

With \(I=\operatorname{Cov}(s_a(D),s_\alpha(D))\) interpreted as the
matrix of the centered two-dimensional score, the proved limit is
\[
\left(r_n(\hat e-e_0),\ N_n(\hat a-a_0,\hat\alpha-2)\right)
\Rightarrow N(0,a_0^2)\otimes N_2(0,I^{-1}).
\]
The matrix is the existing `GEV.information a 2` (the integral of the score
outer product, known endpoint); it is positive definite by
`GEV.nuisance_score_moments` and `GEV.nuisance_moments`. Its score
components, with \(t=(d/a_0)^2\), are
\[
s_a(d)=\frac{2}{a_0}(t-1),\qquad
s_\alpha(d)=\frac12+(1-t)\log(d/a_0).
\]

The endpoint error satisfies \(N_n(\hat e-e_0)\to_P0\)
(`critical_global_endpoint_negligible_at`). The original-coordinate
ordinary-rate limit is the linear image of the nuisance Gaussian with
Jacobian
\[
J=\begin{pmatrix}-1&0\\1/2&-a_0/4\\0&1/4\end{pmatrix}.
\]
Its covariance is \(JI^{-1}J^T\), rank two; the fast endpoint direction
does not contribute at ordinary scale. The theorem
`critical_reported_joint_limit_at` states the explicit image.

### GPD, all free, \(\xi_0=-1/2\)

The repository's GPD has two free parameters \((\sigma,\xi)\) and fixed
threshold zero. Its chart in `GPDJoint.lean` is
\[
(e,\alpha)=(-\sigma/\xi,-1/\xi),\qquad
(\sigma,\xi)=(e/\alpha,-1/\alpha).
\]
The chart calls the endpoint itself `a`; it is not a separate nuisance
scale. In particular there is **only one** known-endpoint nuisance coordinate
(shape), not two. This is the all-free row for the actual library model, not a
three-parameter translated GPD with estimated lower threshold.

For true endpoint \(e_0>0\), on \(0<d\le e_0\) the density at
\(x=e_0-d\) is exactly \(2d/e_0^2\); this is
`critical_density_gap`. Thus \(k=2/e_0^2\), \(c_0=1/e_0^2\),
and \(v_0=e_0^2\). The known-endpoint shape score is
\(1/2+\log((e_0-X)/e_0)\); its centered variance is \(I=1/4\)
by `critical_shape_information` and scaling. The proved joint law is
\[
\left(r_n(\hat e-e_0),\ N_n(\hat\alpha-2)\right)
\Rightarrow N(0,e_0^2)\otimes N(0,4).
\]
`critical_global_joint_product` writes exactly this product; the
equivariance theorem `critical_global_joint_limit_scaled` writes the
equivalent pushforward of the normalized product. The endpoint error is
\(o_P(N_n^{-1})\). The reported-coordinate root-n law is the image
\((-e_0 Z/4,Z/4)\) for \(Z\sim N(0,4)\), with covariance
\[
\frac14\begin{pmatrix}e_0^2&-e_0\\-e_0&1\end{pmatrix}.
\]

Both statements retain the full fitted domains, including the zero-shape seam
and the nonnegative shapes (GEV has its library shape range, GPD has
\(\sigma>0,\xi\ge-1\)). They assume a measurable sequence of exact global
maximizers, as requested; they do not establish all-free measurable existence
for every finite sample or certify numerical fitter outputs.

## 2. Proof evidence

### GPD — critical localization and mixed score limit

* `global_consistency_above_one` directly uses the existing confinement
  plus compact separation theorem `global_consistency_via_confinement`;
  the proof needs \(\alpha>1\), not \(\alpha<2\).
* The stationary inverse sum is
  \(\sum_i(\hat e-X_i)^{-1}=n\hat\alpha/[(\hat\alpha-1)\hat e]\)
  in normalized units. The rational remainder satisfies
  \(|\beta/((\beta-1)a)-2|\le4|\beta-2|+4|a-1|\)
  throughout a two-sided half-radius box. The existing local shape-oracle
  comparison bounds the shape plug-in error by \(C|\hat e-1|\).
* The fractional single-extreme upgrade is inappropriate here. Instead,
  `Triang.fixed_curvature_cutoff` and `Triang.two_scale_inverse_change`
  give an absorbable fixed-cutoff curvature and the additional critical
  curvature up to a small endpoint displacement. `critical_endpoint_tight`
  obtains tightness at \(r_n\) using the critical inverse-square LLN,
  clearance, truth score CLT, and shape-oracle tightness. This avoids
  assuming the endpoint rate before proving it.
* The same clearance and the secant-square estimate give
  `critical_endpoint_linearization`. After localization the rational
  score remainder divided by \(r_n\) is bounded by constants times
  \(N_n/r_n\). Shape oracle equivalence follows from the Lipschitz
  comparison and \(N_n/r_n\to0\).
* The cross absolute moment of \(d^{-1}-2\) and the centered log-distance
  score is finite: the linear density cancels the inverse singularity
  and the residual is dominated by an integrable logarithm. The
  mixed normalization \(n/(r_nN_n)=(\log n)^{-1/2}\to0\) is proved in
  `critical_cross_scale`. `Triang.joint_rowSum_of_cross` with a zero
  third coordinate yields the product score limit. The shape oracle
  linearization transforms the score variance \(1/4\) to variance 4.
* Exact likelihood scale equivariance transports the result to arbitrary
  physical units. The ordinary-rate endpoint error then vanishes, and the
  delta method for the inverse chart gives the reported-coordinate limit.

### GEV — consistency, local curvature, and independent oracle product

* The existing GEV confinement and compact separation proofs have unused
  strict upper bound \(\alpha<2\) arguments. Their new versions in
  `GEVCritical.lean` remove those arguments without changing master.
  They give consistency on the full domain via the existing
  `consistent_of_positive_excludes` machinery.
* At \(\alpha=2\) the smooth part of the actual endpoint score is exactly
  \(2a_0^{-2}d\). The centered sum of this part divided by \(r_n\)
  vanishes by finite variance, and its change at a fixed critical shift
  divided by \(r_n\) is of order \(n/r_n^2\to0\). The exact mean relation
  and squared-integrability are inherited from the proved Weibull
  distance moment formulas. Actual shifted score Gaussian limits, critical
  clearance, and the known-nuisance root-tail equivalence yield the
  endpoint oracle Gaussian limit. The inverse-square LLN plus relative
  clearance give the endpoint oracle linearization; the known-endpoint
  nuisance oracle linearization is already valid at shape 2.
* The uniform inverse-square curvature at the critical law follows from
  the logarithmically divergent *truncated* second moment: choose a
  fixed positive cutoff with sufficiently large expectation before
  applying the strong LLN. It replaces the single-band fractional
  argument. Uniform Schur bounds are proved on a two-sided feasible
  log-scale box, allowing shape up to 3 instead of 2; the needed
  smooth envelopes use integrable cubic polynomials. The deterministic
  nuisance block and cross score constants are adjusted accordingly
  (e.g. cross bound \(V+10S+3R\), block curvature cutoff
  \(228C^2+1\)). This yields the required local strict concavity through
  the existing line-curvature theorem.
* The feasible hybrid of the two known-nuisance estimators has a
  directional residual bounded after mixed scaling by
  \(4LK(N_n/r_n)\) times the mixed norm on high-probability events.
  Reciprocal sums are controlled at stationary or truth endpoints,
  not by an invalid uniform bound through contact. Critical clearance
  and the inverse-square LLN give a uniform lower curvature on the
  critical-scale comparison segment, rather than the fractional
  minimum-distance argument. The likelihood drop and local concavity
  force every consistent exact global maximizer to agree with the hybrid
  at both scales. The error is transported from log scale to physical
  scale using the existing exact Lipschitz comparison.
* The generic mixed-row characteristic argument factorizes only the
  scalar endpoint block from the two-dimensional nuisance block; it
  does **not** treat the nuisance coordinates as independent. All
  needed cross absolute moments are discharged for the actual scores.
  In particular the inverse-weighted nuisance score is integrable,
  using \(d^q\log d\) integrability for \(q>-3/2\) and the Weibull
  moments. Applying the inverse information linear map and projecting
  gives each mixed cross moment. The phase covariance bound and
  \(n/(r_nN_n)\to0\) yield factorization in the characteristic limit.
  Slutsky transfers the resulting product through both oracle
  linearizations and the global-fit oracle comparison.
* Translation of the original location gives the result for arbitrary
  true endpoint. Projecting the mixed limit proves tightness of
  the endpoint term and hence negligible root-n endpoint error.
  The inverse-chart delta method supplies the reported-coordinate limit.

## 3. Sources and coverage

All six modules are new and lie under `dev/lean/Asymptotics/Endpoint/`.
No original proof source is changed.

| Module | Role |
|---|---|
| `GPDCritical.lean` | GPD full-domain mixed limit, score identities, two-scale localization and linearization, independent score law, scaling, reported coordinates |
| `GEVCritical.lean` | Consistency above shape one, critical endpoint score, known-nuisance oracle limit and linearization, density slope |
| `GEVCriticalCurvature.lean` | Fixed-truncation divergence, two-sided smooth bounds, nuisance and curvature blocks |
| `GEVCriticalCompare.lean` | Cross derivatives, stationary reciprocal sum, hybrid residual and finite-data localization |
| `GEVCriticalGlobal.lean` | Discharged global oracle transfer, physical and log-scale charts |
| `GEVCriticalMixed.lean` | Cross moments, mixed-row vector characteristic factorization, independent joint oracle and global limits, translation and reporting |

Coverage rows:

| Family | Regime | Truth | Result |
|---|---|---|---|
| gpd | all free | xi = -1/2 | closed; `GPDJoint.critical_global_joint_product` |
| gev | all free | xi = -1/2 | closed; `GEV.critical_global_joint_limit_at` |

## 4. Checked theorem signatures

The following copies the public theorem signatures from the new modules
(proofs are in the source). Namespaces are as indicated; the common
sample-space and probability-measure variables are those of the source
modules.

### GPDCritical.lean — `Asymptotics.Endpoint.GPDJoint`

```lean
theorem global_consistency_above_one (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart 1 α)
```

```lean
theorem critical_endpointOracle_limit
    (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * ((endpointOracle s).estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1)
```

```lean
theorem critical_sqrt_ratio :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/criticalRate n) atTop (𝓝 0)
```

```lean
theorem critical_endpoint_negligible {X : ℕ → Ω → ℝ}
    (hX : BoundedInProbability P (fun n ω ↦ criticalRate n * X n ω)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ)*X n ω) atTop (fun _ ↦ 0)
```

```lean
theorem critical_stationary_remainder {a β : ℝ}
    (ha : |a-1|≤1/2) (hβ : |β-2|≤1/2) :
    |β/((β-1)*a)-2| ≤ 4* |β-2|+4* |a-1|
```

```lean
theorem critical_localization_point {d : ℕ → ℝ} {n : ℕ}
    {a β v C δ r K R : ℝ}
    (hn : 0<n) (hr : 0<r) (hK : 0<K) (hC : 0≤C) (hR : 0≤R)
    (hδ : 0<δ) (ha : |a-1|≤1/2) (hβ : |β-2|≤1/2)
    (hnear : |a-1|≤δ)
    (hd : ∀ i ∈ Finset.range n,0<d i)
    (hf : ∀ i ∈ Finset.range n,0<d i+(a-1))
    (hshape : |β-v|≤C* |a-1|)
    (hv : (n:ℝ)* |v-2|≤R*r)
    (hscore : |(∑ i ∈ Finset.range n,(d i)⁻¹)-2*n|≤R*r)
    (hfit : (∑ i ∈ Finset.range n,(d i+(a-1))⁻¹) = β*n/((β-1)*a))
    (hclear : ∀ i ∈ Finset.range n,K/r≤d i)
    (hfixed : 4*(4*C+4)*(n:ℝ)≤∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hcrit : 2*((4*C+4)*(n:ℝ)+r^2/8)≤∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hlarge : 5*R<K/8) :
    r* |a-1|<K
```

```lean
theorem inverse_sum_of_endpoint_score {n : ℕ} (x : Fin n → ℝ)
    {a β : ℝ} (ha : 0<a) (hβ : 1<β) (hf : ∀ i,x i<a)
    (he : endpointScore β x a=0) :
    (∑ i,(a-x i)⁻¹) = β*n/((β-1)*a)
```

```lean
theorem critical_shape_oracle_error
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m)
    (hX : BoundedInProbability P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)
```

```lean
theorem critical_endpoint_tight
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    BoundedInProbability P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1))
```

```lean
theorem critical_cross_scale :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*((criticalRate n)⁻¹*(Real.sqrt (n:ℝ))⁻¹))
      atTop (𝓝 0)
```

```lean
theorem critical_chart_scale_derivative {e : ℝ} :
    HasFDerivAt (fun p : ℝ × ℝ ↦ unchart p.1 p.2)
      ((ContinuousLinearMap.fst ℝ ℝ ℝ -
        (e/2) • ContinuousLinearMap.snd ℝ ℝ ℝ).smulRight (1/2:ℝ) |>.prod
        ((ContinuousLinearMap.snd ℝ ℝ ℝ).smulRight (1/4:ℝ))) (e,2)
```

```lean
theorem critical_cross_moment :
    Integrable (fun d : ℝ ↦ |d⁻¹-2| * |distanceScore 2 d|) (distanceLaw 2)
```

```lean
theorem critical_score_joint (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦
      (endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/criticalRate n,
       normalizedScore (distanceSample s) (distanceScore 2) n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 (1/4)))
```

```lean
theorem critical_endpoint_linearization
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1)-
      endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1/criticalRate n)
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_global_joint_limit
    (s : IIDSample P (powerBetaLaw 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-1),rootNError (shapeEstimate m) 2 n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 1).prod (gaussianReal 0 4))
```

```lean
theorem critical_global_joint_limit_scaled {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-c),
        rootNError (shapeEstimate m) 2 n ω))
      atTop (fun p : ℝ × ℝ ↦ (c*p.1,p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4))
```

```lean
theorem critical_global_endpoint_negligible {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*(endpointEstimate m n ω-c))
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_rootN_chart_limit {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (c,2))
      atTop (fun p : ℝ × ℝ ↦ (0,p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4))
```

```lean
theorem critical_reported_joint_limit {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (rootNError m.estimate (unchart c 2))
      atTop (fun p : ℝ × ℝ ↦ (-(c/4)*p.2,(1/4)*p.2)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (gaussianReal 0 4))
```

```lean
theorem critical_density_gap {c d : ℝ} (hc : 0<c) (hd : 0<d) (hdc : d≤c) :
    density (c-d) (c/2) (-1/2) = (2/c^2)*d
```

```lean
theorem critical_physical_endpoint_variance {c : ℝ} (hc : 0<c) :
    2/(2/c^2)=c^2 := by field_simp [hc.ne']

theorem critical_shape_information :
    (∫ x, (2:ℝ)⁻¹+Real.log (1-x) ∂powerBetaLaw 2)=0 ∧
    Var[fun x ↦ (2:ℝ)⁻¹+Real.log (1-x); powerBetaLaw 2] = 1/4
```

```lean
theorem critical_shape_information :
    (∫ x, (2:ℝ)⁻¹+Real.log (1-x) ∂powerBetaLaw 2)=0 ∧
    Var[fun x ↦ (2:ℝ)⁻¹+Real.log (1-x); powerBetaLaw 2] = 1/4
```

```lean
theorem critical_global_joint_product {c : ℝ} (hc : 0<c)
    (s : IIDSample P (scaledTruthLaw c 2)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInDistribution (fun n ω ↦
      (criticalRate n*(endpointEstimate m n ω-c),rootNError (shapeEstimate m) 2 n ω))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (c^2).toNNReal).prod (gaussianReal 0 4))
```

### GEVCritical.lean — `Asymptotics.Endpoint.GEV`

```lean
theorem confinement_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ fitDomain ∧
      ∃ δ > 0, Excludes P (gap s) (fitDomain \ K) δ
```

```lean
theorem compact_separation_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (gap s)
      (K ∩ {p | ε ≤ dist p (unchart (0,a,α))}) δ
```

```lean
theorem consistency_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart (0,a,α))
```

```lean
theorem critical_edge_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦ Edge.score (distanceLaw a 2) 2 (criticalRate n)
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-(a⁻¹)^2*v) ((a⁻¹)^2).toNNReal)
```

```lean
theorem critical_powerScore (a d : ℝ) : powerScore a 2 d = 2*(a⁻¹)^2*d
```

```lean
theorem critical_remainder {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n)
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_truth_endpoint_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInDistribution (fun n ω ↦
      (∑ i ∈ Finset.range n,((s.obs i ω)⁻¹-powerScore a 2 (s.obs i ω)))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((a⁻¹)^2).toNNReal)
```

```lean
theorem critical_endpoint_variance {a : ℝ} (ha : 0<a) :
    2/(2*(a⁻¹)^2) = a^2
```

```lean
theorem critical_shift_remainder {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω+v/criticalRate n))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n)
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_shifted_endpoint_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦
      (∑ i ∈ Finset.range n,((s.obs i ω+v/criticalRate n)⁻¹-
        powerScore a 2 (s.obs i ω+v/criticalRate n)))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal (-(a⁻¹)^2*v) ((a⁻¹)^2).toNNReal)
```

```lean
theorem critical_endpoint_oracle_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*b.estimate n ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

```lean
theorem critical_endpoint_oracle_linearization {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*b.estimate n ω -
      Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2)
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_density_slope {a : ℝ} (ha : 0<a) :
    Tendsto (fun d ↦ distanceDensity a 2 d/d) (𝓝[>] 0) (𝓝 (2/a^2))
```

### GEVCriticalCurvature.lean — `Asymptotics.Endpoint.GEV`

```lean
theorem critical_uniform_inverse_square {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (B : ℝ) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      B*(n:ℝ) ≤ ∑ i ∈ Finset.range n, ((e+s.obs i ω)⁻¹)^2
```

```lean
theorem critical_uniform_inverse_cross {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) {η : ℝ} (hη : 0 < η) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ e : ℝ,
      |e| ≤ δ → (∀ i < n, 0 < e+s.obs i ω) →
      (∑ i ∈ Finset.range n,(e+s.obs i ω)⁻¹)^2 ≤
        η*(n:ℝ)*(∑ i ∈ Finset.range n,((e+s.obs i ω)⁻¹)^2)
```

```lean
theorem uniform_localPower_mean_below_three {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 3)
    (s : IIDSample P (distanceLaw a α)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,α) ≤ δ →
      |empiricalMean s (fun d ↦ localPower d q) n ω-1| < ε
```

```lean
theorem band_nuisance_bound_below_three {β : ℝ} (hβ : 1 ≤ β) (hβ2 : β ≤ 3)
    {n : ℕ} (T A : ℕ → ℝ) (S : Finset ℕ) (hS : S ⊆ Finset.range n)
    {k M : ℝ} (hk : 0 < k) (hM : 0 ≤ M) (hT : ∀ i < n, 0 ≤ T i)
    (hband : ∀ i ∈ S, k ≤ T i ∧ |A i| ≤ M)
    (hcount : (n:ℝ)/4 ≤ S.card) (y z : ℝ) :
    let lam0 := min (k/8) (1/(18*M^2+9))
    lam0*(n:ℝ)*(y^2+z^2) ≤
      (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2
```

```lean
theorem smooth_cross_envelope_below_three {D β w γ W L : ℝ}
    (hD : 0 < D) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hw : |w| ≤ W) (hL : 1 ≤ L) (hDL : D ≤ L) :
    let T := Real.exp (β*(Real.log D-w))
    T/D ≤ Real.exp (3*W)*L^2 ∧
    T/D*|Real.log D-w| ≤ Real.exp (3*W)*(1/γ+L^3+W*L^2)
```

```lean
theorem curvature_of_blocks_below_three {n : ℕ} (D T A : ℕ → ℝ) {β γ lam C : ℝ}
    (hn : 0 < n) (hγ : 0 < γ) (hβ : 1+γ ≤ β) (hβ2 : β ≤ 3)
    (hlam : 0 < lam) (hC : 0 ≤ C)
    (hD : ∀ i < n, 0 < D i) (hT : ∀ i < n, 0 ≤ T i)
    (hblock : ∀ y z : ℝ, lam*(n:ℝ)*(y^2+z^2) ≤
        (n:ℝ)*z^2/β^2+∑ i ∈ Finset.range n,T i*(-β*y+z*A i)^2)
    (hmean : |(n:ℝ)-∑ i ∈ Finset.range n,T i| ≤ lam*(n:ℝ)/2)
    (hS : ∑ i ∈ Finset.range n,T i/D i ≤ C*(n:ℝ))
    (hSA : ∑ i ∈ Finset.range n,T i/D i*|A i| ≤ C*(n:ℝ))
    (hQ : (228*C^2+1)*(n:ℝ) ≤ γ*lam/16*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (hV : (∑ i ∈ Finset.range n,(D i)⁻¹)^2 ≤
        γ*lam/32*(n:ℝ)*∑ i ∈ Finset.range n,(D i)⁻¹^2)
    (x y z : ℝ) (hnz : x ≠ 0 ∨ y ≠ 0 ∨ z ≠ 0) :
    (γ*(∑ i ∈ Finset.range n,(D i)⁻¹^2)/2)*x^2+lam*(n:ℝ)/4*(y^2+z^2) <
      ∑ i ∈ Finset.range n,
      (z^2/β^2+((β-1)+β*(β-1)*T i)*(x/D i)^2+
       T i*(-β*y+z*A i)^2+
       2*(x/D i)*(T i*β*(-β*y+z*A i)-(1-T i)*z)+2*(1-T i)*z*y)
```

```lean
theorem critical_uniform_lineCurvature_mixed {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) :
    ∃ δ > 0, δ < ((2:ℝ)-1)/2 ∧ ∃ c > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      0 < n ∧
      ∀ q p : Param, dist q (0,Real.log a,2) ≤ δ →
      (∀ i < n, 0 < q.1+s.obs i ω) →
      (c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2) ≤ ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p) ∧
      (c*((∑ i ∈ Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) q p)
```

```lean
theorem critical_uniform_smooth_cross {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) :
    ∃ δ > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q : Param,
      dist q (0,Real.log a,2) ≤ δ → (∀ i < n, 0 < q.1+s.obs i ω) →
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1|) ≤ C*(n:ℝ)
```

### GEVCriticalCompare.lean — `Asymptotics.Endpoint.GEV`

```lean
theorem crossScore_sum_bound_below_three {n : ℕ} (d : ℕ → ℝ) (q : Param)
    (hβ : 0 ≤ q.2.2) (hβ2 : q.2.2 ≤ 3)
    (hf : ∀ i < n, 0 < q.1+d i) (y z : ℝ) :
    let S := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)
    let R := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
      |Real.log (q.1+d i)-q.2.1|
    let V := ∑ i ∈ Finset.range n,(q.1+d i)⁻¹
    |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ (V+10*S+3*R)*(|y|+|z|)
```

```lean
theorem reciprocal_sum_at_stationary_below_three {n : ℕ} (d : ℕ → ℝ) (q : Param)
    {γ C : ℝ} (hγ : 0 < γ) (hb : 1+γ ≤ q.2.2) (hb2 : q.2.2 ≤ 3) (hC : 0 ≤ C)
    (hf : ∀ i < n, 0 < q.1+d i)
    (hS : (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ))
    (hzero : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = 0) :
    (∑ i ∈ Finset.range n,(q.1+d i)⁻¹) ≤ (3*C/γ)*(n:ℝ)
```

```lean
theorem hybrid_residual_bound_below_three {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+d i)
    (hS : ∀ q ∈ K,
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
        |Real.log (q.1+d i)-q.2.1|) ≤ C*(n:ℝ))
    (b w0 β0 wv βv : ℝ) (hb : (b,w0,β0) ∈ K) (hv : (0,wv,βv) ∈ K)
    (hh : (b,wv,βv) ∈ K)
    (hV0 : ∑ i ∈ Finset.range n,(d i)⁻¹ ≤ C0*(n:ℝ))
    (hE : ∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,w0,β0) = 0)
    (hN : ∀ y z : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) y z = 0)
    (p : Param) :
    |∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0| ≤
      (C0+3*C/γ+13*C)*(n:ℝ)*
      (|p.1| *(|wv-w0|+|βv-β0|)+|b| *(|p.2.1|+|p.2.2|))
```

```lean
theorem critical_hybrid_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η k : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hk : 0 < k)
    (hhR : r*|h.1| ≤ R)
    (hclear : ∀ i < n, (R+ε)/r ≤ d i)
    (hcrit : k*r^2/2 ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hscore : ∀ p : Param, |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 (8/k))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε
```

### GEVCriticalGlobal.lean — `Asymptotics.Endpoint.GEV`

```lean
theorem critical_nuisance_oracle_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) •
      (nuisance (0,v.estimate n ω)-nuisance (0,a,2)))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information a 2)⁻¹)
```

```lean
theorem critical_oracles_tight {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    BoundedInProbability P (criticalOracleError a b v)
```

```lean
theorem critical_oracle_coord_bounds {a : ℝ}
    (b : EstimatorSequence Ω ℝ) (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) :
    let r := criticalRate n
    let N := Real.sqrt (n:ℝ)
    r*|b.estimate n ω| ≤ ‖criticalOracleError a b v n ω‖ ∧
    N*|(v.estimate n ω).1-a| ≤ ‖criticalOracleError a b v n ω‖ ∧
    N*|(v.estimate n ω).2-2| ≤ ‖criticalOracleError a b v n ω‖
```

```lean
theorem critical_log_oracle_transfer {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (criticalRate n) (Real.sqrt n)
      (logChart (m.estimate n ω)-hybridChart b v n ω)) atTop (fun _ ↦ 0)
```

```lean
theorem critical_oracle_transfer {a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦ criticalMixedError a m n ω -
      criticalOracleError a b v n ω) atTop (fun _ ↦ 0)
```

### GEVCriticalMixed.lean — `Asymptotics.Endpoint.GEV`

```lean
theorem critical_log_power_integrable {a q : ℝ} (ha : 0<a) (hq : -(3/2:ℝ)<q) :
    Integrable (fun d ↦ d^q*Real.log d) (distanceLaw a 2)
```

```lean
theorem critical_inverse_nuisance_integrable {a : ℝ} (ha : 0<a) :
    Integrable (fun d ↦ d⁻¹ • nuisanceScore a 2 d) (distanceLaw a 2)
```

```lean
theorem critical_cross_integrable {a : ℝ} (ha : 0<a) (v : Nuisance) :
    Integrable (fun d ↦ |d⁻¹-(∫ x,x⁻¹ ∂distanceLaw a 2)| *
      |⟪Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹ (nuisanceScore a 2 d),v⟫|)
      (distanceLaw a 2)
```

```lean
theorem critical_mixed_rows {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} {G : ℝ → Nuisance}
    (hf : Measurable f) (hG : Measurable G)
    (hfi : Integrable f ν) (hGi : Integrable G ν)
    (hcross : ∀ v : Nuisance, Integrable (fun d ↦ |f d| * |⟪G d,v⟫|) ν)
    (u : ℕ → ℝ)
    (hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure Nuisance} [IsProbabilityMeasure R]
    (hF : TendstoInDistribution (Triang.rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n ω ↦ (Triang.rowSum s f u n ω,normalizedScore s G n ω))
      atTop id (fun _ ↦ P) (Q.prod R)
```

```lean
theorem critical_inverse_score_joint {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInDistribution (fun n ω ↦
      (Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2,
        Matrix.toEuclideanCLM (𝕜:=ℝ) (information a 2)⁻¹
          (normalizedScore s (nuisanceScore a 2) n ω)))
      atTop id (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod
        (multivariateGaussian 0 (information a 2)⁻¹))
```

```lean
theorem critical_oracle_joint {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    TendstoInDistribution (criticalOracleError a b v) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹))
```

```lean
theorem critical_global_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    TendstoInDistribution (criticalMixedError a m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹))
```

```lean
theorem critical_global_joint_limit_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (criticalMixedErrorAt e0 a m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹))
```

```lean
theorem critical_global_endpoint_negligible_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*((chart (m.estimate n ω)).1-e0))
      atTop (fun _ ↦ 0)
```

```lean
theorem critical_rootN_chart_limit_at {e0 a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (rootNError (fun n ω ↦ chart (m.estimate n ω)) (e0,a,2))
      atTop (fun z : ℝ × Nuisance ↦ (0,z.2 0,z.2 1))
      (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹))
```

```lean
theorem critical_reported_joint_limit_at {e0 a : ℝ} (ha : 0 < a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInDistribution (rootNError m.estimate (unchart (e0,a,2)))
      atTop (fun z : ℝ × Nuisance ↦
        (-z.2 0,(2:ℝ)⁻¹*z.2 0-(a/(2:ℝ)^2)*z.2 1,((2:ℝ)^2)⁻¹*z.2 1))
      (fun _ ↦ P) ((gaussianReal 0 (a^2).toNNReal).prod (multivariateGaussian 0 (information a 2)⁻¹))
```

## 5. Open items

None for the requested two coverage rows. The precise scope of the GPD
chart and exact-global-maximizer premise is recorded in Section 1. No
admissions, placeholder assumptions, or unproved model-specific lemmas
are retained.

## 6. Checks, timings and memory

The pre-reboot work was resumed from the preserved source. The earlier
temporary logs were lost when the machine rebooted. The table records
the final successful standalone checks performed serially after reboot.
All used the exact prescribed command, from `dev/lean/`:

```sh
/usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```

| Module | Lines | Seconds | Peak RSS (KB) | Exit |
|---|---:|---:|---:|---:|
| GPDCritical | 913 | 6.19 | 2105436 | 0 |
| GEVCritical | 493 | 5.41 | 2070140 | 0 |
| GEVCriticalCurvature | 777 | 20.29 | 2231572 | 0 |
| GEVCriticalCompare | 345 | 4.84 | 1759604 | 0 |
| GEVCriticalGlobal | 437 | 6.45 | 2039388 | 0 |
| GEVCriticalMixed | 452 | 4.37 | 2049076 | 0 |

Slowest and memory-heaviest standalone module: GEVCriticalCurvature,
20.29 s and 2,231,572 KB (about 2.13 GiB). Each module is below 1,500
lines. All final checks exited zero; warnings are nonfatal lint warnings.

With all six modules temporarily imported, the final aggregate command was:

```sh
/usr/bin/time -f '%e s %M KB' timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

Result: **exit 0, Build completed successfully (8746 jobs)**.
Elapsed 33.71 s; peak RSS 1,893,224 KB. The temporary imports were then
removed and `git diff --exit-code dev/lean/Asymptotics.lean` returned
zero. The new Lean source scan found no admissions, axioms, or
native-decide calls. No existing file is changed, and no commit or board
edit was made.

Both all-free critical-shape coverage targets are complete.
