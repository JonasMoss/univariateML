# TASK-636 — Chaining, a C¹ local likelihood route, and homeomorphism transfer

**Date:** 2026-12-02. **Branch:** `codex/asymp-chaining`.
**Result:** all four machinery targets check on pinned Lean; the test is the normal
location model with variance held at one. No admitted lemmas or hidden moment
or stochastic-remainder assumptions were introduced. No commits or board edits.

## 1. Vendor extraction

New module: [`KolmogorovChentsov.lean`](../../lean/Asymptotics/Vendor/KolmogorovChentsov.lean)
(2,031 lines). Read-only source:
`/home/jonas/.cache/umvl-codex/vendor-src/brownian-motion`, verified HEAD
`8fd8dc52830cdd07cf9cc8eadd533e284425fa6f`, upstream Lean v4.36.0-rc2,
Apache-2.0. [License](../../lean/Asymptotics/Vendor/LICENSE-BrownianMotion)
is the verbatim upstream 201-line file (different from the Azurite license file).
The original source copyright/license headers are preserved at the extracted
blocks. There is no external Lake dependency.

Source inventory and line ranges are also recorded in the appended rows of
[`Vendor/README.md`](../../lean/Asymptotics/Vendor/README.md):

| Upstream module (under `BrownianMotion/`) | Original lines | Extracted |
|---|---:|---|
| `Auxiliary/ENNReal.lean` | 55 | 11–13, 49–55 (geometric sum, division power, monotonicity alias). |
| `Auxiliary/FiniteInf.lean` | 61 | 12–61 (finite extrema). |
| `Auxiliary/MeanInequalities.lean` | 54 | 24–38, 46–54 (finite-sum Minkowski and subunit power). |
| `Auxiliary/Metric.lean` | 51 | 23–51 (closed-ball separation and addition). |
| `Auxiliary/MeasureTheory.lean` | 343 | 219–254 (Haar ball volume/ratio). |
| `Continuity/CoveringNumber.lean` | 320 | 32–36, 162–205, 228–244, 269–289 (finite covers and covering-number upper bounds). |
| `Continuity/HasBoundedInternalCoveringNumber.lean` | 123 | 21–44 (diameter bound). |
| `Continuity/Chaining.lean` | 316 | Nearest points (20–84), chaining and comparison (117–316). |
| `Continuity/IsKolmogorovProcess.lean` | 1042 | 23–47, 72–1042 (finite-set increment moment inequality). |
| `Continuity/KolmogorovChentsovInequality.lean` | 399 | 24–41 and 70–399 (ratio bound, finite/countable inequalities and finite constant). |

The extraction deliberately does not reintroduce Mathlib's
`HasCoveringExponent`, `IsKolmogorovProcess` or `IsAEKolmogorovProcess`.
The changes are narrow imports, grouping in one Lean module, omission of
unused declarations, and updating `edist_eq_enorm_sub` to
`eDist_eq_eNorm_sub`. The original KC proof and constants are retained.
Volume/packing is needed for the Euclidean dimension bound: the extracted
closed-ball covering bound is
$N(\varepsilon,B(x,r))\le(2r/\varepsilon+1)^d$.
The compact-set corollary uses a containing ball and Mathlib's covering
exponent subset and isometry rules, not a covering-exponent hypothesis on the
compact supplied by the caller.

## 2. Empirical-process result

New handwritten modules:

| Module | Lines | Result |
|---|---:|---|
| [FourthMoment](../../lean/Asymptotics/Chaining/Moments.lean) | 186 | Fourth-moment identity, uniform normalized sum bound, i.i.d. specialization, centering. Since merged with the second- and sixth-moment copies into `Chaining/Moments.lean` (`iid_normalized_moment_le`, `centered_moment_le`). |
| [Equicontinuity](../../lean/Asymptotics/Chaining/Equicontinuity.lean) | 502 | Euclidean covering, KC corollaries, empirical increment bound, measurable modulus and expected-supremum bounds, uniform local-small probability. |
| [Local](../../lean/Asymptotics/Chaining/Local.lean) | 291 | C¹ normalized-remainder route, quadratic comparison, root-n expansion and efficiency. |
| [NormalLocation](../../lean/Asymptotics/Chaining/NormalLocation.lean) | 162 | Held-variance normal pilot; all hypotheses discharged. |
| [Homeomorphism](../../lean/Asymptotics/Chaining/Homeomorphism.lean) | 172 | Parameter-domain optimizer and consistency correspondence, triangular CMT, exact cube inverse example. |

For independent centered real variables with common second and fourth
moments $v,m_4$, induction on the independent partial sum factors all mixed
moments and proves
$$E S_n^4=n m_4+3n(n-1)v^2.$$
All integrability is derived from $L^4$ membership. A variance inequality
$v^2\le m_4$ then yields $E(S_n/\sqrt n)^4\le 3m_4$, including $n=0$
with the library's empty sum convention. Jensen and the deterministic
fourth-power inequality give $E(Y-EY)^4\le16EY^4$.

The empirical process is $G_nf_\theta=n^{-1/2}\sum_i
(f_\theta(X_i)-P f_\theta)$. If each function is measurable and in $L^4$,
and $\|f_s-f_t\|_4\le L\,d(s,t)$, then
$$E|G_nf_s-G_nf_t|^4\le48L^4d(s,t)^4.$$
This is proved, not assumed. On any compact $K\subset\mathbb R^d$ with
$1\le d\le3$ and $0<\beta<(4-d)/4$, KC gives a finite constant $C_4$,
uniform in $n$, satisfying
$$E\sup_{s,t\in K:\,d(s,t)\le\delta}|G_nf_s-G_nf_t|^4
\le C_4\delta^{4\beta}.$$
The ordinary expected modulus is at most $C_4^{1/4}\delta^\beta$.
The supremum is AE measurable: select a countable dense set of the constrained
pair space. For the actual process (rather than an unspecified continuous
modification), the results require continuous observation paths; the
$L^4$ increment condition and Jensen imply the needed continuity of the
mean. The countable KC Hölder envelope extends to all pairs by closedness
and density. Markov on this measurable envelope provides the uniform
outer-probability local-small conclusion without measurability assumptions
on the supremum event. This is the stochastic input to the local route.

## 3. Local C¹ route

Let $p$ be the truth and
$$r_\theta(x)=\frac{\ell_\theta(x)-\ell_p(x)
-\langle s(x),\theta-p\rangle}{\|\theta-p\|},\qquad r_p=0.$$
`C1LocalLikelihood` states the first-order identity rather than requiring
a particular derivative API. Continuity and the zero value at truth give
the pointwise first derivative there. The normalized remainder has measurable,
$L^4$-Lipschitz paths on a fixed compact ball. The population assumption is
$$\|h\|P r_{p+h}+\tfrac12\langle Jh,h\rangle=o(\|h\|^2)$$
with positive-definite symmetric invertible $J$. With centered score, this
is exactly the conventional expected criterion expansion.

The negative likelihood contrast at displacement $a=\sqrt n(\theta-p)$
equals the negative quadratic plus an error bounded by
$\|a\||G_nr_\theta|+n|\|\theta-p\|P r_\theta+
\langle J(\theta-p),\theta-p\rangle/2|$.
For a consistent maximizing sequence, both it and the feasible candidate
$p+n^{-1/2}J^{-1}G_ns$ lie in the small ball with probability tending to one.
The quadratic growth lemma and relative error
$\epsilon(\|a\|+\|a\|^2)$ yield root-n localization directly: no initial
root-n tightness of the estimator, no Hessian, and no global concavity are
required. The score limit supplies tightness for the comparison point.
The resulting asymptotic linear representation is
$$\sqrt n(\widehat\theta_n-p)-J^{-1}G_ns\to_P0.$$
The generic theorem accepts a score CLT (like the existing local route);
the efficiency wrapper obtains the Gaussian CLT from `ScoreMoments`
and returns the existing `Efficient` predicate with inverse Fisher
information. Consistency is a separate input, suitable for Wald/block Wald.

### Pilot: normal location, held variance

The model is the unit-variance normal location family at truth zero
(on the one-dimensional Euclidean space, observation law
`stdGaussian V`). The criterion $-\|x-\theta\|^2/2$ differs from the
log density only by a parameter-independent constant. Here $s(x)=x$,
$J=I=1$, and $r_\theta=-\|\theta\|/2$ is deterministic. Its $L^4$ increment
constant is exactly bounded by $1/2$; the population remainder identity is
exact. The score moments/covariance are proved using Mathlib's standard
Gaussian. Independently, finite-sample quadratic comparison proves for
every maximizer and $n>0$ that its root-n value is the normalized score
(the sample mean), and this supplies consistency. The pilot then calls
the **new efficiency theorem**, yielding the same expansion and
$N(0,1)$ root-n limit for every measurable maximizing sequence. This is a
held-parameter case of the covered normal family, not a claim of a new
all-free logistic or gamma proof.

## 4. Homeomorphisms

The optimizer theorem works on parameter subtypes; the exact criterion
identity gives equivalence of maximization events and hence equivalence
of failure-probability convergence. Continuity transfers consistency
in either direction by using the homeomorphism or its inverse. No
Jacobian is required.

The triangular continuous mapping theorem uses local uniform convergence
of scaled maps on bounded balls, tightness of the source limit, and
Slutsky. The domain-aware form allows an arbitrary displacement scaling
map (including different coordinate rates or mixing coordinates); an
extension of the scaled map only needs to agree on the rescaled parameter
domain. This is suitable for the centred-to-original skew-normal
coordinate map **once its own locally uniform scaled limit is established**.
No differentiability of the original map is needed. A concrete formal
example constructs the real cube order isomorphism and its inverse
homeomorphism, proves its signed cube-root property, and verifies
$$\sqrt n\,\widehat\gamma_n\Rightarrow Z
\quad\Longrightarrow\quad n^{1/6}\,\operatorname{cbrt}(\widehat\gamma_n)
\Rightarrow\operatorname{cbrt}(Z).$$

## 5. Public interface (Lean statements)

The excerpts below are copied from the new modules, removing only proof
bodies. They are in their respective file's namespace and use the
surrounding variables and notation there.

### Vendor: finite/countable KC

```lean
lemma constL_lt_top
    (hc : c ≠ ∞) (hd_pos : 0 < d) (hp_pos : 0 < p) (hdq_lt : d < q) (hβ_lt : β < (q - d) / p) :
    constL c d p q β < ∞
```

```lean
lemma finite_kolmogorov_chentsov
    (hT : HasCoveringExponent U c d)
    (hX : IsAEKolmogorovProcess X P p q M)
    (hd_pos : 0 < d) (hdq_lt : d < q)
    (hβ_pos : 0 < β) (T' : Set T) [hT' : Finite T'] (hT'U : T' ⊆ U) :
    ∫⁻ ω, ⨆ (s : T') (t : T'), edist (X s ω) (X t ω) ^ p / edist s t ^ (β * p) ∂P
      ≤ M * constL c d p q β
```

```lean
theorem countable_kolmogorov_chentsov (hT : HasCoveringExponent U c d)
    (hX : IsAEKolmogorovProcess X P p q M)
    (hd_pos : 0 < d) (hdq_lt : d < q) (hβ_pos : 0 < β)
    (T' : Set T) [hT' : Countable T'] (hT'U : T' ⊆ U) :
    ∫⁻ ω, ⨆ (s : T') (t : T'), edist (X s ω) (X t ω) ^ p / edist s t ^ (β * p) ∂P
      ≤ M * constL c d p q β
```


### Fourth moments

```lean
theorem fourthMoment_sum {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h4 : ∀ i, MemLp (Y i) 4 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 4 ∂P) =
      (n : ℝ) * m4 + 3 * n * (n - 1 : ℝ) * v ^ 2
```

```lean
theorem normalized_fourthMoment_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h4 : ∀ i, MemLp (Y i) 4 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4) (n : ℕ) :
    (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ 4 ∂P) ≤ 3 * m4
```

```lean
theorem iid_normalized_fourthMoment_le {X : Type*} [MeasurableSpace X]
    {ν : Measure X} (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h4 : MemLp f 4 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w) ^ 4 ∂P) ≤ 3 * ∫ x, f x ^ 4 ∂ν
```

```lean
theorem centered_fourthMoment_le {f : Ω → ℝ} (hf : MemLp f 4 P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ 4 ∂P) ≤ 16 * ∫ w, f w ^ 4 ∂P
```


### Compact chaining and empirical modulus

```lean
theorem compact_coveringExponent {d : ℕ} (hd : 0 < d)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K) :
    ∃ c : ℝ≥0∞, c < ∞ ∧ HasCoveringExponent K c d
```

```lean
theorem compact_kolmogorov_chentsov {d : ℕ} (hd : 0 < d)
    {Ω Y : Type*} [MeasurableSpace Ω] [PseudoEMetricSpace Y]
    [MeasurableSpace Y] [BorelSpace Y] {P : Measure Ω}
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    {p q : ℝ} (hp : 0 < p) (hq : (d : ℝ) < q)
    {M β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (q-d)/p) :
    ∃ C : ℝ≥0∞, C < ∞ ∧
      ∀ G : K → Ω → Y, IsAEKolmogorovProcess G P p q M →
      ∀ (D : Set K) [Countable D],
        (∫⁻ w, ⨆ (s : D) (t : D), edist (G s w) (G t w) ^ p /
          edist s t ^ ((β : ℝ)*p) ∂P) ≤ C
```

```lean
theorem empiricalProcess_kolmogorov (sample : IIDSample P ν) (f : T → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν) (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (n : ℕ) : IsAEKolmogorovProcess (empiricalProcess sample f n) P 4 4 (48 * L^4)
```

```lean
theorem empiricalProcess_compact_modulus {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hcont : ∀ n w, Continuous (fun t ↦ empiricalProcess sample f n t w))
    {β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (4 - d) / 4) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ n (δ : ℝ≥0),
      (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ δ}),
        edist (empiricalProcess sample f n s w) (empiricalProcess sample f n t w) ^ (4 : ℝ) ∂P)
        ≤ (δ : ℝ≥0∞) ^ ((β : ℝ)*4) * C
```

```lean
theorem empiricalProcess_compact_expected_modulus {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hpath : ∀ x, Continuous (fun t ↦ f t x))
    {β : ℝ≥0} (hβ : 0 < β) (hβ' : (β : ℝ) < (4 - d) / 4) :
    ∃ C : ℝ≥0∞, C < ∞ ∧ ∀ n (δ : ℝ≥0),
      (∫⁻ w, ⨆ (s : K) (t : {t : K // edist s t ≤ δ}),
        edist (empiricalProcess sample f n s w) (empiricalProcess sample f n t w) ∂P)
        ≤ (δ : ℝ≥0∞) ^ (β : ℝ) * C
```

```lean
theorem empiricalProcess_local_small {Ω X : Type*} [MeasurableSpace Ω]
    [MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure X} [IsProbabilityMeasure ν]
    {d : ℕ} (hd : 0 < d) (hd4 : d < 4)
    {K : Set (EuclideanSpace ℝ (Fin d))} (hK : IsCompact K)
    (sample : IIDSample P ν) (f : K → X → ℝ) (t₀ : K)
    (hf : ∀ t, Measurable (f t)) (h4 : ∀ t, MemLp (f t) 4 ν)
    (L : ℝ≥0)
    (hLip : ∀ s t, (∫ x, (f s x - f t x)^4 ∂ν) ≤ (L : ℝ)^4 * dist s t ^ 4)
    (hpath : ∀ x, Continuous (fun t ↦ f t x)) (hzero : ∀ x, f t₀ x = 0)
    (ε : ℝ) (hε : 0 < ε) (η : ℝ≥0∞) (hη : 0 < η) :
    ∃ δ > (0 : ℝ), ∀ n,
      P {w | ¬ ∀ t : K, dist t t₀ < δ → |empiricalProcess sample f n t w| < ε} < η
```


### C¹ local route

```lean
structure C1LocalLikelihood {X : Type*} [MeasurableSpace X] (ν : Measure X)
    (p : InteriorPoint (EuclideanSpace ℝ (Fin d))) (ℓ : X → (EuclideanSpace ℝ (Fin d)) → ℝ) (score : X → (EuclideanSpace ℝ (Fin d)))
    (J : (EuclideanSpace ℝ (Fin d)) ≃L[ℝ] (EuclideanSpace ℝ (Fin d))) where
  radius : ℝ
  radius_pos : 0 < radius
  ball_subset : Metric.closedBall p.truth radius ⊆ p.domain
  remainder : Metric.closedBall p.truth radius → X → ℝ
  expansion : ∀ (θ : Metric.closedBall p.truth radius) x, ℓ x θ - ℓ x p.truth =
    ⟪score x, (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ + ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖ * remainder θ x
  zero_remainder : ∀ x, remainder ⟨p.truth, Metric.mem_closedBall_self radius_pos.le⟩ x = 0
  continuous_remainder : ∀ x, Continuous (fun θ ↦ remainder θ x)
  measurable_remainder : ∀ θ, Measurable (remainder θ)
  lp_remainder : ∀ θ, MemLp (remainder θ) 4 ν
  lipschitz : ℝ≥0
  lip_remainder : ∀ s t, (∫ x, (remainder s x - remainder t x)^4 ∂ν) ≤
    (lipschitz : ℝ)^4 * dist s t ^ 4
  mean_expansion : ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ θ : Metric.closedBall p.truth radius,
    dist (θ : (EuclideanSpace ℝ (Fin d))) p.truth < δ →
    |‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖ * (∫ x, remainder θ x ∂ν) +
      ⟪J ((θ : (EuclideanSpace ℝ (Fin d))) - p.truth), (θ : (EuclideanSpace ℝ (Fin d))) - p.truth⟫ / 2| ≤ ε * ‖(θ : (EuclideanSpace ℝ (Fin d))) - p.truth‖^2
  symmetric : ∀ x y, ⟪J x, y⟫ = ⟪J y, x⟫
  positive : ∀ x, x ≠ 0 → 0 < ⟪J x, x⟫
```

```lean
theorem C1LocalLikelihood.mle_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → (EuclideanSpace ℝ (Fin d))}
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m)
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore sample score n w)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      J.symm (normalizedScore sample score n w)) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate p.truth ∧
    TendstoInDistribution (rootNError m.estimate p.truth) atTop Z (fun _ ↦ P) Q
```

```lean
theorem C1LocalLikelihood.efficient_mle_limit
    (H : C1LocalLikelihood ν p ℓ score J) (hd : 0 < d) (hd4 : d < 4)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : MaximizesInProbability sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I
```


### Normal pilot

```lean
theorem rootN_of_maximizer {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (stdGaussian V)) {n : ℕ} (hn : 0 < n) (w : Ω) (θ : V)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n w) Set.univ θ) :
    Real.sqrt (n : ℝ) • θ = normalizedScore sample id n w
```

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (stdGaussian V)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate 0 n w -
      normalizedScore sample id n w) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate 0 ∧ Efficient P m.estimate 0 (1 : Matrix (Fin 1) (Fin 1) ℝ)
```


### Homeomorphism

```lean
theorem homeomorph_isMaxOn_iff {E F : Type*} [TopologicalSpace E] [TopologicalSpace F]
    {s : Set E} {t : Set F} (g : s ≃ₜ t) (L : E → ℝ) (K : F → ℝ)
    (h : ∀ x : s, L x = K (g x)) (x : s) :
    IsMaxOn L s x ↔ IsMaxOn K t (g x)
```

```lean
theorem homeomorph_maximizes_in_probability_iff {Ω X E F : Type*}
    [MeasurableSpace Ω] [MeasurableSpace X] [TopologicalSpace E] [TopologicalSpace F]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {s : Set E} {t : Set F} (g : s ≃ₜ t)
    (L : X → E → ℝ) (K : X → F → ℝ) (h : ∀ θ : s, ∀ x, L x θ = K x (g θ))
    (m : ℕ → Ω → s) :
    Tendsto (fun n ↦ P {w | ¬ IsMaxOn (sampleLogLikelihood sample L n w) s (m n w)}) atTop (𝓝 0) ↔
    Tendsto (fun n ↦ P {w | ¬ IsMaxOn (sampleLogLikelihood sample K n w) t (g (m n w))}) atTop (𝓝 0)
```

```lean
theorem homeomorph_consistent {s : Set E} {t : Set F} (g : s ≃ₜ t)
    {m : ℕ → Ω → s} {x : s}
    (h : Consistent P (fun n w ↦ (m n w : E)) x) :
    Consistent P (fun n w ↦ (g (m n w) : F)) (g x)
```

```lean
theorem scaled_map_limit [SecondCountableTopology F]
    {a : ℕ → Ω → E} {Z : Ω' → E} {gₙ : ℕ → E → F} {g : E → F}
    (h : TendstoInDistribution a atTop Z (fun _ ↦ P) Q)
    (hg : Continuous g) (hm : ∀ n, AEMeasurable (gₙ n ∘ a n) P)
    (hu : ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ x, ‖x‖ ≤ R → ‖gₙ n x - g x‖ < ε) :
    TendstoInDistribution (fun n ↦ gₙ n ∘ a n) atTop (g ∘ Z) (fun _ ↦ P) Q
```

```lean
theorem scaled_homeomorph_limit [SecondCountableTopology F]
    {s : Set E} {t : Set F} (g : s ≃ₜ t) {x : s}
    {m : ℕ → Ω → s} {Z : Ω' → E}
    (scale : ℕ → F → F) (gₙ : ℕ → E → F) (G : E → F)
    (h : TendstoInDistribution (rootNError (fun n w ↦ (m n w : E)) x)
      atTop Z (fun _ ↦ P) Q)
    (hG : Continuous G)
    (hagree : ∀ (n : ℕ) (u : s),
      gₙ n (Real.sqrt (n : ℝ) • ((u : E) - x)) = scale n ((g u : F) - g x))
    (hm : ∀ n, AEMeasurable (fun w ↦ scale n ((g (m n w) : F) - g x)) P)
    (hu : ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ y, ‖y‖ ≤ R → ‖gₙ n y - G y‖ < ε) :
    TendstoInDistribution (fun n w ↦ scale n ((g (m n w) : F) - g x))
      atTop (G ∘ Z) (fun _ ↦ P) Q
```

```lean
theorem cube_root_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {m : ℕ → Ω → ℝ} {Z : Ω' → ℝ}
    (h : TendstoInDistribution (rootNError m 0) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ (n : ℝ) ^ (1/6 : ℝ) * cubeRootHomeomorph (m n w))
      atTop (cubeRootHomeomorph ∘ Z) (fun _ ↦ P) Q
```


## 6. Validation, remaining work, and integration

All finished statements check, with no `sorry`, `admit`, `axiom`, or
`native_decide`. There are no named unfilled targets. The C¹ route's
remainder Lipschitz condition is a **model hypothesis**, not claimed to
follow merely from C¹ or DQM; similarly the population expansion and
global consistency are genuine model hypotheses. The moment identity,
centering and probabilistic bounds needed to use them are proved. A
positive parameter dimension is assumed (the zero-dimensional case is
trivial but is not a target of the new route). Continuity of observation
paths is needed for the full uncountable supremum; the countable KC
inequality does not need that assumption.

Remaining family-specific work, outside the generic machinery task:
the centred skew-normal model must discharge its normalized-remainder
$L^4$ Lipschitz bound (or use a weaker appropriate empirical-process
condition), expected contrast expansion, nonsingular information and
global consistency, then establish its **actual joint scaled inverse
coordinate limit**. C¹ alone does not prove the normalized remainder
Lipschitz field. The exact cube example is illustrative, not a proof of
these skew-normal identities. The test here is the held-variance normal,
not all-free gamma/logistic.

The checks were run sequentially from `dev/lean/` with
```sh
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```
The initial aggregate build populated dependent oleans; these are the
actual separate-file final module checks (not the transient combined
scratch checks used while iterating):

| Module | Wall seconds | Peak RSS (KB) |
|---|---:|---:|
| Vendor.KolmogorovChentsov | 5.74 | 1,811,968 |
| Chaining.FourthMoment | 2.02 | 1,714,000 |
| Chaining.Equicontinuity (final) | 2.22 | 1,741,984 |
| Chaining.Local | 3.14 | 1,755,720 |
| Chaining.NormalLocation | 2.37 | 1,727,276 |
| Chaining.Homeomorphism | 1.34 | 1,675,804 |

Slowest individual module: vendored KC (5.74 s, 1,811,968 KB); next is
Local (3.14 s). The largest individual-module RSS is also the vendor
module. Combined scratch checks during iteration took up to about 11 s and
approximately 2.03 million KB; the scratch file has been removed.

The initial aggregate build completed successfully (8408 jobs, 17.61 s,
1,651,508 KB). Following the final additions to Equicontinuity, the required
aggregate command was run again with the six new modules temporarily
imported in `Asymptotics.lean`:

```sh
/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Final result:** `Build completed successfully (8408 jobs).`
Wall time **9.41 s**, maximum RSS **1,566,608 KB** (GNU time).
Only new Asymptotics modules/root required rebuilding; no Mathlib
rebuild, update, or cache operation was used. The build produced
nonfatal style-linter warnings (long lines and flexible tactics,
including existing files), not proof errors. The temporary root imports
were removed, and `git diff --exit-code dev/lean/Asymptotics.lean` returned
0. No other existing source file was changed except the appended vendor
README rows. The coordinator can add the imports when merging the job.

## Coordinator review (2026-12-02)

Merged as proved. One scope limit matters for the next step: `C1LocalLikelihood.lip_remainder`
asks the *normalized* remainder $r_\theta=R_h/\lVert h\rVert$ to be $L^4$-Lipschitz on the whole
ball, across radii. That is close to a $C^{1,1}$ condition, and the centred skew-normal fails it.
Along the shape axis $R_h\approx\tfrac{j}{24}H_4(y)t^4$ with $t\propto\gamma_1^{1/3}$, so
$r_\theta\propto\lvert\gamma_1\rvert^{1/3}H_4(y)$, which is only Hölder-$1/3$; Hölder increments
give a KC exponent $q=4/3<d=3$. The [sn-ground report](2026-12-02-sn-ground-report.md#remainder-class-for-kc)
chains instead the shell class $u\mapsto R_{ru}/r$ on the unit ball at each fixed radius $r$, Lipschitz
in $u$ with constant $B_r$ ($\lVert B_r\rVert_4$ bounded and $\to0$), and localizes by peeling over
dyadic shells. The machinery here supports that directly (`compact_kolmogorov_chentsov` gives a
constant uniform over processes with the same moment constant), but a shell/peeling variant of the
local route is needed before the skew-normal can be discharged.
