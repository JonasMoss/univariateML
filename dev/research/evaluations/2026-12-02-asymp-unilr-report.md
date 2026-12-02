# Uniform likelihood-ratio coverage for exponential families (TASK-632)

## Results

| Target | Result |
| --- | --- |
| Drifting Wilks | Proved for every dimension of the existing regular natural exponential-family model. |
| Compact-uniform LR coverage | Proved at every continuity cutoff; for positive dimension all real cutoffs are continuity cutoffs. The nominal-level corollary uses a cutoff with chi-square mass $1-\alpha$. |
| Poisson | Natural and reported-rate compact-uniform instances; exact positive-sample-mean deviance identity and the one-degree-of-freedom cutoff identity cross-check the earlier direct proof. |
| Binomial, positive held size | Natural and reported-probability compact-uniform instances; carrier cancellation proved. |
| Normal, free mean and variance | Natural and reported-coordinate compact-uniform instances; minimality proved throughout the interior, not merely at the centered parameter. |

Source: [LRExpFamily.lean](../../lean/Asymptotics/Uniform/LRExpFamily.lean).
No changes to existing Lean modules are required. Add
`public import Asymptotics.Uniform.LRExpFamily` to the umbrella at integration.

## Proof

The score CLT and moving-parameter partition expansion are supplied by
`Uniform.ExpMoments`. On each row use
$a_n(u)=q_n+n^{-1/2}u$, information $J=I(p)$ at the limiting truth,
normalized score $S_n$, and quadratic comparison center $b_n=J^{-1}S_n$.
The negative log likelihood increment is exactly a deterministic convex
partition remainder plus $-\langle S_n,u\rangle$. The deterministic
remainder converges pointwise to $\langle Ju,u\rangle/2$; the existing
convex uniform-in-probability theorem gives the corresponding compact
uniform bound, without any extra remainder hypothesis.

The original dependent row spaces are lifted to a countable product using
measure-preserving evaluation maps. The convex argmin theorem makes the
root-n fit asymptotically equal to the comparison center, so both are
bounded in probability. On a compact ball containing both, and on the
event that the estimator maximizes, the value at the fit is sandwiched
between the minimum quadratic value minus the uniform error and that
value plus the uniform error. Four exceptional events (the two tail
events, the uniform remainder event, and failure of maximization) have
arbitrarily small total probability. The LR statistic therefore differs
from $\langle J b_n,b_n\rangle$ by a term tending to zero in
probability. Slutsky on the product space and preservation of the
pushforward laws give the limit on the original row spaces.

The chi-square law is defined as the image of the standard Gaussian vector
under squared Euclidean norm. The matrix square root of $J^{-1}$ is
self-adjoint and satisfies $BJB=1$, so the limit information quadratic
has exactly that law. The atomlessness proof for positive dimension splits
off one Gaussian coordinate from the finite product, applies Fubini, and
uses that each squared-coordinate level set contains at most two points.
Portmanteau and the existing compact drifting-sequence argument give
uniform coverage. On nonempty compacts the `TendstoUniformlyOn` statement
means the supremum of absolute coverage errors tends to zero.

## Hypotheses and scope

There is no new hypothesis structure. The existing `ExpFamily.Model`
requires an open convex natural domain, a measurable statistic, a carrier
measure, and a partition normalizing the density on the domain. The
drifting theorem takes a limit in that domain, convergent interior row
truths, positive definite covariance of the sufficient statistic at the
limit (`MinimalAt`), independent identically distributed observations
within each row, a measurable estimator value, and probability of failure
to select a maximizer tending to zero. No relation between the row spaces
is imposed. On the uniform compact, minimality is required at each point
and the failure condition is required along each convergent parameter
sequence. The indexed variant also asks that the map from reported to
natural parameters be continuous on the compact.

The three existing models supply the normalization and sufficient
statistic fields. Poisson minimality follows from its positive scalar
information, binomial from $m p(1-p)>0$ for positive held size and
interior success probability. For normal, a zero directional variance
would imply that the polynomial $u(x-c)-w(x-c)^2$ is almost surely
constant. A positive-variance Gaussian dominates Lebesgue measure, so the
continuous polynomial must be constant everywhere; evaluations at
$c,c+1,c-1$ force both coefficients to vanish. Thus the information is
positive definite throughout the interior. The reported-coordinate
instances discharge continuity and domain membership of the natural
coordinate map. Poisson uses log rate, binomial log odds, and normal
$((\mu-c)/\sigma^2,1/(2\sigma^2))$ for fixed origin $c$. The
reported variants take truth-indexed samples from the natural model law;
the existing family law identities identify these with their respective
reported observation distributions.

The LR statistic is totalized to zero outside the natural domain; only
on successful interior fits is it asserted to equal the ordinary LR.
Measurability is proved using a continuous-on-domain partition extended
by zero and measurable representatives of the almost-everywhere
measurable observations in `IIDSample`. The failure assumption makes
the choice of fallback asymptotically immaterial. The existing direct
Poisson LR theorem handles the boundary sample mean zero without this
fallback; the new `lr_eq_deviance` identifies the two formulas whenever
the fitted rate is the positive sample mean, and `chiSquare_one_cdf`
identifies their limiting masses for cutoff $z^2$. The theorem
`Uniform.Poisson.lr_coverage_uniform_chiSquare` directly rewrites the
earlier boundary-inclusive uniform theorem in terms of the new chi-square law.

**Remaining scope.** All requested weak convergence, coverage, information
and remainder results are proved without admissions. The instantiated
theorems, like `ExpWald`, are conditional on the measurable estimator
selecting a maximum with probability tending to one along drifting
truths. They do not construct the concrete sample-mean, binomial
sample-proportion, or normal mean/variance estimator and prove that
condition for those selectors. In particular the direct Poisson theorem
is stronger on the zero-mean boundary, and a direct comparison of the
two statistics there is not claimed. The reported-coordinate instances
index the truth in reported coordinates but take fitted values in
natural coordinates. On successful fits the displayed likelihood
identities show they give the same LR as the reported likelihood.
The nominal-level statement takes the quantile through its mass identity;
it does not define an inverse CDF or prove quantile existence.

**Integration note.** The new module uses `public import` plus
`import all` for the three existing family modules to access their
unexposed model/coordinate definitions and private density identities
in proofs. This avoids editing shared files. Public lemmas exposing
domain, coordinate-map and log-density identities could replace these
private imports later.

## Public interface

The declarations below are copied from the new module. Local `V` is
`EuclideanSpace ℝ (Fin d)` in the generic namespace and has dimension
one (Poisson/binomial) or two (normal) in the family namespaces. The
generic `F : Model X d`, dependent row spaces `Ω`, measures `P`,
and measure-space/probability instances are section variables as in
`Uniform.ExpFamily`. In the quadratic statements `op` abbreviates
`Matrix.toEuclideanCLM (𝕜 := ℝ)`.

### `Asymptotics.Uniform`

```lean
@[expose] noncomputable def chiSquare (d : ℕ) : Measure ℝ :=
  (stdGaussian (EuclideanSpace ℝ (Fin d))).map (fun x ↦ ‖x‖ ^ 2)

instance (d : ℕ) : IsProbabilityMeasure (chiSquare d)

theorem chiSquare_singleton (d : ℕ) (hd : 0 < d) (c : ℝ) :
    chiSquare d {c} = 0

theorem chiSquare_frontier_Iic (d : ℕ) (hd : 0 < d) (c : ℝ) :
    chiSquare d (frontier (Iic c)) = 0

theorem chiSquare_one_cdf {z : ℝ} (hz : 0 ≤ z) :
    (chiSquare 1).real (Iic (z^2)) = (gaussianReal 0 1).real (Icc (-z) z)
```

### `Asymptotics.Uniform.Poisson`

```lean
theorem lr_coverage_uniform_chiSquare {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    (laws : ℝ≥0 → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real
        {x | likelihoodRatio (r
```

### `Asymptotics.ExpFamily.Model`

```lean
@[expose] noncomputable def lrStatistic {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) (F.law (q n))) (m : ∀ n, Ω n → V)
    (n : ℕ) (x : Ω n) : ℝ := by
  classical
  exact if m n x ∈ F.domain then
    2 * (sampleLogLikelihood (sample n) F.logDensity n x (m n x) -
      sampleLogLikelihood (sample n) F.logDensity n x (q n)) else 0

theorem lr_quadratic_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (F.lrStatistic sample m) atTop
      (fun x : V ↦ ⟪op (F.information p) x, x⟫) P
      (multivariateGaussian 0 (F.information p)⁻¹)

theorem information_quadratic_map {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : V) J⁻¹).map (fun x ↦ ⟪op J x, x⟫) =
      Uniform.chiSquare d

theorem lr_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (F.lrStatistic sample m) atTop id P (Uniform.chiSquare d)

theorem lr_coverage_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    Tendsto (fun n ↦ (P n).real {x | F.lrStatistic sample m n x ≤ c}) atTop
      (𝓝 ((Uniform.chiSquare d).real (Iic c)))

theorem lr_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ (Uniform.chiSquare d).real (Iic c)) atTop K

theorem lr_coverage_uniform_nominal (hd : 0 < d)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c α : ℝ) (hc : (Uniform.chiSquare d).real (Iic c) = 1 - α) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ 1 - α) atTop K

theorem lr_coverage_uniform_indexed {Θ : Type*} [TopologicalSpace Θ] [FirstCountableTopology Θ]
    (t : Θ → V) (laws : Θ → ∀ n, Measure (Ω n))
    [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law (t r)))
    (m : Θ → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set Θ} (hK : IsCompact K) (ht : ContinuousOn t K)
    (hKD : ∀ r ∈ K, t r ∈ F.domain) (hmin : ∀ r ∈ K, F.MinimalAt (t r))
    (hmax : ∀ (q : ℕ → Θ) (p : Θ), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ (Uniform.chiSquare d).real (Iic c)) atTop K
```

### `Asymptotics.ExpFamily.Poisson`

```lean
theorem lr_minimal (p : EuclideanSpace ℝ (Fin 1)) : model.MinimalAt p

theorem lr_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (model.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ model.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) model.logDensity n x)
          model.domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | model.lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K

theorem lr_eq_deviance {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) (model.law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n)
    (h : Real.exp (m n x 0) =
      (∑ i ∈ Finset.range n, ((sample n).obs i x : ℝ)) / n)
    (hn : 0 < n) :
    model.lrStatistic sample m n x =
      2 * n * (Real.exp (m n x 0) * Real.log (Real.exp (m n x 0) / Real.exp (q n 0)) -
        Real.exp (m n x 0) + Real.exp (q n 0))

theorem lr_coverage_uniform_reported
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (model.law (toNatural r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ rateDomain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ model.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) model.logDensity n x)
          model.domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | model.lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K
```

### `Asymptotics.ExpFamily.Binom`

```lean
theorem lr_minimal {size : ℕ} (hs : 0 < size) (p : EuclideanSpace ℝ (Fin 1)) :
    (model size).MinimalAt p

theorem lr_coverage_uniform {size : ℕ} (hs : 0 < size)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model size).law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model size).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model size).logDensity n x)
          (model size).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model size).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K

theorem lr_eq_reported (size : ℕ) {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) ((model size).law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n) :
    (model size).lrStatistic sample m n x =
      2 * (sampleLogLikelihood (sample n) (logDensity size) n x
          (WithLp.toLp 2 (fun _ ↦ prob (m n x))) -
        sampleLogLikelihood (sample n) (logDensity size) n x
          (WithLp.toLp 2 (fun _ ↦ prob (q n))))

theorem lr_coverage_uniform_reported {size : ℕ} (hs : 0 < size)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model size).law (toNatural r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model size).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model size).logDensity n x)
          (model size).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model size).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K
```

### `Asymptotics.ExpFamily.Normal`

```lean
theorem lr_minimal (c : ℝ) {p : V} (hp : p ∈ (model c).domain) :
    (model c).MinimalAt p

theorem lr_coverage_uniform (c : ℝ)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model c).law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ (model c).domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model c).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model c).logDensity n x)
          (model c).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model c).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 2).real (Iic cutoff)) atTop K

theorem lr_eq_reported (c : ℝ) {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) ((model c).law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n)
    (hq : q n ∈ (model c).domain) (hm : m n x ∈ (model c).domain) :
    (model c).lrStatistic sample m n x =
      2 * (sampleLogLikelihood (sample n) logDensity n x (toReported c (m n x)) -
        sampleLogLikelihood (sample n) logDensity n x (toReported c (q n)))

theorem lr_coverage_uniform_reported (c : ℝ)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model c).law ((toNatural c) r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model c).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model c).logDensity n x)
          (model c).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model c).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 2).real (Iic cutoff)) atTop K
```

## Verification

All Lean invocations used the required wrapper, one process at a time,
with `nice -n 10` and `LEAN_NUM_THREADS=1`. Timings were measured with
`/usr/bin/time -f '%e s %M KB'`.

| Check | Wall time (s) | Peak RSS (KB) |
| --- | ---: | ---: |
| Final standalone `LRExpFamily.lean` | 7.93 | 1,815,400 |
| Final temporary-umbrella `lake build Asymptotics` | 8.55 | 1,643,056 |

There is only one new module, so it is both the slowest standalone module
and the one with the largest peak RSS. The largest recorded standalone
peak during iteration was 1,831,628 KB; the slowest recorded standalone
check was 8.80 s.

The final integration build completed successfully (8,330 jobs).
It replayed pre-existing warnings in other modules, and the new module
built without warnings. The temporary import was removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. There are no
admitted proofs, new axioms, or native-decide proofs in the new source.
No git writes or board edits were performed.
