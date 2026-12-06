# TASK-628 · Unconditional negative-binomial asymptotics at the Poisson face

## Result

All four targets are discharged in the new
[`Asymptotics/Face/NBinomUnconditional.lean`](../../lean/Asymptotics/Face/NBinomUnconditional.lean).
No shared module or atlas theorem was edited. In particular the existing
conditional theorem in `Face/NBinom.lean` remains untouched.

The main entry point is `Asymptotics.Face.NBinom.mle_limit`. For i.i.d.
Poisson observations at a strictly positive mean $\mu$, every measurable
estimator sequence maximizing the extended likelihood over $\mu'>0$,
$\tau\geq 0$ with probability tending to one is consistent and satisfies
$$
 \sqrt n(\hat\mu-\mu,\hat\tau)
 \ \Rightarrow\
 \left(\mu Z_0,\max\{0,2 Z_1/\mu^2\}\right),
 \qquad Z\sim N\!\left(0,\operatorname{diag}(1/\mu,\mu^2/2)\right).
$$
It also satisfies $P(\hat\tau=0)\to 1/2$. The mean has a centered normal
limit of variance $\mu$ and the dispersion limit is the positive part
of a centered normal of variance $2/\mu^2$. The Gaussian experiment is
expressed directly using Mathlib's multivariate Gaussian, so the
covariance and joint law are specified, not just marginal limits.

There are no unproved model-specific hypotheses or named unfinished lemmas
in this development. The statistical hypotheses that remain are a
positive Poisson mean, the i.i.d. sample and a measurable sequence
satisfying `MaximizesInProbability` (as in the generic Face API). No claim
is made here about measurably selecting an exact global maximizer on
every sample, floating-point classification, or the degenerate truth
$\mu=0$.

## 1. Moments and CLTs

The existing `poisson_factorial_moment` gives every descending-factorial
moment. The new `integrable_factorial` also proves integrability by
shifting the summable Poisson series; this is necessary because a bare
Bochner integral equality is not by itself an integrability proof.
`factorial_succ_real` is valid even for $k>n$ (the descending factorial
is then zero). Induction on the power gives `integrable_power` for
all nonnegative integer powers. Expanding the first four factorial
moments yields raw moments
$$
 \mu,\quad \mu^2+\mu,\quad \mu^3+3\mu^2+\mu,\quad
 \mu^4+6\mu^3+7\mu^2+\mu.
$$
The projected score is a quadratic polynomial, its square is quartic.
Integration of these polynomials proves mean zero and variance
$\mu^{-1}t_0^2+(\mu^2/2)t_1^2$ for every projection $t$. These identities
discharge all fields in `ScoreMoments` and identify the score covariance
operator exactly with the existing `information`.

`score_clt` uses `iid_vector_clt`, with the centered canonical
multivariate Gaussian projections. `dispersion_identity` proves for
$n>0$
$$
 \sqrt n(s_n^2-\bar X_n)
 = 2 U_{n,1}-\sqrt n(\bar X_n-\mu)^2,
 \qquad
 \sqrt n(\bar X_n-\mu)=\mu U_{n,0},
$$
where $U_n$ is the normalized score and $s_n^2$ has divisor $n$.
Tightness of $U_n$ bounds the second term by
$\mu^2\|U_n\|^2/\sqrt n$; the resulting convergence in probability is
`dispersion_correction`. Continuous mapping, the Gaussian projection
law and Slutsky then give `dispersion_clt`, a nondegenerate centered
Gaussian with variance $2\mu^2$.

## 2. Joint one-sided expansion

`log_seam_integral` proves the stated integral identity by the fundamental
theorem of calculus. On the entire nonnegative ray the integrand satisfies
$$
 0\le 1-u\tau+(u\tau)^2-(1+u\tau)^{-1}
     ={(u\tau)^3\over 1+u\tau}\le (u\tau)^3.
$$
Integrating yields `log_seam_remainder`; `log_quadratic_remainder`
proves the analogous ordinary logarithm bound
$0\le\log(1+x)-x+x^2/2\le x^3/3$ for all $x\ge 0$.
Thus no restriction on $k\tau$ is needed for the rising factorial sum.
Summing the latter error over $0\le j<k$ costs at most
$k^4\tau^3/3$. The fixed-mean estimate follows, including exactly
$\tau=0$. For the mean coordinate, `mean_log_remainder` applies
Mathlib's log-series estimate for $|d|\le\mu/2$ to
$\log(\mu+d)-\log\mu$.

The resulting joint quadratic in displacements $(d,\tau)$ is
$$
 s_\mu(k)d+s_\tau(k)\tau
 -\frac{k}{2\mu^2}d^2+(\mu-k)d\tau
 +\left(-\frac{1}{2}\sum_{j<k}j^2+\frac{k\mu^2}{2}
 -\frac{\mu^3}{3}\right)\tau^2.
$$
For $|d|,\tau\le R\le\min(1,\mu/2)$ and $\tau\ge0$,
`joint_remainder` bounds its error by $R^3 M_\mu(k)$ with the explicit,
integrable polynomial `remainderEnvelope` of degree four. This proof
uses ordinary real algebra and the two scalar Taylor estimates, rather
than an extension of the log mass through the face.

`quadratic_moments` gives the three expected quadratic coefficients
$-1/(2\mu),0,-\mu^2/4$, including integrability of both the coefficients
and the envelope. This is the expected negative Hessian identity with
information $\operatorname{diag}(1/\mu,\mu^2/2)$.

Writing $e_n$ for the sum of the absolute errors in the three empirical
quadratic coefficients, and $\bar M_n$ for the empirical envelope,
`sample_remainder` establishes
$$
 |A_n(h)-q_{U_n}(h)|
 \le \|h\|^2\left(e_n+\frac{\|h\|}{\operatorname{scale}(n)}
 \bar M_n\right)
$$
for feasible $h$ with $\|h\|/\operatorname{scale}(n)\le
\min(1,\mu/2)$. The strong law (then convergence in measure) gives
$e_n\to0$ and $\bar M_n\to E M_\mu$. The one theorem `expansions`
supplies both Face conditions: the absolute error on every fixed
bounded feasible set tends to zero in probability, and in a fixed
ordinary neighborhood the error is less than one quarter of the
information curvature times $\|h\|^2$ with probability tending to one.
All supremum-style bad events are bounded by the two ordinary empirical
mean tail events; no measurability of the supremum is assumed.

## 3. Consistency: finite-prefix Wald instead of compact-cover Wald

The suggested localization argument is available: `frequency_one_localizes`
proves that if the empirical frequency of ones is at least $c>0$ and
a parameter has average log likelihood at least $-C$ ($C\ge0$), then
$\tau\le \exp(C/c)$. Normalization and the ratio at one give
$p_1=p_0\mu'/(1+\tau\mu')\le 1/\tau$ for positive $\tau$; every other
log mass is nonpositive. Under the positive-mean Poisson truth the
frequency and truth average satisfy the strong law. This excludes
large $\tau$ for competitive points.

For the consistency proof proper, a stronger count-specific Wald
argument avoids compactification or a separate profile-mean step.
It applies directly on the entire extended domain, including arbitrarily
large or small positive means. `mass_normalized` proves normalization
including the seam: the Poisson side is Mathlib's Poisson series,
and the NB side is the real binomial series
`one_div_one_sub_rpow_hasFPowerSeriesOnBall_zero`, after the change
$(r,p)=(1/\tau,1/(1+\tau\mu'))$. The Atlas and asymptotic log likelihoods
are connected by `atlas_likelihood`. The true log mass is integrable,
using $0\le\log(k!)\le k^2$.

Let $w_k$ denote the true Poisson mass and $p_k$ the mass at any
competitor. The elementary inequality
$$
 \log t\le t-1-(\sqrt t-1)^2\quad(t>0)
$$
and normalization give the uniform finite-prefix separation in
`prefix_gap`. If $|p_j-w_j|\ge\epsilon$, and the prefix includes $j$,
the weighted prefix log likelihood is bounded above by the true
prefix log likelihood plus the missing true tail mass minus
$$
 G=w_j\left[\frac{\epsilon}{w_j(\sqrt{1/w_j}+1)}\right]^2>0.
$$
Choose a sufficiently long finite prefix so the true-log-mass tail
and the missing true mass are small compared with $G$. The empirical
frequencies on the prefix are simultaneously at least
$(1-\alpha)w_k$ with probability approaching one, for suitably small
$\alpha>0$. All log masses outside the prefix are nonpositive. The
empirical prefix bound therefore excludes every feasible competitor
with $|p_j-w_j|\ge\epsilon$ uniformly, since its average likelihood
would be strictly worse than the true average. The proof uses only
finitely many frequency errors and the true mean log mass, and transfers
the result through the maximization failure probability. This is
`fitted_mass_consistent`, valid for **every** fixed count $j$.

Finally the masses at counts zero, one and two recover the parameters:
$$
 \tau=2p_0p_2/p_1^2-1,\qquad \mu'=p_1/(p_0-\tau p_1).
$$
Their denominators are nonzero at a positive Poisson truth, and
`recover_mass` and `recover_continuousAt_truth` justify the inverse and
its continuity there. The finite-prefix separation plus this recovery
proves `consistent`. Thus both mean and inverse-size localization are
consequences, and no compact-set hypothesis is left to the caller.
This replaces the originally suggested remaining-compact-set Wald
step; no `WaldCondition` instance is needed.

## 4. Exact atom and the cone law

The sign event is proved separately, not inferred from weak convergence
at the atom of the constrained limit. For a positive-mean sample the
Atlas theorem `UnivariateML.NegBinomial.poisson_supremum` proves that
every strictly positive inverse size is strictly worse than the
Poisson-face optimum if the population-divisor sample variance is at
most the mean. Conversely `overdispersion_improves_face` proves
strict improvement at some positive inverse size if the variance
exceeds the mean: the coefficient of $\tau$ at the Poisson profile
maximum is $n(s_n^2-\bar X_n)/2>0$, and the proved quadratic/cubic
bounds give an explicit sufficiently small positive displacement.
`face_le_mean` proves the Poisson face maximum at the positive sample
mean using the log inequality. These two directions give
`fin_escape_iff`. `dispersion_count_iff` and
`fin_escape_count_iff` also prove the exact integer condition
$2nQ\le S^2$, where $Q=\sum_i\binom{X_i}{2}$ and $S=\sum_i X_i$;
the positive mean condition excludes the all-zero sample.

The nonpositive-sample-mean event has probability tending to zero
by the root-$n$ tightness of the mean score. On its complement and
on the exact maximization event, the fitted zero-dispersion event
is equivalent to the uncensored dispersion statistic being
nonpositive. `escape_bridge` bounds the probability of failure of that
equivalence by the sum of the two negligible failure probabilities.
`dispersion_clt` gives a continuous, nondegenerate Gaussian law, hence
the probability of its nonpositive half converges to $1/2$
(`gaussian_sign_probability`, via the existing `escape_probability`).
The theorem `exact_escape_limit` is independent of the consistency and
joint-expansion proofs.

For the joint limit, `coneProjection_argmax` minimizes the separable
information quadratic over the exact tangent half-space by completing
the square in each coordinate. This verifies the explicit projection
in `coneProjection`, including its mean coordinate.
`likelihood_increment_measurable` supplies the required measurable
log-likelihood difference directly from the piecewise formula,
countable observation space and measurable estimator.

## Hypothesis accounting

| Generic structure or theorem | Required fields / hypotheses | Discharge |
|---|---|---|
| `ScoreMoments` | positive-definite covariance; measurable score; square-integrable, centered projections with information variance | `scoreCovariance_posDef`, discrete measurability, `score_square_integrable`, `score_centered`, `score_variance`, `scoreCovariance_operator` |
| `iid_vector_clt` | independent identically distributed score, finite projection second moments, centered Gaussian limit and matching projection variances | `score_clt`, using the sample laws and `ScoreMoments` identities |
| `Information` | symmetric operator, positive curvature and lower quadratic bound | existing `positiveInformation hμ` |
| `UniformExpansion` | absolute on bounded feasible sets | `expansions`.1 from `sample_remainder` and the two LLNs |
| `RelativeExpansion` | a positive ordinary radius and a curvature/4 relative quadratic error | `expansions`.2 |
| `local_mle_limit` | convex domain, truth belongs, positive information, score CLT, both expansions, measurable estimator, asymptotic maximization, consistency, measurable likelihood increment | existing geometry; `score_clt`, `expansions`, `consistent`, `likelihood_increment_measurable`; estimator and maximization are the caller's assumptions |
| `escape_probability` | nonzero Gaussian variance, uncensored statistic CLT, asymptotically negligible bridge failure | `dispersion_clt`, positivity at $\mu>0$, `escape_bridge` |
| `WaldCondition` | not instantiated; its compactification hypotheses are unnecessary here | `prefix_gap`, `fitted_mass_consistent`, continuous inverse from three count masses |

No changes to the shared modules are required. The coordinator need only
add `public import Asymptotics.Face.NBinomUnconditional` to the umbrella
module on integration. The new module imports the pre-existing atlas
`UnivariateML.Family.NegBinomial` for its finite-sample supremum theorem,
not an alternative or assumed classification.

## Validation and resource use

All checks were run from `dev/lean/`, one at a time, through the specified
CPU wrapper, niceness and single Lean thread. Each was timed with
`/usr/bin/time -f '%e s %M KB'`. There is one new module.

| Check | Wall time | Peak RSS |
|---|---:|---:|
| Final standalone `NBinomUnconditional.lean` | 7.35 s | 2,038,280 KB |
| Slowest successful iterative standalone check (integer escape addition, predecessor filename before rename) | 9.48 s | 2,041,484 KB |
| Peak standalone measured RSS (final filename, before documentation headings) | 8.77 s | 2,041,968 KB |
| Final umbrella `lake build Asymptotics` | 10.41 s | 1,869,848 KB |

The final build output includes
`Built Asymptotics.Face.NBinomUnconditional (7.5s)`,
`Built Asymptotics (763ms)` and
`Build completed successfully (8330 jobs).`
There were non-fatal formatting/flexible-tactic linter warnings
in the new module and replayed warnings from existing atlas dependencies.
No Mathlib rebuild was run. The temporary umbrella import was removed by
the exit trap; `git diff --exit-code -- Asymptotics.lean` returned zero.
No commit, branch change, board edit, or publication was made.

Reproduction commands (from `dev/lean/`):
```sh
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean Asymptotics/Face/NBinomUnconditional.lean
# Temporarily add the public import to Asymptotics.lean.
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
# Remove that import again and check the tracked umbrella is unchanged.
git diff --exit-code -- Asymptotics.lean
```

## Public interface (copied from the new module)

All declarations are in namespace `Asymptotics.Face.NBinom`. Local
notation `V` stands for `EuclideanSpace ℝ (Fin 2)`. The following
are the theorem statements and exposed definitions, grouped in source
order. Private proof helpers are not API.


```lean
theorem integrable_factorial (r : ℝ≥0) (k : ℕ) :
    Integrable (fun n : ℕ ↦ (n.descFactorial k : ℝ)) (poissonMeasure r)
```

```lean
theorem factorial_succ_real (n k : ℕ) :
    (n.descFactorial (k+1) : ℝ) = ((n : ℝ) - k) * (n.descFactorial k : ℝ)
```

```lean
theorem integrable_power (r : ℝ≥0) (k : ℕ) :
    Integrable (fun n : ℕ ↦ (n : ℝ)^k) (poissonMeasure r)
```

```lean
theorem poisson_raw_moments (r : ℝ≥0) :
    (∫ n : ℕ, (n : ℝ) ∂poissonMeasure r) = r ∧
    (∫ n : ℕ, (n : ℝ)^2 ∂poissonMeasure r) = (r : ℝ)^2 + r ∧
    (∫ n : ℕ, (n : ℝ)^3 ∂poissonMeasure r) = (r : ℝ)^3 + 3*(r : ℝ)^2 + r ∧
    (∫ n : ℕ, (n : ℝ)^4 ∂poissonMeasure r) = (r : ℝ)^4 + 6*(r : ℝ)^3 + 7*(r : ℝ)^2 + r
```

```lean
theorem score_centered {μ : ℝ} (hμ : 0 < μ) (t : V) :
    (∫ n : ℕ, ⟪score μ n, t⟫ ∂poissonMeasure (Real.toNNReal μ)) = 0
```

```lean
theorem score_square_integrable {μ : ℝ} (hμ : 0 < μ) (t : V) :
    MemLp (fun n : ℕ ↦ ⟪score μ n, t⟫) 2 (poissonMeasure (Real.toNNReal μ))
```

```lean
theorem score_variance {μ : ℝ} (hμ : 0 < μ) (t : V) :
    Var[fun n : ℕ ↦ ⟪score μ n, t⟫; poissonMeasure (Real.toNNReal μ)] =
      ⟪information μ t, t⟫
```

```lean
@[expose] noncomputable def scoreCovariance (μ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![μ⁻¹, μ^2/2]
```

```lean
theorem scoreCovariance_posDef {μ : ℝ} (hμ : 0 < μ) :
    (scoreCovariance μ).PosDef
```

```lean
theorem scoreCovariance_operator (μ : ℝ) :
    Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ) (scoreCovariance μ) = information μ
```

```lean
theorem score_moments {μ : ℝ} (hμ : 0 < μ) :
    ScoreMoments (poissonMeasure (Real.toNNReal μ)) (score μ) (scoreCovariance μ)
```

```lean
theorem score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInDistribution (normalizedScore sample (score μ)) atTop id
      (fun _ ↦ P) (multivariateGaussian 0 (scoreCovariance μ))
```

```lean
theorem dispersion_identity {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (_hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    dispersionStatistic sample n ω = 2 * normalizedScore sample (score μ) n ω 1 -
      Real.sqrt (n : ℝ) * (empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω - μ)^2
```

```lean
theorem mean_score_identity {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    Real.sqrt (n : ℝ) * (empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω - μ) =
      μ * normalizedScore sample (score μ) n ω 0
```

```lean
theorem dispersion_correction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (fun n ω ↦ dispersionStatistic sample n ω -
      2 * normalizedScore sample (score μ) n ω 1) atTop (fun _ ↦ 0)
```

```lean
theorem dispersion_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInDistribution (dispersionStatistic sample) atTop id
      (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal (2*μ^2)))
```

```lean
theorem log_seam_integral {a τ : ℝ} (ha : 0 ≤ a) (hτ : 0 < τ) :
    Real.log (1 + a*τ) / τ = ∫ u in (0 : ℝ)..a, (1+u*τ)⁻¹
```

```lean
theorem log_seam_remainder {a τ : ℝ} (ha : 0 ≤ a) (hτ : 0 < τ) :
    0 ≤ a - a^2*τ/2 + a^3*τ^2/3 - Real.log (1+a*τ)/τ ∧
    a - a^2*τ/2 + a^3*τ^2/3 - Real.log (1+a*τ)/τ ≤ a^4*τ^3/4
```

```lean
theorem log_quadratic_remainder {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ Real.log (1+x) - x + x^2/2 ∧
    Real.log (1+x) - x + x^2/2 ≤ x^3/3
```

```lean
@[expose] noncomputable def dispersionQuadratic (k : ℕ) (μ τ : ℝ) : ℝ :=
  τ * ((∑ j ∈ Finset.range k, (j : ℝ)) - k*μ + μ^2/2) +
    τ^2 * (-(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3)
```

```lean
theorem fixed_mean_remainder (k : ℕ) {μ τ : ℝ} (hμ : 0 < μ) (hτ : 0 ≤ τ) :
    |logDensity k (WithLp.toLp 2 ![μ,τ]) - logDensity k (truth μ) -
      dispersionQuadratic k μ τ| ≤
      τ^3 * ((k : ℝ)^4/3 + k*μ^3/3 + μ^4/4)
```

```lean
theorem mean_log_remainder {μ d : ℝ} (hμ : 0 < μ) (hd : |d| ≤ μ/2) :
    |Real.log (μ+d) - Real.log μ - d/μ + d^2/(2*μ^2)| ≤
      2*|d|^3/μ^3
```

```lean
theorem atlas_likelihood {n : ℕ} (x : Fin n → ℕ) {μ τ : ℝ} (hm : 0 < μ) (ht : 0 < τ) :
    finLogLikelihood logDensity x (WithLp.toLp 2 ![μ,τ]) =
      UnivariateML.NegBinomial.logLik x τ⁻¹ (1+τ*μ)⁻¹
```

```lean
@[expose] noncomputable def jointQuadratic (k : ℕ) (μ d τ : ℝ) : ℝ :=
  ((k : ℝ)-μ)/μ*d + (((k : ℝ)-μ)^2-k)/2*τ -
    (k : ℝ)/μ^2*d^2/2 + (μ-k)*d*τ +
    (-(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3)*τ^2
```

```lean
@[expose] noncomputable def remainderEnvelope (μ : ℝ) (k : ℕ) : ℝ :=
  (k : ℝ)^4/3 + k*(μ+1)^3/3 + (μ+1)^4/4 + 2*k/μ^3 +
    1/2 + k*μ + μ^2 + k/2 + μ + 1/3
```

```lean
theorem joint_remainder (k : ℕ) {μ d τ R : ℝ} (hμ : 0 < μ)
    (hR : 0 ≤ R) (hR1 : R ≤ 1) (hRμ : R ≤ μ/2)
    (hd : |d| ≤ R) (ht : 0 ≤ τ) (htR : τ ≤ R) :
    |logDensity k (WithLp.toLp 2 ![μ+d,τ]) - logDensity k (truth μ) -
      jointQuadratic k μ d τ| ≤ R^3 * remainderEnvelope μ k
```

```lean
@[expose] noncomputable def meanQuadratic (μ : ℝ) (k : ℕ) : ℝ := -(k : ℝ)/(2*μ^2)
```

```lean
@[expose] noncomputable def crossQuadratic (μ : ℝ) (k : ℕ) : ℝ := μ-k
```

```lean
@[expose] noncomputable def tauQuadratic (μ : ℝ) (k : ℕ) : ℝ :=
  -(∑ j ∈ Finset.range k, (j : ℝ)^2)/2 + k*μ^2/2 - μ^3/3
```

```lean
theorem quadratic_moments {μ : ℝ} (hμ : 0 < μ) :
    let ν := poissonMeasure (Real.toNNReal μ)
    Integrable (meanQuadratic μ) ν ∧ Integrable (crossQuadratic μ) ν ∧
      Integrable (tauQuadratic μ) ν ∧ Integrable (remainderEnvelope μ) ν ∧
      (∫ k, meanQuadratic μ k ∂ν) = -μ⁻¹/2 ∧
      (∫ k, crossQuadratic μ k ∂ν) = 0 ∧
      (∫ k, tauQuadratic μ k ∂ν) = -μ^2/4
```

```lean
@[expose] noncomputable def hessianError {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) (n : ℕ) (ω : Ω) : ℝ :=
  |empiricalMean sample (meanQuadratic μ) n ω + μ⁻¹/2| +
    |empiricalMean sample (crossQuadratic μ) n ω| +
    |empiricalMean sample (tauQuadratic μ) n ω + μ^2/4|
```

```lean
theorem sample_remainder {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (hμ : 0 < μ) (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    {n : ℕ} (hn : 0 < n) (ω : Ω) (h : V)
    (hh : h ∈ localDomain domain (truth μ) n)
    (hsmall : ‖h‖ / scale n ≤ min 1 (μ/2)) :
    |contrast sample logDensity (truth μ) n ω h -
      criterion (information μ) (normalizedScore sample (score μ) n ω) h| ≤
      ‖h‖^2 * (hessianError sample n ω +
        ‖h‖ / scale n * empiricalMean sample (remainderEnvelope μ) n ω)
```

```lean
theorem hessian_error_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (hessianError sample) atTop (fun _ ↦ 0)
```

```lean
theorem envelope_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    TendstoInMeasure P (empiricalMean sample (remainderEnvelope μ)) atTop
      (fun _ ↦ ∫ k, remainderEnvelope μ k ∂poissonMeasure (Real.toNNReal μ))
```

```lean
theorem expansions {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    UniformExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)) ∧
    RelativeExpansion P (localDomain domain (truth μ)) (contrast sample logDensity (truth μ))
      (information μ) (normalizedScore sample (score μ)) (positiveInformation hμ).curvature
```

```lean
theorem overdispersion_improves_face {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x)
    (hv : UnivariateML.NegBinomial.mean x < UnivariateML.NegBinomial.variance x) :
    ∃ τ > 0, finLogLikelihood logDensity x (truth (UnivariateML.NegBinomial.mean x)) <
      finLogLikelihood logDensity x (WithLp.toLp 2 ![UnivariateML.NegBinomial.mean x,τ])
```

```lean
theorem fin_escape_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x) {p : V}
    (hp : p ∈ domain) (hmax : IsMaxOn (finLogLikelihood logDensity x) domain p) :
    p 1 = 0 ↔ UnivariateML.NegBinomial.variance x ≤ UnivariateML.NegBinomial.mean x
```

```lean
theorem positive_mean_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ))) :
    Tendsto (fun n ↦ P {ω | empiricalMean sample (fun k : ℕ ↦ (k : ℝ)) n ω ≤ 0})
      atTop (nhds 0)
```

```lean
theorem escape_bridge {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω 1 = 0 ↔ dispersionStatistic sample n ω ≤ 0)})
      atTop (nhds 0)
```

```lean
theorem exact_escape_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (nhds (1 / 2))
```

```lean
theorem mass_normalized {p : V} (hp : p ∈ domain) :
    HasSum (fun k : ℕ ↦ Real.exp (logDensity k p)) 1
```

```lean
@[expose] noncomputable def mass (p : V) (k : ℕ) : ℝ := Real.exp (logDensity k p)
```

```lean
theorem mass_le_one {p : V} (hp : p ∈ domain) (k : ℕ) : mass p k ≤ 1
```

```lean
theorem logDensity_nonpos {p : V} (hp : p ∈ domain) (k : ℕ) : logDensity k p ≤ 0
```

```lean
theorem truth_log_integrable {μ : ℝ} (_hμ : 0 < μ) :
    Integrable (fun k ↦ logDensity k (truth μ)) (poissonMeasure (Real.toNNReal μ))
```

```lean
theorem prefix_gap {μ ε : ℝ} (_hμ : 0 < μ) (hε : 0 < ε) (j N : ℕ) (hj : j < N)
    {p : V} (hp : p ∈ domain) (hbad : ε ≤ |mass p j - mass (truth μ) j|) :
    let w := mass (truth μ)
    let gap := w j * (ε / (w j * (Real.sqrt (1/w j)+1)))^2
    (∑ k ∈ Finset.range N, w k * logDensity k p) ≤
      (∑ k ∈ Finset.range N, w k * logDensity k (truth μ)) +
        (1-∑ k ∈ Finset.range N, w k) - gap
```

```lean
@[expose] noncomputable def frequency {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (k n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample (fun x ↦ if x=k then (1 : ℝ) else 0) n ω
```

```lean
theorem fitted_mass_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m)
    (j : ℕ) :
    TendstoInMeasure P (fun n ω ↦ mass (m.estimate n ω) j) atTop (fun _ ↦ mass (truth μ) j)
```

```lean
theorem mass_ratio_one {p : V} (hp : p ∈ domain) :
    mass p 1 / mass p 0 = p 0/(1+p 1*p 0)
```

```lean
theorem mass_ratio_two {p : V} (hp : p ∈ domain) :
    mass p 2 / mass p 1 = p 0*(1+p 1)/(2*(1+p 1*p 0))
```

```lean
@[expose] noncomputable def recover (q : ℝ × ℝ × ℝ) : V :=
  let τ := 2*q.1*q.2.2/q.2.1^2-1
  WithLp.toLp 2 ![q.2.1/(q.1-τ*q.2.1), τ]
```

```lean
theorem recover_mass {p : V} (hp : p ∈ domain) :
    recover (mass p 0,mass p 1,mass p 2) = p
```

```lean
theorem recover_continuousAt_truth {μ : ℝ} (hμ : 0 < μ) :
    ContinuousAt recover (mass (truth μ) 0,mass (truth μ) 1,mass (truth μ) 2)
```

```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate (truth μ)
```

```lean
theorem logDensity_measurable : Measurable (fun q : ℕ × V ↦ logDensity q.1 q.2)
```

```lean
theorem likelihood_increment_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ : ℝ} (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (truth μ)) P
```

```lean
@[expose] noncomputable def coneProjection (μ : ℝ) (z : V) : V :=
  WithLp.toLp 2 ![μ*z 0, max 0 ((2/μ^2)*z 1)]
```

```lean
theorem coneProjection_argmax {μ : ℝ} (hμ : 0 < μ) (z : V) :
    argmax (C := tangent domain (truth μ)) isClosed_closure
      (zero_mem_tangent domain (truth μ) (truth_mem hμ)) (positiveInformation hμ) z =
      coneProjection μ z
```

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : ℝ} (hμ : 0 < μ)
    (sample : IIDSample P (poissonMeasure (Real.toNNReal μ)))
    (m : EstimatorSequence Ω V) (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate (truth μ) ∧
    TendstoInDistribution (rootNError m.estimate (truth μ)) atTop (coneProjection μ)
      (fun _ ↦ P) (multivariateGaussian 0 (scoreCovariance μ)) ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 1 = 0}) atTop (nhds (1 / 2))
```

```lean
theorem dispersion_count_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    UnivariateML.NegBinomial.variance x ≤ UnivariateML.NegBinomial.mean x ↔
      2*n*(∑ i, (x i).choose 2) ≤ (∑ i, x i)^2
```

```lean
theorem fin_escape_count_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hm : 0 < UnivariateML.NegBinomial.mean x) {p : V}
    (hp : p ∈ domain) (hmax : IsMaxOn (finLogLikelihood logDensity x) domain p) :
    p 1 = 0 ↔ 2*n*(∑ i, (x i).choose 2) ≤ (∑ i, x i)^2
```

```lean
theorem frequency_one_localizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {r : ℝ≥0} (sample : IIDSample P (poissonMeasure r)) (n : ℕ) (ω : Ω)
    {p : V} (hp : p ∈ domain) {c C : ℝ} (hc : 0 < c) (hC : 0 ≤ C)
    (hfreq : c ≤ frequency sample 1 n ω)
    (hcomp : -C ≤ empiricalMean sample (fun k ↦ logDensity k p) n ω) :
    p 1 ≤ Real.exp (C/c)
```
