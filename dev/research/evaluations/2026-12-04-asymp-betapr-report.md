# TASK-662 — transformed-gamma and beta-prime regular asymptotics

Working tree: `codex/asymp-betapr`. No commits or board edits.

## Result and coverage

Two all-free regular families are completed for the library's exact
maximization-in-probability convention:

| Family | Regime | Point | Result |
|---|---|---|---|
| `trgamma` | all free | interior | Full-domain positive-margin confinement, compact separation, local Gaussian limit in reported coordinates |
| `invtrgamma` | all free | interior | The same conclusions by reflected data and reciprocal-scale transfer |
| `betapr` | all free | interior | Open: statistical confinement in harmonic concentration chart and local information proof |
| `gb2` | all free | interior | Open: statistical confinement across gamma, lognormal, and power/Pareto faces |
| `genbeta` | all free | edge exponent >2 | Global statement obstructed by unbounded all-free likelihood |
| `kumar` | all free | interior | Open: uniform confinement and local information identity |
| `nsbeta` | all free | edge exponent >2 | Skip: all-free likelihood unbounded |

For both completed families, the near-maximizer **consistency** theorem
also holds with vanishing mean log-likelihood slack. The Gaussian theorem
uses `MaximizesInProbability`, as in the worked regular-family modules.
An arbitrary vanishing mean slack does not imply root-n efficiency; a
genuine approximate argmax limit needs, for example, an o_P(1) gap in the
*total* likelihood, plus a proof using the local quadratic objective rather
than the exact score equation. That stronger approximate-argmax efficiency
extension is not proved here. No coverage claim is made for it.

The new modules, in dependency order:

- `Asymptotics/Families/TrGamma.lean`: probability law and parameter
  chart, reported score and information, exponential moments, compact
  population separation, large-power and bounded-power shape/scale escapes.
- `Asymptotics/Families/TrGammaSmallPower.lean`: Binet-normalized
  lognormal collar via three sample moments, complete confinement, compact
  Wald consistency (including mean-near-maximizers).
- `Asymptotics/Families/TrGammaLocal.lean`: actual Hessian, uniform
  integrable local envelope, information identity by differentiating a
  mean score under a dominating reference law, `WaldLocalLikelihood`
  instance and exact Gaussian limit.
- `Asymptotics/Families/InvTrGamma.lean`: reflection/reciprocal transfer of
  objective, probability law, whole-domain margin, compact separation,
  reported-coordinate Fisher identity, inverse-information score CLT,
  and exact Gaussian limit.

There is no conditional family limit standing in for an unfinished
population or Hessian hypothesis.

## Transformed gamma

### Model and reported information

Use reported coefficient order `(k,b,a)` = (shape1, shape2, scale).
For log observations $y=\log x$,

$$
\ell(y;k,b,a)=\log b-\log\Gamma(k)+kb(y-\log a)
               -e^{b(y-\log a)}.
$$

The Prentice coordinates are

$$
(\mu,\sigma,Q)=(\log a+\log k/b,\;(b\sqrt k)^{-1},\;k^{-1/2}).
$$

The positive-$Q$ component is exactly this family. The chart and its inverse
are verified on the whole positive parameter domain.
`logDensity_eq_chart`, `law_isProbabilityMeasure`, and
`mean_logDensity_eq_logLik` identify the normalized law and the existing
existence-library objective (the raw observation log Jacobian is data-only).
`logDensity_identifiable` uses the existing generalized-gamma
identifiability theorem.

Write $z=y-\log a$, $E=e^{bz}$, and $\psi(k)=\Gamma'(k)/\Gamma(k)$.
The actual Fréchet score in reported coordinates is

$$
S=(bz-\psi(k),\;b^{-1}+(k-E)z,\;b(E-k)/a)^\top.
$$

The matrix `information p` is the covariance matrix of these three
scores, not the Prentice-coordinate information. The coordinate chain
rule transfers centering and square integrability from GenGamma.
For positive definiteness, a constant projection would give
$A+Bz+(C+Dz)e^{bz}=K$ for every real $z$.
Twice differentiating and using $b>0$ gives
$2bD+b^2(C+Dz)=0$ for every $z$, hence $D=C=B=0$ and all score
projection coefficients vanish. The law has positive density everywhere;
an almost-everywhere constant continuous score projection is constant
everywhere. This is the variance-rank argument, not a determinant test.

### Full-domain escape analysis

The escape regions are covered in sequence, using deterministic parameter
cutoffs (depending on truth/sample law, not on the realized sample).
Every exclusion has a fixed positive margin on the empirical *mean*
likelihood scale.

Let $w=b(y-\log a)$ and
$P(k,b)=\log b-\log\Gamma(k)+k\log k-k$.
Then $\ell\le P(k,b)\le\log(bk)$. The second inequality follows by
integrating the gamma integrand on $(0,k]$:
$\Gamma(k)\ge e^{-k}k^k/k$. This gives the low-peak envelope
(`excludes_low_peak`).

The existence-library `GBTTrGamma.power_exterior` and
`GBTTrGamma.lognormal_exterior` are also transported verbatim to the
log-data objective. They bound the finite-block profile uniformly over the
other two coefficients, but their collars can depend on the realized block.
`pairLogDensity_lt` independently gives the universal two-observation
mean upper bound $-1-\log((y_2-y_1)/2)$ using GenGammaTwoPoint. The
statistical proof below avoids needing dominated convergence of random
block collar widths.

1. **Power to infinity, including a moving upper-endpoint power law.**
   Choose a fixed upper-tail threshold $T$ arbitrarily far above a bound
   $m$ on the population log-data mean. The log-data law assigns positive
   mass to this tail. The two empirical quantities $\bar y$ and the
   indicator mean for $y\ge T$ satisfy the SLLN. On the good event,
   $\bar y\le m$ and that tail has mass at least $r>0$. Optimizing
   the scale penalty gives
   $\bar\ell\le P(k,b)-k[b(T-m)+\log r]$.
   For a prescribed $M>0$ choose $T=m+M+1$ and $b\ge\max(1,-\log r)$.
   The bound becomes $\log(bk)-bkM\le-\log M-1$, below the
   truth mean for sufficiently large $M$. This is
   `mean_logDensity_le_of_upper_mass` and `excludes_large_power`.
2. **Power to zero, including the lognormal face.**
   The vendored Binet identity gives
   $P(k,b)\le\log(b\sqrt{k})-\tfrac12\log(2\pi)$:
   its kernel is nonnegative, proved by two elementary derivative
   monotonicity arguments (`binet_kernel_nonneg`,
   `peak_le_normalization`).
   The centered empirical exponential moment $Z_b$ satisfies
   $\bar\ell\le P(k,b)-k\log Z_b$.
   A global cubic lower Taylor polynomial of $e^x$ gives
   $Z_b\ge1+b^2V_n/2+b^3C_{3,n}/6$, where $V_n$ and $C_{3,n}$
   are sample centered moments. The first three raw moments satisfy
   the SLLN (indeed all powers exist). Thus for an appropriate
   $0<v_0<V_\text{truth}$, a sufficiently small deterministic upper
   bound on $b$ gives $\log Z_b\ge v_0b^2/2$ on the common good event.
   Maximizing the last expression over $k$ yields
   $-\tfrac12[\log(2\pi)+\log v_0+1]$.
   The best normal population log density at variance
   $V_\text{truth}$ is strictly below the truth by KL separation and
   positive-$Q$ identifiability; $v_0$ is chosen close enough that the
   strict gap persists. This is `excludes_small_power`.
   No third parameter derivatives are used; the cubic bound is an
   observation-moment inequality for consistency only.
3. **Gamma shape to zero or infinity with power in a compact positive
   interval.** The same fixed-tail event yields a strict uniform
   Jensen gap: if $b\ge b_0>0$ and there is mass $r$ at least one
   log unit above the sample mean, then
   $Z_b\ge1+r(e^{b_0}-1-b_0)>1$. Thus
   $\bar\ell\le\log(Bk)-ck$ for $c>0$, $b\le B$.
   This tends to minus infinity at both shape ends, independently of
   scale; the explicit bounds are in `excludes_shape_extremes`.
4. **Scale to zero or infinity with both shapes in compact positive
   intervals.** The same sample mean/tail-mass event works. As scale
   increases, the term $kb(\bar y-\log a)$ tends uniformly to minus
   infinity. As scale decreases, the tail exponential term dominates
   the linear term; a quadratic lower bound for $e^w$ suffices for
   explicit cutoffs. This is `excludes_scale_extremes`.

Together these four exclusions cover every coefficient outside a single
positive compact box. In particular no uncoupled-shape assumption is
made on a shape/scale escape. `confine` takes the minimum of the four
positive margins. On compact subsets, every wrong finite parameter has a
strict expected log-likelihood gap: the normalized continuous densities are
identifiable, and cross log densities are integrable. The continuous peak
has a uniform constant upper bound on each compact set. The generic
`compact_excludes_of_continuous` and
`consistent_of_positive_excludes` then give the full-domain
consistency theorem.

### Local likelihood and Fisher identity

The displayed matrix of second derivatives (as `hessianMatrix`) is

$$
\begin{pmatrix}
-\psi'(k)&z&-b/a\\
z&-b^{-2}-Ez^2&(E-k+bEz)/a\\
-b/a&(E-k+bEz)/a&-b(E-k+bE)/a^2
\end{pmatrix}.
$$

The actual gradient and Hessian Fréchet derivatives, and continuity of
the Hessian, are proved. For any compact positive parameter set, a
single polynomial-exponential envelope
$C(1+|y|+e^{By})^N$ bounds the norm of both the score and
Hessian. Exact positive-shape exponential tilting proves
$E_p e^{ty}<\infty$ whenever $k+t/b>0$; all powers of the envelope
are therefore integrable under any positive transformed-gamma law.
This supplies the local closed-ball `LocalLikelihood` fields.

For the information identity, it is not enough to integrate the Hessian
formally. A fixed heavier-tailed transformed gamma is constructed for
each compact positive box: its log-observation power and left-tail
rate are strictly below those on the box. All likelihood density ratios
to this reference law are uniformly bounded. The proof uses the
exponential versus linear bound on the left and a quadratic bound in
the reference exponential term on the right. This permits the
differentiation of the score expectation under a fixed probability law,
with the derivative dominated by the sum of the Hessian envelope and
the squared-score envelope. The mean score is zero at all nearby
parameters; its derivative is therefore zero. Transporting the resulting
identity back to the truth gives
$E[H+SS^\top]=0$. The actual covariance equals $E[SS^\top]$
by centering. This proves `mean_hessian` without a third derivative
or any residual integrability/normalization hypothesis.

The score CLT is the existing `ScoreMoments.inverse_information_clt`.
The `WaldLocalLikelihood` instance uses the above consistency,
closed-ball local likelihood, negative-information expected Hessian,
and inverse-information score limit. Its final theorem follows.

### Lean statements (proved, copied)

All names below are in `Asymptotics.TrGamma`. Binder notation is
as in the modules.

```lean
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ

theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p)

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p ∂law p) = -op (information p)

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Here `Efficient` means positive definite information and convergence in
distribution of the centered root-n estimator to the zero-mean multivariate
Gaussian with covariance `(information p)⁻¹`.

## Inverse transformed gamma

The reciprocal observation transform $x\mapsto x^{-1}$ is
$y\mapsto-y$ on the log axis, with corresponding parameter involution
$F(k,b,a)=(k,b,a^{-1})$. Its likelihood identity is exact and includes
the raw-data Jacobian in the finite-sample transfer. The probability law is
the pushforward of the trgamma law at $F(p)$; reflection of the IID sample
recovers that source law. The proof uses `IIDSample.mapObservations`
to obtain the reflected observation law and the parameter involution
to transfer the argmax event. Both global confinement and compact
separation transfer with exactly the same positive margin and the
compact image under $F$. Thus the source large-power upper-endpoint
power face becomes an inverse/Pareto face; the lognormal collar is
reflected; the two bounded-power shape escapes are unchanged and
the scale escapes are interchanged.

Write $J(p)=\operatorname{diag}(1,1,-a^{-2})$. The target information
is proved to satisfy

$$
 I_{\rm inv}(p)=J(p)^\top I_{\rm tr}(F(p))J(p).
$$

The score is the adjoint derivative pullback of the source score on
reflected log data. The Fisher identity is proved by the derivative
and variance chain rule and preservation of variance under the data
map; its matrix is positive definite. Square integrability, centering,
and the inverse-information CLT are also transferred. The local
Gaussian limit uses the source result and the library's
`Reparam.efficient_map` delta method (the Jacobian inverse is
verified directly). It does not require re-proving any of the source
Hessian domination or expected-Hessian facts in inverse coordinates.

### Lean statements (proved, copied)

Names are in `Asymptotics.InvTrGamma`.

```lean
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ

theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p

theorem information_eq {p : Parameter} (hp : p ∈ domain) :
    information p = (jacobian p)ᵀ * TrGamma.information (flip p) * jacobian p

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p)

theorem mle_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

## Remaining target families and precise frontier

The subsequent regular rows are not counted as closed. No partial or
conditional Lean family-limit files were added for them.

- **betapr:** the existence-library `BPJoint.superlevel_envelope` and
  `BPJoint.compact_superlevels` use the harmonic concentration chart
  $(r,k,m)$ where $r$ is the shape fraction and $k$ the harmonic
  concentration. They give finite-sample superlevels in a box with
  $r\in[0,1]$, and endpoint completions to gamma/inverse gamma
  (`continuous_completed`, `competitive_subsequence`). The box radii
  depend on realized data, and several key lower-deviance and chart
  identities are private. Statistical uniform exclusion needs a
  deterministic mass/spread event and strict expected comparison against
  the completed faces. The small/large concentration and log-mode bounds
  must be extended from fixed-sample to whole-sample high-probability
  bounds. The beta-prime reported-coordinate information and local
  Hessian moment proof also remain. The growth-profile/reference-law
  construction above is a candidate shared local route.
- **gb2:** `GBTGB2.superlevel_tail_rates` and
  `GBTGB2.held_lower_gamma_trace` / `held_upper_gamma_trace`
  provide structure in the log-data chart. The lognormal, transformed
  gamma, inverse transformed gamma, Pareto, power, and double-Pareto
  escapes all need uniform exclusion at interior truth (including
  simultaneous changes of the three shape coordinates). Local score
  coordinates contain logarithmic factors. No unconditional local or
  global result is established.
- **genbeta:** the all-free theorem is obstructed even at a truth with
  endpoint exponent greater than two. The permissible full fit domain
  includes second shape below one. The existing
  `UnivariateML.Endpoint2GeneralizedBeta.free_second_shape_unbounded`
  gives unboundedness for every nonempty positive sample, by fixing
  allowed positive first shape and power and taking second shape 1/2
  while scale decreases to the sample maximum from above. A local
  regular limit in a restricted domain would be a different theorem.
- **kumar:** existence library `Kumaraswamy.profile_strictConcave`,
  `profile_tendsto_zero` and `profile_tendsto_atTop` are useful for the
  one-dimensional shape profile. The uniform statistical exclusion and
  the local information proof remain. The moving large-shape/vanishing
  dependent-shape path to concentration is an escape to handle, not a
  regular finite information point.
- **nsbeta:** skip per instruction. `UnivariateML.Endpoint2NonstandardBeta.free_endpoints_unbounded`
  shows unboundedness when either shape is less than one with endpoints
  free. The full domain contains those shapes irrespective of the truth;
  this is not just an unproved asymptotic lemma.

## Secondary rows

Not started, respecting the regular-first order. The 18 rows in
the classification report's beta-prime and powered gamma section
(rows 35, 36, 42, 43, 46, 47, 253, 254, 262, 265, 324, 325,
334, 337, 677, 704, 715, 521 in its indexing) still need a one-sided
gamma-seam chart, local uniform expansion, positive transverse
information, and confinement at face truth. Interior confinement
does not itself establish consistency when the truth is on a face.

## Verification

All new declarations were iterated on using the specified Lean command
with `LEAN_NUM_THREADS=1`. No Mathlib rebuild, dependency update, C++/R/JS
build, or `just` invocation was requested or performed. No new axioms,
`sorry`, `admit`, or `native_decide` occur in the retained files.

Final direct checks, sequentially run from `dev/lean/`:

| Module | Wall time | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| TrGamma | 12.99 s | 1,859,332 | 0 |
| TrGammaSmallPower | 4.91 s | 1,780,496 | 0 |
| TrGammaLocal | 10.73 s | 1,869,012 | 0 |
| InvTrGamma | 5.01 s | 1,756,748 | 0 |

The first full build populated previously absent Asymptotics oleans,
including Confine and several unrelated recent endpoint modules. It
completed in 19:58.55 (peak RSS 2,179,304 KiB). Subsequent integration
builds completed in 51.78 s, 15.31 s, and 19.59 s.

**Final build:** temporarily imported all four new modules from
`dev/lean/Asymptotics.lean`, then ran

```sh
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 \
  /home/jonas/.elan/bin/lake build Asymptotics
```

Result: **Build completed successfully (8812 jobs)**, exit 0, wall
26.46 s, peak RSS 1,681,232 KiB (GNU time's maximum RSS, not an
aggregate of all child processes). All temporary imports were removed,
and `git diff --exit-code -- dev/lean/Asymptotics.lean` passed.
Only the four new Lean files and this new report are untracked;
no existing tracked file has changed. The direct source checks
also passed after restoring the root module.


# Continuation after checkpoint

The initial four modules above are now on master. This continuation adds
eight modules, with a full interior beta-prime theorem and held regular
theorems for the three completed families. GB2, Kumaraswamy and the 18
face rows are **not closed**; partial supporting lemmas are distinguished
from unconditional family theorems below. Genbeta and nsbeta were not
revisited.

## Beta prime — closed interior

Theorem (in `Asymptotics.BetaPrime`, `Families/BetaPrimeLocal.lean`):

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

The all-free domain is the positive orthant in reported coordinates
(shape1, shape2, scale). The observations are log X; the additive
Jacobian term is independent of the fit. The proof uses the existence
library's GB2 log density and its BPJoint harmonic chart. Normalization
is proved in the shared `GB2LogLaw.lean`.

The global result in `BetaPrimeChart.lean` is

```lean
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap sample logDensity p) (domain \ K) δ
```

Write r=p/(p+q), k=pq/(p+q), m=log(b)+log(p/q).
The completed chart has r in [0,1], k>0, m real. The upper log-density
bound on the entire completed domain is
log k - k (|y-m| + exp(-|y-m|) - 1).
The LLN gives a deterministic positive fraction of observations on
either side of [-2,2] and a bounded mean absolute observation. The
bound excludes k→0, k→∞ and |m|→∞ by uniform positive mean-loss
margins. This handles all simultaneous shape/scale escapes apart from
the two finite chart faces. The r=0 and r=1 completed densities are
gamma and inverse gamma on the original observation axis; their
normalization uses the transformed-gamma law and reflection.
Their observation log-density derivatives have an unbounded tail,
unlike the bounded beta-prime derivative, so no completed face equals
an interior truth. The compact completed box admits uniform strict
separation by a square-root density ratio majorant:

  L_truth(y) + 2 (exp((L_candidate(y)-L_truth(y))/2) - 1).

This is essential: the gamma log density itself need not be integrable
at a beta-prime truth. The candidate log densities are uniformly
bounded above on the completed box, and the inverse square root of
the beta-prime truth density is integrable under the truth (normalizes
to half-shapes). `BetaPrimeCommon.compact_excludes_of_rootRatio` gives
the compact LLN for the majorant, with a strictly negative expected
gap by normalization, Cauchy–Schwarz and distinguishability. Removing
both completed faces therefore yields a compact subset of the original
reported domain. Compact Wald proves consistency, including the
separately proved mean-near theorem:

```lean
theorem consistent_near [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p
```

For local inference, write u=sigmoid(y-log b). The score in reported
coordinates is

- ψ(p+q)-ψ(p)+log u;
- ψ(p+q)-ψ(q)+log(1-u);
- ((p+q)u-p)/b.

Information is the covariance matrix of that score, equal to the
negative expected Hessian; the theorem uses its inverse without an
additional coordinate transformation. Independence modulo constants
is shown by differentiating a constant score combination in u,
multiplying by u(1-u), and comparing the resulting polynomial at
three interior points. No determinant argument is used. The local
Hessian is continuous and the score and Hessian have a polynomial
growth bound in 2+|y| on a positive compact neighbourhood. Exponential
tilts in the log observation translate the beta shapes (p+t,q-t),
so all polynomial moments exist. For differentiation of normalization
and of the weighted score, a reference beta-prime law with both
shapes half the minimum shape of the neighbourhood and scale 1
dominates its density ratios uniformly.

`LocalDensity.lean` packages this general local route: a normalized
positive Lebesgue density, first and second parameter derivatives,
independent score and the local envelope/reference ratio hypotheses
imply the score covariance identity, positive definite information,
integrability, and the local likelihood theorem. All its hypotheses
are discharged for beta prime. `ScoreMoments.inverse_information_clt`
and the local likelihood expansion deliver efficiency for exact
maximizers in probability. As at the checkpoint, mean-near optimality
alone gives consistency, not Gaussian efficiency; a separate
total-log-likelihood o_P(1) near-maximizer expansion is not proved.

## Held interior — closed

The injective coordinate embedding theorem in
`Families/TrGammaHeld.lean` is:

```lean
theorem mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ logDensity x (Asymptotics.Held.chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
```

The same statement holds in `Asymptotics.BetaPrime.Held`
(`BetaPrimeLocal.lean`), replacing `interior p hp` by
`LocalDensity.interior regularDensity p hp`.
Both use `Held.coordinate_mle_limit_confined`: the all-domain
exclusion remains valid when restricted to the held slice, and
compact Wald separates points away from its truth. The held information
is the principal submatrix in the reported free coordinates (not a
submatrix of the inverse full information).

The inverse transformed gamma theorem in `InvTrGammaHeld.lean`:

```lean
theorem mle_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 3) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z))
      (point (includeCoordinates e) (interior p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
```

Here F is EuclideanSpace ℝ (Fin k). Reflection of log observations
and reciprocal scale transfer the entire held slice to the transformed
gamma slice. The free-coordinate Jacobian is diagonal, with entry
-1/b² for the scale coordinate if free and 1 otherwise. The inverse
map and the equality of principal information submatrices under
congruence are proved, so the delta method returns the requested
reported-coordinate information. Escape control is transferred, not
reproved.

New closed coverage rows (all point=interior, local_type=regular):

| Family | Regimes | Count |
|---|---|---:|
| betapr | all free | 1 |
| betapr | scale; scale+shape1; scale+shape2; shape1; shape1+shape2; shape2 | 6 |
| trgamma | scale; scale+shape1; scale+shape2; shape1; shape1+shape2; shape2 | 6 |
| invtrgamma | scale; scale+shape1; scale+shape2; shape1; shape1+shape2; shape2 | 6 |

Total **19 newly closed regular rows**, plus the two earlier all-free
checkpoint rows. No update to the coverage CSV was made.

## GB2 — open

`GB2LogLaw.lean` proves the general log-axis normalization
for a,p,q>0 and log scale v, positivity/full support, integrability
of the inverse square root of the density, and exponential tilting
(a tilt t replaces p,q by p+t/a,q-t/a). These lemmas apply across the
whole positive family and are used in the closed beta-prime proof.

The obstruction to the global theorem is the absence of a uniform
competitive sequence exhaustion/coercive chart in the power parameter.
The existence-library GBTGB2 module explicitly leaves exhaustion of
the full family open; its finite-sample superlevel tail-rate bounds and
held lower/upper gamma traces are insufficient. When the power stays
between positive finite constants, the completed harmonic chart and
gamma endpoint construction provide the natural route. When a→0 the
concentration can diverge and a²k stay finite (lognormal seam), and
when a→∞ the products ap and aq need separate treatment, including
Pareto and power cutoff and double Pareto. Directly applying the
beta-prime deviance estimate cannot exclude these sequences:
the bound rescales to log(ak)-k (a|y-m| + exp(-a|y-m|) - 1),
which is not a uniform coercive bound in (a,k). The missing lemma
must give a compactification or uniform likelihood separation covering
all of these paths and simultaneous degenerations, not merely the
two held gamma traces. A family-specific four-dimensional score
independence and local derivative witness also remain to be completed.
The probability-law lemmas do not constitute a GB2 MLE result.
No GB2 regular row (all free or held) is counted.

## Kumaraswamy — open

`KumarProfile.lean` proves `outside_profile`, a deterministic
uniform exclusion result using the existing strict concavity of the
profile: if the profile values at L<a₀<U lie at least δ below the
truth objective, every a outside [L,U], for **every** b>0, has at
least the same likelihood deficit. It uses adjacent secant slopes
and the existing held-shape maximum identity; no finite-sample
tail approximation is required. This is not yet an unconditional
statistical result. To discharge the two comparisons, normalize the
law on z=log(-log X), with log density
log a + log b - a exp z + (b-1) log(1-exp(-a exp z)) + z.
For a fixed trial a, the profile b is the reciprocal of the sample
mean of -log(1-exp(-a exp z)); its positive finite expectation and
the strict KL gap to truth must be proved. Then monotonicity of this
mean at L,U bounds the profile denominator above and away from zero,
and log b - b times that denominator excludes both b endpoints.
The remaining local witness needs normalized law, score and Hessian
envelopes and independence (large exp z separates a's linear tail
term from b's decaying logarithmic term). Those obligations were
not discharged; there is no all-free/held statistical theorem.
This is incomplete formalization, not evidence of a mathematical
failure or unbounded likelihood.

## Gamma seam faces — open

Rows 35, 36, 42, 43, 46, 47, 253, 254, 262, 265, 324, 325,
334, 337, 677, 704, 715, 521 remain open. The beta-prime completed
chart now provides normalized gamma endpoints and a compact-boundary
separation tool at *interior* truth, but at a face those endpoints
must be included, not excluded. In the seam t=1/q≥0 with rescaled
Y=(X/b0)^a, the missing proof is uniform differentiation through
t=0 of the gamma ratio normalizer and of the tail factor
(1+tY)^(-1/t-p). The transverse score predicted by the classification
is Y²/2-pY+p(p-1)/2, independent of the nuisance gamma scores by
the quadratic term. A pointwise formula does not establish the
uniform local likelihood expansion or the root-n localization at
face truth needed by StudentTUnconditional's route. The held
face charts require separate coordinate restrictions and reciprocity;
the GB2 power extremes additionally require the global exhaustion
described above. No face inference theorem is asserted.

## Continuation verification

Final direct sequential checks from dev/lean, with LEAN_NUM_THREADS=1
and the prescribed timeout/CPU wrapper:

| Module | Lines | Wall seconds | Peak RSS KiB | Exit |
|---|---:|---:|---:|---:|
| TrGammaHeld | 39 | 3.96 | 1657148 | 0 |
| InvTrGammaHeld | 221 | 4.72 | 1728796 | 0 |
| BetaPrimeCommon | 174 | 3.45 | 1694896 | 0 |
| GB2LogLaw | 190 | 3.08 | 1719480 | 0 |
| BetaPrimeChart | 917 | 6.01 | 1814140 | 0 |
| LocalDensity | 337 | 11.20 | 1765852 | 0 |
| BetaPrimeLocal | 549 | 13.85 | 1869648 | 0 |
| KumarProfile | 52 | 3.48 | 1498720 | 0 |

Final aggregate build with temporary public imports of InvTrGammaHeld,
BetaPrimeLocal and KumarProfile (which together import all eight new
modules): **Build completed successfully (8898 jobs)**, exit 0,
14.41 s wall, peak RSS 1515948 KiB. The original Asymptotics.lean
was restored and git diff --exit-code on it passed. All eight new
files were verified individually again after restoration. No
sorry/admit/axiom/native_decide token occurs in any new Lean source.
No existing Lean source, existence-library file, configuration, or
coverage row was modified; only this tracked report and eight new
modules remain. No commits or board edits were made.

# Third checkpoint continuation: GB2, Kumaraswamy and gamma seams

This continuation adds **seven new regular limits**: four GB2 held regimes
and all three Kumaraswamy regimes. In addition, it proves the full completed
beta-prime confinement at both gamma faces and the common powered-gamma
seam's normalization, score moments and smooth extension. None of the
18 face inference rows is yet counted as closed.

## GB2

### All-free and one-beta-shape-held: precise unfinished escape obligation

GB2PowerConfine.lean uses internal coordinates (a,p,q,b), distinct from
the dossier's reported (q,a,p,b). The pointwise peak-rate inequality in
GBTGB2 implies L(y) ≤ min(log(ap),log(aq)) at every observation. The
log-observation exponential moments and softplus bound establish
integrability of every interior cross log likelihood. This yields:

```lean
theorem excludes_small_tail_rates {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ c > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | q 0*q 1 ≤ c ∨ q 0*q 2 ≤ c} δ
```

Here c=exp(E_truth L_truth-1). The corollary
excludes_small_power_held_shape excludes a→0 uniformly on every slice
holding either beta shape fixed (with arbitrary motions of scale and
the other beta shape). These are whole-domain positive-margin exclusions.

The unresolved global proof is uniform competitive-sequence exhaustion
as a→0 with both beta shapes diverging or a→∞ with both tail rates
bounded below. The lower bounds on ap,aq do not separate the lognormal
path p=q=K, a proportional to K^(-1/2), nor the double-Pareto path
p=P/a,q=Q/a; nor do they exhaust mixed gamma and cutoff paths.
The existence library's two held gamma traces and its finite-sample
superlevel bounds do not imply that exhaustion. With one beta shape
held the a→0 obstruction is now removed, but a→∞ jointly with moving
scale and free beta shape still needs exclusion (cutoff and gamma-type
competitors). A four-dimensional interior derivative/information witness
also remains. These are unfinished mathematical formalizations, not a
counterexample to regularity. No all-free or one-beta-shape-held MLE
limit is asserted.

### Held power and scale — three rows closed

GB2HeldPowerScale.lean proves the parameter-independent affine
transformation y→a(y-v), where y=log X and v=log b. The transformed law
is beta prime with scale 1; the sample log likelihood changes by
n log a. The free coordinates (q,p) are in dossier order; their beta-prime
embedding reverses them and holds scale at 1. The theorem permits
either or both shapes to be free:

```lean
theorem slice_mle_limit {k : ℕ} [IsProbabilityMeasure P] {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w)) (j : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y (chart (includeCoordinates j) w (freeTruth j w) z))
      {z | chart (includeCoordinates j) w (freeTruth j w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth j w) ∧
      Efficient P m.estimate (freeTruth j w) ((information w).submatrix j j)
```

The theorem mle_limit is also proved separately for the full two-shape
fit. Information is the selected principal submatrix of beta-prime
information, in the swapped shape order. All beta-prime escape envelopes
and local likelihood arguments transfer, including small/large shapes
and restrictions of the two gamma escapes. The normalization and
transformation of the sample law, and equivalence of the entire slice
argmax, are proved explicitly.

### Held beta shapes — one row closed

GB2HeldBetaShapes.lean uses the strictly convex asymmetric logistic loss
g(z)=log B(p,q)-p z+(p+q)log(1+exp z). Its first derivative is
(p+q)sigmoid(z)-p, its second derivative is
(p+q)sigmoid(z)(1-sigmoid(z))>0, and both are bounded in absolute value
by p+q. The base density is normalized and has finite second and fourth
moments by GB2 log-law tilting. LocScale.scoreMoments_and_curvature
provides the information identity; the bounded-second-derivative
remainder theorem provides the local expansion. The globally concave
source chart (a,a log b) excludes all location and scale escapes by
the concave route. LogLocScale.mle_limit_shapeScale transports the
limit to the physical free coordinates (a,b):

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p q : ℝ} (hp : 0 < p) (hq : 0 < q)
    {θ : Parameter} (hθ : θ ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.shapeScaleLaw (loss p q) false θ))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (LogLocScale.shapeScaleLogDensity (loss p q) false)
      LogLocScale.shapeScaleDomain m) :
    Consistent P m.estimate θ ∧ Efficient P m.estimate θ
      (LogLocScale.shapeScaleInformation (loss p q) false θ)
```

The physical density is proved equal to the GB2 log-axis density minus
log x; information is the location-scale covariance conjugated by the
inverse-power and exponential-location Jacobian in LogLocScale.Model.

## Kumaraswamy — all three regular rows closed

KumarLaw.lean and KumarLocal.lean complete the previous profile proof.
The parameters are the reported (a,b), both positive. The
parameter-independent observation z=log(-log X) has log density

    L(z;a,b) = log a + log b - a exp z
               + (b-1)log(1-exp(-a exp z)) + z.

Normalization follows from u=(1-exp(-a exp z))^b, a monotone bijection
onto (0,1) with derivative exp L. The finite_log_eq theorem shows
equivalence to the existing Kumaraswamy sample objective up to the
fixed sum of exp z-z.

With R=a exp z, R/(1+R) ≤ 1-exp(-R) ≤ R. For z≤0 this yields
log a+z-log(1+a) ≤ log base ≤ log a+z, and for z≥0 it gives
-log(1+1/a) ≤ log base ≤ 0. The tilted left density is bounded by
constant times exp((b+t)z), and the right by constant times exp(-z),
using the quadratic lower bound on exp z. Thus every positive
exponential moment and sufficiently small negative exponential
moments exist. Cross log densities are integrable. Identifiability
uses the unbounded exp z term in the right tail to identify a,
then the nonconstant log base to identify b. Strict population
comparison follows by normalized square-root density ratios.

### Confinement

```lean
theorem confine [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s logDensity p) (domain \ K) δ
```

At fixed a the optimal b is the reciprocal of
G_n(a)=mean[-log(1-exp(-a exp z))]. The profile means converge to the
normalized cross entropy at b=1/E G(a). Positivity and finiteness of
that expectation are proved. Choose L=a0/2 and U=2a0. The population
profile gaps at both trial shapes are strictly negative. On a common
LLN event, the checkpoint's KumarProfile.outside_profile and strict
concavity imply uniform exclusion of every a outside [L,U], regardless
of b. This handles a→0, a→∞ and simultaneous dependent-shape escapes.
Inside [L,U], monotonicity of G_n and LLN at the endpoints bound it
above and away from zero. The common envelope D+log b-c b with c>0
therefore excludes b→0 and b→∞, producing a deterministic compact box.
A compact integrable envelope and strict population separation give
Wald consistency. Both consistent_near and consistent are proved.

### Local inference

Write Y=exp z, R=aY, B=1-exp(-R), r=Y exp(-R)/B,
h=Y² exp(-R)/B². The reported score and Hessian are

    S_a = 1/a-Y+(b-1)r,     S_b = 1/b+log B,
    H_aa = -1/a²-(b-1)h,    H_ab=H_ba=r,    H_bb=-1/b².

The bounds 0≤r≤1/a and 0≤h≤2/a² hold uniformly in the observation.
The score and Hessian norms on every compact positive neighborhood
are bounded by C(1+|z|+exp z), with integrable square. A reference
law with both shapes half their compact minima uniformly dominates
the density ratios. Score/Hessian derivatives and Hessian continuity
are checked. Independence modulo constants follows from the unbounded
-exp z term of S_a in the right tail and nonconstant S_b. The
normalized LocalDensity witness gives the information identity,
positive-definite reported-coordinate score covariance and score CLT.

```lean
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

The held theorem restricts full-domain confinement and uses the
principal information submatrix:

```lean
theorem mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun z w ↦ logDensity z (Asymptotics.Held.chart (includeCoordinates e) p (freeTruth e p) w))
      (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
```

As in the earlier checkpoint, exact maximizers in probability are
required for Gaussian efficiency; mean-near optimality suffices
for consistency only.

## Gamma seam faces — nine rows closed; powered local experiment proved

BetaPrimeFaceConfine.lean proves full completed beta-prime domain
consistency at gamma and inverse-gamma truth. The harmonic-chart
deviance bound extends to both endpoints by continuity and closure
of (0,1); both completed endpoints are normalized. At gamma truth,
half the concentration with the same mode supplies the integrable
inverse square-root envelope. Identifiability uses the unbounded
observation derivative on opposite tails for the two faces, versus
bounded logistic derivative for the interior; two evaluations
identify gamma shape and scale. The same LLN mass/spread bounds
exclude k→0, k→∞ and |m|→∞. Compact square-root separation now
applies at face truth, and the reciprocal map (r,k,m)→(1-r,k,-m)
transfers all these conclusions to inverse gamma:

```lean
theorem confine_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) :
    ∃ K : Set Chart, IsCompact K ∧ K ⊆ D ∧ (0,k,m) ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap sample L (0,k,m)) (D \ K) δ

theorem consistent_near_left [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (law (0,k,m))) (est : EstimatorSequence Ω Chart)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (est.estimate n ω ∈ D ∧
      meanGap sample L (0,k,m) n ω (est.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P est.estimate (0,k,m)
```

Here L is completedLogDensity, D is BPJoint.completedDomain.
confine_right and consistent_near_right are the parallel statements
at (1,k,m). These theorems include the entire closed fit domain, not
only the gamma face. The local cone limit is established below.

GammaRatioSeam.lean proves an exact removable gamma-ratio extension
for t=1/q,

    A(p,t)=p logQuot(pt)+(p-1/2)log(1+pt)-p
             + seam(t/(1+pt))-seam(t).

At positive p,t it is log Γ(1/t+p)-log Γ(1/t)-p log(1/t).
At zero its value is 0, first derivative p(p-1)/2, and second
derivative -p(p-1)(2p-1)/6. Dominated convergence with the bounded
Binet kernel gives continuity of the second transform derivative;
the normalizer is jointly C² on 1+pt>0. The data kernel extension

    K(p,Y,t)=-Y logQuot(tY)-p log(1+tY)+Y

is jointly C² on 1+tY>0, and K_t at zero equals Y²/2-pY. Its cubic
remainder is uniform in the whole observation tail:

    |K - t(Y²/2-pY) - t²(pY²/2-Y³/3)|
      ≤ t³ ((Y+pY)Y³/4 + pY³/3)

for p,Y≥0 and 0≤t≤1. The analogous normalizer bound is polynomial
in p (ratio_cubic_bound). logQuot_derivatives_bounded supplies
uniform bounds on both derivatives for all nonnegative arguments;
the chain rule need not introduce singular inverse-t terms. Binet
is reused with the repository's import all convention, without
changing any existing definitions.

GammaFaceScore.lean defines the four-dimensional seam chart
(p,a,b0,t) by adding A+K to the transformed gamma log density.
It proves equality to the actual GB2 density for t>0 with
q=1/t, b=b0 t^(-1/a), and to transformed gamma at t=0.
Each observation has a C² extension through feasible points.
The transverse score T=Y²/2-pY+p(p-1)/2 is verified. Repeated
differentiations prove independence of log Y, Y, Y log Y and Y²
modulo constants, hence of the new score and all nuisance scores,
including any held subset. Exact gamma shape tilting gives
E Y^n=Γ(p+n)/Γ(p) and E[Y^n log Y]=Γ(p+n)/Γ(p) ψ(p+n);
the digamma recurrence is checked. In particular T is centered,
square integrable and has variance p(p+3)/2. Twice the expected
transverse quadratic coefficient is -p(p+3)/2, the inverse-shape
diagonal information identity. The full joint score covariance
is positive definite without determinant calculations, and
the following unconditional score CLT witness is proved:

```lean
theorem scoreMoments {p : TrGamma.Parameter} (hp : p ∈ TrGamma.domain) :
    ScoreMoments (TrGamma.law p) (fun y ↦ faceScore y p) (information p)
```

### Mixed information and joint uniform likelihood expansion

GammaFaceCross.lean checks the three mixed nuisance/transverse
expectations. In seam order (p,a,b0,t), the cross entries for t
are 1/2, -(p ψ(p)+p+1)/a, and ap/b0. The corresponding negative
expected mixed derivatives equal these entries. The t,t entry is
p(p+3)/2; the nuisance block is TrGamma.information. Thus the full
covariance equals expected negative curvature, not merely the
transverse marginal information.

GammaFaceGrowth.lean establishes a uniform joint relative Taylor
remainder on feasible ordinary neighborhoods. The empirical
nuisance Hessian is controlled by the TrGamma uniform LLN; the
transverse normalizer and kernel cubic bounds are integrated against
the gamma polynomial/log moments; the first-order variation of the
transverse score in nuisance has the mixed derivative just verified.
The full quadratic is identified with the covariance of the joint
score by quad_split. No third nuisance derivatives are required.
In particular local_joint_event gives, for each ε>0, a deterministic
radius and events of probability tending to one on which the mean
log-likelihood Taylor error is at most ε times the squared displacement
uniformly on the feasible neighborhood.

GammaFaceLimit.lean proves both UniformExpansion and RelativeExpansion
required by Face.local_mle_limit on every subset of the seam domain,
and the normalized score CLT with positive-definite full information.
Joint likelihood measurability includes the removable normalizer
and kernel (Gamma is measurable by continuity away from countably
many nonpositive integers). The generic local_limit_of_consistency
gives the cone-projected Gaussian and the likelihood-ratio limit
whenever the estimator is consistent on a convex seam domain.
This is a checked local component, not by itself a global GB2 theorem.

### Beta-prime, gamma and inverse gamma endpoints

BetaPrimeGammaFace.lean connects the seam to the entire completed
harmonic chart. The exact maps at a=1 are

    β(w) = (p t/(1+p t), p/(1+p t), log b0+log p),
    β⁻¹(r,k,m) = (k/(1-r), 1, exp(m)(1-r)/k, r/k).

Both maps are measurable; the inverse is continuous at r=0. For
t>0, the physical beta-prime coordinates are (p,1/t,b0/t);
for t=0 the log density is exactly the gamma log density.
The equality of the completed likelihood with the seam likelihood
is checked including t=0. In the reciprocal chart the physical
parameters are (1/t,p,t/b0), with inverse-gamma scale 1/b0.
The reflected sample transfers the actual likelihood, not only
its pointwise limiting density.

The key theorem for all-free and held-shape fits is:

~~~lean
theorem beta_mle_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    {D : Set Parameter} (hD : D ⊆ betaDomain) (hd : Convex ℝ D)
    (ht : truth (BetaPrime.faceParam k m) ∈ D)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam k m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D est) :
    let p := BetaPrime.faceParam k m
    let b := Face.argmax (C := Face.tangent D (truth p)) isClosed_closure
      (Face.zero_mem_tangent D (truth p) ht) (positiveInformation (BetaPrime.faceParam_mem (m := m) hk))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω (truth p)))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)
~~~

Here op is Matrix.toEuclideanCLM, p is the gamma nuisance parameter,
and D may be betaDomain or betaHeldDomain k. Convexity and truth
membership of both domains are checked, and beta_tangent and
betaHeld_tangent identify the two cones explicitly as

    {h | h 1 = 0 ∧ 0 ≤ h 3}
    {h | (h 1 = 0 ∧ 0 ≤ h 3) ∧ h 0 = 0}.

The zero coordinates are held, so the ambient four-dimensional
projected Gaussian is exactly the free-coordinate cone experiment.
The theorem needs no consistency hypothesis: beta_consistent
deduces it from full completed-chart confinement by mapping the
estimate and comparison with the truth. The inverseBeta_mle_limit
statement is the same with inverseLaw and reflected log density.
For inverse truth the scale coordinate is reciprocal physical face
scale, an explicitly documented smooth seam coordinate.

Moreover completed_beta_face_limit and completed_inverseBeta_face_limit
apply directly to maximizers over the *entire* completed chart,
including the opposite endpoint, rather than assuming a priori
which endpoint is selected. The proof transfers the estimator to
the appropriate seam with probability tending to one, using
whole-domain consistency to exclude the rival endpoint. These
are unconditional full-domain results. Specifically:

~~~lean
theorem completed_beta_face_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (0,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    let p := BetaPrime.faceParam k m
    let b := Face.argmax (C := Face.tangent betaDomain (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaTruth_mem hk))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) hk))
    Consistent P est.estimate (0,k,m) ∧
    TendstoInDistribution (rootNError (seamEstimator est).estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)
~~~

The inverse completed theorem uses the reflected chart estimator and
truth (1,k,m), with gamma nuisance faceParam k (-m). The two
held-shape rows at each endpoint follow with betaHeldDomain k
and the same true k; the exponential and inverse exponential are
k=1. The likelihood ratio limit is included in beta_mle_limit and
inverseBeta_mle_limit; as in the generic Face theorem, these
limit statements concern exact maximization with probability
tending to one.

### Fixed transformation face rows

The same module proves paretoII_face_limit, invPareto_face_limit
and paretoIV_heldPower_face_limit. These use the exact density
definitions from UnivariateML.Family.Transfers, not a comparison
only at the limiting distribution:

* Pareto II with min μ held: x=μ+exp y, p=a=1.
  At t>0 its shape is 1/t and scale b0/t, and at t=0 the
  shifted exponential has scale b0. paretoII_seam_eq proves
  that the original density on the log-excess observations is
  logDensity y w-y, including the face.
* Inverse Pareto: x=exp y, p=a=1; physical shape 1/t,
  scale t/b0, inverse exponential scale 1/b0 at t=0.
  invPareto_seam_eq gives logDensity (-y) w-y.
* Pareto IV with both min and power c>0 held: transform the
  excess by power c and take logs, x=μ+exp(y/c). Physical
  shape1=1/t and scale=(b0/t)^(1/c); the shifted Weibull
  face has scale b0^(1/c). paretoIV_seam_eq gives
  logDensity y w+log c-y/c, including t=0. This is the
  powered-scale chart, not an assertion that b0 is itself
  the reported Weibull scale.

All corrections are parameter-independent, and the maximization
transfer is proved on the entire seam domain betaHeldDomain 1.
The true sample law in each theorem is the gamma/exponential (or
reflected gamma) law of the transformed observations, equivalently
the corresponding raw truth under the given change of data.
The root-n limit is in (powered or reciprocal where indicated)
seam scale and inverse diverging shape; the other coordinates are held.

~~~lean
theorem paretoIV_heldPower_face_limit [IsProbabilityMeasure P] {m c : ℝ} (hc : 0 < c)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (paretoIV_seamLogDensity c) (betaHeldDomain 1) est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent (betaHeldDomain 1) (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)
~~~

### Remaining face obstructions

Nine of the original eighteen face rows remain open: GB2 324, 325,
334, 337; Feller-Pareto 253, 254, 262, 265; Pareto IV 704.
The common obstacle is global confinement with a genuinely free
power. The proved joint local expansion has removed the local
obstruction, including for a held beta shape at one, but does not
force competitive sequences into the finite-power seam. In GB2
with both shapes free, small-power sequences can keep both tail
rates away from zero by simultaneous shape divergence; a
pointwise gamma escape limit cannot control this triangular
sequence. Large-power mixed-rate, double-Pareto/cutoff and
lognormal limits likewise require uniform likelihood exclusions.
With one beta shape fixed, the small-power escape is easier,
but large power and the other shape moving together toward
zero or infinity remain: in the unit-shape case the Pareto
cutoff can be approached while the location simultaneously
moves. The available finite-sample Burr face/profile results
do not yet imply a uniform population gap for these moving
paths. Fixed translation/reciprocity preserves the likelihood
but cannot supply the missing base exclusion. This is also
why Pareto IV with power free is not closed by the held-power
transform. No theorem assuming consistency is counted as a
closed row for these families.

## Coverage for this continuation

| Family | Regime(s) | Point | Count |
|---|---|---|---:|
| gb2 | shape1; shape3; shape1+shape3 | interior | 3 |
| gb2 | scale+shape2 | interior | 1 |
| kumar | all free; a; b | interior | 3 |
| betapr | all free | gamma; invgamma (35,36) | 2 |
| betapr | shape1 | exp; gamma (42,43) | 2 |
| betapr | shape2 | invexp; invgamma (46,47) | 2 |
| pareto2 | min | shifted exp (677) | 1 |
| invpareto | all free | invexp (521) | 1 |
| pareto4 | min+shape2 | shifted Weibull (715) | 1 |

**Sixteen newly closed rows: seven regular and nine finite-information
faces.** Remaining GB2 regular rows: all free, scale+shape1+shape2,
scale+shape2+shape3, interior. The nine remaining face rows are
enumerated above. Genbeta and nsbeta were not revisited, as requested.

## Third continuation verification

Final direct checks from dev/lean were sequential, using the prescribed
timeout/CPU wrapper and LEAN_NUM_THREADS=1.

| Module | Lines | Wall seconds | Peak RSS KiB | Exit |
|---|---:|---:|---:|---:|
| GB2PowerConfine | 115 | 3.20 | 1697476 | 0 |
| GB2HeldPowerScale | 288 | 3.29 | 1718460 | 0 |
| GB2HeldBetaShapes | 178 | 4.20 | 1722344 | 0 |
| KumarLaw | 829 | 6.81 | 1808300 | 0 |
| KumarLocal | 575 | 12.33 | 1839436 | 0 |
| BetaPrimeFaceConfine | 542 | 4.21 | 1763908 | 0 |
| GammaRatioSeam | 393 | 6.56 | 1711856 | 0 |
| GammaFaceScore | 547 | 5.07 | 1803252 | 0 |
| GammaFaceCross | 289 | 5.89 | 1754736 | 0 |
| GammaFaceGrowth | 719 | 10.88 | 1806184 | 0 |
| GammaFaceLimit | 244 | 3.99 | 1764956 | 0 |
| BetaPrimeGammaFace | 745 | 8.38 | 1781264 | 0 |

**Final aggregate build: successful (9000 jobs), exit 0,
15.58 s wall, peak RSS 1603068 KiB.** All twelve new modules were
included directly or transitively by temporary imports in Asymptotics.lean.
The imports were removed and git diff --exit-code on the root passed.
The final direct checks were repeated after restoration. No forbidden
proof-placeholder token occurs in the retained Lean sources. Only the
twelve new Lean modules and this report changed; no commit, board edit,
coverage CSV edit, existence-library edit or configuration edit was made.
