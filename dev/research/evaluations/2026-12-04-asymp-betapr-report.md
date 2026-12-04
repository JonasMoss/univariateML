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
