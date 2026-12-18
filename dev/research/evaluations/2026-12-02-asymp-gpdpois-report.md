# GPD with negative shape and held threshold: mixed-rate limit

TASK-647 · 2026-12-02 · continuation after coordinator review

**Result: full global-maximizer joint limit proved.** The earlier four
pending declarations have been discharged. The three historical names
`global_consistency_pending`, `endpoint_oracle_error_pending`, and
`shape_oracle_error_pending` are retained but their proofs are complete.
The previous `oracle_joint_pending` declaration has been removed in favor
of the proved `oracle_joint_limit`. There are no named sorrys and no
additional unproved probabilistic hypotheses.

## 1. Statements and scope

New source modules, all under `dev/lean/Asymptotics/Endpoint/`:

- `GPDJoint.lean`: full fitted likelihood, consistency, curvature,
  oracle consistency and both marginal transfers.
- `RareWindowMixed.lean`: finite-sample mixed-characteristic
  factorization for a marked-window threshold event.
- `GPDJointLimit.lean`: joint score/endpoint crossing law, reciprocal
  nuisance transformation, joint fitted limit, and scale equivariance.

For excess observations with a held threshold, the full fitted GPD domain
is sigma > 0 and xi >= -1, with the exponential seam and the closed
uniform contact included. Negative shape uses the exact chart
a = -sigma/xi and alpha = -1/xi. The truth is 1 < alpha_0 < 2.
For every measurable sequence of exact global maximizers, the proved
limit in normalized units is

$$
\left(n^{1/\alpha_0}(\hat a-1),\sqrt n(\hat\alpha-\alpha_0)\right)
\Rightarrow U\otimes N(0,\alpha_0^2).
$$

Here U is the canonical reflected Poisson root from PowerBeta.
The known-endpoint shape information is exactly alpha_0^(-2).
The scaled theorem `global_joint_limit_scaled` allows any true endpoint
distance c > 0 and replaces the first limit by c U and the centering
by c. Scaling the Poisson distance by c gives intensity
alpha_0 c^(-alpha_0) y^(alpha_0-1); the theorem uses the pushforward
root, not a separately constructed second Poisson space.

The results concern ideal exact global selections, not numerical
fitter certification, nor estimated thresholds. The original public
coordinate map is exact; a separate delta-method limit theorem
expressed entirely in (sigma, xi) is not included. Uniform negative
Hessian positivity is proved; its deterministic strict-concavity
consequence on a convex feasible box is not separately packaged as
a Lean `StrictConcaveOn` declaration. Neither optional packaging
item is a hypothesis of the proved mixed-rate limit.

## 2. Smith-write steps and evidence

### 2.1 Full-domain consistency

All three uniform density bounds are proved on positive excess:

- density <= 1/sigma;
- density <= 1/x;
- density <= 1/(xi*x) for positive xi.

The proofs reuse the existing exact GPD log-ratio integral
and inequalities in Base7bGPD, including the zero-shape extension.
The decreasing density is also proved on the entire nonnegative
half-line, with the uniform contact treated separately.

The log-survival loss is decreasing in shape by its positive-base
integral representation. For bounded shape xi <= K with K > 0 the
smooth survival is bounded by (1 + K*x/sigma)^(-1/K).
The decreasing-density half-interval argument gives

$$
p_{\sigma,\xi}(x)
\le \frac{2}{x}(1+Kx/(2\sigma))^{-1/K}.
$$

This also holds at uniform contact (by its exact value), and
trivially outside support. The escape-envelope theorem constructs
explicit positive scale and shape bounds such that, on the fixed
interior band, every escaping density is bounded by
exp(-L)/x for any prescribed finite L. The universal log envelope
is integrable under the true law (reflected distance density and
the logarithm integral), the fixed band has probability
(1/2)^alpha, and the true log density is integrable. The strong law
then proves deterministic compact containment almost surely
eventually, simultaneously for every global fit.

On the compact, the Wald separation is proved via **square-root
likelihood-ratio envelopes** rather than a real log extension at
contact. This is a finite-cover Wald argument using the same LLN
structure, with a nonnegative criterion that remains finite at
zero model density. The following steps are all checked:

1. The model density has mass at most one on the unit truth
   support; integration of the survival derivative covers all
   shapes including uniform contact and an endpoint before one.
2. Cancellation of the true density in an importance weight
   identifies its integral with the ordinary Lebesgue integral
   on the unit interval.
3. If a competing density equals the truth almost everywhere,
   the reflected truth measure is equivalent to Lebesgue on
   the interior. Near the threshold, the continuous smooth
   density and its derivative identify sigma and xi:
   p(0+) = 1/sigma, p'(0+) = -(1+xi)/sigma².
4. Cauchy/elementary square-root algebra gives strict separation:
   the expectation of sqrt(p/p0) is strictly less than 1 unless
   the parameters are the truth. The equality case uses the
   checked identifiability lemma.
5. Parameter upper semicontinuity is proved at every positive
   excess in the fitted domain, including the seam xi=0 and
   closed uniform contact xi=-1. The supremum of the densities
   on the intersection of a compact fitted box and a shrinking
   parameter ball is measurable: it is decreasing in the
   observation, after extension by clamping the observation at
   zero. The supremum converges pointwise on the true support
   and the square-root ratio is dominated by an integrable
   bound, giving a local expected envelope < 1.
6. A finite cover of the compact complement of any truth
   neighborhood and LLN for its envelopes exclude all competing
   global maxima. Global likelihood domination gives a sample
   mean of sqrt(p/p0) >= 1 by the log inequality.

Thus global consistency is unconditional for the stated ideal
global-maximizer sequences, not assumed as a local hypothesis.

### 2.2 Uniform curvature and local rate transfer

The three negative Hessian entries in the feasible (a,alpha)
chart are

$$
A=(\alpha-1)\sum_i(a-x_i)^{-2}-\alpha n/a^2,\quad
B=n/a-\sum_i(a-x_i)^{-1},\quad C=n/\alpha^2.
$$

The exact band mass for true distances in [delta,2 delta) is
(2 delta)^alpha - delta^alpha. The normalized weighted
cross-gap sum

$$
n^{-1}\sum_i\frac{x_i}{(a-x_i)(b-x_i)}
$$

exceeds any prescribed finite B almost surely eventually,
uniformly for two feasible endpoints in a sufficiently small
deterministic box. On the band, x_i >= 1/2 and both denominators
are <= 3 delta. The lower bound grows as delta^(alpha-2).
This proves the truncated-edge LLN without an infinite-moment
strong-law assertion. Taking a=b also bounds the inverse-square
sum from below.

For the Schur estimate, the near-edge inverse sum is bounded
by Cauchy–Schwarz using the sample count m of true distances
below a small fixed d. The remaining inverse sum is bounded by
2n/d. The checked deterministic inequality is

$$
B^2\le 4m\sum_i(a-x_i)^{-2}+(8+16/d^2)n^2.
$$

The near count obeys its ordinary LLN with fraction d^alpha,
so the first contribution is made arbitrarily small relative
to nA by choosing d small. The second contribution is made
small by choosing the endpoint curvature lower bound large.
`uniform_hessian_schur` proves, for arbitrary H,eta > 0,
A >= H n and B² <= eta n A uniformly on a deterministic
feasible box almost surely eventually.
`uniform_hessian_positive` chooses the ratio small relative
to the shape information and uses the completed square to prove
positive definiteness in every nonzero direction.

The rate proof uses a more direct route than the sphere argmax/
strict-concavity localization calculation in smith-write §4.1:
it compares the two exact feasible roots. The difference identity
is

$$
(a-b)\sum_i\frac{x_i}{(a-x_i)(b-x_i)}
=\frac{n(\hat\alpha-\alpha_0)}
{(\hat\alpha-1)(\alpha_0-1)}.
$$

The fixed first inverse-distance moment is proved exactly:
E[(1-X)^(-1)] = alpha/(alpha-1). The shape score identity gives a
deterministic bound by |a-1| times the sum of this empirical mean,
the bounded stationary inverse mean, and a bounded scale term.
In particular the fitted shape differs from the known-endpoint
oracle by at most C|a-1| on events whose probability tends to
one, using the just-proved global consistency.

The known-endpoint shape oracle root-n CLT and the fixed-shape
endpoint oracle Poisson limit are unconditional. The uniform
cross-gap lower bound and reciprocal shape equation absorb the
two ordinary-scale errors to bound the fitted shape error by a
constant times n^(-1/2), with arbitrarily high probability.
One extreme then upgrades the endpoint error. The minimum true
distance has the exact Weibull extreme limit at scale r=n^(1/alpha)
from the distance CDF d^alpha. Thus for a suitable nearest
observation j, r(b-x_j) is tight. The root comparison gives
the deterministic inequality

$$
|a-b| x_j \le C_n (b-x_j)(b-x_j+|a-b|),\qquad
C_n=\frac{n|\hat\alpha-\alpha|}{(\hat\alpha-1)(\alpha-1)}.
$$

Since C_n=O_P(sqrt n) and b-x_j=O_P(1/r), the coefficient
on |a-b| is negligible. The checked bound then makes
r|a-b|=O_P(sqrt n/r)=o_P(1). The proof uses explicit probability
events and the deterministic inequality rather than assuming
mixed-rate tightness. The shape plug-in error is subsequently
o_P(n^(-1/2)) by the same log bound and sqrt n/r -> 0.
Both oracle-error statements are discharged for every
measurable global fit.

### 2.3 Joint law by marked-window factorization

The endpoint is a score crossing, **not** the minimum. A reusable
finite-sample factorization in RareWindowMixed handles any event
of the form E={t < sum w(X_i)}, for a mark w zero outside a rare
set B, not merely no-observation threshold events. For complex
g with |g|<=1 and a=E g(X), the proved bound is

$$
\left| E[1_E\prod_{i=1}^n g(X_i)] - P(E)a^n\right|
\le n\int_B |g-a|\,d\nu.
$$

To prove it, telescope the product by prefixes. For the k-th
increment, remove the k-th observation from the tested sum.
The remaining event times the preceding product depends only
on observations other than k, hence is independent of
g(X_k)-a. Its integral against that centered mark is zero.
The difference of the two indicator-weighted products is
bounded by one and vanishes off the rare set, giving the
single-coordinate error bound, and summation yields the
displayed inequality. This uses the actual iid independence
of finite tuples, not a heuristic count/score independence.

For GPD, use normalized true distances, the centered score
-log d - 1/alpha, and its exact exponential log-distance law.
The score is in L²; its ordinary normalized sum has the
Gaussian limit with variance alpha^(-2). The joint proof reuses
JumpJoint's rare-score characteristic-function estimates:
on the fixed window d<=M/r, n times the cell mass is exactly
M^alpha eventually, the window shrinks to zero, and the
rare score-square integral tends to zero. Cauchy–Schwarz and
the characteristic-function norm bound therefore make
n times the restricted centered characteristic discrepancy
tend to zero.

The PowerBeta capped-inverse crossing representation turns the
finite-window test into a threshold of a bounded marked sum.
The finite-window law is the proved PowerBeta marked-window
limit, based on finite refinement/box counts. Applying the
factorization above yields the finite-window mixed characteristic
limit with the Gaussian factor. No new point-process
convergence theorem is assumed.

The full crossing is reached through the existing cutoff tail
bounds. The positive-threshold cutoff event lies a.e. inside
the full monotone crossing enlarged by the explicit cutoff
error event. A bounded restricted-integral inequality controls
the mixed characteristic difference by the difference of
crossing probabilities plus twice the cutoff error probability.
Choose the threshold small, then the dyadic window large,
then the sample size large. PowerBeta's no-atom threshold
limit gives the required probability continuity and the
full mixed characteristic-function limit follows.

The measurable endpoint oracle's tail is a.e. the score
crossing by the finite-sample strict monotone root identity.
The canonical limit crossing is the upper tail of the
Poisson root. A generalized version of JumpJoint's
mixed-characteristic rectangle argument allows zero-mass
limit tails (trivial domination on those tails) and gives
weak convergence to the independent product law.

Finally the reciprocal delta-method remainder transforms the
known-endpoint log mean to the shape oracle, replacing the
variance alpha^(-2) with alpha². Pair Slutsky with the two
proved fitted-oracle differences gives the full mixed-rate
global-maximizer theorem. The scale equivariance theorem
transfers it from true endpoint distance 1 to arbitrary c>0.

## 3. Principal checked statements (copied)

~~~lean
theorem global_consistency_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart 1 α)
~~~

~~~lean
theorem uniform_hessian_schur {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) {H η : ℝ} (hH : 0 < H) (hη : 0 < η) :
    ∃ δ > 0, ∃ ρ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a β : ℝ,
      |a-1| ≤ δ → |β-α| ≤ ρ → (∀ i : Fin n, s.obs i ω < a) →
      let A := (β-1)*(∑ i : Fin n, ((a-s.obs i ω)⁻¹)^2)-β*(n:ℝ)/a^2
      let B := (n:ℝ)/a-(∑ i : Fin n, (a-s.obs i ω)⁻¹)
      H*(n:ℝ) ≤ A ∧ B^2 ≤ η*(n:ℝ)*A
~~~

~~~lean
theorem uniform_hessian_positive {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) :
    ∃ δ > 0, ∃ ρ > 0, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a β : ℝ,
      |a-1| ≤ δ → |β-α| ≤ ρ → (∀ i : Fin n, s.obs i ω < a) →
      ∀ u v : ℝ, u ≠ 0 ∨ v ≠ 0 →
      let A := (β-1)*(∑ i : Fin n, ((a-s.obs i ω)⁻¹)^2)-β*(n:ℝ)/a^2
      let B := (n:ℝ)/a-(∑ i : Fin n, (a-s.obs i ω)⁻¹)
      0 < A*u^2+2*B*u*v+((n:ℝ)/β^2)*v^2
~~~

~~~lean
theorem oracle_errors_of_consistency (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hc : Consistent P m.estimate (unchart 1 α)) :
    (TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)) ∧
    (TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0))
~~~

~~~lean
theorem global_marginal_limits (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) ∧
    TendstoInDistribution (rootNError (shapeEstimate m) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal)
~~~

~~~lean
theorem rare_window_mixed_bound (s : IIDSample P ν) (w : ℝ → ℝ) (g : ℝ → ℂ)
    (hw : Measurable w) (hg : Measurable g) (hg1 : ∀ x, ‖g x‖ ≤ 1)
    (B : Set ℝ) (hB : MeasurableSet B) (hzero : ∀ x ∉ B, w x = 0)
    (n : ℕ) (t : ℝ) :
    ‖(∫ ω in {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)},
        ∏ i ∈ Finset.range n, g (s.obs i ω) ∂P) -
      (P.real {ω | t < ∑ i ∈ Finset.range n, w (s.obs i ω)} : ℂ) *
        (∫ x, g x ∂ν)^n‖ ≤
      (n:ℝ) * (∫ x in B, ‖g x-∫ y, g y ∂ν‖ ∂ν)
~~~

~~~lean
theorem oracle_mixed_char_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v u : ℝ) :
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    Tendsto (fun n ↦ ∫ ω in ((fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v),
      Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v):ℂ)*charFun Q u))
~~~

~~~lean
theorem oracle_joint_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*((endpointOracle s).estimate n ω-1),
        rootNError (shapeOracle s) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal))
~~~

~~~lean
theorem global_joint_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*(endpointEstimate m n ω-1),
        rootNError (shapeEstimate m) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal))
~~~

~~~lean
theorem global_joint_limit_scaled {c : ℝ} (hc : 0 < c)
    (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*(endpointEstimate m n ω-c),
        rootNError (shapeEstimate m) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (c*poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal))
~~~

## 4. Validation and provenance

All checks were from `dev/lean/`, with the prescribed CPU slot runner,
nice level, `LEAN_NUM_THREADS=1`, and one Lean invocation at a time.
All direct module checks used `/usr/bin/time -f '%e s %M KB'`.
The initial session's report described the then-open lemmas; those
are now completed. Continuation measurement:

| Check | Wall s | Peak RSS (KB) | Result |
|---|---:|---:|---|
| Final direct GPDJoint (iteration 51) | 18.04 | 2,390,308 | exit 0 |
| Final direct RareWindowMixed (iteration 3) | 1.97 | 1,721,096 | exit 0 |
| Final direct GPDJointLimit (iteration 16) | 2.51 | 2,073,640 | exit 0 |
| Joint axiom audit | 2.55 | 2,074,824 | exit 0 |
| Slowest direct iterative check (GPDJoint iteration 20) | 20.00 | 1,873,120 | earlier failed check, subsequently fixed |
| Largest observed direct-check RSS (GPDJoint iteration 50) | 15.32 | 2,393,400 | earlier failed check, subsequently fixed |
| Intermediate aggregate build (two new modules) | 20.96 | 2,181,776 | exit 0, 8620 jobs |
| Final lake build Asymptotics (all three modules) | 23.39 | 2,182,612 | exit 0, 8622 jobs |

Lake reported 17 s for GPDJoint and 2.9 s for GPDJointLimit in the
final build; RareWindowMixed was cached from the preceding aggregate
build. The final aggregate build reported existing/replayed lints
and style lints in the new modules, but no errors or sorry warnings.
The earlier first-session final direct check was 4.82 s / 1,777,100 KB
and final build 7.93 s / 1,591,636 KB, at that time with the four
unfinished declarations. Those checks are superseded.

Temporary `#print axioms` commands audited
`global_consistency_pending`, `endpoint_oracle_error_pending`,
`shape_oracle_error_pending`, `global_marginal_limits`,
`rare_window_mixed_bound`, `oracle_mixed_char_limit`,
`oracle_joint_limit`, `global_joint_limit`, and
`global_joint_limit_scaled`. Each listed only propext,
Classical.choice and Quot.sound; none depended on sorryAx.
The audit commands were removed. A source scan found no sorry,
admit, axiom or native_decide declarations in the three modules.

The temporary aggregate imports were removed after the final build.
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
Only the three new Lean files and this requested report remain.
No commit, board edit, push, other language build, lake update,
cache fetch or Mathlib rebuild was run.

## Appendix: remaining checked theorem statements

The module namespaces and variable context are as in the source.
All remaining theorem headers are copied below, including the finite
calculus, measure identities, probability estimates and transfer
helpers. The principal ones printed above are not duplicated.

### GPDJoint

~~~lean
theorem density_interior {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1 + ξ*x/σ) :
    density x σ ξ = Real.exp (-((1+ξ)*UnivariateML.GPD.logRatio (x/σ) ξ)) / σ
~~~

~~~lean
theorem density_nonneg (x σ ξ : ℝ) : 0 ≤ density x σ ξ
~~~

~~~lean
theorem density_le_inv_scale {x σ ξ : ℝ} (hs : 0 < σ) :
    density x σ ξ ≤ σ⁻¹
~~~

~~~lean
theorem density_le_inv_excess {x σ ξ : ℝ} (hx : 0 < x) (hs : 0 < σ) :
    density x σ ξ ≤ x⁻¹
~~~

~~~lean
theorem density_le_large_shape {x σ ξ : ℝ} (hx : 0 < x) (hs : 0 < σ) (hξ : 0 < ξ) :
    density x σ ξ ≤ (ξ*x)⁻¹
~~~

~~~lean
theorem logRatio_antitone_shape {z ξ K : ℝ} (hz : 0 ≤ z) (hξK : ξ ≤ K)
    (hf : 0 < 1+ξ*z) :
    UnivariateML.GPD.logRatio z K ≤ UnivariateML.GPD.logRatio z ξ
~~~

~~~lean
theorem survival_le_bounded_shape {x σ ξ K : ℝ} (hx : 0 ≤ x)
    (hs : 0 < σ) (hK : 0 < K) (hξK : ξ ≤ K) (hf : 0 < 1+ξ*x/σ) :
    smoothSurvival x σ ξ ≤ (1+K*x/σ)^(-1/K)
~~~

~~~lean
theorem density_survival {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1+ξ*x/σ) :
    density x σ ξ = smoothSurvival x σ ξ / (σ+ξ*x)
~~~

~~~lean
theorem smoothSurvival_deriv {x σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hξ : -1 ≤ ξ) (hf : 0 < 1+ξ*x/σ) :
    HasDerivAt (fun t ↦ smoothSurvival t σ ξ) (-density x σ ξ) x
~~~

~~~lean
theorem density_antitone_interior {x y σ ξ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x)
    (hxy : x ≤ y) (hξ : -1 ≤ ξ)
    (hfx : 0 < 1+ξ*x/σ) (hfy : 0 < 1+ξ*y/σ) :
    density y σ ξ ≤ density x σ ξ
~~~

~~~lean
theorem density_le_bounded_shape {x σ ξ K : ℝ} (hx : 0 < x)
    (hs : 0 < σ) (hK : 0 < K) (hξK : ξ ≤ K) :
    density x σ ξ ≤ (2/x)*(1+K*(x/2)/σ)^(-1/K)
~~~

~~~lean
theorem escape_envelope {ε : ℝ} (hε : 0 < ε) (L : ℝ) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ x σ ξ, ε ≤ x → x ≤ 1 → 0 < σ →
        (σ < lo ∨ hi < σ ∨ K < ξ) →
        density x σ ξ ≤ Real.exp (-L)/x
~~~

~~~lean
theorem density_uniform {x σ : ℝ} (hs : 0 < σ) (hx : 0 ≤ x) :
    density x σ (-1) = if x ≤ σ then 1/σ else 0
~~~

~~~lean
theorem density_antitone_nonneg {x y σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ)
    (hx : 0 ≤ x) (hxy : x ≤ y) : density y σ ξ ≤ density x σ ξ
~~~

~~~lean
theorem density_measurable {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    Measurable (fun x ↦ density x σ ξ)
~~~

~~~lean
theorem density_integrable_unit {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    IntegrableOn (fun x ↦ density x σ ξ) (Ioc (0:ℝ) 1)
~~~

~~~lean
theorem smoothSurvival_eq_rpow {x σ ξ : ℝ} (hξ : ξ ≠ 0)
    (hf : 0 < 1+ξ*x/σ) :
    smoothSurvival x σ ξ = (1+ξ*x/σ)^(-1/ξ)
~~~

~~~lean
theorem density_mass_unit_le_one {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    (∫ x in Ioc (0:ℝ) 1, density x σ ξ) ≤ 1
~~~

~~~lean
theorem density_eventually_upper {x σ ξ ε : ℝ} (hx : 0 < x) (hs : 0 < σ)
    (hξ : -1 ≤ ξ) (hε : 0 < ε) :
    ∀ᶠ p : ℝ × ℝ in 𝓝 (σ,ξ), p ∈ fitDomain →
      density x p.1 p.2 ≤ density x σ ξ + ε
~~~

~~~lean
theorem chart_inverse {a α : ℝ} (hα : 0 < α) :
    chart (unchart a α) = (a, α)
~~~

~~~lean
theorem density_chart {x a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hx : 0 ≤ x) (hf : x < a) :
    density x (a/α) (-1/α) = α/a * ((a-x)/a)^(α-1)
~~~

~~~lean
theorem shape_deriv {n : ℕ} (x : Fin n → ℝ) (a : ℝ) {α : ℝ} (hα : 0 < α) :
    HasDerivAt (jointLog x a)
      ((n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a) α
~~~

~~~lean
theorem endpoint_deriv {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ jointLog x b α) (endpointScore α x a / a) a
~~~

~~~lean
theorem fitLikelihood_chart {n : ℕ} (x : Fin n → ℝ)
    {a α : ℝ} (ha : 0 < a) (hα : 1 < α) (hx : ∀ i, 0 ≤ x i)
    (hf : ∀ i, x i < a) :
    fitLikelihood x (unchart a α) = Real.exp (jointLog x a α)
~~~

~~~lean
theorem unchart_mem {a α : ℝ} (ha : 0 < a) (hα : 1 < α) :
    unchart a α ∈ fitDomain
~~~

~~~lean
theorem density_zero_of_contact {x a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hx : 0 ≤ x) (hbad : a ≤ x) :
    density x (a/α) (-1/α) = 0
~~~

~~~lean
theorem global_max_scores {n : ℕ} (x : Fin n → ℝ) {a α α₀ : ℝ}
    (ha : 0 < a) (hα : 1 < α) (hα₀ : 1 < α₀)
    (hx : ∀ i, 0 < x i ∧ x i < 1)
    (hm : IsMaxOn (fitLikelihood x) fitDomain (unchart a α)) :
    (∀ i, x i < a) ∧ endpointScore α x a = 0 ∧
      (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0
~~~

~~~lean
theorem stationary_identities {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hα : 1 < α) (hf : ∀ i, x i < a)
    (he : endpointScore α x a = 0)
    (hs : (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    (∑ i, (a-x i)⁻¹) = α*n/((α-1)*a) ∧
      (∑ i, Real.log ((a-x i)/a)) = -(n:ℝ)/α
~~~

~~~lean
theorem log_gap_bound {a b x : ℝ} (ha : x < a) (hb : x < b) :
    |Real.log (a-x) - Real.log (b-x)| ≤
      |a-b| * ((a-x)⁻¹ + (b-x)⁻¹)
~~~

~~~lean
theorem root_difference {n : ℕ} (x : Fin n → ℝ) {a b α β : ℝ}
    (hα : 1 < α) (hβ : 1 < β)
    (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore α x a = 0) (hB : endpointScore β x b = 0) :
    (a-b) * (∑ i, x i / ((a-x i)*(b-x i))) =
      (n:ℝ)*(α-β)/((α-1)*(β-1))
~~~

~~~lean
theorem extreme_root_bound {n : ℕ} (x : Fin n → ℝ) {a b α β : ℝ}
    (hα : 1 < α) (hβ : 1 < β) (hx : ∀ i, 0 < x i)
    (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore α x a = 0) (hB : endpointScore β x b = 0)
    (j : Fin n)
    (hsmall : (n:ℝ)*|α-β|/((α-1)*(β-1))*(b-x j)/x j ≤ 1/2) :
    |a-b| ≤ 2*((n:ℝ)*|α-β|/((α-1)*(β-1)))*(b-x j)^2/x j
~~~

~~~lean
theorem shape_log_sum_bound {n : ℕ} (x : Fin n → ℝ) {a b : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hfa : ∀ i, x i < a) (hfb : ∀ i, x i < b) :
    |(∑ i, Real.log ((a-x i)/a)) - (∑ i, Real.log ((b-x i)/b))| ≤
      |a-b| * ((∑ i, (a-x i)⁻¹) + (∑ i, (b-x i)⁻¹) + n*(a⁻¹+b⁻¹))
~~~

~~~lean
theorem inverse_shape_plugin_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a α : ℝ} (ha : 0 < a) (hα : 1 < α)
    (hf : ∀ i, x i < a) (ht : ∀ i, x i < 1)
    (he : endpointScore α x a = 0)
    (hs : (n:ℝ)/α + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    |α⁻¹ + (n:ℝ)⁻¹*(∑ i, Real.log (1-x i))| ≤
      |a-1| * (α/((α-1)*a) + (n:ℝ)⁻¹*(∑ i, (1-x i)⁻¹) + (a⁻¹+1))
~~~

~~~lean
theorem shape_curvature {n : ℕ} (x : Fin n → ℝ) (a : ℝ) {α : ℝ} (hα : 0 < α) :
    HasDerivAt (fun β ↦ (n:ℝ)/β + ∑ i, Real.log (a-x i) - n*Real.log a)
      (-(n:ℝ)/α^2) α
~~~

~~~lean
theorem cross_curvature {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ (n:ℝ)/α + ∑ i, Real.log (b-x i) - n*Real.log b)
      ((∑ i, (a-x i)⁻¹) - n/a) a
~~~

~~~lean
theorem endpoint_curvature {n : ℕ} (x : Fin n → ℝ) {a α : ℝ}
    (ha : 0 < a) (hf : ∀ i, x i < a) :
    HasDerivAt (fun b ↦ (α-1)*(∑ i, (b-x i)⁻¹) - α*n/b)
      (-(α-1)*(∑ i, ((a-x i)^2)⁻¹) + α*n/a^2) a
~~~

~~~lean
theorem schur_positive {A B C : ℝ} (hA : 0 < A) (hdet : B^2 < A*C)
    {u v : ℝ} (hne : u ≠ 0 ∨ v ≠ 0) :
    0 < A*u^2 + 2*B*u*v + C*v^2
~~~

~~~lean
theorem absorb_errors {e s A B c d : ℝ} (he : 0 ≤ e) (_hs : 0 ≤ s)
    (hc : 0 ≤ c) (hd : 0 ≤ d) (hsmall : c*d ≤ 1/2)
    (h₁ : e ≤ A+c*s) (h₂ : s ≤ B+d*e) :
    e ≤ 2*(A+c*B) ∧ s ≤ B+2*d*(A+c*B)
~~~

~~~lean
theorem logDistance_law (α : ℝ) :
    (powerBetaLaw α).map (fun x ↦ -Real.log (1-x)) = expMeasure α
~~~

~~~lean
theorem logDistance_moments {α : ℝ} (hα : 0 < α) :
    MemLp (fun x ↦ -Real.log (1-x)) 2 (powerBetaLaw α) ∧
    (∫ x, -Real.log (1-x) ∂powerBetaLaw α) = α⁻¹ ∧
    Var[fun x ↦ -Real.log (1-x); powerBetaLaw α] = (α^2)⁻¹
~~~

~~~lean
theorem distanceLaw_density {α : ℝ} (hα : 1 < α) :
    distanceLaw α = (volume.restrict (Ioc (0:ℝ) 1)).withDensity
      (fun d ↦ ENNReal.ofReal (α*d^(α-1)))
~~~

~~~lean
theorem log_excess_integrable {α : ℝ} (hα : 1 < α) :
    Integrable Real.log (powerBetaLaw α)
~~~

~~~lean
theorem truth_inverse_integrable {α : ℝ} (hα : 1 < α) :
    Integrable (fun x ↦ (1-x)⁻¹) (powerBetaLaw α)
~~~

~~~lean
theorem truth_inverse_mean {α : ℝ} (hα : 1 < α) :
    (∫ x, (1-x)⁻¹ ∂powerBetaLaw α) = α/(α-1)
~~~

~~~lean
theorem truth_inverse_lln {α : ℝ} (hα : 1 < α)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ empiricalMean s (fun x ↦ (1-x)⁻¹) n ω)
      atTop (𝓝 (α/(α-1)))
~~~

~~~lean
theorem reflected_distance_law (α : ℝ) :
    (powerBetaLaw α).map (fun x ↦ 1-x) = distanceLaw α
~~~

~~~lean
theorem distance_cdf {α t : ℝ} (hα : 1 < α) (ht : 0 < t) (ht1 : t ≤ 1) :
    cdf (distanceLaw α) t = t^α
~~~

~~~lean
theorem distance_min_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    let := Threshold.weibullExtremeLaw_probability (α:=α) (c:=1) (by norm_num)
    TendstoInDistribution (fun n ω ↦ endpointScale α n *
        Threshold.sampleMin (distanceSample s) n ω) atTop id (fun _ ↦ P)
      (Threshold.weibullExtremeLaw 1 α)
~~~

~~~lean
theorem edge_band_mass {α δ : ℝ} (hα : 0 < α) (hδ : 0 < δ) (hδ2 : 2*δ ≤ 1) :
    (powerBetaLaw α).real {x | δ ≤ 1-x ∧ 1-x < 2*δ} = (2*δ)^α-δ^α
~~~

~~~lean
theorem uniform_cross_gap_lln {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P (powerBetaLaw α)) (B : ℝ) :
    ∃ δ : ℝ, 0 < δ ∧ δ < 1/4 ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a b : ℝ,
        |a-1| ≤ δ → |b-1| ≤ δ →
        (∀ i : Fin n, s.obs i ω < a) → (∀ i : Fin n, s.obs i ω < b) →
        B*(n:ℝ) ≤ ∑ i : Fin n, s.obs i ω / ((a-s.obs i ω)*(b-s.obs i ω))
~~~

~~~lean
theorem truthDensity_reflected {α d : ℝ} (hα : 1 < α) (hd : d ∈ Ioc (0:ℝ) 1) :
    truthDensity α (1-d) = α*d^(α-1)
~~~

~~~lean
theorem truthDensity_pos {α x : ℝ} (hα : 1 < α) (hx : 0 ≤ x ∧ x < 1) :
    0 < truthDensity α x
~~~

~~~lean
theorem truthDensity_measurable {α : ℝ} (hα : 1 < α) : Measurable (truthDensity α)
~~~

~~~lean
theorem truth_weight_integrable {α : ℝ} (hα : 1 < α) {f : ℝ → ℝ}
    (hf : Measurable f) (hi : IntegrableOn f (Ioc (0:ℝ) 1)) :
    Integrable (fun x ↦ f x/truthDensity α x) (powerBetaLaw α)
~~~

~~~lean
theorem truth_weight_integral {α : ℝ} (hα : 1 < α) {f : ℝ → ℝ}
    (hf : Measurable f) :
    (∫ x, f x/truthDensity α x ∂powerBetaLaw α) = ∫ x in Ioc (0:ℝ) 1, f x
~~~

~~~lean
theorem truth_ae_eq_reflected {α : ℝ} (hα : 1 < α) {f g : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (h : f =ᵐ[powerBetaLaw α] g) :
    (fun d ↦ f (1-d)) =ᵐ[volume.restrict (Ioc (0:ℝ) 1)] (fun d ↦ g (1-d))
~~~

~~~lean
theorem smoothDensity_zero (σ ξ : ℝ) : smoothDensity σ ξ 0 = 1/σ
~~~

~~~lean
theorem smoothDensity_deriv_zero {σ ξ : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ) :
    HasDerivAt (smoothDensity σ ξ) (-(1+ξ)/σ^2) 0
~~~

~~~lean
theorem smoothDensity_continuous {σ ξ x : ℝ} (hs : 0 < σ) (hξ : -1 ≤ ξ)
    (hx : 0 ≤ x) (hf : 0 < 1+ξ*x/σ) :
    ContinuousAt (smoothDensity σ ξ) x
~~~

~~~lean
theorem truth_density_identifiable {α σ ξ : ℝ} (hα : 1 < α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ)
    (he : (fun x ↦ density x σ ξ) =ᵐ[powerBetaLaw α] truthDensity α) :
    (σ,ξ) = unchart 1 α
~~~

~~~lean
theorem sqrt_ratio_mean_lt_one {α σ ξ : ℝ} (hα : 1 < α) (hs : 0 < σ)
    (hξ : -1 ≤ ξ) (hne : (σ,ξ) ≠ unchart 1 α) :
    (∫ x, Real.sqrt (density x σ ξ/truthDensity α x) ∂powerBetaLaw α) < 1
~~~

~~~lean
theorem compact_sqrt_separation {α lo : ℝ} (hα : 1 < α) (hlo : 0 < lo)
    (K : Set (ℝ × ℝ)) (hK : ∀ p ∈ K, lo ≤ p.1 ∧ p ∈ fitDomain)
    {θ : ℝ × ℝ} (hθ : θ ∈ K) (hne : θ ≠ unchart 1 α) :
    ∃ U : Set (ℝ × ℝ), ∃ g : ℝ → ℝ, IsOpen U ∧ θ ∈ U ∧ Measurable g ∧
      Integrable g (powerBetaLaw α) ∧
      (∀ p ∈ K ∩ U, ∀ x, 0 < x → x < 1 →
        Real.sqrt (density x p.1 p.2/truthDensity α x) ≤ g x) ∧
      (∫ x, g x ∂powerBetaLaw α) < 1
~~~

~~~lean
theorem global_sqrt_ratio_sum {n : ℕ} (x : Fin n → ℝ) {α : ℝ} (hα : 1 < α)
    (hx : ∀ i, 0 < x i ∧ x i < 1) {p : ℝ × ℝ}
    (hmax : IsMaxOn (fitLikelihood x) fitDomain p) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density (x i) p.1 p.2/truthDensity α (x i))
~~~

~~~lean
theorem cross_hessian_split {n : ℕ} (x : Fin n → ℝ) {a δ : ℝ}
    (hδ : 0 < δ) (ha : |a-1| ≤ δ/2) (ha0 : 1/2 ≤ a)
    (hf : ∀ i, x i < a) :
    let m := ((Finset.univ : Finset (Fin n)).filter (fun i ↦ 1-x i < δ)).card
    ((n:ℝ)/a - ∑ i, (a-x i)⁻¹)^2 ≤
      4*(m:ℝ)*(∑ i, ((a-x i)⁻¹)^2)+(8+16/δ^2)*(n:ℝ)^2
~~~

~~~lean
theorem truth_band_mass {α : ℝ} (hα : 0 < α) :
    (powerBetaLaw α).real (Ioi (1/2:ℝ)) = (1/2:ℝ)^α
~~~

~~~lean
theorem shape_score_information {α : ℝ} (hα : 0 < α) :
    (∫ x, α⁻¹ + Real.log (1-x) ∂powerBetaLaw α) = 0 ∧
    Var[fun x ↦ α⁻¹ + Real.log (1-x); powerBetaLaw α] = (α^2)⁻¹
~~~

~~~lean
theorem endpointOracle_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * ((endpointOracle s).estimate n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α)
~~~

~~~lean
theorem shapeOracle_limit (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (rootNError (shapeOracle s) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal)
~~~

~~~lean
theorem endpointEstimate_measurable (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) :
    Measurable (endpointEstimate m n)
~~~

~~~lean
theorem shapeEstimate_measurable (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) :
    Measurable (shapeEstimate m n)
~~~

~~~lean
theorem truthLog_integrable (hα : 1 < α) :
    Integrable (truthLog α) (powerBetaLaw α)
~~~

~~~lean
theorem truthLog_eq {α x : ℝ} (hα : 1 < α) (hx : 0 < x ∧ x < 1) :
    Real.log (density x (unchart 1 α).1 (unchart 1 α).2) = truthLog α x
~~~

~~~lean
theorem global_compact_containment (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    ∃ lo hi K : ℝ, 0 < lo ∧ 0 < hi ∧ 0 < K ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ Icc lo hi ×ˢ Icc (-1) K
~~~

~~~lean
theorem consistent_map_real {T : Type*} [NormedAddCommGroup T] [NormedSpace ℝ T]
    {X : ℕ → Ω → T} {t : T} {f : T → ℝ}
    (h : Consistent P X t) (hf : ContinuousAt f t) :
    Consistent P (fun n ω ↦ f (X n ω)) (f t)
~~~

~~~lean
theorem chart_consistent (hα : 1 < α) (m : EstimatorSequence Ω (ℝ × ℝ))
    (h : Consistent P m.estimate (unchart 1 α)) :
    Consistent P (endpointEstimate m) 1 ∧ Consistent P (shapeEstimate m) α
~~~

~~~lean
theorem unchart_chart {p : ℝ × ℝ} (h : p.2 ≠ 0) :
    unchart (chart p).1 (chart p).2 = p
~~~

~~~lean
theorem shape_plugin_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {a β : ℝ} (ha : 0 < a) (hβ : 1 < β) (hx : ∀ i, 0 < x i ∧ x i < 1)
    (hf : ∀ i, x i < a) (he : endpointScore β x a = 0)
    (hs : (n:ℝ)/β + ∑ i, Real.log (a-x i) - n*Real.log a = 0) :
    let v := (-(n:ℝ)⁻¹ * (∑ i, Real.log (1-x i)))⁻¹
    |β-v| ≤ β * |v| * |a-1| *
      (β/((β-1)*a)+(n:ℝ)⁻¹*(∑ i, (1-x i)⁻¹)+(a⁻¹+1))
~~~

~~~lean
theorem sqrt_div_endpointScale_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/endpointScale α n) atTop (𝓝 0)
~~~

~~~lean
theorem negligible_of_good_scaled_bound {X Y : ℕ → Ω → ℝ} {G : ℕ → Set Ω}
    {c : ℕ → ℝ} (hX : BoundedInProbability P X)
    (hc : Tendsto c atTop (𝓝 0)) (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hbound : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ G n →
        ‖Y n ω‖ ≤ |c n| * ‖X n ω‖) :
    TendstoInMeasure P Y atTop (fun _ ↦ 0)
~~~

~~~lean
theorem shapeOracle_consistent (hα : 1 < α) (s : IIDSample P (powerBetaLaw α)) :
    Consistent P (shapeOracle s) α
~~~

~~~lean
theorem inverseMean_consistent (hα : 1 < α) (s : IIDSample P (powerBetaLaw α)) :
    Consistent P (empiricalMean s (fun x ↦ (1-x)⁻¹)) (α/(α-1))
~~~

~~~lean
theorem local_shape_oracle_bound (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α)) :
    ∃ C > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ω ∈ G n →
        let a := endpointEstimate m n ω
        let β := shapeEstimate m n ω
        0 < a ∧ 1 < β ∧ (α-1)/2 ≤ β-1 ∧
        (∀ i : Fin n, 0 < s.obs i ω ∧ s.obs i ω < 1) ∧
        (∀ i : Fin n, s.obs i ω < a) ∧
        endpointScore β (fun i : Fin n ↦ s.obs i ω) a = 0 ∧
        |β-shapeOracle s n ω| ≤ C * |a-1|
~~~

~~~lean
theorem shape_oracle_error_of_endpoint_tight (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α))
    (hX : BoundedInProbability P (fun n ω ↦ endpointScale α n*(endpointEstimate m n ω-1))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)
~~~

~~~lean
theorem endpointOracle_root (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n, s.obs i ω < (endpointOracle s).estimate n ω) ∧
      endpointScore α (fun i : Fin n ↦ s.obs i ω) ((endpointOracle s).estimate n ω) = 0
~~~

~~~lean
theorem failure_tendsto_of_ae_eventually {G : ℕ → Set Ω}
    (hG : ∀ n, NullMeasurableSet (G n) P)
    (h : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) :
    Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0)
~~~

~~~lean
theorem uniform_cross_gap_good (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : ℝ) :
    ∃ δ > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n, ∀ᵐ ω ∂P, ω ∈ G n → ∀ a b : ℝ,
        |a-1| ≤ δ → |b-1| ≤ δ →
        (∀ i : Fin n, s.obs i ω < a) → (∀ i : Fin n, s.obs i ω < b) →
        B*(n:ℝ) ≤ ∑ i : Fin n, s.obs i ω / ((a-s.obs i ω)*(b-s.obs i ω))
~~~

~~~lean
theorem deterministic_mixed_endpoint_bound {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℝ) {a b β α v C R r : ℝ}
    (hα : 1 < α) (hβ : 1 < β) (hβlo : (α-1)/2 ≤ β-1)
    (hC : 0 < C) (hR : 0 < R) (hr : 0 < r)
    (hsr : Real.sqrt (n:ℝ) ≤ r)
    (hx : ∀ i, 0 < x i) (ha : ∀ i, x i < a) (hb : ∀ i, x i < b)
    (hA : endpointScore β x a = 0) (hB : endpointScore α x b = 0)
    (hshape : |β-v| ≤ C * |a-1|)
    (hcross : 4*C/(α-1)^2*(n:ℝ) ≤ ∑ i, x i/((a-x i)*(b-x i)))
    (hv : Real.sqrt (n:ℝ)* |v-α| ≤ R) (hb0 : r* |b-1| ≤ R)
    (j : Fin n) (hj : 1/2 ≤ x j) (hgap : r*(b-x j) ≤ 2*R)
    (hsmall : 4*(4*(C+1)*R/(α-1)^2)*R*(Real.sqrt (n:ℝ)/r) ≤ 1/2) :
    r* |a-b| ≤ 16*(4*(C+1)*R/(α-1)^2)*R^2*(Real.sqrt (n:ℝ)/r)
~~~

~~~lean
theorem endpoint_oracle_error_of_consistency (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) (hcons : Consistent P m.estimate (unchart 1 α)) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)
~~~

~~~lean
theorem endpoint_oracle_error_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0)
~~~

~~~lean
theorem shape_oracle_error_pending (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)
~~~

~~~lean
theorem marginal_limits_of_oracle_errors (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (he : TendstoInMeasure P (fun n ω ↦ endpointScale α n *
      (endpointEstimate m n ω - (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0))
    (hs : TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) *
      (shapeEstimate m n ω - shapeOracle s n ω)) atTop (fun _ ↦ 0)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) ∧
    TendstoInDistribution (rootNError (shapeEstimate m) α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal)
~~~

### RareWindowMixed

~~~lean
theorem windowProduct_aemeasurable (s : IIDSample P ν) {w : ℝ → ℝ} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) (n k : ℕ) (t : ℝ) :
    AEMeasurable (windowProduct s w g n k t) P
~~~

~~~lean
theorem windowProduct_norm (s : IIDSample P ν) (w : ℝ → ℝ) (g : ℝ → ℂ)
    (hg : ∀ x, ‖g x‖ ≤ 1) (n k : ℕ) (t : ℝ) (ω : Ω) :
    ‖windowProduct s w g n k t ω‖ ≤ 1
~~~

~~~lean
theorem removed_window_indep (s : IIDSample P ν) {w : ℝ → ℝ} {g : ℝ → ℂ}
    (hw : Measurable w) (hg : Measurable g) {n k : ℕ} (hk : k < n) (t : ℝ) (a : ℂ) :
    IndepFun (fun ω ↦ g (s.obs k ω)-a)
      (fun ω ↦ {ω | t < ∑ i ∈ (Finset.range n).erase k, w (s.obs i ω)}.indicator
        (fun ω ↦ ∏ i ∈ Finset.range k, g (s.obs i ω)) ω) P
~~~

### GPDJointLimit

~~~lean
theorem distanceScore_measurable (α : ℝ) : Measurable (distanceScore α)
~~~

~~~lean
theorem distance_log_law (α : ℝ) :
    (distanceLaw α).map (fun d ↦ -Real.log d) = expMeasure α
~~~

~~~lean
theorem distanceScore_memLp (hα : 0 < α) : MemLp (distanceScore α) 2 (distanceLaw α)
~~~

~~~lean
theorem distanceScore_eq_mean (s : IIDSample P (powerBetaLaw α)) :
    normalizedScore (distanceSample s) (distanceScore α) =
      rootNError (empiricalMean (logSample s) id) α⁻¹
~~~

~~~lean
theorem distanceScore_limit (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (normalizedScore (distanceSample s) (distanceScore α))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal)
~~~

~~~lean
theorem shapeOracle_linearization (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInMeasure P (fun n ω ↦ rootNError (shapeOracle s) α n ω -
      (-(α^2)) * normalizedScore (distanceSample s) (distanceScore α) n ω)
      atTop (fun _ ↦ 0)
~~~

~~~lean
theorem cut_crossing_as_mark_sum (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (n M : ℕ) (v t : ℝ) {C : ℕ}
    (hH : 0 < (α*(M:ℝ)^(α-1)+t)/(α-1))
    (hC : (α*(M:ℝ)^(α-1)+t)/(α-1) < C) :
    sampleCutCrossing s n M v t =
      {ω | (α*(M:ℝ)^(α-1)+t)/(α-1) <
        ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
          (endpointScale α n * (distanceSample s).obs i ω)}
~~~

~~~lean
theorem distance_rare_score_char (hα : 1 < α) (M : ℕ) (hM : 0 < M) (u : ℝ) :
    let ν := distanceLaw α
    let g := distanceChar α u
    Tendsto (fun (n : ℕ) ↦ (n:ℝ) * (∫ x in Iic ((M:ℝ)/endpointScale α n),
      ‖g n x-∫ y,g n y ∂ν‖ ∂ν)) atTop (𝓝 0)
~~~

~~~lean
theorem fixed_window_mixed_limit (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (M : ℕ) (hM : 0 < M) (v t u : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    Tendsto (fun n ↦ ∫ ω in sampleCutCrossing s n M v t,
      Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u))
~~~

~~~lean
theorem cut_crossing_ae_subset (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (M : ℕ) (v ε : ℝ) (hM : |v| ≤ (M:ℝ)) :
    ∀ᶠ n : ℕ in atTop, sampleCutCrossing s n M v ε ≤ᵐ[P]
      crossingEvent s n v ∪ sampleCutError s n M v ε
~~~

~~~lean
theorem cut_crossing_nullMeasurable (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (n M : ℕ) (v t : ℝ) (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    NullMeasurableSet (sampleCutCrossing s n M v t) P
~~~

~~~lean
theorem oracle_crossing_ae (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0 < n) (v : ℝ) :
    (fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v
      =ᵐ[P] crossingEvent s n v
~~~

~~~lean
theorem mixed_integral_diff_bound {E F H : Set Ω} (hE : NullMeasurableSet E P)
    (hF : NullMeasurableSet F P) {g : Ω → ℂ} (hg : AEMeasurable g P)
    (hg1 : ∀ ω, ‖g ω‖ ≤ 1) (hsub : E ≤ᵐ[P] F ∪ H) :
    ‖(∫ ω in F,g ω ∂P)-(∫ ω in E,g ω ∂P)‖ ≤ P.real F-P.real E+2*P.real H
~~~

~~~lean
theorem joint_of_mixed_char_any_tail {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → ℝ}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure ℝ} [IsProbabilityMeasure F] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (hmix : ∀ (t : ℝ) (u : ℝ), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi t) : ℂ)*charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q)
~~~

Since the December 18 compression this statement is
`Threshold.joint_of_mixed_char` in `Threshold/JumpJoint`, for any
finite-dimensional score space.

~~~lean
theorem oracle_score_joint (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    let F := (poissonLaw α).map (poissonRoot α)
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr
      (poissonLaw_probability α)
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*((endpointOracle s).estimate n ω-1),
        normalizedScore (distanceSample s) (distanceScore α) n ω))
      atTop id (fun _ ↦ P) (F.prod Q)
~~~

~~~lean
theorem pair_error_negligible {a b : ℕ → Ω → ℝ}
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ (a n ω,b n ω)) atTop (fun _ ↦ (0,0))
~~~

~~~lean
theorem density_scale_equiv {c x σ ξ : ℝ} (hc : 0 < c) :
    density (c*x) (c*σ) ξ = density x σ ξ/c
~~~

~~~lean
theorem likelihood_scale_equiv {n : ℕ} (x : Fin n → ℝ)
    {c : ℝ} (hc : 0 < c) (p : ℝ × ℝ) :
    fitLikelihood (fun i ↦ c*x i) (c*p.1,p.2) = fitLikelihood x p/c^n
~~~

~~~lean
theorem normalized_global_fits {c : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    GlobalFits (normalizeSample hc s) (normalizeEstimator c m)
~~~
