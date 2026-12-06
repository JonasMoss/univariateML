# TASK-686 — remaining GB2, generalized gamma, Weibull-type, EMG and Huber faces

2026-12-05 · worktree `codex/asymp-left` · uncommitted work

## Scope and accounting

This is a **partial mathematical continuation**, not a claim that the fifteen
remaining rows are closed. Two generalized gamma rows retain their previously
proved conditional rate and marginal Gaussian result; the other thirteen
remain open. In particular, none should be changed to `lean` on the strength of
the new proofs alone. The new work establishes actual power-truth compact
separation for three families, inverse-Weibull-truth exclusion of the entire
shape range separated from zero (and a global shape-consistency theorem),
the deterministic uniform gamma profile expansion and conditional uniqueness
of its Poisson-layer maximizing shape, standard PGW Gompertz-face score
centering, leading GB2 moment-chart geometry, EMG edge chart and fixed-contact
limit, and Huber normalization inequalities.

The earlier ledgers (TASK-679, TASK-681 and the Weibull clan regular-family
continuation) are the starting point. A fixed sample escape limit, local
normalization, or a fixed-contact expansion is not a full-family MLE limit.
The return of a face estimate rather than a finite maximizer is also a
statistical selection problem: it cannot simply be ignored when applying a
finite-MLE theorem. All new theorems below are in job-specific namespaces
with no edits to the existence library or other ongoing asymptotics sources.

## 1. Exponentiated Weibull, inverse-Weibull (atlas limit 4)

The chart from `ExpWeibullInverseFace` is (k,m,t), k>0, t≥0,
with t=1/log(c), k=b log(c), m=log(a)+log(log(c))/b. On t=0 its
log-data law is reflected Gumbel. The face score, at z=k(y-m), is

    (1/k+(exp(-z)-1)(y-m), k(1-exp(-z)),
     z+(exp(-z)-1)z²/2).

The existing score covariance information is positive definite; it is the
appropriate information in the chart, not in the diverging original shape
and scale. The predicted information-cone projection remains plausible
and is not proved here.

New: `LeftEWConfine.reference` is the actual normalized inverse-Weibull
log-data law, with finite entropy by the continuous bounded concave log
density argument. In particular the density is bounded by k. At this truth,
the old large-b envelope does transfer: positive mass arbitrarily far in
the right tail and nonzero mass in a fixed left interval yield
`upperTrace_bad_tendsto`; the three-parameter finite block is dominated by
the integrable pair-spike envelope. The old strict expected block envelope
therefore excludes all sufficiently large b. On every fixed strip a≤b≤B
the exact finite-block `strip_superlevel_bounded` bounds the location,
c and 1/c by the finite random nuisance bound. The neighborhood-envelope
argument turns this into a deterministic compact exclusion with positive
margin. Finally `inverseLog_ne_truth` supplies strict KL floors on the
remaining finite compact box (the right tail distinguishes all finite EW
laws from the inverse truth). Cross-log integrability was not assumed.

The following two statements are now checked:

```lean
theorem nonseam_excludes {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) {a : ℝ} (ha : 0<a) :
    ∃ δ>0, Excludes P (meanGap s (comparison p) (0,0,0))
      (chartDomain∩{q | a≤q.1}) δ

theorem shape_consistent {p : ℝ×ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : MaximizesInProbability s logChartDensity chartDomain m) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1) atTop (fun _ ↦ 0)
```

Here `comparison` uses the inverse log-density at the dummy (0,0,0),
and the exact EW density at every feasible parameter (dummy outside
the native domain). The consistency result is an actual estimator claim:
`dominates_inverse` uses the existing seam path and normalization to
compare the exact maximum to the inverse truth at every finite sample,
then combines the exclusion events and the maximizing event.

Remaining: small-b entry alone does not confine the effective k,m
or prove c>1 with probability tending to one; need a uniform small-b
near-competitive retention in those coordinates. The conditional
profile small-shape upper bound does not prove retention for the
unprofiled parameters. The previous pointwise C² seam is not a uniform
local Hessian bound: the log quotient's argument can approach −1 on
the far left at any positive t. A feasible local uniform remainder,
differentiated normalization (or equivalent expected quadratic
expansion), rate and cone argmax are still missing. No inferred inverse
chart rate from b→0 alone.

## 2. Exponentiated Weibull power (atlas limit 5), inverse Burr power (atlas limit 4),
and GB2 one-sided layers (atlas limits 7 and 8)

The common new lemma is `LeftPowerCompact.compact_log_exclusion`.
Normalize log distance to d≥0 with d distributed Exp(a), so the sharp
log-density at y=−d is log(a)−ad. For a normalized continuous finite full
support competitor L, the root ratio is exp((L(−d)−log(a)+ad)/2).
Its squared expectation is strictly less than one: it equals the
competitor mass on the negative half-axis and the omitted positive
half-axis has strictly positive measure. This proves strict expected
root-ratio gap via `LocalRootExtended.ratio_integral_lt_one`, not by
assuming cross-log integrability of the competitor. On a compact finite
parameter set with a uniform log-density upper bound B, the whole
class is dominated above by exp((B−log a)/2) exp(ad/2). The latter is
integrable by the existing generalized-gamma comparison. Compact Wald
excludes the box with a positive gap. The inequality 1+u≤exp u
transfers the root-ratio separation to strict total-log-likelihood
exclusion. The argument generalizes the held generalized gamma
comparison but discharges the family-specific density hypotheses.

Checked actual-family statements:

```lean
theorem ew_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set ExpWeibull.Param} (hK : IsCompact K) (hKD : K⊆WeibullClan.chartDomain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,ExpWeibull.logChartDensity (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω)

theorem inverse_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set (ℝ×ℝ)} (hK : IsCompact K) (hKD : K⊆ExpWeibull.inverseDomain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,ExpWeibull.inverseLog (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω)

theorem gb2_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set GB2.Parameter} (hK : IsCompact K) (hKD : K⊆GB2.domain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,GB2.logDensity (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω)

theorem invburr_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set (ℝ×ℝ×ℝ)} (hK : IsCompact K) (hKD : K⊆Burr.domain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n, (UnivariateML.ShapeFacesInverseBurr.logDensity p.1 p.2.1
        (exp p.2.2) (exp (-s.obs i ω))-s.obs i ω))<
        ∑ i : Fin n,(log a-a*s.obs i ω)
```

The bounds used are respectively log(bc), log(k) and log(power*lower
beta shape), made uniform by compactness. Inverse Burr transfers by the
actual physical Jacobian and GB2 shape-q=1 slice, rather than making a
new family density. `inverseBurr_log` verifies the equality.

The regime-specific escapes and remaining steps:

* EW: large b with A=bc finite, b→0 inverse Weibull, concentration/nuisance
  escapes with b bounded. The previous `ew_collar_width_tail` controls
  upper scaled reciprocal width 1/b once the correct collar and rate
  bounds have been established. We now have strict compact exclusion of
  the finite family and inverse family, but not uniform exclusion over
  all noncompact small-b competitors at this power truth, nor the
  bounded-b strip's nuisance escapes at the exponential distance truth.
  The actual positive-width penalty is u+error(u), u=exp(b(y-v)).
  Need full collar entry, compact stochastic process convergence and
  optimizer law including the sharp branch.
* Inverse Burr: positive power trace, competing Weibull seam, shape/scale
  divergence and collapse. The exact kernel is softplus in log-data
  coordinates. `invburr_thin_loses` excludes widths with nAw≤1,
  but the uniform upper-width softplus count and correct full-collar
  entry are missing. A compact exclusion is not control of the Weibull
  seam. No unconditional endpoint rate.
* GB2: the one-sided chart uses p=Aw, q arbitrary positive, with
  normalizer C(p,q)=log Γ(p+q)−log Γ(1+p)−log Γ(q).
  For Pareto exchange p,q and reflect y. The candidate local
  Poisson criterion for fixed q is A t+Aλ(ψ(q)+γ)−q Σ softplus((t−Z_j)/λ).
  The unidentified opposite beta shape may tend to zero (double-small
  shape collar) or infinity (displaced gamma-like layer); compact
  separation does not give a bound uniform across these collars.
  Other transformed/inverse gamma, normal and concentration escapes
  require separate exclusion. No independent Gaussian law for q.
  The common effective rate information is a⁻², with candidate
  root-n nuisance, and log endpoint plus reciprocal power on n scale.
  Neither width nor endpoint has ordinary regular Fisher information;
  a Poisson argmax including its boundary is needed. We do not claim
  these rates for all-free fits here.

## 3. Generalized gamma at power and Pareto (atlas limits 1 and 2)

In both signed charts write k=Q⁻², A=1/(σ|Q|), w=k/A,
v=ε μ−w log k. The log density is log A+A(εy−v)−log Γ(1+k)
−exp((εy−v)/w). The original μ is displaced by w log k; it
does not have an uncorrected n-rate when nw has a nonzero limit.
The regular bulk A has information a⁻², not a finite information
matrix in the original Q,μ,σ coordinates. The existing
`GenGammaFreePowerConfine` excludes competing finite/normal seam,
wrong sign, concentration, and remote nuisance escapes at the actual
one-sided truth. `GenGammaFreePowerRate` controls w and v
conditional on a finite maximum, and `GenGammaFreePowerBulk`
transfers the marginal CLT, in precisely this statement:

```lean
theorem signed_rates_and_bulk {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s (fun d p ↦ GenGamma.logDensity (μ-ε*d) p) GenGamma.domain m) :
    let q := mappedEstimator (signedNormalize μ ε) (signedNormalize_measurable μ ε) m
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(q.estimate n ω 1/q.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (q.estimate n ω)) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (q.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

New module `LeftGammaProfile` resolves a significant part of the
maximizer problem left by TASK-681. With scaled gamma shape r=nk,
the exact profile relative to the sharp contact, from
`GammaPowerLayer.profile_value`, is

    gain(n,r,R) = n normalizer(r/n) − r log(R/r) − r,

where R=sum_i exp((signed y_i−M)A/k). The limiting gain is
r γ−r log(R/r)−r. The sharp branch has gain 0. The sign depends on
whether R<r exp(γ−1), not simply the sign of the width.

```lean
theorem uniform_normalizer {U : ℝ} (hU : 0<U) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop, ∀ r∈Icc (0:ℝ) U, ∀ R : ℝ,
      |gain n r R-limitGain r R|<ε
```

```lean
theorem limitGain_pos_iff {r R : ℝ} (hr : 0<r) (hR : 0<R) :
    0<limitGain r R ↔ R<r*exp (eulerMascheroniConstant-1)
```

A particularly useful new uniqueness argument avoids assuming the
positive-width criterion is concave. Delete the first contact gap x
from the remaining points and let D(r)=Σ exp(−g_j/r), g_j≥0.
The layer objective with its width-only drift is
`gapProfile D drift x r = drift(r)−r log(1+exp(−x/r)D(r))`
for r>0, zero at r=0. Its derivative in x is
exp(−x/r)D(r)/(1+exp(−x/r)D(r)); it is zero at r=0 and
strictly increasing in r for x>0 whenever D is positive and
nondecreasing. Thus maximizing widths are ordered as x increases.
A rational strictly between any two distinct maximizing widths can
belong to the exceptional gap interval for at most one x. This gives:

```lean
theorem exceptional_gaps_countable {D drift : ℝ→ℝ} (hD : ∀ r>0,0<D r)
    (hmono : MonotoneOn D (Ioi 0)) {K : Set ℝ} (hK : K⊆Ici 0) :
    ({x : ℝ | 0<x ∧ ∃ r∈K,∃ s∈K,r≠s ∧ IsMaxOn (gapProfile D drift x) K r ∧
      IsMaxOn (gapProfile D drift x) K s}).Countable

theorem conditional_gap_unique {g : ℕ→ℝ} (hg : ∀ j,0≤g j)
    (hsum : ∀ r>0,Summable (fun j ↦ exp (-g j/r)))
    (d : ℝ→ℝ) {K : Set ℝ} (hK : K⊆Ici 0) :
    ∀ᵐ x ∂expMeasure 1, 0<x →
      ∀ r∈K,∀ s∈K,IsMaxOn (gapProfile (contactTail g) d x) K r →
        IsMaxOn (gapProfile (contactTail g) d x) K s → r=s
```

The theorem includes ties between positive width and the sharp branch;
no strict positive-branch dominance hypothesis is inserted. The canonical
unit Poisson interarrival law is available in the vendored PaperLib
`PoissonLimit` and its axioms were checked. To obtain the unconditional
Poisson argmax theorem, one still needs the actual a.s. summability
and joint measurable process law for D, the independent first gap
construction (conditioning and integration), uniform convergence of
the iid contact sums to the continuous Poisson path with the Gaussian
mark (finite-dimensional Laplace–Fourier transform alone is insufficient),
and a localization proof for the full closure competitors including
samples without a finite maximum. The new deterministic uniform
normalizer and gap-order proof are not substitutes for these steps.
`TauCeti.Probability.Distributions.OrderStatistic.Basic` is referenced
by the vendored Relations module but is not itself vendored; the
exponential spacings law would need to be established rather than
assumed if using an explicit order-statistic coupling route.
Both rows retain `rate`, not `lean`.

## 4. PGW transformed Gompertz and conditional Weibull (atlas limits 1 and 2)

For transformed Gompertz use the closed chart (b,r,h) with r=c a^(−b),
h=1/c. The finite log density is log(br exp(by)/(1+h r exp(by))) plus
loss(r exp(by) logSlope(h r exp(by))). The existing
`PGWGompertzFaceConfine.full_domain_excludes` provides actual global
confinement, including b→∞ conditional-Weibull trace, small b,
concentration and bounded-b unbounded nuisances, at h=0. The standard
truth (1,1,0) has log density y+exp y+1−exp(exp y). Let t=exp y and
B=1+t(1−exp t), S=−t+(exp t−1)t²/2. The reported closed-chart
score at the standard truth is (1+yB, B, S). The existing
`standard_information_pos` proves strict covariance rank, with
the square integrable envelope 4(1+|y|)² exp(6 exp y).

New: `LeftPGWScore` centers all three score coordinates without
interchanging a derivative and an unbounded integral. For f the
standard truth density, f'=fB, (yf)'=f(1+yB),
and (−exp(y)f/2)'=fS. Both limits of these three primitives are zero:
f≤exp y and f≤exp(20−3y) in the right tail, so the weighted
primitive bounds vanish. Square integrability from the existing
result ensures the derivatives are integrable.

```lean
theorem score_centered :
    (∫ y,PGWLayer.bulkScore y ∂law (1,1,0))=0 ∧
    (∫ y,(1+y*PGWLayer.bulkScore y) ∂law (1,1,0))=0 ∧
    (∫ y,PGWLayer.shapeScore y ∂law (1,1,0))=0
```

The covariance matrix of that score is standard chart information;
for general truth use z=by+log r and the invertible nuisance coordinate
change. A feasible local Hessian bound, second differentiated
normalization/expected-quadratic identity and halfspace projection
remain. The unmodified ambient analytic formula for h<0 is not valid
on a common neighborhood for all y (1+h t can vanish); a feasible
one-sided Taylor route or suitable ambient extension is required.

For the lower-threshold conditional Weibull limit the log-distance
law is k exp(kd+1−exp(kd)), d≥0, with jump intensity k, not
exponential distance data. `PowerLayerExperiment.conditional_intensity`
and `conditional_laplace_functional` give the fixed-test point-process
transform. `PowerLayerContactClearance.pgw_thin_loses` compares the
large-b trace; it is not the inverse-Burr kernel nor the power
trace. No new estimator theorem for this row. Need global collar
entry at this supported truth (including Gompertz competition),
upper-width bound, localized continuous process and joint argmax.
There is no regular information in endpoint/width.

## 5. GB2 double Pareto and lognormal (atlas limits 9 and 6)

Double Pareto is **not** a support edge: on the log scale it is the
full-support asymmetric Laplace law. The existing
`GB2DoubleParetoLayerDegenerate.n_width_L1` proves the n-width
experiment degenerates in L1. The two rare-window corrections have
matching quadratic deterministic expectations; the candidate
nondegenerate width is n⁻¹/³ with cubic deterministic information,
rather than n⁻¹. The regular nuisance information in rates P,Q and
log kink v is as recorded in the prior layer report. The cubic-order
normalized likelihood expansion, triangular-array Gaussian process,
full localization and nuisance transfer remain unproved. No new
result for this row; the earlier correction should not be marked
as a completed limit theorem.

At lognormal truth, the leading logit-beta cumulant asymptotics
suggest u=1/p, v=1/q, normalized skew s=(v−u)/sqrt(u+v)
and excess k=(u+v)/2+3 s²/2. These expressions are the **leading
chart only**, not the finite GB2 cumulants. New
`LeftGB2MomentGeometry` proves exact inversion of that chart:
u,v>0 iff k>2s², with S=2k−3s²,
D=s sqrt S, u=(S−D)/2, v=(S+D)/2. The pure skew tangent axis is
not excluded by the curved finite-region inequality.

```lean
theorem inverse_exists {s k : ℝ} (hk : 2*s^2<k) :
    ∃ u>0, ∃ v>0, skew u v=s ∧ excess u v=k

theorem tangent_recovery (s k : ℝ) (hk : 0≤k) :
    ∃ u v : ℕ→ℝ, (∀ n,0<u n ∧ 0<v n) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*skew (u n) (v n)) atTop (𝓝 s) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*excess (u n) (v n)) atTop (𝓝 k) ∧
      Tendsto u atTop (𝓝 0) ∧ Tendsto v atTop (𝓝 0)
```

The recovery takes s/(n+1), k/(n+1)+(2s²+1)/(n+1)². This proves
the accessible directions for the leading chart and positivity of
excess; it is not yet a uniform exact standardized logit-beta
cumulant expansion. The candidate Gaussian score directions are H1
through H4 (information diagonal in standardized moment coordinates
after normalization by the factorials), not a proved likelihood
score matrix. Need polygamma/Binet two-shape uniform expansions,
exact scaled cone and inversion (including asymmetric paths), global
lognormal-truth exclusions of all other limit models (transformed
and inverse gamma, power/Pareto, double Pareto and concentration),
relative local remainder and argmax. No statistical rate is claimed.

## 6. EMG (atlas limits 1 and 2)

Normal end: the moment chart (μ+λ⁻¹, σ²+λ⁻², λ⁻³) has cubic
first candidate identifiable skewness, candidate H3 score
orthogonal to H1 and H2. The rate n^(1/6) for λ⁻¹ and corrections
n^(1/6) for μ and n^(1/3) for σ are predictions, not transferred
MLE rates. `EMGRegular` has interior-truth block Wald, pointwise
normal and shifted exponential traces, peak, far-pair and collapse
envelopes. At normal truth the normal trace cannot have positive
gap. Need actual normal-truth confinement away from its seam
(including translated exponential and location/scale/collapse);
uniform moment-matched cubic log-density and normalization expansion
through λ→∞. None of those has been completed here.

Translated exponential: use m,A as true location and rate, candidate
μ=m+t/N, σ=w/N, λ=A. New `LeftEMGEdge` proves the exact
contact ratio and its limit using `EMGRegular.logDensity_formula`,
not by asserting a different soft-layer law.

```lean
theorem edge_split {m A t w N : ℝ} (hA : 0<A) (hw : 0<w) (hN : 0<N) (x : ℝ) :
    logDensity x (edgeParam m A t w N) =
      log A-A*(x-m)+A*t/N+(A*w/N)^2/2+
        log (Φ ((N*(x-m)-t)/w-A*w/N))

theorem contact_limit {m A t w : ℝ} (hA : 0<A) (hw : 0<w) (z : ℝ) :
    Tendsto (fun n : ℕ ↦
      logDensity (m+z/(n+1:ℝ)) (edgeParam m A t w (n+1:ℝ))-
        (log A-A*z/(n+1:ℝ))) atTop (𝓝 (log (Φ ((z-t)/w))))
```

Here Φ is the standard normal CDF. At n scale, the bulk shift is At,
the normalizer contribution A²w²/(2n) disappears for fixed w, and
the contact loss is −log Φ((Z−t)/w). The sharp branch allows the
endpoint at first contact. The bulk rate information is A⁻²; no
ordinary information for normal scale and moving endpoint.
The pointwise limit suggests a Poisson layer with Gaussian-CDF
kernel and exponential distance intensity A. Need global
translated-exponential-truth chart confinement including normal
competition, uniform rare-window tails and width/endpoint
localization, process convergence and joint closed-family argmax.
No MLE rate established.

## 7. Huber (atlas limits 2 and 3)

Both endpoints already have exact global closed-chart consistency
by `HuberEndpointConsistency.endpoint_consistent`; the chart is
(Euclidean location, effective scale, ε/(1+ε)). It excludes remote
scale/location, collapse, interior shapes and opposite endpoint
via compact root ratios and common exponential nuisance envelope.
Ordinary center/scale information is that of location-scale normal
or Laplace; the normal tail and Laplace core have no fixed shape
score at their endpoints.

New `LeftHuberNormalization` proves the structural centering and
normalization inequalities used for both local experiments.
For any L² perturbation g vanishing outside S, applying restricted
Cauchy–Schwarz gives

```lean
theorem rare_centering {g : X→ℝ} (hg : MemLp g 2 ν)
    {S : Set X} (hS : MeasurableSet S) (hsupp : ∀ x∉S,g x=0) :
    (1-ν.real S)*(∫ x,g x^2 ∂ν) ≤
      (∫ x,g x^2 ∂ν)-(∫ x,g x ∂ν)^2
```

This proves that centering the squared perturbation is asymptotically
negligible if window probability tends to zero. For unnormalized
square-root likelihood ratio g, M=E g and Z=E g²,
`normalized_affinity` proves

```lean
theorem normalized_affinity {M Z : ℝ} (hM : 0≤M) (hZ : 0<Z) :
    2*(1-M/sqrt Z)=2*(Z-M^2)/(sqrt Z*(sqrt Z+M))
```

The variance of g equals the variance of g−1. This identifies
precisely how normalization enters Hellinger size, rather than
implicitly identifying the squared log perturbation and Hellinger
distance.

At Laplace put a=ε², retained scale σ/ε. The existing bump is
B=(a−|z|)²/(2a) on |z|≤a, zero elsewhere. Its squared weighted
half-window integral is between exp(−a)a³/40 and a³/40.
The new uniform pointwise comparison verifies that exponentiating
the small bump preserves its order:

```lean
theorem laplace_sqrt_bump {a : ℝ} (ha : 0<a) (z : ℝ) :
    exp (-a/4)*HuberLaplaceWindow.bump a z/2 ≤
      1-exp (-HuberLaplaceWindow.bump a z/2) ∧
    1-exp (-HuberLaplaceWindow.bump a z/2) ≤ HuberLaplaceWindow.bump a z/2
```

Thus there are concrete normalization tools toward the candidate
a∼n⁻¹/³, ε∼n⁻¹/⁶. The complete measure-level two-sided bound
and the moving-core Gaussian process, nuisance profiling and
argmax localization remain; no MLE rate theorem here.

At normal let c=ε, the positive log bump outside |z|>c is
(max(|z|−c,0))²/2. `HuberNormalTailWindow.tail_bounds`
gives its squared positive-tail log perturbation scale
exp(−c²/2)/c⁵, with fixed positive lower and upper constants.
New `normal_sqrt_bump` proves

```lean
theorem normal_sqrt_bump {c z : ℝ} :
    (max (|z|-c) 0)^2/4 ≤ exp ((max (|z|-c) 0)^2/4)-1
```

The upper comparison is not a uniform linear bound (the
normal log bump is unbounded), so the matched overshoot
integral for the square-root perturbation, normalization and
the full triangular-array rare-tail joint process still need
proof. The proposed scale n φ(c)/c⁵=O_P(1) is not established.
Neither endpoint's regular nuisance limit follows merely from
closed-chart consistency and an unnormalized window size.

## Verification

Each new module was individually checked using the specified
`timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1
/home/jonas/.elan/bin/lake env lean <file>` invocation, one Lean
process at a time. Successful individual check times (wall seconds,
peak resident KiB; final successful rerun when a module was extended):

| Module | wall s | RSS KiB |
|---|---:|---:|
| LeftEWConfine | 4.50 | 1870456 |
| LeftGammaProfile | 3.62 | 1923064 |
| LeftPGWScore | 2.88 | 1851712 |
| LeftGB2MomentGeometry | 3.29 | 1837844 |
| LeftEMGEdge | 3.05 | 1814740 |
| LeftHuberNormalization | 2.74 | 1829236 |
| LeftPowerCompact | 3.74 | 1924444 |

Principal new theorem audits using `#print axioms` reported only
`propext`, `Classical.choice`, and `Quot.sound`. The audit for the
vendored `ProbabilityTheory.hasLaw_stdPoissonInterarrival` did too.
The build diagnostics and source scans are recorded below after
the aggregate build. No commits, board edits, pushes, C++/R/JS builds,
cache updates or existence-library edits.

Aggregate build: the first attempt appended temporary imports after
the closing `end` of the umbrella; Lake compiled/replayed the existing
library but the umbrella rejected the misplaced import (exit 1,
9:56.18 wall, 1,973,780 KiB peak RSS). The saved umbrella was restored.
The retry inserted the imports in the initial import block and ran the
exact requested aggregate command: **Build completed successfully
(11558 jobs), exit 0, 23.82 s wall, 1,683,364 KiB peak RSS.**
All seven new module imports compiled. The temporary imports were
restored byte-for-byte; `git diff --exit-code -- dev/lean/Asymptotics.lean`
and `git diff --exit-code` passed. The placeholder scan of the new
sources found no prohibited proof placeholders.

## Coverage ledger

Status is intentionally conservative; `rate` here is the prior
conditional finite-maximizer result and is not a full closure law.

| family | regime | point | status | theorem |
|---|---|---|---|---|
| expweibull | all free | invweibull [atlas limit 4] | open | LeftEWConfine.shape_consistent; effective inverse nuisances and uniform cone expansion still open |
| expweibull | all free | power [atlas limit 5] | open | LeftPowerCompact.ew_compact, inverse_compact; global collar entry and layer argmax open |
| gengamma | all free | power [atlas limit 1] | rate | GenGammaFreePowerBulk.signed_rates_and_bulk (+); LeftGammaProfile.uniform_normalizer, conditional_gap_unique; process/closure selection open |
| gengamma | all free | pareto [atlas limit 2] | rate | GenGammaFreePowerBulk.signed_rates_and_bulk (−); LeftGammaProfile.uniform_normalizer, conditional_gap_unique; process/closure selection open |
| pgw | all free | power-transformed Gompertz [atlas limit 1] | open | PGWGompertzFaceConfine.mle_consistent; LeftPGWScore.score_centered; feasible Hessian and cone limit open |
| pgw | all free | lower-threshold conditional Weibull [atlas limit 2] | open | PowerLayerContactClearance.pgw_thin_loses (prior); full localization and argmax open |
| invburr | all free | power [atlas limit 4] | open | LeftPowerCompact.invburr_compact; global collar and layer argmax open |
| gb2 | all free | pareto [atlas limit 7] | open | LeftPowerCompact.compact_log_exclusion (reflected chart), opposite shape collars and layer argmax open |
| gb2 | all free | power [atlas limit 8] | open | LeftPowerCompact.gb2_compact; opposite shape collars and layer argmax open |
| gb2 | all free | dblpareto [atlas limit 9] | open | prior GB2DoubleParetoLayerDegenerate.n_width_L1; cubic-information process open |
| gb2 | all free | lnorm [atlas limit 6] | open | LeftGB2MomentGeometry.tangent_recovery (leading chart only); actual process and localization open |
| emg | all free | norm [atlas limit 1] | open | no new theorem; cubic expansion and global seam confinement open |
| emg | all free | translated exponential [atlas limit 2] | open | LeftEMGEdge.contact_limit; global localization and smooth edge argmax open |
| huber | all free | norm [atlas limit 2] | open | LeftHuberNormalization.normal_sqrt_bump, rare_centering; normalized tail scale and argmax open |
| huber | all free | laplace [atlas limit 3] | open | LeftHuberNormalization.laplace_sqrt_bump, rare_centering; joint window process and argmax open |

# Continuation (2026-12-06)

The continuation starts from the merged first pass. It adds complete
statistical limit experiments for both generalized-gamma layer rows and
finite-information cone limits for both the PGW Gompertz face and
the exponentiated-Weibull inverse-Weibull face. All four have
measurable closed-global-fit selection and finite-family supremum
comparisons with probability tending to one.

## Generalized gamma: power and Pareto

Both orientations are treated together. Let the observations on the log
scale be `μ − ε*d`, where `d` is iid exponential of rate `a > 0`,
and `ε = 1` for power, `ε = -1` for Pareto. The principal result is
`Asymptotics.LeftGammaJointFit.signed_closed_fit_limit`:

```lean
theorem signed_closed_fit_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1∨ε= -1) :
    ∃ m : EstimatorSequence Ω (ℝ×ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n w (hn : 0<n), w∈G n →
        IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i : Fin n, GenGamma.logDensity (μ-ε*s.obs i w) p) ''
          GenGamma.domain) (profiled hn a (fun i : Fin n ↦ s.obs i w) (m.estimate n w))) ∧
      TendstoInDistribution (fun n w ↦ (((m.estimate n w).2,endpointEstimate s m n w),
        rootNError (fun n w ↦ (m.estimate n w).1) a n w))
        atTop (fun z : Z×ℝ ↦ (globalTuple z.1,-a*z.2)) (fun _ ↦ P) jointLaw ∧
      TendstoInDistribution (fun n w ↦ hardBranch (m.estimate n w).2)
        atTop (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law
```

This is an existence and global supremum statement, not a hypothesis
that some fitted sequence is already tight. The estimator maximizes
the exact closed profiled criterion: rate A and scaled width ell =
n*a*physical width. A positive width gives a finite generalized-gamma
fit; width zero is the sharp boundary trace. Given the profile
endpoint v in the oriented coordinate, the Prentice parameters are
k = (A/a)*ell/n, Q = ε/sqrt(k), σ = sqrt(k)/A and nominal location
μ + ε*(v + ell/(n*a)*log k), for ell > 0. Reported endpoint is
scaled by n*a, as is width. The root-n rate error converges to
−a times a standard normal, independently of the boundary pair.
Consequently the bulk information in rate coordinates is 1/a².
The boundary pair is the unique Poisson-layer argmax and associated
profile endpoint, not a Gaussian information experiment.

* LeftGammaRace: exact finite profile and domination; tight width and
  bulk consistency; exponential race representation and compact/window
  argmax of the continuous Poisson profile. Its profile (up to the
  common constant) at ell>0 is first + (γ−1)ell + ell log ell
  − ell log(1+sum exp(−gap/ell)), extended at zero.
* LeftGammaClosure: explicit endpoint and bulk rate score, the physical
  width-to-endpoint transfer, inverse rate difference O_P(1/n),
  global comparison against **all** finite Q (not just the preferred
  sign), sharp branch and least upper bound using a genuine limiting
  finite path. In particular the previous confinement theorem rules
  out the opposite Q sign and all other escapes on competitive
  likelihood events.
* LeftGammaSelect: the compact search rectangle
  [a/2,2a] × [0,4n] covers competitive positive widths; the sharp
  branch is maximized by the reciprocal empirical mean adjusted to
  sample contact. The compact-selector theorem gives a measurable
  global closed fit with probability tending to one.
* LeftGammaJointRace: independent Gaussian bulk and Poisson path,
  rather than just separate marginal convergence. A split exponential
  sequence and splicing of its first floor(sqrt(n)) terms proves the
  joint law; the error in the bulk is controlled by the SLLN and the
  exact exponential-race sum identity.
* LeftGammaJointFit: the existing unique compact/global and marked
  window argmax machinery transfers that joint path law to the
  fitted boundary pair and rate, including the sharp indicator.

Thus both coverage predictions are realized in the closure chart,
with the exact joint limit and sharp-branch probability law. No
claim that every finite sample has an attained interior MLE is made.

## PGW: power-transformed Gompertz

At the standard face (b,r,h)=(1,1,0), with h=1/c, let
p=(b,log r,h), z=log r+b*y, T=exp z and H=T*logQuot(h*T).
The log-density is L=log b+z+(1−h)H+1−exp H.
The tangent cone is h≥0; normalize arbitrary b0,r0 by the affine
log-data transformation b0*y+log r0 and use the corresponding chart
(b/b0, log r−(b/b0)log r0,h).

```lean
theorem normalized_cone_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0)))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s L domain m) :
    let I := matrixInformation information_posDef
    let a := argmax (C:=tangent domain truth) isClosed_closure (zero_mem_tangent domain truth truth_mem) I
    TendstoInDistribution (rootNError (fun n w ↦ normalize b r (m.estimate n w)) truth) atTop
      (a ∘ (op information : V→V)) (fun _ ↦ P) (multivariateGaussian 0 information⁻¹)
```

LeftPGWHessian derives the feasible Hessian, including at h=0,
and proves global derivative bounds for the logarithmic quotient:
−1/2≤Q'≤0 and 0≤Q''≤2/3. On the local feasible ball the Hessian
has the integrable envelope
10(1+|y|)² exp(5 exp(1+2 max(y,0))). LeftPGWInformation and
LeftPGWMeanHessian prove that the mean feasible Hessian is minus the
positive definite score covariance. The proof is a twice-differentiated
CDF transport followed by integration by parts with vanishing tail
terms; it does not assume normalization in an ambient open chart
with negative h. The information is the covariance of the score in
the displayed normalized coordinates, explicitly defined by
`LeftPGWInformation.information`.

LeftFeasibleTaylor extends the existing feasible Hessian/LLN route
to compact convex neighborhoods relative to a domain, giving both
uniform local expansion and relative expansion needed for localization.
LeftPGWCone combines it with the existing face consistency,
score CLT and generic `Face.local_mle_limit`. All escape exclusion
comes from PGWGompertzFaceConfine.full_domain_excludes (unbounded
shape envelope, bounded-shape escape envelope, compact KL gap).
The prediction of the one-sided finite-information cone experiment is
proved. LeftPGWSelect.exists_normalized_fit and global_supremum provide
actual measurable selection and the full finite likelihood supremum,
by compact selection on a fixed feasible ball and exclusion outside it.
The h>0 approximating path makes the extension a genuine closure,
not an enlarged family with a different supremum.

## Exponentiated Weibull: inverse Weibull

LeftEWRetention proves actual full nuisance retention, not just
shape consistency. Effective inverse rate k=b log c and location
m=logScale+log(log c)/b are confined on competitive events; c≤1
is excluded. The profile block loss is n(x−1−log x) where x=cH/n;
a two-point integrable block envelope handles the small-shape
collar. Combining this with the earlier nonseam exclusion yields
closed-collar entry and the compact KL gap. Main theorem:

```lean
theorem closed_full_excludes {k m : ℝ} (hk : 0<k)
    (s : IIDSample P (ExpWeibullInverseFace.law (truth k m))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s extLog (truth k m))
      {q∈D | ε≤dist q (truth k m)} δ
```

LeftEWRetention.mle_consistent transfers this to the effective
closed estimator. The one-sided shape coordinate is t=1/log c.
LeftEWFlatCorrection gives the following pointwise uniform cubic
error, avoiding a false uniform bound on logQuot near argument −1:

```lean
theorem correction_bound {p : V} (ht : 0<p 2) (y : ℝ) :
    |extLog y p-coreLog y p|≤
      6*(p 2)^3*(exp (-phase y p)+exp (-2*phase y p)*(1+p 2*exp (-(p 2*phase y p))))
```

Here z=phase=k(y−m), w=z*expQ(t*z),
coreLog=log k+t*z−w−exp(−w). The correction is identically zero
at t=0. LeftEWExpQuotient proves expQ equals the integral of exp(xs)
over s∈[0,1], and the derivatives are its first and second moments,
bounded by exp(max(x,0)); this eliminates singular divisions in the
core derivatives. The continuation also completes this local route. LeftEWCoreHessian
derives the analytic core's gradient and Hessian. At z=k(y−m), with
A=v0*z/k−k*v1, T=A+v2*z²/2 and
U=−2v0*v1+2*z*v2*A+z³*v2²/3, differentiation of the second
transport G=U+(exp(−z)−1)T² gives the truth density times the
Hessian quadratic plus the square of the truth score. LeftEWCoreMean
proves that this derivative integrates to zero via weighted polynomial
integrability. This avoids treating the positive-t core as normalized
(the transformed coordinate has lower endpoint −1/t). LeftEWMeanHessian
then proves the full mean Hessian is minus the positive definite
information matrix, the covariance of the actual face score in
(k,m,t) coordinates.

LeftEWCoreEnvelope provides explicit integrable bounds on the entire
small feasible ball of radius min(k/2,1/k,1/16). In standardized
observation z=k(y−m), write
D=(4+2k+2/k)(1+|z|), E=exp((1+|z|)/8),
W=exp(2)(1+exp(−2z)). The Hessian envelope is 25 W E² D⁴;
the cubic correction coefficient is bounded by 6(W+W²(1+E)).
Both are integrable because the Gumbel density times a common
envelope (1+|z|)^4 exp(|z|/4)(1+exp(−4z)) is integrable.
LeftEWCone.ext_local_event absorbs the correction into the
relative empirical quadratic expansion using the LLN, rather
than assuming pointwise Taylor expansion is uniform. LeftEWCone
then proves both local expansions, the tangent halfspace t≥0,
and the cone limit by existing Face.local_mle_limit.

```lean
theorem cone_limit {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain est) :
    let I := matrixInformation (information_posDef hk m)
    let a := argmax (C:=tangent domain (truth k m)) isClosed_closure (zero_mem_tangent domain (truth k m) (truth_mem hk m)) I
    TendstoInDistribution (rootNError est.estimate (truth k m)) atTop
      (a ∘ (op (information k m) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information k m)⁻¹)
```

LeftEWSelect.exists_closed_fit proves measurable closed-global
selection; global_supremum handles **all** finite exponentiated
Weibull parameters including exponent ≤1 (excluded by finite_collar)
and approximation of the face by positive t. Native chart inversion
at t>0 is b=k*t, original log scale m−log(1/t)/(k*t),
exponent exp(1/t). The prediction is proved: information-metric
projection of a centered normal onto the halfspace, with root-n
effective rate, location and reciprocal log exponent.

## Exponentiated Weibull: power layer

The earlier missing global collar entry is now proved. The new reusable
`LeftPowerCollar.compact_margin` strengthens LeftPowerCompact's
compact Hellinger-ratio exclusion to a **positive empirical mean log
likelihood margin** at the reflected exponential truth. The fact that
full-support competitors leak strictly positive density outside the
true support is central; no cross-log integrability assumption is used.
`LeftPowerCollar.block_escape` combines a deterministic two-point
superlevel bound with the integrable log-concave pair-spike envelope,
and converts it into a uniform positive-margin probabilistic exclusion.

LeftEWPowerCollar uses this for the entire inverse-Weibull family
(including unbounded inverse rate and log location), and then
uses the actual EW small-shape trace and the block transfer to
exclude b↓0 at the power truth. For any finite B,
`bounded_shape_excludes` rules out all b≤B, including the nuisance
escapes in a fixed shape strip. The inverse-Weibull trace is separated
with a fixed positive margin, not merely pointwise.

LeftEWPowerRate.endpoint_block uses the existing existence-library
max-time bound on a distinct block to exclude b→∞ with log scale
below the block contact by a fixed amount. The stochastic block
envelope applies it to a positive-probability subset of two-point
blocks; the remaining blocks have the common spike envelope. The
strict EW bulk inequality, empirical exponential mean consistency,
and compact bulk-rate gap give:

```lean
theorem free_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε R₀ : ℝ) (hε : 0<ε) (hR₀ : 0<R₀) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ q∈chartDomain,
      (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logChartDensity (-s.obs i ω) q →
      R₀<q.1 ∧ |q.2.1|<ε ∧ |q.1*q.2.2-a|<ε
```

Here q=(b,v,c), v=log scale and A=b*c. Thus the large-shape
power collar is a conclusion, not a restriction before fitting.
LeftEWPowerTight.sharp_dominated verifies that every sharp trace
at or beyond the sample contact is attainable as a limiting
finite-path value; finite global maximizers dominate it.
Writing M=max y_i and z=b(M−v), contact_offset proves z>0,
exp(z)/2≤n*c*z and 1<n*c. The existing soft-count width tail is
then applicable, uniformly over all competitors beating the sharp
traces, without postulating entry into the collar. In particular
n/b is bounded in probability uniformly on that class, and
when n/b≤L and A≤Amax, n|M−v|≤4 Amax L².

LeftEWPowerBulk verifies the finite exponent score exactly. With
A=b*c and y_i=−d_i,

    A⁻¹ = mean(v−y_i) − sum error(exp(b(y_i−v)))/(n*b).

Since the contact correction sum is bounded in absolute value by
2*n*c*z, the inverse-rate difference from the sharp gap mean is
O_P(1/n), uniformly. The sample minimum is tight on the n-scale
by the already proved Threshold.exponential_min_limit.
The main uniformly quantified result does not hypothesize that a
finite max exists on any particular sample:

```lean
theorem uniform_rates {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ η:ℝ≥0∞,0<η → ∃ L>0,∃ C>0,∀ᶠ n in atTop,
      P {ω | ∃ q : ExpWeibull.Param,q∈chartDomain ∧ IsMaxOn (F (fun i : Fin n ↦ -s.obs i ω)) chartDomain q ∧
        (L<(n:ℝ)*q.1⁻¹ ∨ C<(n:ℝ)* |q.2.1+Threshold.sampleMin s n ω| ∨
          C < |(n:ℝ)*((q.1*q.2.2)⁻¹-Threshold.exponentialGapMean s n ω)|)}<η
```

In addition, conditional on a sequence of finite global maximizers
with probability tending to one:

```lean
theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : MaximizesInProbability s (fun d q ↦ logChartDensity (-d) q) chartDomain m) :
    TendstoInDistribution (rootNError (fun n ω ↦ bulkRate (m.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal)
```

The information for the surviving rate is 1/a². This proves a
rate result of the same status as the earlier generalized-gamma
conditional finite-maximizer rate results; it is **not** a joint
closure law. A full closure selection/optimizer theorem must handle
the positive-probability sharp branch. On the positive-width region
the limit involves the shot-noise loss
`u + error(u)`, with u=exp((endpoint−gap)/width), rather than
the purely exponential loss admitting the gamma closed profiler.
The endpoint first-order equation is implicit. I investigated
the direct reuse of the gamma first-gap uniqueness method:
the value slope in a single gap no longer algebraically determines
the width, because the soft loss is not a single exponential.
One possible route is differentiability in each individual Poisson
arrival conditioned on its neighboring arrivals; equality of every
arrival slope, together with the asymptotic exponential decay of
the loss derivative along the unbounded arrivals, would identify
both width and endpoint. That conditional differentiability,
uniform process transfer, and global closure selection have not
been checked. Thus the row is upgraded only to `rate`.

## Remaining layer/singular rows

No theorem closing the following rows is claimed. The new general
compact margin and two-block escape theorem can be used at the
reflected exponential truth, but a deterministic finite-block
superlevel bound must still be proved in the relevant free-shape
coordinates; normalization of the individual densities alone is
not enough.

* **Inverse Burr power:** the exact softplus layer and contact
  lower-width exclusion from the earlier report remain valid.
  The EW upper-width comparison uses a loss lower bound proportional
  to exp(z) for every z. This is false for softplus at positive z
  tending to infinity, so substituting it for the EW loss would
  invalidate the proof. For a shifted contact, the concavity bound
  log(1+e^z t) ≥ t log(1+e^z), 0≤t≤1, gives only the
  soft count bound with coefficient z/log(1+e^z), tending to
  one. It does not give the strict uniform coefficient needed
  by the existing 5/6 lower-count grid. A two-sided count/integral
  argument or another fixed strict margin is needed, in addition
  to global collar entry and the implicit two-variable argmax.
* **GB2 Pareto/power:** the opposite beta shape is free; fixed-shape
  Poisson test convergence does not handle either the zero or
  infinity collar. Need uniform bounds on the moving contact
  displacement, competition with the gamma and double-small-shape
  traces, and selection over that entire compactification.
* **PGW lower-threshold conditional Weibull:** the thin-loss
  deterministic comparison uses the actual nonexponential
  conditional Weibull hazard; the reflected exponential soft-count
  theorem is not directly applicable. Need global collar entry,
  upper-width tightness and the marked process at the true lower
  threshold. The full-support PGW Gompertz argument proved here
  does not imply this support-changing result.
* **GB2 double Pareto:** fixed opposing rates and kink have
  degenerate n-width likelihood increments in L1. Need the
  cubic-information scaling after second/third-order normalizer
  cancellations, triangular-array Gaussian width process, joint
  nuisance localization and argmax. The earlier theorem is not
  a nonexistence verdict or an incompatibility of the family.
* **GB2 lognormal:** the first-pass tangent recovery identifies the
  leading moment geometry; it is not the closed cone nor a uniform
  likelihood expansion along multi-path shape divergence. Need the
  full skewness/excess-kurtosis chart inversion and global
  localization, then the appropriate projected limit or a
  correction of the cone prediction.
* **EMG normal:** the first identifiable skewness is cubic, but
  neither the uniform expansion in the cubic direction nor global
  all-free seam confinement and argmax have been proved.
  The translated-exponential edge still needs global localization
  and the actual smooth-contact optimizer process. The two regimes
  cannot be conflated by simply assuming a finite Fisher matrix.
* **Huber normal and Laplace:** prior normalized contact estimates
  give local scales but not the normalized triangular-array
  process. Need control of the unbounded normal-tail log bump,
  the joint rare-tail likelihood experiment, and shrinking-window
  process with nonsmooth nuisance for Laplace. The candidate rates
  remain predictions. These last two were not newly formalized
  during this continuation.

The unresolved rows are mathematical obligations, not failures of
the build, and not proof-level assumptions presented as completed
theorems. This continuation does not close the entire card.

## Principal finite-information selection statements

**`Asymptotics.LeftEWSelect.closed_fit_limit`**

```lean
theorem closed_fit_limit {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) :
    ∃ est : EstimatorSequence Ω V, MaximizesInProbability s extLog domain est ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω,ω∈G n →
        IsLUB ((sampleLogLikelihood s ExpWeibull.logChartDensity n ω) '' WeibullClan.chartDomain)
          (sampleLogLikelihood s extLog n ω (est.estimate n ω))) ∧
      (let I := Face.matrixInformation (information_posDef hk m)
       let b := Face.argmax (C:=Face.tangent domain (truth k m)) isClosed_closure
          (Face.zero_mem_tangent domain (truth k m) (truth_mem hk m)) I
       TendstoInDistribution (rootNError est.estimate (truth k m)) atTop
          (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (information k m) : V→V))
          (fun _ ↦ P) (multivariateGaussian 0 (information k m)⁻¹))
```

**`Asymptotics.LeftPGWSelect.closed_fit_limit`**

```lean
theorem closed_fit_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (PGWGompertzFaceConfine.law (b,r,0))) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s L domain m ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n ω,ω∈G n →
        IsLUB ((sampleLogLikelihood s PGW.logChartDensity n ω) '' WeibullClan.chartDomain)
          (sampleLogLikelihood s L n ω (m.estimate n ω))) ∧
      (let I := matrixInformation information_posDef
       let a := argmax (C:=tangent domain truth) isClosed_closure (zero_mem_tangent domain truth truth_mem) I
       TendstoInDistribution (rootNError (fun n w ↦ normalize b r (m.estimate n w)) truth) atTop
          (a ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) information : V→V))
          (fun _ ↦ P) (multivariateGaussian 0 information⁻¹))
```

## Continuation verification

All 25 new modules (8,010 source lines) were checked using the
specified single-process Lean command. The following are successful
individual checks, wall seconds and peak resident KiB, with the final
rerun for extended modules or a subsequent verification rerun.
Warnings about style, deprecated names and unused simp arguments
are not proof errors.

| Module | wall s | RSS KiB |
|---|---:|---:|
| LeftGammaRace | 7.61 | 2060092 |
| LeftGammaClosure | 4.78 | 2033248 |
| LeftGammaSelect | 5.50 | 1994668 |
| LeftGammaJointRace | 4.71 | 2003844 |
| LeftGammaJointFit | 4.89 | 2011556 |
| LeftEWRetention | 12.07 | 1914558 |
| LeftEWFlatCorrection | 3.33 | 1851684 |
| LeftEWExpQuotient | 2.41 | 1841288 |
| LeftEWCoreHessian | 5.61 | 1927244 |
| LeftEWCoreMean | 3.11 | 1916560 |
| LeftEWCoreEnvelope | 9.27 | 2040856 |
| LeftEWMeanHessian | 4.03 | 1920012 |
| LeftEWCone | 6.98 | 1928152 |
| LeftEWSelect | 3.78 | 1873292 |
| LeftPGWHessian | 18.34 | 1987420 |
| LeftPGWInformation | 30.03 | 2062844 |
| LeftPGWMeanHessian | 4.76 | 1932296 |
| LeftFeasibleTaylor | 5.94 | 1868384 |
| LeftPGWCone | 9.30 | 1930060 |
| LeftPGWSelect | 3.67 | 1879880 |
| LeftPowerCollar | 3.67 | 1879928 |
| LeftEWPowerCollar | 3.33 | 1944432 |
| LeftEWPowerRate | 11.26 | 1987656 |
| LeftEWPowerTight | 3.17 | 2012588 |
| LeftEWPowerBulk | 3.22 | 2042388 |

The final aggregate validation temporarily imported all 25 new
modules in the import block of Asymptotics.lean and ran the requested
Lake build via /tmp/umvl-cpu/run, nice -n 10, LEAN_NUM_THREADS=1.

**Build completed successfully (11628 jobs), exit 0, wall 19.63 s,
peak RSS 1,690,420 KiB.** All temporary imports were removed
byte-for-byte. `git diff --exit-code -- dev/lean/Asymptotics.lean`
passed. Source scan found no prohibited placeholders in the new
Lean files. The principal `#print axioms` results, including
signed_closed_fit_limit, both closed_fit_limit theorems,
uniform_rates and bulk_limit, report only
`propext`, `Classical.choice`, and `Quot.sound`.
No commit, board or coverage edit, cache update, vendored or
existence-library edit, or C++/R/JS build was performed.

## Continuation coverage ledger

Literal point names from coverage.csv; status is the evidence
produced by the cumulative work, not an edit to the CSV.
`lean` is a full limit with a global measurable closure fit and
finite-family supremum comparison. `rate` is uniform finite
maximizer rate control and conditional surviving-coordinate limit,
not a closure selection law.

| family | regime | point | status | theorem |
|---|---|---|---|---|
| gengamma | all free | power [atlas limit 1] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=1) |
| gengamma | all free | pareto [atlas limit 2] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=−1) |
| expweibull | all free | invweibull [atlas limit 4] | lean | LeftEWSelect.closed_fit_limit; LeftEWCone.cone_limit |
| pgw | all free | power-transformed Gompertz [atlas limit 1] | lean | LeftPGWSelect.closed_fit_limit; LeftPGWCone.normalized_cone_limit |
| expweibull | all free | power [atlas limit 5] | rate | LeftEWPowerRate.free_competitors_near; LeftEWPowerTight.uniform_width; LeftEWPowerBulk.uniform_rates, bulk_limit; full closure argmax open |
| invburr | all free | power [atlas limit 4] | open | LeftPowerCompact.invburr_compact; global collar and two-sided width count/argmax open |
| gb2 | all free | pareto [atlas limit 7] | open | LeftPowerCompact.compact_log_exclusion (reflected chart); opposing shape collars and layer argmax open |
| gb2 | all free | power [atlas limit 8] | open | LeftPowerCompact.gb2_compact; opposing shape collars and layer argmax open |
| pgw | all free | lower-threshold conditional Weibull [atlas limit 2] | open | PowerLayerContactClearance.pgw_thin_loses; global localization and nonexponential process/argmax open |
| gb2 | all free | dblpareto [atlas limit 9] | open | GB2DoubleParetoLayerDegenerate.n_width_L1; cubic-information process open |
| gb2 | all free | lnorm [atlas limit 6] | open | LeftGB2MomentGeometry.tangent_recovery; full cone recovery/localization open |
| emg | all free | norm [atlas limit 1] | open | cubic expansion, seam confinement and argmax open |
| emg | all free | translated exponential [atlas limit 2] | open | LeftEMGEdge.contact_limit; global localization and smooth edge argmax open |
| huber | all free | norm [atlas limit 2] | open | LeftHuberNormalization.normal_sqrt_bump, rare_centering; normalized rare-tail process open |
| huber | all free | laplace [atlas limit 3] | open | LeftHuberNormalization.laplace_sqrt_bump, rare_centering; joint shrinking-window process open |

**Totals: 4 lean, 1 rate, 10 open; 15 rows.** All four named
priority rows are fully closed. No incompatible or nonexistence
verdict has been substituted for an unproved limit. The remaining
rows do not have a completed Lean limit theorem, and the entire
card remains mathematically incomplete.
