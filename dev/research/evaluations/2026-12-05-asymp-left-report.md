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

## Continuation 2 (2026-12-06): nonlinear power-layer closure

### Exponentiated Weibull, power truth — closed

For upper-endpoint power truth of effective exponent $a>0$, use reflected
log observations $-d$, where $d\sim\mathrm{Exp}(a)$. Write the finite EW
chart $(b,v,c)$, effective rate $A=bc$, contact $M=\max_i(-d_i)$,
and scaled width/offset $\ell=na/b$, $z=b(M-v)$. The actual finite gain
at a fixed rate $A$ over its sharp contact trace is

$$
 r\ell z-K(e^z)-\sum_i K(e^{z-g_{ni}/\ell})
 +\frac{r\ell}{n}\left[E(e^z)+\sum_i E(e^{z-g_{ni}/\ell})\right],
 \qquad r=A/a,
$$

where $E(u)=\log((1-e^{-u})/u)$ and
$K(u)=u+E(u)=\log((e^u-1)/u)$ for $u>0$. The sums exclude the
first contact, which is written separately. The limit criterion is

$$
 G(\ell,z)=\ell z-K(e^z)-\sum_{i\ge0}K(e^{z-g_i/\ell}),
 \qquad \ell>0,
 \quad g_i=\sum_{j=1}^{i+1}X_j,
$$

where the $X_j$ are iid unit-rate exponential interarrivals.
The sharp point $(0,0)$ has gain exactly zero and is a separate
branch of the compact selection space. The earliest mark $X_0$
is kept separately. The EW kernel is not a gamma or softplus kernel.

The previous global collar and width tightness exclude the inverse
Weibull, small shape, other scale paths and unbounded scaled widths.
The new finite compact selector, compared to the exact sharp trace,
is globally maximizing with probability tending to one; it has a
measurable sharp sentinel when the supremum is not attained in the
finite domain. The rate difference from the sharp fit is $O_P(n^{-1})$.

The shared nonlinear heat-sum bounds
`LeftLayerRace.transformed_uniform` and
`LeftLayerJoint.transformed_splice_vanishes` use any continuous
kernel with a linear absolute bound on nonnegative inputs.
The exact exponential race law, gamma independent-prefix/bulk
splice, and compact uniform convergence prove a marked path law
with independent standard Gaussian bulk. The fitted-rate substitution
is uniform on the whole window, not an unchecked pointwise plug-in.

**Uniqueness.** Vary one arrival while preserving the sum of its two
adjacent exponential spacings. The conditioned upper envelope
(including the sharp trace) is monotone and differentiable almost
everywhere. Active branches therefore have equal arrival slopes
$e^{z-g/\ell}K'(e^{z-g/\ell})/\ell$. At every positive branch
this slope is strictly positive, ruling out a tie with the sharp
branch. Since $K'(0+)=1/2>0$, equality at successive unbounded
arrivals identifies both width and displacement. The measurable
slope event, exponential pair law, Lebesgue shear, Fubini and
countable intersection give the almost-sure statement
(`LeftEWLayerCondition.ae_active_unique`).
No uniqueness hypothesis remains.

For global localization, a linear arrival envelope gives
$1+\sum_i e^{-g_i/\ell}\ge3\ell/4$ eventually; $K(u)>u/2$
makes every sufficiently large width lose strictly. Every positive
nonnegative competitor has $\ell>1$, $0<z\le4\ell$.
Compact windows eventually agree with the unique global argmax.
The estimator transfer follows the gamma route using exact
finite window maximization, measurable fallback selection, two
encoded marks, `RateupArgmax.compact_argmax_limit` and
`RateupMarkedArgmax.window_transfer`.

Actual theorem in `LeftEWLayerReported`:

```lean
theorem closed_fit_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω ExpWeibull.Param,
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (reported a m) atTop (target a)
        (fun _ ↦ P) LeftLayerJoint.jointLaw
```

Here `reported` is $(((na/b,nc),na v),\sqrt n(A-a))$ with zero
width/shape at the sharp sentinel. The limiting tuple is
$(((\ell_*,\ell_*),-X_0-\ell_*z_*),-aZ)$, where $Z$ is standard
normal independent of the entire Poisson experiment. The bulk
information is $1/a^2$. `reported_limit` also holds for any
asymptotically global closed fit. This closes the EW power row.

### Inverse Burr, power truth — closed

By the exact reciprocal/log transformation, the reflected data
$d$ have exponential rate $a$ and the finite Burr chart $(k,b,v)$
has effective rate $A=kb$. The physical inverse-Burr log endpoint
is the negative of $v$. Its finite gain over the same-rate sharp
trace at the first log-distance $M$ is

$$
 nA(v-M)-(1+k)\sum_j\log(1+\exp(b(v-d_j))).
$$

The width/offset chart is $\ell=na/b$, $z=b(v-M)$.
The limiting criterion is the same form as EW with the different
kernel $K(u)=\log(1+u)$ and no leading beta normalization.
The sharp point is zero. The small finite coefficient correction is
$-(r\ell/n)$ times the same softplus sum.

Actual global collar: `LeftInvBurrCollar.preliminary_collars`
obtains two deterministic rectangles from separated positive-probability
windows. In the low-shape chart it controls $kb$ and $v$, in the
high-shape chart $b$ and $v-\log k/b$.
`LeftInvBurrStable.unbounded_power_collar` extends the second
chart through $1/k=0$ using the Binet log quotient (the Weibull escape),
then strictly excludes that compactified chart and the bounded-$b$
part of the low-shape chart by a missing-mass square-root contrast.
`LeftInvBurrRate.free_competitors_near` excludes incorrect
bulk rate/location, giving uniform global collar entry. The exact
contact comparison enforces $nk>1$ and $z>0$.
`LeftInvBurrWidth.uniform_width` applies the two-statistic Burr
width exclusion (geometric-grid count and heat bounds);
`LeftInvBurrOffset.uniform_coords` adds a near-edge count to bound
the contact displacement. All are uniform over global competitors.
`LeftInvBurrSelect.exists_closed_fit` constructs the global finite-or-sharp
selector and `LeftInvBurrBulk.rate_diff_tight` proves the $O_P(n^{-1})$
bulk difference from the sharp exponential fit.

The common `LeftLayerKernel.LayerKernel` now supplies loss,
finite correction and slope for the EW and Burr instances:
continuity, linear bounds, nonnegative loss, positive slope at
zero and at positive inputs, and the exact derivative are all proved.
The same marked path limit, arrival-perturbation uniqueness,
compact argmax and global transfer apply. The Burr Poisson
localization is not imported from EW: the near-one heat bound and
large-width count bound together beat the contact gain, first for
bounded offset and then for large offset. At bounded widths, a fixed
finite prefix of arrivals bounds the offset.
See `LeftInvBurrPoisson.localized_ae`, `LeftLayerGlobal.global_unique_ae`,
`LeftLayerFit.global_joint_of`, and `LeftInvBurrJoint.fitJoint_limit`.

Actual statement in `LeftInvBurrReported`:

```lean
theorem closed_fit_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω Chart,
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (reported a m) atTop (target a)
        (fun _ ↦ P) LeftLayerJoint.jointLaw
```

The reported tuple is $(((na/b,nk),-na v),\sqrt n(A-a))$, with
zero width/shape at the sharp sentinel. Its limit is
$(((\ell_*,\ell_*),-X_0-\ell_*z_*),-aZ)$ for the *Burr* kernel
argmax. The original endpoint is recovered by exponentiation plus
the reciprocal transformation; the bulk information is $a^{-2}$.
This is a global closed fit theorem, not a held GB2 shape slice.
The corresponding `reported_limit` covers any such asymptotically
global fit. This closes the inverse-Burr power row.

### GB2 one-sided power and Pareto — competing closure branch

The free opposite beta shape invalidates simply applying the
one-fixed-kernel theorem to these two rows. A new checked
`LeftGB2PowerCompetingFace.finite_competing_trace` proves a finite
competitor in a distinct collar: for $n\ge4$, effective left rate
$A>0$, a unique upper contact $M$, and all other observations at
most $M-D/n$ with $D>8/A$, the two-small-shape path
$b=1/w$, $p=Aw$, $q=(nA/2)w$, $v=M-D/n$ beats the one-sided
sharp likelihood at the same $A$, eventually as $w\downarrow0$.
The strict inequality follows from the exact two-sided trace:
its gain is
$-n\log(1+2/n)+(nA-(A+nA/2))D/n>0$.

Thus the zero-width boundary cannot consist only of the single
one-sided sharp trace, even on the relevant $1/n$ endpoint scale.
Reflection exchanges the two beta shapes and gives the analogous
Pareto branch. The needed additional compactification must retain
right-tail rate on the $n$ scale, the shape-to-zero double-Pareto
branch and the shifted gamma-like branch at the opposite shape
infinity. This is a checked obstruction to reuse of the fixed-kernel
argmax theorem, not an all-free limit or a nonexistence theorem.
Both rows remain open.

The obstruction also occurs on a nonvanishing probability event under
power truth, not just on a hand-picked data vector. The sorted
exponential-race law and positivity of all race increments give
`LeftGB2CompetingProbability.sample_isolated` with lower bound
$e^{-9}$ at a gap of $9/(na)$. More strongly, the consistency of the
sharp exponential rate is enough to replace the true rate by the
sharp fitted rate: `LeftGB2CompetingProbability.sharp_fitted_competition`
proves, for all sufficiently large sample sizes, probability at least
$e^{-17}/2$ that a finite GB2 along the two-small-shape direction
strictly beats the one-sided sharp fit at its optimized rate.
It uses the event with top gap $17/(na)$ and fitted rate exceeding
$a/2$.

```lean
theorem sharp_fitted_competition (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ᶠ n : ℕ in atTop,
      ENNReal.ofReal (exp (-17)/2)≤P {w | ∃ j : Fin n,
        (∀ i : Fin n, -s.obs i w≤ -s.obs j w) ∧
        ∃ b p q : ℝ, 0<b ∧ 0<p ∧ 0<q ∧
          LeftGB2PowerCompetingFace.sharp (fun i : Fin n ↦ -s.obs i w)
            (Threshold.exponentialShape s n w) (-s.obs j w) <
            ∑ i : Fin n,GB2LogLaw.logDensity
              (-s.obs j w-(17/a)/(n:ℝ)) b p q (-s.obs i w)}
```

This does not compare the competing trace with every smooth
one-sided fit. It proves a non-negligible competitor to the sharp
branch and explains why the fixed-kernel two-branch transfer alone
is insufficient to control all GB2 paths.

### PGW lower-threshold conditional Weibull — closed

Use log distances $d\ge0$ at true endpoint zero, with density
$a\exp(ad+1-e^{ad})$. The exact hazard transform
$H_a(d)=(e^{ad}-1)/a$ maps this law to $\mathrm{Exp}(a)$
(`LeftPGWThresholdHazard.hazard_law`); the log distances are
not exponential themselves.

Global entry is now proved. `LeftPGWThresholdTruth` gives a
missing-mass square-root likelihood comparison, with the half-root
envelope integrable under the true conditional Weibull density.
`LeftPGWThresholdCollar.bounded_shape_loses` excludes all bounded
powers including their closed Gompertz chart: a positive-probability
window supplies a likelihood level at a point in a bounded interval,
the old closed-chart point bound gives the compact box, and
strict missing-mass separation excludes the box.
`LeftPGWThresholdLarge.location_upper` uses two separated windows
and the exact PGW softplus ratio to prevent large powers with an
inward distant endpoint; the quadratic hazard penalty then
bounds the effective exponent and negative location.
`LeftPGWThresholdSeparation.free_competitors_near` uses the
retained-side bulk upper envelope and an explicit hazard-tail
integral for the shifted sharp law. This proves $b\to\infty$,
$bc\to a$ and $v\to0$ uniformly over truth-competitive finite fits.

The actual finite gain is bounded by
$D_n(v-M)-\sum_j\log(1+e^{b(v-d_j)})$ for $v>M$, where
$D_n=A\sum_j(e^{A(d_j-M)}-1)$ and $A=bc$.
The hazard drift bound follows from dominated convergence and
the LLN, with mean $a$ per observation at truth.
`LeftPGWThresholdLocal.contact_width_lower` proves $b<D_n$
for competitive finite fits. The exact hazard transformation
dominates the near-edge distances by exponential ones, hence
the same geometric-grid count and heat estimates give
`LeftPGWThresholdWidth.uniform_width` and
`LeftPGWThresholdOffset.uniform_coords`. The compact finite
and sharp selectors with proof of global supremacy are in
`LeftPGWThresholdSelect.exists_closed_fit`.

The effective exponent has the actual score
$s_a(d)=a^{-1}+d(1-e^{ad})$. Centering, square integrability and
the information identity are proved:
$$ I_a=E[s_a(d)^2]=a^{-2}+E[d^2 e^{ad}]>0. $$
See `LeftPGWThresholdScore.info_identity`. The finite score
at the fitted $A$ is exactly the sharp score evaluated at
$\log(1+e^{b(d-v)})/b$, a substitute differing from $d$ by at
most $|v|+1/b$. Uniform first and second derivative envelopes
give the fitted-rate score linearization and actual Gaussian
bulk limit, rather than merely a sharp-submodel limit.

Actual theorem in `LeftPGWThresholdLinear`:

```lean
theorem exists_closed_bulk_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop id
        (fun _ ↦ P) (gaussianReal 0 ((info a)⁻¹).toNNReal) ∧
      BoundedInProbability P (fun n w ↦ (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹))
```

Remaining: the true PGW likelihood differs from the softplus
kernel by a nonlinear hazard-loss increment. Its uniform
positive-width-window expansion requires controlling the
weighted shot noise and empirical hazard derivatives. The
exponential race must be pulled back through the nonlinear hazard
map, and the actual Gaussian bulk score (not the exponential
mean score) jointly coupled to the Poisson process.
The generic Burr-kernel uniqueness/compact selectors apply
to the candidate limiting criterion once these process comparisons
are established. Those were the remaining obligations at the rate-only checkpoint; they are discharged in the following subsection.

#### PGW process comparison follow-through

The remaining process proof is now considerably narrower. The exact hazard
score is
`LeftPGWThresholdHazardScore.hScore_eq`, with the Lipschitz estimate
`hScore_lipschitz` growing only linearly in the hazard coordinates.
The shorter prefix of length floor(fourth-root(n)) still captures the
Poisson edge; its effect on the nonlinear normalized score vanishes
almost surely by the strong law and a finite bound on all ordered
arrival shifts (`LeftLayerRaceScoreBound.score_splice_ae`). The
permutation-symmetric order-statistic transfer then gives the joint
limit of the hazard-mark window process, first mark and **actual**
normalized PGW score (`LeftPGWThresholdRaceJoint.sample_joint_limit`).
The Gaussian is independent of the limiting exponential race.

`LeftPGWThresholdHeat.heatSum_expectation` proves a uniform expectation
bound for raw heat sums: for every fixed R>0, the expectation of
sum exp(-na*d_i/R) is at most R. Hence `heatSum_tight`.
The hazard versus raw contact heat and softplus differences are
bounded by an explicit constant times this heat sum divided by n
(`LeftPGWThresholdHeatCompare.softplus_compare`). More importantly,
`LeftPGWThresholdWindowError.gain_error` compares the actual PGW gain
uniformly over each positive-width window with the Burr-kernel
hazard-mark criterion, with only the following remainder terms:
the error in the empirical drift divided by na, the tight raw heat sum
divided by n, and the empirical exp(2ad) sum divided by n².
`LeftPGWThresholdDriftError.drift_error` bounds the drift error by
the LLN error at the true hazard rate and explicit first-moment
envelopes times the effective-rate and endpoint errors. These are
deterministic inequalities for the actual likelihood, not asserted
uniform convergence hypotheses.

The remaining transfer is now complete: `LeftPGWThresholdMomentEvent.moment_event`
supplies the empirical moment bounds, and
`LeftPGWThresholdProcess.path_compare` proves the difference of the
actual fitted-rate path and the hazard-mark Burr path tends to zero in
measure in the continuous-map norm. The actual joint window process
and marked compact argmax are in `LeftPGWThresholdJoint.window_joint`.
The deterministic inverse chart and comparison at the fitted rate are
`LeftPGWThresholdArgmax.actual_value` and `fit_max`. The width/contact
bounds and positive clearance put every finite fit in a common window
with probability tending to one in the iterated radius limit;
`LeftPGWThresholdJoint.fitJoint_limit` applies the existing
`LeftLayerFit.global_joint_of` and Burr Poisson localization and
uniqueness. There is no assumed optimizer or unproved uniform
expansion in this transfer. The first hazard mark differs from the
raw first mark by O_P(1/n) in rescaled coordinates, by
`LeftPGWThresholdReported.hazard_mark_error`; the bulk-score
linearization transfers the actual fitted rate.

**Closed theorem** (supersedes the rate-only result above):

```lean
theorem LeftPGWThresholdReported.closed_fit_limit
    (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (reported a m) atTop (target a)
        (fun _ ↦ P) LeftLayerJoint.jointLaw
```

The reported coordinates are
`(((na/b, nc), na*v), sqrt(n)*(A-a))` (shape and width zero on the
sharp branch, A=bc on the finite branch and the surviving rate on
the sharp branch). The limiting vector is
`(((ell*,ell*), X0+ell*z*), Z/sqrt(I_a))`, with
`(ell*,z*)` the unique global maximizer of the Burr-kernel Poisson
layer, including the separate sharp point (0,0), and X0 the first
unit-exponential arrival. The standard normal Z is independent of
the entire race. This establishes the all-free conditional
Weibull row.

### GB2 double Pareto — checked cubic variance, not full experiment

The fixed-nuisance likelihood is the exact sharp double-Pareto log
density plus the gamma normalizer correction and minus the bump
$(A+B)w\log(1+\exp(-|y-v|/w))$; here $A=bp$, $B=bq$,
$w=1/b$. The old `GB2DoubleParetoLayerDegenerate.n_width_L1` shows
that the $1/n$ endpoint-layer experiment is degenerate in this
two-sided slice. The new `LeftGB2DoubleParetoMoment.moment_scaling`
uses an exact change of variables at standardized kink zero and the
normalized double-Pareto density. For $J(t)=\log(1+e^{-|t|})$ and
$D=AB/(A+B)$, the kth raw moment of $wJ(y/w)$ is
$w^{k+1}D\int J(t)^k e^{-w(A(-t)_++Bt_+)}dt$.
The domination is $J(t)^k\le e^{-|t|}$ for $k\ge1$; the limiting
integral is finite and strictly positive. In particular the mean
has order $w^2$ and the centered squared size order $w^3$.

Checked statement:

```lean
theorem scaled_cubic_variance {A B : ℝ} (hA : 0<A) (hB : 0<B) :
    Tendsto (fun w : ℝ ↦
      ((∫ y,exp (limitLog A B 0 y)*(w*residual 0 w y)^2)-
        (∫ y,exp (limitLog A B 0 y)*(w*residual 0 w y))^2)/w^3)
      (𝓝[>] 0) (𝓝 ((A*B/(A+B))*(∫ t,kernel t^2)))
```

This identifies the cubic variance scale of the actual random term
(the factor $(A+B)^2$ is fixed). The normalizer must cancel the
order-$w^2$ mean to third order; at the candidate $n^{-1/3}$
width the cancellation cannot be replaced by the old first-order
gamma-remainder lemma. No likelihood-process convergence, joint
moving-kink/nuisance localization, or maximizer limit has been proved.
The all-free double-Pareto row remains open; it is not an endpoint
Poisson law with $n$-width.

### GB2 lognormal — leading chart inverse and candidate information

The previous leading moment geometry has positive inverse beta
shapes $u,v$, skew coordinate $s=(v-u)/\sqrt{u+v}$ and leading
excess $k=(u+v+3s^2)/2$. The new checked
`LeftGB2LeadingRates.inverse_rates` gives the inversion rates, including
the different symmetric and asymmetric orders:

```lean
theorem inverse_rates (u v N : ℕ→ℝ) (hN : ∀ n,0<N n)
    (hNt : Tendsto N atTop atTop)
    (hu : ∀ n,0<u n) (hv : ∀ n,0<v n) {s k : ℝ}
    (hs : Tendsto (fun n ↦ N n*skew (u n) (v n)) atTop (𝓝 s))
    (hk : Tendsto (fun n ↦ N n*excess (u n) (v n)) atTop (𝓝 k)) :
    Tendsto (fun n ↦ N n*(u n+v n)) atTop (𝓝 (2*k)) ∧
    Tendsto (fun n ↦ N n*sqrt (N n)*(v n-u n)) atTop (𝓝 (s*sqrt (2*k)))
```

Thus with $N=\sqrt n$ in the interior of the candidate halfspace,
the sum is of order $n^{-1/2}$ and the signed difference of order
$n^{-3/4}$. On the zero-excess boundary those particular scaled
quantities vanish; this does not identify the faster individual
rates. The candidate normal score covariance in mean, relative
variance, skew and excess coordinates is diagonal
$1,1/2,1/6,1/24$, checked by Hermite polynomial projection in
`LeftGB2LeadingRates.projection_second`.
This is still only the **leading** chart. The two exact gamma ratios
at diverging beta shapes, their asymmetrical cancellation, and the
global confinement from the actual GB2 likelihood at normal truth
are not yet bridged by Binet or a dominated uniform cone quadratic
expansion. The row remains open; no exact cumulant-chart or
individual-coefficient MLE limit is claimed.

### EMG normal — candidate information

Using the centered mean, relative variance and standardized
exponential mean cubed coordinates, the candidate projection is
$mH_1+vH_2/2+tH_3/3$. The previous NIG normal polynomial identity
gives actual Gaussian moments for this polynomial:

```lean
theorem LeftEMGNormalInformation.projection_second (m v t : ℝ) :
    (∫ x,(projection m v t x)^2 ∂gaussianReal 0 1)=m^2+v^2/2+2*t^2/3
```

Centering and square integrability are checked separately. This
confirms the candidate information and orthogonality, not the
identification of the actual EMG log-density with that cubic tangent.
The obstacle is the uniform third-order expansion through
$\lambda=\infty$ in the variance-matched chart: the ordinary EMG
local Hessian envelope is for a compact interior parameter box and
does not dominate that expansion. In addition the normal trace is a
zero KL gap, so the regular block Wald result cannot supply global
seam entry. No $n^{1/6}$ MLE rate or cone limit proved. Row open.

### EMG translated exponential — exact conditional profile

The earlier `LeftEMGEdge.edge_split` and `contact_limit` give the
Gaussian-CDF edge, not a softplus loss. The new
`LeftEMGEdgeProfile.exact_profile` identifies an exact scalar profile
in shifted standardized location $t=(\mu-m)/w+A w$ at fixed width
$w>0$ and rate $A>0$. The varying part is
$nAw t+\sum_i\log\Phi((y_i-m)/w-t)$. The derivative is
$nAw-\sum_i R((y_i-m)/w-t)$, where $R=\phi/\Phi$ is strictly antitone.
The clearance sum is continuous, strictly increasing from zero to
infinity. Consequently `emg_location_max` proves existence and
uniqueness of the **actual** location maximum for each positive
width and rate; this is not an assumed profiling operation:

```lean
theorem emg_location_max {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {a w : ℝ} (ha : 0<a) (hw : 0<w) (m : ℝ) :
    ∃ t,IsMaxOn (fun t ↦ ∑ i,logDensity (y i)
      (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1)) univ t ∧
      ∀ u,IsMaxOn (fun t ↦ ∑ i,logDensity (y i)
        (LeftEMGEdge.edgeParam m a (w*(t-a*w)) w 1)) univ u → u=t
```

The EW/Burr shared uniqueness route needs a strictly positive
derivative of its heat kernel at zero. The EMG CDF loss in heat
coordinates is $-\log\Phi(-\log u)$ and has a superflat positive-tail
decay, so that argument cannot be imported unchanged. The translated
exponential collar must still exclude distant normal and collapse
paths, prove width/contact tightness and prove a separate edge-process
uniqueness and closure transfer. Conditional profiling above removes
one deterministic optimization obstacle, but the row is open.

### Huber endpoints — exact local constants, not MLE limits

Normal: the positive-tail quadratic bump squared integral has exact
leading constant (before Gaussian density normalization and the
$1/4$ squared log-bump factor):
`LeftHuberTailConstant.scaled_tail_limit` proves
$\epsilon^5 e^{\epsilon^2/2}\int_0^\infty
 t^4e^{-(\epsilon+t)^2/2}dt\to24$.
The corresponding unweighted tail count is not finite on this
candidate information scale. The new
`LeftHuberTailCount.growing_count` checks:

```lean
theorem growing_count (c : ℕ→ℝ) (hc : Tendsto c atTop atTop)
    {r : ℝ} (hr : 0<r)
    (hscale : Tendsto (fun n : ℕ ↦
      (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*tailMass (c n)) atTop atTop
```

Here tailMass is the unnormalized one-sided Gaussian tail integral.
The scale has diverging expected count, by a factor of order
$c^4$, not a finite-intensity Poisson extremes experiment. This
narrows the required triangular process to growing occupancy. It
does not prove that the global MLE lies on that scale, nor its
limiting law. Need the normalized quadratic log-likelihood drift,
moving-tail functional limit (including its correlation over cutoffs),
nuisance orthogonalization and global optimizer localization.

Laplace: with effective scale $\sigma/\epsilon$ and width
$a=\epsilon^2$, the half-window weighted squared log bump has exact
limit $1/40$ after division by $a^3$, and the squared unnormalized
square-root decrement has limit $1/160$ on the positive half.
Both are checked, with uniform finite-$a$ bounds, in
`LeftHuberLaplaceConstant.weighted_scaled_limit` and
`decrement_scaled_limit`; the earlier
`LeftHuberNormalization.rare_centering` bounds the effect of
centering. Neither constant is an all-free Hellinger or MLE result.
The actual normalization, overlapping shrinking-window Gaussian
process, location nonsmoothness on that window, and nuisance/shape
argmax remain to be transferred from the already-proved endpoint
consistency. Both Huber rows remain open.

### Checks and resource use

73 new Lean modules were checked in this continuation; no existing
Lean source was retained as modified. The principal theorem checks
below were timed sequentially using the allowed CPU reservation,
nice level and LEAN_NUM_THREADS=1. These are fresh `lake env lean`
checks with existing dependency artifacts; the times do not include
the earlier exploratory iterations or dependency builds.

| Module | Elapsed | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| LeftEWLayerReported | 0:02.91 | 2019444 | 0 |
| LeftInvBurrReported | 0:03.17 | 2016224 | 0 |
| LeftPGWThresholdReported | 0:03.00 | 2025068 | 0 |
| LeftGB2PowerCompetingFace | 0:03.29 | 2009100 | 0 |
| LeftGB2CompetingProbability | 0:02.79 | 2024020 | 0 |
| LeftGB2DoubleParetoMoment | 0:02.96 | 1871280 | 0 |
| LeftGB2LeadingRates | 0:02.53 | 1822208 | 0 |
| LeftEMGNormalInformation | 0:02.96 | 1806012 | 0 |
| LeftEMGEdgeProfile | 0:02.96 | 1835968 | 0 |
| LeftHuberTailCount | 0:02.58 | 1826688 | 0 |
| LeftHuberLaplaceConstant | 0:02.63 | 1831816 | 0 |


Final aggregate check, with all 73 new modules temporarily imported
from `Asymptotics.lean`:

```
/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
Build completed successfully (11980 jobs).
elapsed=0:09.89 maxRSS=1698516 KiB exit=0
```

The aggregate run is incremental (all previously checked dependency
artifacts remained available). The temporary umbrella imports were
then removed and `git diff --exit-code -- dev/lean/Asymptotics.lean`
returned zero. Across the principal checks, the largest reported
peak RSS was 2,025,068 KiB. The new declarations' printed axiom
dependencies contain only propext, Classical.choice and Quot.sound;
no sorryAx, native_decide, unproved axiom, or admit in the final
modules. The full successful aggregate build log contains no errors
or sorryAx. The remaining warnings are linter/style warnings.

### Continuation 2 ledger (all 15 original coverage points)

Status `lean` here is reserved for a checked actual global closure-fit
limit, not a conditional theorem assuming the missing localization or
a fixed-nuisance slice. The four pre-existing closed rows are retained.

| family | regime | point | status | theorem |
|---|---|---|---|---|
| gb2 | all free | lnorm [atlas limit 6] | open | LeftGB2LeadingRates.inverse_rates; projection_second (leading chart, exact GB2 cusp expansion and localization open) |
| gb2 | all free | pareto [atlas limit 7] | open | LeftGB2CompetingProbability.sharp_fitted_competition (reflected chart; competing branch not localized) |
| gb2 | all free | power [atlas limit 8] | open | LeftGB2CompetingProbability.sharp_fitted_competition (opposite tail shape/branch selection open) |
| gb2 | all free | dblpareto [atlas limit 9] | open | LeftGB2DoubleParetoMoment.scaled_cubic_variance (fixed nuisance; cubic drift and global process open) |
| gengamma | all free | power [atlas limit 1] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=1) |
| gengamma | all free | pareto [atlas limit 2] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=−1) |
| expweibull | all free | invweibull [atlas limit 4] | lean | LeftEWSelect.closed_fit_limit; LeftEWCone.cone_limit |
| expweibull | all free | power [atlas limit 5] | lean | LeftEWLayerReported.closed_fit_limit |
| pgw | all free | power-transformed Gompertz [atlas limit 1] | lean | LeftPGWSelect.closed_fit_limit; LeftPGWCone.normalized_cone_limit |
| pgw | all free | lower-threshold conditional Weibull [atlas limit 2] | lean | LeftPGWThresholdReported.closed_fit_limit |
| invburr | all free | power [atlas limit 4] | lean | LeftInvBurrReported.closed_fit_limit |
| emg | all free | norm [atlas limit 1] | open | LeftEMGNormalInformation.projection_second (candidate cubic information; seam theorem open) |
| emg | all free | translated exponential [atlas limit 2] | open | LeftEMGEdgeProfile.emg_location_max (fixed width/rate; all-free edge and collar open) |
| huber | all free | norm [atlas limit 2] | open | LeftHuberTailConstant.scaled_tail_limit; LeftHuberTailCount.growing_count (fixed-nuisance moving-tail scale) |
| huber | all free | laplace [atlas limit 3] | open | LeftHuberLaplaceConstant.decrement_scaled_limit (half-window constant; full process open) |

Three new rows closed in Continuation 2, seven of the original fifteen
now closed across the three passes. Eight open rows are not counted as
closed merely because a local shape calculation or a conditional
optimizer has been formalized. No coverage, board or commits changed.

## Continuation 3 (2026-12-06)

This pass treats the competing GB2 face as a real competitor, rather
than assuming that the sharp fit is the global limit. It also develops
the actual normalized likelihood experiments at the other remaining
seams. Below, a local experiment is not counted as an all-free closure
fit theorem unless the global localization and estimator transfer are
proved.

### GB2: power and Pareto

In the oriented log chart let the true outer exponential rate be A,
the layer width be ell = n A/b, the second beta shape q, and z the
contact displacement in units of 1/b. The reflected chart handles
Pareto. There is a continuum of competing experiments sharing the
same exponential-spacing race, not just a comparison of independent
sharp and smooth statistics. The exact finite gain at fixed A is

    ell z + n C(ell/n,q) - (ell/n+q) sum log(1+exp(z-gap_i/ell)).

The common compact coordinates are (ell,D,T) with D=ell/q and
T=ell(z+log(1+q)). At positive limiting L,D the gain is

    L (z + psi(q) - psi(1)) - q sum log(1+exp(z-gap_i/L)),
    q=L/D, z=T/L-log(1+q).

At D=0, L>0, it is the generalized-gamma experiment
L(T/L+EulerGamma)-exp(T/L) sum exp(-gap_i/L).
At L=0,D>0, the double-Pareto experiment is
T-D-S(T)/D, with S(T) the total positive hinge excess including the
contact observation. At L=D=0 admissible T<=0 has gain T. The
exponential spacing race is common to all of these formulas.
The joint law of three actual finite likelihood probes was checked
in LeftGB2ProbeLaw.sample_probe_limit. The kink profile is uniquely
optimized in its opposite rate when S(T)>0; a first gap exceeding
4 gives strictly positive kink gain at an appropriate displacement.
Thus the competing branch cannot simply be discarded.

The full bounded-chart moving-sequence assertion is
(LeftGB2CompactExperiment.finite_coordinates):

```lean
theorem finite_coordinates {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {L D t : ℝ} (hL : 0≤L) (hD : 0≤D)
    (h : 0<L∨0<D)
    (he : Tendsto ell atTop (𝓝 L))
    (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t))
    (he0 : ∀ᶠ n in atTop,0<ell n)
    (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n))
      atTop (𝓝 (localGain x L D t))
```

The sharp corner has an upper bound for every moving sequence,
including divergent q, and diverges to minus infinity for positive
limiting T (LeftGB2SharpCorner); recovery for every admissible finite
point is LeftGB2SharpRecovery.recover. The moving middle, gamma and
kink lemmas use summable exponential-gap envelopes or the finite
positive-hinge window, as appropriate. Normalizer limits cover
joint sample-size and q-boundary movement. Consequently:

```lean
theorem convergent_selection {x : ℕ→ℝ} (hx : ∀ i,0<x i)
    (hg : (headTail x).1∈goodTail)
    (ell q T err : ℕ→ℝ) {L D t : ℝ}
    (he0 : ∀ᶠ n in atTop,0<ell n)
    (hq0 : ∀ᶠ n in atTop,0<q n)
    (he : Tendsto ell atTop (𝓝 L))
    (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t))
    (herr : Tendsto err atTop (𝓝 0))
    (hmax : ∀ᶠ n in atTop,∀ l>0,∀ q'>0,∀ t',
      adjRace n x l t' q'≤adjRace n x (ell n) (T n) (q n)+err n) :
    admissible L D t ∧
      Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n))
        atTop (𝓝 (localGain x L D t)) ∧
      ∀ l d t',admissible l d t' →
        localGain x l d t'≤localGain x L D t
```

This is LeftGB2CompactSelection.convergent_selection. It makes
no uniqueness assumption and covers the entire finite local
closure, but its convergence and fixed-bulk hypotheses are
essential. The precise obstruction for the all-free power/Pareto
rows is a uniform global collar bound forcing (ell,D,T) tight
for *all* near-global competitors as the bulk rate varies.
Without it the bounded-chart theorem cannot be used as the law
of the actual global closure fit. Even after compactness, a
unique maximizing selection or explicit tie mechanism is needed.
The prior positive-probability obstruction to a sharp-only law
therefore remains in force.

### GB2: double Pareto

The exact normalized bump at fixed kink and limiting outer rates
A,B is -(A+B) w log(1+exp(-|y|/w)) plus the normalization
correction. The limiting information is
(A+B)^2 AB/(A+B) times the integral on the real line of
log(1+exp(-|z|)) squared. LeftSmallBumpDrift.cubic_drift
proves the normalized cubic drift using the small bounded bump
and its second moment; LeftGB2DoubleParetoDrift.actual_drift
instantiates it for the actual normalizer, not a surrogate.
The exponential envelope controls the integral after scaling.
The fixed-nuisance local theorem is:

```lean
theorem likelihood_ratio_limit {A B : ℝ} (hA : 0<A) (hB : 0<B)
    (w : ℕ→ℝ) (hw : ∀ n,0<w n)
    (hw0 : Tendsto w atTop (𝓝 0))
    {r : ℝ} (hr : 0<r)
    (hwr : Tendsto (fun n : ℕ ↦ (n:ℝ)*(w n)^3) atTop (𝓝 r))
    (sample : IIDSample P (law A B)) :
    TendstoInDistribution
      (fun n ω ↦ ∑ i∈Finset.range n,contrast A B (w n) (sample.obs i ω))
      atTop (fun z : ℝ ↦ z-r*information A B/2) (fun _ ↦ P)
      (gaussianReal 0 (r*information A B).toNNReal)
```

(LeftGB2DoubleParetoExperiment.) The cubic rate is an actual
likelihood-ratio experiment. The precise missing all-free step is
uniform confinement of width together with both rates and the moving
kink, followed by the joint width process rather than a single
likelihood ratio. A univariate CLT at a predetermined width does
not give the maximizing width.

### GB2: lognormal

LeftGB2ModeJets proves exact derivatives at the mode. In log
coordinates with ratio r=p/(p+q), precision b^2 pq/(p+q), the
normalized third and fourth log-density jets are
s=b(2r-1), k=b^2(6r(1-r)-1). Their exact image is k>-s^2;
b^2=2k+3s^2. The tangent half-space k>=0 is both necessary
and sufficient (including k=0, where a second-order correction
to the chart is needed):

```lean
theorem tangent_recovery (s k : ℝ) (hk : 0≤k) :
    ∃ a r : ℕ→ℝ, (∀ n,0<a n ∧ r n∈Ioo (0:ℝ) 1) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*skewJet (a n) (r n)) atTop (𝓝 s) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*kurtJet (a n) (r n)) atTop (𝓝 k) ∧
      Tendsto a atTop (𝓝 0)
```

The existing leading information calculation is consistent with
this exact chart image. It does not control the normalization
constant or likelihood on observations far from the mode.
The precise obstruction is the uniform normalized log-density
quadratic expansion in this curved chart, including the
symmetric cusp k=0; derivative jets alone do not prove it.
The prior escape list remains applicable.

### EMG: normal

The actual cubic score has now been derived from the exact EMG
normalizer/Mills ratio, rather than merely from moments.
Matched means and variances use mu=-t, sigma=sqrt(1-t^2),
lambda=1/t, at standardized normal truth. The exact mgf and
log-mgf cubic term are in LeftEMGNormalMgf; LeftEMGNormalCubic
checks the pointwise cubic score. Refined Mills integration gives
a remainder through inverse eighth powers
(LeftEMGMillsRefined, LeftEMGMillsHighOrder); the polynomial
algebra is checked in LeftEMGHighPolynomial. The all-real-x
bound below uses the inner expansion for |tx|<=1/4 and a rough
global log-density bound off that region. Thus an integrable
polynomial envelope, rather than a pointwise nonuniform
formal expansion, is available.

```lean
theorem uniform_expansion : ∃ C>0,∀ t : ℝ,0<t → t≤1/16 → ∀ x : ℝ,
    |logDensity x (matched t)-truthLog x-series t x|
      ≤C*t^7*(1+|x|)^13
```

(LeftEMGGlobalExpansion.) Here series is t^3 p3 + t^4 p4
+ t^5 p5 + t^6 p6, with p3=x^3/3-x,
p4=x^4/4-3x^2/2+3/4, p5=x^5/5-2x^3+3x and
p6=x^6/6-3x^4+19x^2/2-10/3. The standardized information
in mean, relative variance and t^3 coordinates is
diag(1,1/2,2/3), by LeftEMGNormalInformation.projection_second.
The exponential-mean parameter therefore has the expected
cubic scale, not a regular root-n scale.

Global separation is also checked for actual interior EMG
competitors via paired observations and the compactified
three-coordinate escape classification. The normal seam is
the unique unseparated point; wrong normal, finite EMG,
translated exponential and zero-density escapes are treated
by the envelope lemmas in LeftEMGNormalConfine.
The quantified conclusion is:

```lean
theorem collar_entry (sample : IIDSample P lawN)
    (m : EstimatorSequence Ω Parameter)
    (hfit : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈domain ∧
      (∑ i∈Finset.range n,truthLog (sample.obs i w))≤
        ∑ i∈Finset.range n,logDensity (sample.obs i w) (m.estimate n w))})
      atTop (𝓝 0))
    {U : Set (Fin 3→EReal)} (hU : IsOpen U) (h0 : normalPoint∈U) :
    Tendsto (fun n ↦ P {w | compactify (m.estimate n w)∉U})
      atTop (𝓝 0)
```

The remaining mathematical step is the joint nuisance/shape
empirical expansion and the rate bound for all competitive
fits in this collar: after putting y=(x-m)/s, the terms
t^3 p3(y), t^4 p4(y), t^5 p5(y) and t^6 p6(y) must be
controlled simultaneously over moving m,s,t. In particular
the centered t^4 and t^5 empirical coefficients cannot be
bounded merely by the absolute envelope without destroying
the cubic rate. The existing checked matched expansion is
not yet a global all-free cone estimator theorem.

### EMG: translated exponential

LeftEMGEdgeRace gives the actual finite sample log-likelihood
split, with fixed outer rate and normalized contact t and
width ell. The loss -log Phi is bounded by an exponential
envelope on every lower-bounded argument interval. The
infinite exponential-spacing race is therefore summable.

```lean
theorem race_limit {x : ℕ→ℝ} (hx : ∀ j,0<x j)
    (hg : (headTail x).1∈goodTail) {ell : ℝ} (hell : 0<ell) (t : ℝ) :
    Tendsto (fun n ↦ raceCriterion n x ell t)
      atTop (𝓝 (criterion x ell t))
```

The criterion is t-loss(-t/ell)-sum loss((gap-t)/ell).
With the previous unique location profile this identifies
the fixed-width/contact process, not the maximizing width.
The precise obstruction is global collar entry and uniform
width tightness with a free rate under exponential truth
(including contact recovery at ell=0). The fixed-nuisance
race alone does not rule out remote competitors.

### Huber: normal

The tail decrement bump is (|z|-c)_+^2/2. Actual Gaussian
weighted integrals, including the exponential tilt needed
for normalization, satisfy
c^(2k+1) exp(c^2/2) E[bump^k exp(d bump)]
-> 2(2k)!/(sqrt(2 pi) 2^k), for d<=1 and k>0
(LeftHuberNormalMoments.normal_moment_limit). The envelope
after y=c(|z|-c) is an exponential times a fixed power.
LeftRareBumpCLT.centered_limit supplies the triangular-array
Lyapunov CLT without a uniform pointwise bound.
LeftHuberNormalExperiment proves the exact normalizer,
drift, and actual fixed-nuisance likelihood ratio:

```lean
theorem likelihood_ratio_limit (c : ℕ→ℝ) (hc0 : ∀ n,0<c n)
    (hc : Tendsto c atTop atTop)
    {r : ℝ} (hr : 0<r)
    (hscale : Tendsto (fun n : ℕ ↦
      (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r))
    (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (fun n ω ↦ ∑ j∈Finset.range n,
      (bump (c n) (sample.obs j ω)-log (normalizer (c n)/sqrt (2*π))))
      atTop (fun z : ℝ ↦ z-info r/2) (fun _ ↦ P)
      (gaussianReal 0 (info r).toNNReal)
```

Here info r=12 r/sqrt(2 pi). The normalized contrast is
Gaussian, not a bounded-intensity Poisson count; the expected
number of relevant tail observations diverges on this scale.
The precise missing step is a uniform stochastic cutoff
localization across the continuum of rare-tail windows,
jointly with nuisance fitting. A fixed cutoff LR cannot
identify a global maximizing cutoff.

### Huber: Laplace

At effective width a=epsilon^2, the true Laplace density is
1/2 at the contact. The nonnegative quadratic bump has support
|x|<=a. LeftHuberLaplaceMoments.moment_limit proves the
moments E bump^k/a^(k+1) -> 1/(2^k(2k+1)), so the exact
normalized logLR at n a^3->r has mean -r/40 and variance
r/20 (LeftHuberLaplaceExperiment.likelihood_ratio_limit).
The original-parameter identity is checked by original_contrast.
The covariance of overlapping windows is not the covariance of
independent probes. LeftHuberLaplaceFDD.finite_projection proves:

```lean
theorem finite_projection (w : ℕ→ℝ) (hw : ∀ n,0<w n)
    (hw0 : Tendsto w atTop (𝓝 0))
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*(w n)^3) atTop (𝓝 1))
    (s a : ι→ℝ) (hs : ∀ i,0<s i) {I : ℝ} (hI : 0<I)
    (hIC : I=∑ i,∑ j,a i*a j*cov (s i) (s j))
    (sample : IIDSample P law) :
    TendstoInDistribution (fun n ω ↦ ∑ j,a j*(
      ∑ i∈Finset.range n,contrast (w n*s j) (sample.obs i ω)))
      atTop (fun z : ℝ ↦ z-(∑ j,a j*cov (s j) (s j))/2)
      (fun _ ↦ P) (gaussianReal 0 I.toNNReal)
```

The finite-dimensional projections use covariance
1/2 integral of the product of the two scaled bumps, diagonal
s^3/20. The compact width process still needs tightness and
a global localization/rate result with the nonsmooth moving
location nuisance. Endpoint consistency is already available
but does not supply this quantitative localization.

### Checks and resource use

34 new modules. Final aggregate validation with the new modules
temporarily imported from the umbrella:

```
timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
Build completed successfully (12308 jobs).
elapsed=0:39.22 maxRSS=1799780 KiB exit=0
```

This is an incremental aggregate build, not a fresh Mathlib build.
The umbrella was restored and git diff --exit-code returned zero.
The new principal theorems have explicit printed axiom checks;
the aggregate log contains no errors or sorryAx.

### Continuation 3 ledger (all 15 original coverage points)

| family | regime | point | status | theorem |
|---|---|---|---|---|
| gb2 | all free | lnorm [atlas limit 6] | open | LeftGB2ModeJets.tangent_recovery (exact chart; uniform normalized cusp expansion open) |
| gb2 | all free | pareto [atlas limit 7] | open | LeftGB2CompactSelection.convergent_selection (reflected fixed-bulk full finite closure; global tightness open) |
| gb2 | all free | power [atlas limit 8] | open | LeftGB2CompactSelection.convergent_selection (fixed-bulk full finite closure; global tightness open) |
| gb2 | all free | dblpareto [atlas limit 9] | open | LeftGB2DoubleParetoExperiment.likelihood_ratio_limit (actual fixed-nuisance cubic likelihood experiment) |
| gengamma | all free | power [atlas limit 1] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=1) |
| gengamma | all free | pareto [atlas limit 2] | lean | LeftGammaJointFit.signed_closed_fit_limit (ε=−1) |
| expweibull | all free | invweibull [atlas limit 4] | lean | LeftEWSelect.closed_fit_limit; LeftEWCone.cone_limit |
| expweibull | all free | power [atlas limit 5] | lean | LeftEWLayerReported.closed_fit_limit |
| pgw | all free | power-transformed Gompertz [atlas limit 1] | lean | LeftPGWSelect.closed_fit_limit; LeftPGWCone.normalized_cone_limit |
| pgw | all free | lower-threshold conditional Weibull [atlas limit 2] | lean | LeftPGWThresholdReported.closed_fit_limit |
| invburr | all free | power [atlas limit 4] | lean | LeftInvBurrReported.closed_fit_limit |
| emg | all free | norm [atlas limit 1] | open | LeftEMGGlobalExpansion.uniform_expansion; LeftEMGNormalConfine.collar_entry (joint empirical expansion and rate open) |
| emg | all free | translated exponential [atlas limit 2] | open | LeftEMGEdgeRace.race_limit (global collar and width tightness open) |
| huber | all free | norm [atlas limit 2] | open | LeftHuberNormalExperiment.likelihood_ratio_limit (actual normalized rare-tail LR; global process open) |
| huber | all free | laplace [atlas limit 3] | open | LeftHuberLaplaceFDD.finite_projection (correlated normalized window probes; tightness and nuisance localization open) |

Seven of the original fifteen rows remain fully closed. This pass
does not count a bounded-chart variational theorem, a fixed-nuisance
experiment, or a uniform matched-nuisance expansion as an all-free
closure theorem. No commits, board edits or coverage edits.
