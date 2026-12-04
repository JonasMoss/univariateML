# TASK-664 — skewed and heavy-tailed regular asymptotics

2026-12-04 · `codex/asymp-heavy` · uncommitted working-copy report

## Result and scope

One new module, `dev/lean/Asymptotics/Families/Ged.lean`, proves **unconditional
all-free GED confinement and consistency**, including consistency of
measurable near-maximizers in the reported mean, SD and shape coordinates.
It also proves a score-shape linear independence lemma. It does **not** prove
the all-free root-$n$ limit. No conditional MLE-limit theorem is presented as
an unconditional family theorem.

The full GED regular-stratum target encounters a local-route mismatch:
`LocalLikelihood` requires twice differentiable observation sections with a
continuous Hessian throughout a ball, whereas a moving GED cusp need not have a
second location derivative. The fallback in `Chaining/Local.lean` requires a
fourth-moment Lipschitz bound on a *point-normalized* remainder which also fails
on a portion of the requested stratum (see below). This is an obstruction to
these particular hypotheses, not a counterexample to the asserted Gaussian
limit. The existing shell machinery is a possible route around it, but
requires further family-specific proofs.

Following the requested serial ordering, the remaining families have not been
formalized in this worktree. None of the eleven all-free regular coverage rows
is closed as an asymptotic-normality result. All declarations retained in the new
module are fully proved; there are no placeholders or new axioms.

## GED

### Domain, law and coordinate fidelity

Kernel coordinates are $(m,b,v)$, $b>0,v\ge1$; the fitted shape lower bound
is essential. The unrestricted model $v>0$ has unbounded likelihood
(`UnivariateML.TwoPieceGED.unrestricted_unbounded`). The population law is
Lebesgue measure with density $\exp(\ell)$, where

$$
\ell(x;m,b,v)=-\log(2b\Gamma(1+1/v))-(|x-m|/b)^v.
$$

The fitted domain is **closed in the shape direction**, not the open stratum
$v>1$. The new confinement and compact comparison keep the lower boundary
in the competitor set. They also apply when the truth itself is at shape one
(consistency only).

`finLogLikelihood_eq` is the exact bridge to
`UnivariateML.TwoPieceGED.kernelLogLik`. The existing
`kernelLogLik_eq` is reused in `reported_finLogLikelihood_eq` to identify
the reported likelihood with `UnivariateML.Ged.logLik`. The coordinate maps
are mutually inverse and continuous, with

$$
g(v)=\sqrt{\Gamma(3/v)/\Gamma(1/v)},\qquad
\operatorname{report}(m,b,v)=(m,bg(v),v).
$$

The factor is continuously extended off-domain using $v\mapsto\max(1,v)$;
this makes the chart and report globally measurable without changing the fit
domain or its likelihood.

`integral_kernel_moment`, `integral_standardized_kernel_moment`,
`integral_density`, and `law_isProbabilityMeasure` establish normalization
from the positive-half-line gamma integral and reflection, not by assuming
a probability law. The absolute standardized moments are proved for every
$q>-1$:

$$
E_{m,b,v}|(X-m)/b|^q=\Gamma((q+1)/v)/\Gamma(1/v).
$$

### Theorems proved (statements copied)

All statements are in `Asymptotics.Ged`, where `Parameter` is
`ℝ × ℝ × ℝ` and `domain` is `{p | 0 < p.2.1 ∧ 1 ≤ p.2.2}`.

```lean
theorem reported_finLogLikelihood_eq {p : Parameter} (hp : p ∈ domain) (x : Fin n → ℝ) :
    finLogLikelihood reportedLogDensity x p =
      UnivariateML.Ged.logLik p.2.2 x (p.1,p.2.1)

theorem integral_abs_standardized_rpow {p : Parameter} (hp : p ∈ domain)
    {q : ℝ} (hq : -1 < q) :
    (∫ x, (|x-p.1|/p.2.1)^q ∂law p) =
      Gamma ((q+1)/p.2.2) / Gamma (1/p.2.2)

theorem confines_at_truth {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0 : ℝ), Excludes P (meanGap sample logDensity p) (domain \ K) δ

theorem reported_confines {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (reportedLaw p)) :
    ∃ K : Set Parameter, IsCompact K ∧ K ⊆ domain ∧
      ∃ δ > (0 : ℝ), Excludes P (meanGap sample reportedLogDensity p) (domain \ K) δ

theorem consistent_near_maximizers {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p

theorem consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p

theorem consistent_reported_near_maximizers {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (reportedLaw p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample reportedLogDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p

theorem score_shapes_independent {v a b c k : ℝ} (hv : 1 < v)
    (h : ∀ z : ℝ, a * ((if z < 0 then (-1:ℝ) else 1) * |z|^(v-1)) +
      b * |z|^v + c * (|z|^v*log |z|) = k) :
    a = 0 ∧ b = 0 ∧ c = 0
```

### Escape cover and population gap

Let $c>0$ be the minimum of $\Gamma(t)$ on $1\le t\le2$.
The normalizer is bounded below by $c$ simultaneously over **all fitted
shapes**; $\rho^v\ge\rho-1$ for $\rho\ge0, v\ge1$.
The following bounds are uniform, including along combined escaping paths:

| Region | Log-likelihood envelope | Formal statement |
|---|---|---|
| $b\ge B$, no restriction on $m,v$ | $-\log(2cB)$ per observation | `excludes_large_width` |
| $b\le B$, no restriction on $m,v$ | $-2\log(c\lvert x-y\rvert/2)-\lvert x-y\rvert/(2B)$ per pair $x\ne y$ | `small_width_pair_envelope`, `excludes_small_width` |
| $a\le b\le B,\ \lvert m\rvert\ge M$ | $-\log(2ca)+1-(M-\lvert x\rvert)/B$ | `location_envelope`, `excludes_large_location` |
| $a\le b\le B,\ \lvert m\rvert\le M,\ v\ge V$ | $-\log(2ca)-2^V 1_{\{\lvert x\rvert\ge M+2B\}}$ | `large_shape_tail_envelope`, `excludes_large_shape` |

The small-width region uses the disjoint-block exclusion theorem with block
size two. The log-distance integrability is proved: the negative log spike
is integrable against Lebesgue measure (supported on $[-1,1]$), and the GED
density is bounded, giving a uniform bound on its translated inner integral
in the product law. Positive log-distance is dominated by absolute distance.
The pair has distinct observations almost surely and strictly positive
expected distance. The other regions use one-observation exclusion.
Truth log likelihood and absolute observation are integrable, and every tail
event in the last row has positive probability. All of these facts are
discharged in `confines_at_truth`.

The union cover yields a compact rectangle in the kernel chart and its
compact image in the reported chart; in both cases the exclusion is over the
whole all-free fitted domain minus that compact set. The exclusion event has
an asymptotically positive uniform likelihood margin, not just pointwise
escape convergence. No condition on truth-law moments is left in
`reported_confines`.

The strict compact population gap is proved using the inequality
$\log r\le r-1$ with strictness at $r\ne1$, density normalization and
identifiability. Identifiability first recovers the unique density peak
(location), then recovers the distance at which the log density drops by one
(kernel width), then evaluates at twice that distance to identify shape.
Cross-log-density integrability follows from the absolute moments and a
polynomial residual bound. Local compact Wald upper envelopes are constants
because every point with positive width has a neighborhood with width bounded
away from zero. The near-maximizer consistency theorem uses the resulting
compact exclusion and vanishing mean-likelihood slack.

### Local route and information

In kernel coordinates, the analytic score at an interior shape $v>1$, with
$z=(x-m)/b$, is

$$
S_m=\frac{v}{b}\operatorname{sgn}(z)|z|^{v-1},\quad
S_b=\frac{-1+v|z|^v}{b},\quad
S_v=\frac{\psi(1+1/v)}{v^2}-|z|^v\log|z|.
$$

These are mathematical formulas, not yet a Lean gradient identity. The
Lean theorem `score_shapes_independent` proves the core linear independence
modulo constants by evaluating at $0,1,-1,2$. The sign implementation there
is $1$ at zero, which does not affect the product because $v>1$.
Continuity and the strictly positive observation density would upgrade an
almost-everywhere constant relation to an everywhere constant relation.

In reported coordinates $(m,s,v)$, $s=bg(v)$, the information would be

$$
I_{\rm rep}=D^T\operatorname{Cov}(S)D,\qquad
D=\begin{pmatrix}
1&0&0\\
0&1/g&-s g'/g^2\\
0&0&1
\end{pmatrix}.
$$

The transformation is exact for the likelihood and consistency, but the
differentiation, centering, covariance identity, inverse information and
CLT are not proved as Lean declarations.

**Specific obstruction to the prescribed local hypotheses.** For $1<v<2$
the second location derivative at $x=m$ does not exist. Even at $v=2$,
every joint open ball contains shapes below two. This rules out the specified
pointwise `LocalLikelihood` fields on those balls. Merely excluding the single
observation value at the truth does not help for a moving cusp: a ball of
locations includes $m=x$ for a positive-measure interval of observations.

Nor is the point-normalized L4-Lipschitz remainder in
`Chaining.C1LocalLikelihood` available throughout this stratum. For a location
increment $h>0$, standardize to true $m=0,b=1$. Its forced remainder
on the one-dimensional subpath is

$$
R_h(x)=\frac{-|x-h|^v+|x|^v-hv\operatorname{sgn}(x)|x|^{v-1}}{h},
\qquad R_0(x)=0.
$$

For $0\le x\le \eta h$ with fixed sufficiently small $\eta>0$, this
has magnitude bounded below by a positive constant times $h^{v-1}$, since
the corresponding rescaled function is continuous at $x/h=0$ and equals
$-1$ there. The GED density is positive in this interval, so
$E|R_h|^4\gtrsim h^{4v-3}$. The field `lip_remainder` would require this
to be at most a constant times $h^4$, impossible for $1<v<7/4$.
The estimate is analytic here, not a Lean counterexample.

The related existing `Chaining/Shell.lean` shell-scaled score-envelope route
does not require that point-normalized Lipschitz field and is the natural
candidate for the full GED stratum. Its needed population quadratic
expansion, centered score moments, radius-dependent fourth moment bound and
information identity still have to be discharged. Shapes $v>2$ could
instead use the ordinary Hessian route; that subregion alone would not
close the requested row.

The root-$n$ assertion for *near* maximizers also needs a precise convention
on slack: vanishing **mean** slack suffices for consistency, but not for
root-$n$ efficiency (an $n^{-1/4}$ perturbation can have vanishing mean
loss). The library's `MaximizesInProbability` is exact maximization with
probability tending to one; an approximately maximizing efficiency theorem
would ordinarily need $o_P(1)$ total likelihood loss.

## Remaining families

No new Lean theorem for the following rows was produced. The escape list
is the dossier/atlas inventory, **not a claim that an asymptotic envelope
was proved**. For each, the reported-coordinate information identity and
the local CLT remain unformalized in this job.

| Family, point (all free, regular) | Escape inventory / route still to establish |
|---|---|
| sged, interior (regular stratum) | Uniform shape face, two half-GED faces, width/location escape and scale collapse. Reuse GED kernel bounds on each side; moving cusp requires a different local argument. The existing fourth-moment chaining dimension condition $d<4$ also does not cover the four-dimensional model. |
| std, interior | Ordinary-scale collapse, normal face, two-degree-of-freedom ordinary-scale face as SD diverges, scale/location escape. Need t envelopes for nonnormal truth, plus differentiable ordinary-scale-to-SD transfer. |
| sstd, interior | Two-piece normal face, half-t and half-normal faces, two-piece t2 face, skew/width escape and collapse. Need joint two-piece block estimates; moving join defeats everywhere continuous Hessian, and four-dimensional fourth-moment chaining is unavailable as written. |
| st, interior | Skew-normal face, both half-t and half-normal faces, width/location escape, scale collapse. Need joint t-type and CDF-slant envelopes; local derivatives and score rank for finite degrees of freedom. |
| lst, interior | Normal face, scale collapse and location/scale escape (df fitted lower bound one). Reuse t clan ordinary-scale model; existing normal-face theorem is not an interior-t-truth theorem. |
| sn, interior (regular stratum) | Both reflected/ordinary half-normal faces and scale/location escape. Existing `Confine/SkewNormal.lean` is at the normal truth, not all nonsymmetric interior truths; its competitive confinement proof needs to be generalized, then regular information away from alpha zero. |
| snorm, interior | Half-normal faces and scale/location escape, moving second derivative join; use a.e.-join-aware local route or shell argument. |
| slash, interior | Point-mass collapse (half-tie), location/scale escape; needs block envelope and regular two-coordinate likelihood proof. |
| huber, interior | Scale collapse; normal face; Laplace face with $\sigma/\epsilon$ fixed; location/scale escape. Moving two-sided joins require a local argument not relying on everywhere continuous Hessian. |
| tlambda, interior (regular stratum) | Scale collapse, moving support as positive shape varies, location/scale and shape escape; must retain support constraints and distinguish the regular portion from the nonregular endpoint and alias strata. |

The imposed order prevents treating a later, easier family as a substitute
for the unfinished GED full-stratum theorem. These rows are not represented
by dummy hypotheses or a placeholder module.

## Coverage ledger

Closed all-free regular MLE-limit rows: **none**. GED consistency component
is proved but the coverage status must not be upgraded to `lean` for the
root-$n$ limit. All eleven regular rows named above remain open. Existing
face/singular rows were not changed. No CSV, existence-library, board, or
other tracked pre-existing file was changed permanently.

## Validation

Individual iterative checks used the required wrapper and
`LEAN_NUM_THREADS=1`. The final individual check of the complete new module
exited zero: 4.95 s elapsed, peak RSS 1,818,268 KiB as measured by
`/usr/bin/time -v` (wrapper/process peak, not system-wide memory). Earlier
individual checks varied because of workstation CPU contention (roughly
5–76 s wall time, about 1.7–1.8 GiB RSS); intermediate failures were corrected.
The initial baseline Asymptotics build had to build missing Asymptotics
oleans in the worktree; it was interrupted once the confinement dependencies
were available so iteration could proceed. No Mathlib rebuild or cache
fetch was requested.

Final integrated build: see final validation entry below.

## Appendix — unproved pieces, not declarations

- GED: local full-stratum quadratic population expansion, shell score
  envelopes, derivative identification, centered score moments, covariance
  identity and invertibility as a map, score CLT, local-to-reported
  differentiable limit transfer and the final efficient MLE limit.
- An approximately maximizing efficiency statement with the required
  stronger total-likelihood slack, as opposed to the consistency-only
  mean-likelihood condition.
- The remaining ten families: all family-specific consistency and local
  hypotheses described in the table.

## Final integrated validation

The first integration attempt appended the temporary import after the module
body, so the root parser rejected it. This was corrected by placing the
temporary import among the root's header imports.

Final command (with a 1200-second timeout):

```sh
/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

Result: **Build completed successfully (8802 jobs).** Exit status 0,
11.03 s elapsed, peak RSS 1,644,180 KiB. The new GED module was imported
in this build. The temporary import was removed afterwards; the command
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero. No commit or
board mutation was performed.

# Continuation — smooth-family sweep

The continuation retains the GED consistency work. Following the revised
scope, the moving-cusp strata of GED and SGED at shape at most two are
deferred to a shell-route job. The full-stratum route obstruction described
above is deliberate scope exclusion now, not an obstruction to the
shape-greater-than-two subregion. The latter still needs family-specific
density derivative bounds, score centering, information identity and local
limit assembly.

For Student t, the new `Asymptotics/Families/StudentCommon.lean` changes the
normal-face machinery from a normal truth to arbitrary **finite-variance
Student truth**. The chart is (location, log ordinary scale, inverse df).
The closed competitor chart includes the normal seam at inverse df zero
and Cauchy at inverse df one. In this larger domain, the new theorems
`compact_exclusion_at_truth` and `consistent_near` have no assumed
family-specific confinement or population separation hypotheses.
Consequently finite-variance truths in both std and lst can use this
consistency component, even though std's fitted subset has df greater than
two. No restriction on the competitor location or scale is implicit.

The law is the normalized exp-log-density law; its normalization reuses
`Face.StudentT.density_integral`, and finite second moments follow from
the same Student-kernel integral with exponent decreased by one.
The cross-log-density envelope against the entire compactified shape
interval is quadratic, integrable at these truths. Strict population
separation uses the density ratio inequality and identifiability of the
observation score rational function; thus it rejects the normal and
finite lower-df faces as well as distinct interior points.

## Verified outcome of the continuation

Two full **interior regular** coverage rows now have unconditional family
theorems for both the library's `MaximizesInProbability` convention (an exact
global maximizer with probability tending to one) and the stronger
near-maximizer scope described below. The fitting sets in
both theorems are the entire respective all-free reported domain, including
the df=1 restriction for lst. The concentration and compact separation
lemmas additionally handle mean-likelihood slack tending to zero in
probability. The additional `StudentNear.lean` results prove the root-N theorem for
approximate maximizers whose total likelihood loss is o_P(1).

### std (mean, SD, nu): full interior result

`StudentCommon.lean`, `StudentRegular.lean`, `StudentReported.lean`.
The internal parameter is q=(mu, eta, tau), eta=log ordinary scale and
tau=1/nu. Report map R(q)=(mu, exp(eta)/sqrt(1-2 tau),1/tau).
The compactified competitor domain is 0<=tau<=1, larger than the actual
std domain 0<tau<1/2. There is no extra compactness hypothesis on the
fitted sequence.

```lean
theorem std_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample stdLogDensity stdDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p)))
```

```lean
theorem std_reported_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ stdDomain ∧
      ∃ δ > (0:ℝ), Excludes P (meanGap sample stdLogDensity p) (stdDomain \ K) δ
```

```lean
theorem std_fisher_information {p : V} (hp : p ∈ stdDomain) :
    (∀ x, HasFDerivAt (stdLogDensity x)
      (innerSL ℝ ((op (stdJacobian (stdChart p))⁻¹).adjoint
        (gradient x (stdChart p)))) p) ∧
    ∀ h : V, Var[fun x ↦ ⟪(op (stdJacobian (stdChart p))⁻¹).adjoint
      (gradient x (stdChart p)),h⟫;stdLaw p] =
        ⟪h,op (Reparam.targetInformation (stdJacobian (stdChart p))
          (information (stdChart p))) h⟫
```


**Escape envelopes.** The common Student upper bound is
`B - eta - log(1 + ((x-mu)*exp(-eta))^2/2)` for the entire closed
inverse-df chart. Scale inflation is excluded by the -eta term. Scale
collapse (including a moving center) uses the empirical away-weight
`max 0 (min 1 (|x-mu|/d - 1))`: bounded truth density permits a
uniform positive away-mass lower bound (at least 3/4 for a suitable d),
large enough to dominate the divergent scale term. For large |mu| use
the bulk weight `max 0 (1-x^2/M^2)` (expectation at least 3/4 for
sufficiently large M), combined with the scale bounds. The resulting
positive-margin exclusion is over the whole closed chart. The shape
escape nu->infinity is the continuous normal face tau=0; nu->2 from
above is the ordinary-scale df=2 face tau=1/2. Both, including joint
scale/center escapes, are covered by the confinement and strict compact
population separation on the closed chart. Identifiability follows by
equality of the observation score rational functions; the normal face
has linear observation score rather than a nonzero rational tail.

**Local route.** Direct C² Hessian route (no third derivative bound).
The interior log density is analytic. On a small compact ball the Hessian
is bounded by C(1+x²), the score norm squared by C(1+x²), and the density
by C(1+x²)^(-a), a>3/2. These are integrable under the respective truth
and Lebesgue measures after weighting. Differentiation under the integral
first proves the score is centered and then the information identity.
Positive definiteness follows by separating the odd rational location
score, even rational scale score, and logarithmic inverse-df score modulo
constants, using derivatives and evaluations at residuals +/-1,1,2.
The score CLT and local Gaussian theorem give the result in the chart,
then the delta theorem gives the reported result, including actual score
variance via the Fisher chain rule.

**Information.** In chart coordinates t=tau, z=(x-mu) exp(-eta),
D=1+t z², with normalizer N(t), the score is
- (1+t) exp(-eta) z/D;
- -1+(1+t)z²/D;
- N'(t)+log(D)/(2t²)-(1+t)z²/(2tD).

I(q) is the covariance of this score, not a
determinant formula. If A=DR(q), the reported information is
A^(-T) I(q) A^(-1). The rows of A are (1,0,0),
(0,exp(eta)/sqrt(1-2t),exp(eta)/(1-2t)^(3/2)),
and (0,0,-1/t²). The inverse of this information is the covariance in
the limit. The exact finite sample log-likelihood identity uses
`UnivariateML.TDist.stdLogLik_eq`.

### lst (mu, sigma, df): full interior result

`StudentHeavyConsistency.lean`, `StudentHeavy.lean`,
`StudentHeavyReported.lean` extend the common result to every df>1
truth; the finite-variance route remains available separately in
`StudentReported.lean`. The ordinary scale fit includes df=1; the
interior truth assumption is strict df>1. The score formulas and
positive-definiteness proof are shared with std. No finite variance at
the truth is required.

```lean
theorem lst_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p)))
```

```lean
theorem lst_reported_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ lstDomain ∧
      ∃ δ > (0:ℝ), Excludes P (meanGap sample lstLogDensity p) (lstDomain \ K) δ
```

```lean
theorem lst_fisher_information {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2) :
    (∀ x, HasFDerivAt (lstLogDensity x)
      (innerSL ℝ ((op (lstJacobian (lstChart p))⁻¹).adjoint
        (gradient x (lstChart p)))) p) ∧
    ∀ h : V, Var[fun x ↦ ⟪(op (lstJacobian (lstChart p))⁻¹).adjoint
      (gradient x (lstChart p)),h⟫;lstLaw p] =
        ⟪h,op (Reparam.targetInformation (lstJacobian (lstChart p))
          (information (lstChart p))) h⟫
```


**Escape envelopes.** The same global bound, bulk/away weights, and
closed chart give confinement using only E|X|<infinity. The bulk
expectation is bounded using a first-moment tail estimate. The Cauchy
face tau=1 is a permitted fit competitor; the normal face tau=0 is a
compactification competitor. At 1<df<=2 the normal cross log density is
not integrable, so the quadratic expected-log-gap proof genuinely cannot
be used. Instead the compact upper envelope is for the square-root
ratio r_q = sqrt(f_q/f_p), whose mean is strictly less than one for
q != p (normalization, strict squared distance, identifiability).
On a compact chart the density peaks are uniformly bounded, so
r_q <= C/sqrt(f_p); its truth integral is finite because sqrt(f_p)
is Lebesgue integrable for df>1. The compact uniform LLN and
log(f_q/f_p)<=2(r_q-1) give positive-margin separation without imposing
cross-log-density integrability. This establishes the full-domain
`Excludes` statement, not merely tightness of a particular estimator.

**Local route.** The same analytic Hessian formulas now use
|log D| <= 4(K+1)sqrt|z| on a compact parameter set with tau<=K and
K>=1. This gives Hessian norm and squared gradient norm both bounded
by C(1+|x|), integrable at every df>1 truth. The uniform density envelope
C(1+x²)^(-a) with a>1 makes the Lebesgue weighted envelopes integrable.
The score centering, information identity, score CLT and local limit
are proved with these weaker bounds. The report map R(q)=(mu, exp eta,
1/tau) has diagonal derivative A=diag(1, exp eta, -1/tau²), so
I_report=A^(-T) I(q) A^(-1), proved to equal actual reported-score
variance. The exact finite likelihood identity is `lst_finLogLikelihood_eq`.
The Cauchy boundary truth df=1 and the already-treated normal face are
not covered by this interior theorem.

## Remaining target audit

| Family | Outcome and precise remaining steps |
|---|---|
| ged | Whole-domain consistency and reported confinement retained. No root-N theorem. For nu>2 the proposed Hessian route is feasible but not cheap: need joint normalizer/shape derivative bounds including the log powers, integrable local density derivatives, centered score, information identity and delta transfer. For nu<=2 see shell work below. |
| sged | No theorem. For nu>2 both sides have zero second residual derivative at the join, so pointwise C² can work, but also need control of both one-sided scales, skew->0/infinity translated half-GED, nu->0/infinity, scale and center; the existing GED envelope is not sufficient for unequal side scales. For nu<=2 moving joins require shell work. |
| std | Interior row proved as above. |
| sstd | No theorem. For unequal positive side scales a moving join has different left/right second location derivative even at finite df>2. Thus prescribed pointwise C² route fails. The existing C1 local chaining theorem requires d<4, whereas this domain has four dimensions. Need higher-moment/dimension chaining or a join-aware shell argument, and two-piece t confinement including df-two, snorm, half-t and half-normal faces. |
| st | No theorem. The log density adds log of a Student CDF with shape df+1 on a shape-dependent transformed residual: the symmetric-t Hessian envelope does not control the CDF ratio or its df derivatives. Need differentiability in the df argument, uniform logarithmic tail derivative bounds (including joint df and slant escape), shape-rank proof and half-t/half-normal/skew-normal face separation. This is unfinished analytic work, not a proof of impossibility. |
| lst | Interior row proved as above, including infinite-variance truth. |
| sn | No theorem. Existing `Confine/SkewNormal.lean` and `Singular/SkewNormalConsistency.lean` prove normal-truth confinement and separation; their truth-specific constants and integrability lemmas cannot be instantiated at general nonzero slant. Need general truth moment and tail-mass arguments, identifiability at arbitrary slant (not just versus normal), Mills-ratio Hessian/score bounds and actual three-score rank away from alpha=0. No inherent obstruction to C² known. |
| snorm | No theorem. Unequal side scales give a moving second-derivative jump. Need C1 normalized-remainder class and L4 Lipschitz envelope (d=3 allows existing chaining); compact exclusion of both one-sided scale collapses/half-normal faces; quadratic population expansion and score information. |
| slash | No theorem. Existence library `StudentSlash` has peak and off-center r^-2 bounds and finite-sample collapse analysis. `Student2Slash` has removable-singularity analytic density machinery in the residual. Need normalized density integral, full-domain confinement (scale-collapse, scale inflation and joint center/scale escape), regular parametric derivatives including at residual zero and tail bounds. Infinite absolute first moment means a crude linear Hessian or score-square envelope is insufficient; use bounded location/scale score and bounded Hessian or smaller powers. |
| huber | No theorem. Loss is C1, not C² at the moving +/-epsilon joins; use C1 chaining (d=3) with normalized remainder. Need piecewise Lipschitz score envelope, population quadratic expansion, score rank and all-free confinement across epsilon->infinity normal face, epsilon->0 with sigma/epsilon finite Laplace face, and location/scale escapes. |
| tlambda | No theorem. Fitted lower bound lambda=-1 is a boundary; the open whole-real-support stratum is -1<lambda<0, with lambda=0 the logistic seam (full support at truth but positive-shape fits change support in every neighborhood). The positive-shape fit competitors cannot simply be discarded. Need implicit quantile inversion differentiation and density/Hessian envelopes on the strictly negative stratum; support-aware closure separation including positive-lambda fits and collapse. |

The two Student results use actual all-free domains and do not silently
remove difficult fitted competitors. The other targets are **not closed**;
in particular the remaining smooth-model analysis is unfinished rather
than established to be mathematically impossible.

### Shell-route handoff for GED and SGED

For shape<=2 do not claim the ordinary pointwise Hessian-on-a-ball
structure: the translated join crosses each fixed observation as the
location varies. The relevant Hessian in each open side has residual
factor |r|^(nu-2), singular for nu<2, and at nu=2 a ball straddles
shapes below 2. SGED also has a piecewise coefficient change. A later
job needs a near-join shell decomposition with probability mass O(h)
under a bounded continuous density, separate far-shell bounds on
first-order remainders, and uniform empirical control on shrinking
root-N neighborhoods rather than a fixed L4-Lipschitz normalized
remainder. Prove population quadratic expansion and score covariance
identity on the DQM strata (nu>1/2), use the correct critical/subcritical
rates at nu<=1/2 rather than ordinary root-N, and combine with full-domain
confinement. For SGED dimension four, the current d<4 chaining lemma
is independently inadequate. For nu>2 a local smooth ball avoiding
the seam in shape suffices; no shell argument is necessary there.

## Final coverage and validation (continuation)

The two exact CSV row keys closed for exact and o_P(1)-near MLEs are:

- `(std, all free, interior)` (mean+nu+sd);
- `(lst, all free, interior)` (df+mu+sigma).

No other regular row is closed; GED has a full-domain consistency
component only. Coverage CSV was not modified. No face or singular row
is newly claimed.

| New module | Last individual Lean wall time | Peak RSS (KiB) |
|---|---:|---:|
| Ged | 4.95 s | 1,818,268 |
| StudentCommon | 75.91 s | 2,269,620 |
| StudentRegular | 16.07 s | 1,990,012 |
| StudentReported | 5.97 s | 1,814,624 |
| StudentHeavyConsistency | 3.02 s | 1,731,448 |
| StudentHeavy | 14.74 s | 1,891,760 |
| StudentHeavyReported | 4.02 s | 1,738,548 |

Final integrated build temporarily imported Ged and
StudentHeavyReported (transitively importing all Student modules).
Command: `timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`.
**Build completed successfully (8816 jobs)**; exit 0; 9.11 s wall-clock;
peak RSS 1,547,652 KiB. Timings reflect shared-workstation contention and
the incremental cache; peak RSS is process maximum, not aggregate.
Temporary imports removed; root diff checked clean. No commit, board
mutation or existing-file change retained. No placeholders in the new
Lean files. See the additional near-maximizer validation below.

## Near-maximizer extension (supersedes the earlier exact-fit caveat)

`StudentNear.lean` defines a fixed-tolerance-event formulation of global
o_P(1) loss in total summed log likelihood, including fitted-domain
membership:

```lean
def NearMaximizes (sample : IIDSample P ν) (ℓ : X → E → ℝ) (D : Set E)
    (m : EstimatorSequence Ω E) : Prop :=
  ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
    ∀ q ∈ D, sampleLogLikelihood sample ℓ n ω q ≤
      sampleLogLikelihood sample ℓ n ω (m.estimate n ω) + ε)}) atTop (𝓝 0)
```

```lean
theorem std_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample stdLogDensity stdDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p)))
```

```lean
theorem lst_near_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ lstDomain) (hdf : 1 < p 2)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω V)
    (hmax : NearMaximizes sample lstLogDensity lstDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p)))
```


The key auxiliary `normalized_fit_score_small` uses an empirical mean
Hessian norm bound on the local ball, obtained by the LLN on the actual
integrable envelope (with an a.e. measurable representative). Move from
the consistent fitted point by distance d/sqrt(n) in the unit fitted-score
direction. The gradient is Lipschitz with constant nC on that ball,
so the log likelihood improvement exceeds d times the normalized
fitted-score norm minus C d². If the fitted-score norm is bounded below,
choose a fixed sufficiently small d and total-loss tolerance, yielding a
contradiction. Thus the fitted score is o_P(1) on the root-N-normalized
scale. `mle_limit_of_small_score` extends the local score-expansion
argument: the linearization error is bounded by a vanishing relative
Hessian error times the root-N estimator error plus the fitted-score
term. CLT tightness and the uniform LLN then imply the inverse-information
linear expansion without any exact stationarity assumption.
`efficient_near` uses `ScoreMoments.inverse_information_clt`.
The near consistency condition follows from the common full-fit-domain
exclusion with mean slack 1/n. The reported transfers preserve the
total-log-likelihood tolerance and handle rare off-domain values.

Individual check of StudentNear: 9.57 s elapsed, 1,796,124 KiB peak RSS,
exit 0. Final integrated validation with temporary imports of Ged and
StudentNear (all seven Student modules transitively): see last build
entry below. Both rows now satisfy the exact and near-maximizer target.
No other coverage row is claimed.

**Last integrated build (with near-maximizer theorems):** Build completed
successfully (8818 jobs), exit 0, 17.07 s elapsed, peak RSS 1,612,160 KiB.
Temporary imports removed and root diff checked clean.
