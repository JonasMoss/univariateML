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

`StudentNear.lean` (generic part now in `Local/Near.lean`) defines a fixed-tolerance-event formulation of global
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
scale. `mle_limit_of_small_score` (now `LocalLikelihood.mle_limit_of_small_score`) extends the local score-expansion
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

# Continuation after std/lst checkpoint — held Student rows

Base checkpoint: `815f5785`. All merged Lean modules were left unchanged.
Four new modules supply the held-coordinate theorems, including the
previously uncovered small-df part of ordinary-scale Student fitting.

## Coverage closed

All eleven held regular interior CSV rows for the two Student families
are closed under the exact-in-probability maximization convention employed
by TASK-660. In the following table the theorem prefix is
`Asymptotics.StudentHeldRows.`. Free vector coordinate order is the
increasing physical-coordinate index, not the CSV's alphabetical spelling.

| Family | regime (held) | point | free | Theorem |
|---|---|---|---|---|
| std | mean | interior | nu+sd | std_hold_mean |
| std | sd | interior | mean+nu | std_hold_sd |
| std | nu | interior | mean+sd | std_hold_nu |
| std | mean+sd | interior | nu | std_hold_mean_sd |
| std | mean+nu | interior | sd | std_hold_mean_nu |
| std | nu+sd | interior | mean | std_hold_nu_sd |
| lst | df | interior | mu+sigma | lst_hold_df |
| lst | df+mu | interior | sigma | lst_hold_df_mu |
| lst | df+sigma | interior | mu | lst_hold_df_sigma |
| lst | mu | interior | df+sigma | lst_hold_mu |
| lst | sigma | interior | df+mu | lst_hold_sigma |

For std, the truth and fitting domain are exactly SD>0, df>2. For lst
the held-location exemption in the dossier is material: if location
is held and df is free the actual fitted df range is (0,infinity), not
[1,infinity). If df is held, it may be any positive value, including
at or below one. Only the row with sigma held and both mu and df free
uses the restricted df>=1 fitter; its truth is interior df>1.
The Cauchy face of that restricted fit is not a regular interior row.
The theorems below do not silently transfer the full-fit lower bound
to slices where it does not apply.

## Shared local route and information

`StudentHeld.lean` constructs a physical-coordinate LocalLikelihood
witness by differentiating the nonlinear chart, not by treating a
physical coordinate hold as an affine restriction in inverse-df
coordinates. For a C² chart c, let A=dc, g and H be the previously
verified chart score and Hessian. The derivative of the physical
score A* g is A* H A plus the operator obtained by applying the
derivative of A* to g. Both chart derivatives are continuous and
bounded on a sufficiently small physical ball. Thus the old
first-moment domination persists; the second chart derivative term
has zero expectation by score centering. The exact expected Hessian
equals the negative pulled-back information, and
`Held.scoreMoments_restrict` proves the moment identities anew for the
reported score. The physical information is
`Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))`
or the analogous lst expression. `Held.mle_limit_of_consistent`
then restricts the local derivatives, and
`Held.includeCoordinates_information` identifies the principal
information submatrix. No principal submatrix of the inverse all-free
information is used.

`StudentSmallDf.lean` generalizes the interior Student local data to
all positive inverse df. This is required because the former first
absolute moment is unavailable for df<=1. The normalized Student law
integrates to one at every nonnegative inverse df using the existing
Student kernel integral (including the normal seam). On any compact
positive-shape set K, uniform density domination has the form
C(1+x²)^(-a), a>1/2. The proof uses bounded parameters and the smallest
tail exponent on K, not a finite first moment. For every b>0, on K
the Hessian norm and squared score norm are bounded by
B(1+x²)^b: apply log D <= D^(b/2)/(b/2) to the already proved rational
Hessian/score formulas, whose only growing term is logarithmic. Choose
b small enough that a-b>1/2. The product of the density and derivative
envelopes is then Lebesgue integrable. This proves score centering and
the Hessian/information identity by differentiation of normalized
density; the existing score independence proof is valid for any positive
inverse df, and gives positive definite Fisher information. The
new `ScoreMoments` theorem therefore covers every strictly positive df.
`StudentHeldSmallDf.lean` transports these bounds by the same C²
chart construction, with the fractional weight replacing the first-moment
weight, and supplies the physical held likelihood identities.

## Full held-domain confinement

`StudentSmallDfConfine.lean` proves positive-margin exclusion outside
every neighborhood on a bounded closed inverse-df chart [0,T], for any
T>=1 and any positive-df truth. The uniform curve bound is

    B - eta - ((1+1/T)/2) log(1+((x-mu) exp(-eta))²/2).

For inverse df<=1 reuse the original universal Student envelope; for
1<=inverse df<=T use the displayed kernel and compact normalizer bound.
For scale inflation the -eta term suffices. For collapse, choose the
empirical away mass b so that b(1+1/T)>1: because the continuous truth
density is bounded this is possible with a sufficiently small excluded
interval. Bulk and away mass can both be chosen arbitrarily close to
one; the former uses dominated convergence on bounded bulk weights,
not a finite moment. Location divergence is then excluded by the
bulk tail penalty. The deterministic Student confinement lemma applies
with effective coefficient c=b(1+1/T)/2>1/2. Thus all location-scale
escapes are excluded on the entire bounded shape chart even at df<=1.

The compact population separation uses the normalized square-root
density ratio. The previous bound involving integral sqrt(true density)
is not applicable at df<=1. Instead uniform compact density domination
provides an integrable competitor envelope g, and the square-root ratio
is bounded by 1+g/f_truth, whose truth integral is finite irrespective
of df. The generalized rational observation-score identity proves
identifiability, including the normal seam. Strict Hellinger separation
and the uniform LLN give a positive log likelihood gap on every compact
off-truth region. This is not an integrability assumption on a normal
competitor's log density.

For the unrestricted held-location shape escape, the existence library's
`UnivariateML.StudentFaces.density_residual_bound` and
`normalizer_small_df` give a uniform upper envelope over every scale
at fixed location, for df<=1:

    log f_q(x) <= logNormalizer(df) + max(0,-log |x-mu|)    (x != mu).

The spike has finite Lebesgue integral over the unit interval about
mu and zero outside; the truth density is bounded and has no atoms.
Consequently it is truth-integrable. As df->0, the normalizer tends to
minus infinity. The envelope mean becomes strictly below the truth
mean, giving exclusion over all scales at once. Combine this with bounded
inverse df confinement to cover the entire held-location fit domain.
For held df, all competitors have the same finite inverse df, so the
bounded-chart theorem suffices directly. For held sigma with location
and df free, the existing all-free df>=1 confinement applies unchanged.

Both exact likelihood and physical coordinate domain are preserved by
the chart. For all slices the complement of any physical neighborhood
inherits a uniform positive-margin exclusion, because the inverse
chart is continuous at the truth. The held theorem pulls this event
back using the coordinate isometry and restricts the local maximization
event after consistency. Thus the full fitting domain is used, even
when the local expansion only holds on an open interior subset.

## Statements (copied)

```lean
theorem lst_held_mle_limit {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (e : Fin k ↪ Fin 3)
    (hheld : (0 : Fin 3) ∉ range e ∨ (2 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e)
```

```lean
theorem std_hold_mean {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 0) (twoFree 0))
```

```lean
theorem std_hold_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 1) p z))
      (slice (twoFree 1) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 1) (twoFree 1))
```

```lean
theorem std_hold_nu {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 2) p z))
      (slice (twoFree 2) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 2) (twoFree 2))
```

```lean
theorem std_hold_mean_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 2) p z))
      (slice (oneFree 2) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 2) (oneFree 2))
```

```lean
theorem std_hold_mean_nu {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 1) (oneFree 1))
```

```lean
theorem std_hold_nu_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 0) (oneFree 0))
```

```lean
theorem lst_hold_mu {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 0) (twoFree 0))
```

```lean
theorem lst_hold_df {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 2) p z))
      (slice (twoFree 2) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 2) (twoFree 2))
```

```lean
theorem lst_hold_df_mu {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (oneFree 1) (oneFree 1))
```

```lean
theorem lst_hold_df_sigma {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (oneFree 0) (oneFree 0))
```

```lean
theorem lst_hold_sigma {p : V} (hp : p ∈ StudentHeld.lstInterior)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 1) p z))
      (slice (twoFree 1) p ⁻¹' lstDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 1) (twoFree 1))
```


The same general std slice theorem is `Asymptotics.StudentHeld.std_held_mle_limit`.
The members of the above table instantiate it with the displayed
coordinate embeddings. The extra unrestricted lst held-location or
held-df theorem has no df>1 truth assumption. No near-maximizer claim
is added for the held rows here: TASK-660 uses exact maximization with
probability tending to one. The previous all-free near-MLE results
remain intact.

## Validation of the held continuation

| New module | Lines | Last individual Lean wall time | Peak RSS (KiB) |
|---|---:|---:|---:|
| StudentHeld | 413 | 11.62 s | 1,814,472 |
| StudentSmallDf | 567 | 13.56 s | 1,884,292 |
| StudentSmallDfConfine | 820 | 12.61 s | 2,152,316 |
| StudentHeldSmallDf | 488 | 13.86 s | 1,779,940 |

Each individual invocation used the mandated wrapper, timeout and
LEAN_NUM_THREADS=1. The aggregate build temporarily imported
StudentHeldSmallDf, which imports the other three transitively.
**Build completed successfully (8948 jobs)**, exit 0, elapsed 12.15 s,
peak RSS 1,595,816 KiB. Root restored and diff checked clean.
No forbidden placeholders in any of these four modules. No commit or
board edit. Coverage CSV left unchanged.

# Skew-normal interior and regular held slices (same continuation)

Five new modules implement the complete nonzero-slant result for the
Azzalini skew-normal, in the direct physical coordinates (xi,omega,alpha).
The law and log likelihood are exactly the existing
`Singular.SkewNormal.density` and `directLogDensity`. The fitting domain
is the full positive-scale domain, including zero slant. No assumption
of nonzero fitted slant is imposed. The truth is nonzero slant for the
all-free regular result. The generic near-MLE theorem from the previous
checkpoint is reused, as are the existing normal-truth normalization
and Mills-ratio machinery.

## Main statements

```lean
theorem near_mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample directLogDensity directDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample directLogDensity directDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

```lean
theorem held_mle_limit {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice e p z))
      (StudentHeld.slice e p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

```lean
theorem held_mle_limit_zero {p : V} (hp : p ∈ directDomain) (ha : p 2 = 0)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hheld : (0:Fin 3) ∉ range e ∨ (2:Fin 3) ∉ range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ directLogDensity x (StudentHeld.slice e p z))
      (StudentHeld.slice e p ⁻¹' directDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```


## Confinement and compact Wald

`SkewNormalInterior.lean` establishes the density law, normalization,
null-set equality to Lebesgue measure, and a uniform Gaussian tail
envelope on compact positive-scale sets. Thus all polynomial moments
are integrable at every finite skew-normal truth. Identifiability is
no longer restricted to comparison with a normal truth. Differentiate
the two equal log densities with respect to the observation. In the
positive and negative tails the normalized observation-score slopes
(up to their signs) are respectively

    (1+min(0,alpha)^2)/omega^2
    (1+max(0,alpha)^2)/omega^2.

The Mills limit proves the unfavorable-tail rate, while the favorable
Mills ratio tends to zero. The minimum of the two rates identifies
omega, the two squared positive/negative slant parts identify alpha.
Subtract the leading linear observation-score term along the favorable
tail to identify xi. This establishes identifiability even when the
competitor is the normal point.

`SkewNormalInteriorConfine.lean` generalizes the existing normal-specific
confinement instead of instantiating its normal-truth constants.
The all-free Gaussian upper envelope is

    logConstant - log omega - ((x-xi)/omega)^2/2.

The empirical mean and variance and the truth log likelihood obey the
LLN. The population variance is strictly positive by full-support
continuity (not a presumed moment formula). On the corresponding
high-probability event, competition implies a deterministic inequality
with positive empirical variance lower bound v. This excludes omega
inflation by the log term, omega collapse by the quadratic term and
xi divergence by the squared distance from the empirical mean;
`nuisance_bounds` gives explicit lower/upper scale and center bounds.

Once these nuisance coordinates are confined, positive fractions
of observations to the left and right of the nuisance interval are
available with probability tending to one. If slant tends to positive
infinity use the left fraction; if negative infinity use the right.
The extra log CDF term on the wrong-side fraction is at most
log Phi(-|alpha|/A), where A bounds scale. It tends to minus infinity
and excludes the corresponding half-normal escape; both directions
are handled without restricting the estimate's shape beforehand.
`confines_at_truth` supplies an actual compact positive-scale rectangle
and mean-gap margin one. Compact separation uses strict KL inequality,
proved from normalization, the nonnegative exponential/log ratio
contrast, and the new full identifiability. The quadratic log-CDF
envelope in the existing singular regularity module is truth-integrable.
`excludes_outside_ball` supplies uniform positive-margin exclusion
over the full fitting domain outside every physical neighborhood,
ready for arbitrary held slices and near maximizers.

## Local route and information

With z=(x-xi)/omega and m=phi(alpha z)/Phi(alpha z), the verified score is

    ((z-alpha*m)/omega,
     (-1+z^2-alpha*z*m)/omega,
     z*m).

The existing Mills derivative m'(u)=-u*m(u)-m(u)^2 and linear Mills
envelope are reused. `SkewNormalInteriorLocal.lean` differentiates the
score explicitly to a symmetric Hessian and proves measurable,
continuous Hessian and gradient. On a small compact ball the
primitive residual and Mills quantities are bounded by A(1+x²)^2.
The resulting (deliberately loose) common Hessian-norm and squared
score-norm bound is C(1+x^32), integrable under every such truth.
A compact Gaussian density bound times the same polynomial is
Lebesgue integrable. No third derivatives are used.
`SkewNormalInteriorMoments.lean` uses differentiation of the density
integral and score density integral to prove the score is centered
and E H = -I. Information is defined coordinatewise as the actual
score covariance in the reported coordinates. For alpha nonzero,
the favorable tail separates the quadratic and linear scores:
divide a constant linear projection by z² and then z (Mills tends to
zero) to force the scale and location coefficients to zero. The
remaining shape direction is nonconstant (evaluate at standardized
residual zero and one). Positive definiteness follows from this
linear independence; no determinant rank test. The score CLT and
the local Gaussian route then give inverse-information covariance.
The near-MLE statement uses an o_P(1) loss in summed log likelihood
and the vanishing normalized fitted score theorem from StudentNear (now `NearLocal.normalized_fit_score_small`).

For regular held slices at alpha=0, both location and slant free
would be singular. If at least one of those coordinates is held,
the restricted projection reduces to a linear and quadratic
polynomial in z, and evaluations at zero and +/-1 prove strict
score rank on the slice. This does not assume all-free positive
definite information at the normal point. The same local and
confinement witnesses restrict to these regular held submodels.

## Coverage rows closed

All entries below are in `Asymptotics.SkewNormalInterior`.
The all-free row `(sn, all free, interior (regular stratum))` is
closed by `mle_limit` and `near_mle_limit`.

| Held regime | Point | Theorem |
|---|---|---|
| alpha | interior (regular stratum) | hold_alpha |
| xi | interior (regular stratum) | hold_xi |
| omega | interior (regular stratum) | hold_omega |
| alpha+omega | interior (regular stratum) | hold_alpha_omega |
| alpha+xi | interior (regular stratum) | hold_alpha_xi |
| omega+xi | interior (regular stratum) | hold_omega_xi |
| xi | alpha=0 | hold_xi_zero |
| omega+xi | alpha=0 | hold_omega_xi_zero |

The last normal-point row formerly had written evidence; it now has a
Lean proof. All held statements use the exact-in-probability convention
of Held/CoordinateGeneral. The normal all-free singular result and
the singular held-scale-at-normal row are not newly claimed.

## Individual validation

| Module | Lines | Wall time | Peak RSS (KiB) |
|---|---:|---:|---:|
| SkewNormalInterior | 369 | 3.16 s | 1,770,332 |
| SkewNormalInteriorConfine | 460 | 7.57 s | 1,807,740 |
| SkewNormalInteriorLocal | 455 | 17.12 s | 2,031,484 |
| SkewNormalInteriorMoments | 460 | 7.61 s | 1,845,196 |
| SkewNormalInteriorLimit | 335 | 7.99 s | 1,793,992 |

Temporary aggregate import of SkewNormalInteriorLimit also imports
all four new Student held/small-df modules. Build completed
successfully (8958 jobs), exit 0, 10.06 s, peak RSS 1,607,624 KiB.
All existing Lean source files unchanged; root import restored.

## Final remaining-target audit after the SN and held Student proofs

The new theorem-bearing modules close 20 additional coverage rows
(11 Student held, 1 SN all-free, 8 SN held). This supersedes the
earlier audit's open SN entry. The checkpoint's two all-free
Student rows remain closed. No other row is claimed here.

| Target | Remaining precise proof obligation / route obstruction |
|---|---|
| sstd | Two-piece t with unequal side scales: the second derivative in the moving location differs across the join. Ordinary pointwise C² on a ball fails. The existing fourth-moment C1 chaining route requires dimension strictly less than four, whereas this fit has four coordinates. A stronger chaining moment or shell route is needed, in addition to full confinement (df-two, two-piece normal, skew/width and one-sided collapse faces). |
| st | The Azzalini multiplier is a Student CDF at `alpha*z*sqrt((df+1)/(df+z²))`, which is bounded in residual on compact slant/df sets. Thus the local CDF envelope need not be a growing observation-tail envelope; the missing steps are joint CDF shape derivatives, strictly positive compact minimum and bounds for the slant/df derivatives, score rank, and simultaneous face exclusion (shape and slant escapes, half-t, half-normal and skew-normal limits). The existing observation-derivative CDF lemmas do not supply these. This is unfinished formalization, not a mathematical failure of the smooth route. |
| snorm | A two-piece Gaussian with distinct scales has a jump in its second location derivative at the fitted mode. A C1 remainder argument on three coordinates is appropriate; still need construction of the normalized remainder class, its L4 Lipschitz domination, integrated quadratic expansion and score rank, and full exclusion of shrinking one-sided scales/half-normal faces. In total-width coordinates a Gaussian upper bound is available because both side scales are at most the total width; a wrong-side positive empirical mass excludes either vanishing side when location and total width are bounded. These observations are not a proved confinement statement. |
| slash | The removable singularity and lack of a first moment are not inherent obstructions to local C². A checked scratch calculation proves analytic positive normalized base density and global bounded derivatives as detailed below. The missing end-to-end proof is population separation, full-domain empirical confinement including scale collapse with center tracking an observation, coordinate Hessian/score integrability and differentiation of density under its integral, score rank and the final exact/near and held wrappers. No slash theorem or coverage row is retained. |
| huber | The moving two-sided loss joins have continuous first derivatives and jumping second derivatives. Need the three-dimensional C1 normalized-remainder class, Lipschitz envelope and population expansion, score rank, exclusion of scale/center escape and shape-to-infinity normal and shape-to-zero Laplace faces (the latter at finite sigma/epsilon). Existing pointwise Hessian results cannot be applied unchanged. |
| tlambda | The open whole-real-line-support shape stratum is -1 < lambda < 0; lambda=0 is a logistic support-transition seam. Lambda=-1 is a fitted boundary. Need implicit quantile-inverse differentiation, local score/Hessian envelopes and rank for negative lambda, and a support-aware whole-domain confinement proof which includes positive-shape competing fits. Merely fitting negative lambda would not prove the requested all-free result. |
| held slices of the unfinished families | No new coverage claim; the parent model's appropriate local and global witnesses are not yet constructed. |

### Slash checked analytic handoff (not a closure)

Using the existing `UnivariateML.SkewLSSlash.density` at unit scale,
the scratch module established the mixture representation
`f(z) = ∫ u in Ioc 0 1, c*u*exp(-(u*z)^2/2)`,
where `c = 1/sqrt(2*pi)`. Fubini and Gaussian normalization give
`∫ f = 1`. The removable singularity is represented through the
analytic divided slope of `1-exp(-t)` at zero, with `t=z²/2`.
Consequently the base density and its logarithm g are analytic
everywhere. For nonzero z, writing E=exp(-z²/2), the verified
derivatives are

- g'(z) = z*E/(1-E) - 2/z;
- g''(z) = E/(1-E) - z²*E/(1-E)² + 2/z².

The checked tail limits are z*g'(z) -> -2 and z²*g''(z) -> 2 at
large absolute residual, and continuity on a compact interval
then supplies one global constant bounding |g'|, |z*g'|, |g''|,
|z*g''| and |z²*g''| simultaneously. These are exactly the
quantities for ordinary physical location-scale score and
Hessian domination on a ball with positive minimum scale.
In the second physical score the expression is
`(-1-z*g'(z))/sigma`; the location score is `-g'(z)/sigma`.
This resolves the earlier concern that an envelope proportional
to |x| would not be integrable.

The scratch check passed (7.04 s, 2,015,556 KiB peak RSS). To obey
the no half-proved family instruction, it is not a production
module or aggregate import. The scratch source is at
`/tmp/asymp-heavy-scratch/SlashRegular.lean`; no coverage credit
is taken for this calculation. A subsequent proof should use a
two-sided bound comparable to 1/(1+z²), finite log-moment
confinement (not finite-first-moment confinement), and parity of
the location and scale scores plus a nonzero location-score
evaluation for independence.

## Final validation (all retained continuation modules)

The aggregate build with a temporary header import of
`Asymptotics.Families.SkewNormalInteriorLimit` (transitively
all nine new production modules) succeeded: **8958 jobs,
exit 0, wall 6.04 s, peak RSS 1,516,196 KiB**. The import
was removed, and `git diff --exit-code dev/lean/Asymptotics.lean`
passed. An intermediate appended import outside the Lean header
was rejected; relocating it to the header gave the successful
build above. No new production file contains sorry, admit, axiom
or native_decide. No commit, board edit, or existence-library
source edit was made.

# Continuation after the held Student and skew-normal checkpoint

## Outcome

The third sweep closes 12 additional regular coverage rows: skew Student
(`st`) all-free plus its eight listed held regimes, and slash all-free
plus its two held regimes. Both all-free results include measurable
near-maximizers with o_P(1) loss in the **total** log likelihood.
The exact held-fit convention is the same as the preceding TASK-660 slices.

## Slash (mu, sigma)

Five new modules: `SlashRegular`, `SlashConfine`, `SlashLocal`,
`SlashMoments`, `SlashLimit`, namespace `Asymptotics.SlashRegular`.
The former scratch module is now a checked production module, extended
through the full regular theorem. The reported parameter is an ordinary
location and positive scale, with no shape coordinate or fit restriction.

Theorems (statements):

```lean
theorem excludes_outside_ball {p : V} (hp : p ∈ domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample logDensity p)
      (domain \\ Metric.ball p r) δ

theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem held_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

The base density is exactly `UnivariateML.SkewLSSlash.density x 1`.
Normalization uses the Gaussian-uniform mixture and Fubini as in the
scratch calculation above. Its logarithm g is analytic including at zero;
the five bounded expressions in `derivative_bounds` follow from the
weighted tail limits and continuity. The physical density
`base((x-mu)/sigma)/sigma` is proved equal to the existence-library
density at ordinary scale. The base has a strict peak at zero (reuse
`Student2Slash.slashShape_strictAnti`), so the peak location identifies
mu, and peak height identifies sigma. Moreover there are positive
constants a,B with a/(1+z²) ≤ base(z) ≤ B/(1+z²), yielding comparability
to the Student df=1 chart in ordinary scale and hence finite log moment.

Escapes: a uniform upper log density
B - log(sigma) - log(1+((x-mu)/sigma)²/2) works on the whole
positive-scale domain. `StudentNuisance.nuisance_exclusion` generalizes
the checked Student nuisance argument to arbitrary coefficient spaces:
empirical bulk weights and uniform away weights yield compact
location/log-scale bounds. The away mass exceeds one half with high
probability, excluding moving-center point collapse even if the center
tracks an observation (the sample half-tie trace is not a truth law).
The same bound excludes scale inflation, distant location, and coupled
escapes. The proof uses no finite absolute first moment. Compact Wald
uses square-root ratios and a common integrable power-tail density
envelope; strict identification gives strict Hellinger separation.
These establish the stated `Excludes` on the whole fit domain.

For z=(x-mu)/sigma, the physical score and Hessian are
`(-g'(z)/sigma,(-1-z*g'(z))/sigma)` and the symmetric matrix

```
[ g''(z),                g'(z)+z*g''(z)          ]
[ g'(z)+z*g''(z),        1+2*z*g'(z)+z²*g''(z) ] / sigma².
```

Both the Hessian norm and score-square have constant envelopes on a
compact interior ball. Differentiation of the normalization twice
under the Lebesgue integral, dominated by the compact density envelope,
proves the score mean and information identity. Information is the
actual covariance of the physical score; `information_entry` identifies
it with the second moments. For rank, g is even, its derivative odd,
and g'(1)≠0. Opposite unit residuals force the location coefficient of
a constant score projection to be zero, then residuals zero and one
force the scale coefficient to vanish. The inverse-information CLT and
local likelihood route prove the asserted root-N limit. The new
`FiniteNear` module (since merged into `Local/Near.lean`) is the finite-dimension generalization of the earlier
Student near-maximizer calculus, with no assumptions beyond the same
local likelihood, score CLT and o_P(1) total likelihood loss.

Coverage rows closed (all point `interior`):

| Regime | Theorem |
|---|---|
| all free | mle_limit, near_mle_limit |
| mu | hold_mu |
| sigma | hold_sigma |

## Azzalini skew Student (xi, omega, alpha, nu)

New modules `SkewStudentCDF`, `SkewStudentConfine`,
`SkewStudentClosure`, `SkewStudentLocal`, `SkewStudentRank`,
`SkewStudentMoments`, `SkewStudentLimit`, namespace
`Asymptotics.SkewStudentCDF`. The physical coordinates are in the
dossier order; fit domain with free df is omega>0, nu≥1, and
the all-free regular interior truth has nu>1. Zero slant is included
(it does **not** have the skew-normal finite-df score degeneracy).
A held positive df need not satisfy the free-df lower bound.

Main theorem statements:

```lean
theorem excludes_outside_ball {p : V} (hp : p ∈ fitDomain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (fitDomain \\ Metric.ball p r) δ

theorem near_mle_limit {p : V} (hp : p ∈ fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p ∈ fitInterior)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem held_limit_interior {p : V} (hp : p∈fitInterior)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' fitDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)

theorem held_df_limit {p : V} (hp : p∈physicalDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (he : (3:Fin 4)∉range e)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' physicalDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

### CDF and normalization

Use `UnivariateML.StudentSkew.studentCDF`, not an alternative CDF.
The standard-t kernel integrates to one by the prior Student result.
Reflection gives F_v(-z)=1-F_v(z), hence the skew kernel is normalized
with the factor two; physical scale normalization follows by change
of variables. The argument is precisely
a z sqrt((v+1)/(v+z²)), z=(x-m)/s, equal to the dossier's argument.
The key joint CDF formula is

    F_v(z) = 1/2 + z * integral_{0<u<=1} f_v(z*u) du .

The integral has fixed compact integration domain, so
`ContDiffOn.parametric_integral` proves joint smoothness in positive
raw df and finite argument, to arbitrary finite order. A compact
rectangle has strictly positive CDF minimum, and the residual argument
is bounded by |a| sqrt(v+1). This supplies the missing joint df
derivatives from the previous checkpoint.

### Escape cover and compact Wald

The skew multiplier is at most two, so the symmetric Student
upper envelope with inverse df in [0,T], T≥1, gains only log 2.
The generalized `StudentNuisance` argument supplies location and
log-scale bounds uniformly, with away coefficient b chosen so
((1/T+1)/2)b>1/2. No finite-first-moment assumption.
The truth log likelihood is integrable by comparison to its symmetric
Student law and the bounded log-CDF correction.

For slant escape, uniform CDF smallness on a wrong tail is proved over
**all** raw df≥1 using the compactified standardized Student density
envelope C/(1+x²) and its integrable left tail. On the left or right
halfline beyond the bounded center rectangle and unit gap, the
wrong-sign argument has magnitude at least |alpha| min(1,exp(-H)),
where H is the log-scale bound. This follows from
|z|sqrt((v+1)/(v+z²))≥min(1,|z|). Each wrong halfline has positive truth
mass, so the empirical wrong-side term excludes both slant infinities
with margin, uniformly in df (including simultaneous half-normal
limits). This handles half-t, reflected half-t, and their joint
df-to-infinity escapes, not just fixed-df paths.

For the remaining normal face use the closed chart ((xi,log omega,1/nu),
alpha), with inverse df=0 included. `cdfInv_continuousOn` uses the
existing moving-argument Student-to-normal CDF limit at that face, and
`chartDensity_normal` identifies the face with the normalized skew
normal exactly. Interior truth compared to this face is distinguishable:
a finite skew t has log density -(nu+1)log|x| plus a finite constant
on either tail, whereas a skew normal has a quadratic upper log bound.
For finite competitors these same log-tail slopes identify nu;
summing the two positive density tail coefficients after exponentiating
the finite log-tail constants identifies scale (CDF reflection);
their ratio then identifies slant by strict CDF monotonicity.
With those fixed, unequal locations would imply a nonzero period,
contradicting log density tending to minus infinity at the right tail.
No asymptotic determinant calculation is used.

The compact chart admits a common integrable density envelope
C(1+x²)^(-((1/T+1)/2)); Hellinger ratios have norm-square integral one,
strict population gap, and the integrable neighborhood envelope
1+g/f_truth. Thus compact Wald excludes all points off any truth ball,
including the skew-normal seam. Continuity of the report map at
positive inverse df transfers the exclusion to reported coordinates.
The general bounded-domain theorem uses T arbitrary ≥1, then
specializes to T=1 for free df; the held-df proof uses
T=max(1,1/nu_truth) so every candidate on that held slice is covered.
No difficult physical fit competitor is silently dropped.

### Local calculus and information

Compactify observation x as (u,w)=(1,x)/sqrt(1+x²) on the unit circle.
The denominator Q=nu*(omega*u)²+(w-xi*u)² is strictly positive on
the product of that circle and every compact positive-scale/df
parameter set. Define the smooth extended log criterion

    K = logNormalizer(nu)-log(omega)
        -(nu+1)/2 log(Q/(nu*omega²))
        + log 2 + log F_{nu+1}(alpha*(w-xi*u)*sqrt((nu+1)/Q)).

The actual log density is K-(nu+1)/2 log(1+x²).
Its exact physical gradient is the partial parameter gradient of K
minus log(1+x²)/2 times the df axis, and its Hessian is the partial
parameter derivative of that gradient of K (the removed term is affine
in df, so its Hessian is zero). `jointGrad_inner`, `log_deriv`,
`gradient_deriv` prove these are actual derivatives, not merely
bounds on formal expressions. By compactness, the joint derivatives
of K are uniformly bounded, including at both observation infinities.
Consequently the physical Hessian has constant envelope and the
score-square has C(1+x²)^b envelope for every b>0 on compact interior
balls (log ≤ rpow/exponent). The density envelope has exponent a>1/2;
choose b with a-b>1/2. These jointly dominate the two differentiations
under the normalized density integral, proving centered score and
negative expected Hessian equal to the actual score covariance matrix.
The score projections are in L2 and the inverse-information CLT applies.

Rank proof uses different score growth rather than a determinant.
For a constant projection v, the exact identity
inner(gradient(±t),v)+v_df log t=inner(jointGrad(p,(1/t,±1)),v)
shows v_df=0 by bounded tail limits. At the two endpoints the remaining
projection is

    nu*v_omega/omega +
    v_alpha*(±sqrt(nu+1))*f_{nu+1}(±alpha*sqrt(nu+1))
                               /F_{nu+1}(±alpha*sqrt(nu+1)).

The two positive Mills-like factors force v_alpha=0 and give constant
k=nu*v_omega/omega. For fixed df and alpha the location-scale
projection equals

    -v_omega/omega
      - baseLog'(z)*(v_xi+z*v_omega)/omega.

If v_omega≠0, set z=-v_xi/v_omega to contradict the tail value
because nu>0. If v_xi≠0 the derivative of the base log density would
vanish everywhere, contradicting its log-tail decay. Thus all
coordinates vanish, including at alpha=0. This gives positive
definite information for every positive raw df, positive scale,
finite slant. The `LocalLikelihood` witness and `FiniteNear` (now `Local/Near.lean`)
yield root-N efficiency on the full fitting domain, using consistency
to restrict the local ball to nu>1 when nu is free. Held rows use
the inverse of the free-coordinate principal information submatrix.

Coverage rows closed, all point `interior`:

| Regime | Theorem |
|---|---|
| all free | mle_limit, near_mle_limit |
| alpha | hold_alpha |
| alpha+nu | hold_alpha_nu |
| alpha+nu+xi | hold_alpha_nu_xi |
| alpha+xi | hold_alpha_xi |
| nu | hold_nu |
| nu+xi | hold_nu_xi |
| omega | hold_omega |
| xi | hold_xi |

The held-df rows cover all positive held df, and the four free-df
held rows cover the strictly interior nu>1 truth. No boundary or
support-change row is newly claimed.

## Continuation: two-piece regular families

### sstd

The dossier's actual density is a Fernández–Steel two-piece Student density,
not the Azzalini multiplier used by `st`. In natural mode/scale coordinates
write $z=(x-m)/b$, and use $w=z/\xi$ for $z>0$ and $w=\xi z$
for $z\le0$. The common kernel is
$- (\nu+1)\log(1+w^2/(\nu-2))/2$, plus the normalization.
At the join the first location derivative agrees (zero for the kernel),
but the second location derivatives on the two sides are respectively
$- (\nu+1)/(b^2(\nu-2)\xi^2)$ and
$- (\nu+1)\xi^2/(b^2(\nu-2))$.
Unless $\xi=1$, there is no second derivative as the location passes the
observation. Standardizing to reported mean and SD is a smooth invertible
coordinate change for $\nu>2,\xi>0$; it does not remove that moving join.
Even a symmetric truth has asymmetric competitors in any all-free ball.
Hence the prescribed pointwise $C^2$ witness is false. The current
`Chaining/Local` L4 theorem also has the strict dimension hypothesis
$d<4$; the all-free sstd dimension is four. A later treatment must use a
higher-moment or shell route, and prove confinement of both skew infinities,
df two and infinity, and coupled location/scale escapes. No all-free or held
regular row is closed here. For held slices with fixed join the smooth route
may be available; fixing reported mean alone does not fix the join.

### snorm

Exactly the same moving two-piece join occurs with a normal kernel:
the two second location derivatives are $-1/(b^2\xi^2)$ and
$-\xi^2/b^2$. It is C1, not pointwise C2 on a parameter ball (including
balls centered at symmetry). The three-dimensional L4 route is possible
in principle: the generic `C1RemainderCommon` lemma below now supplies
the remainder class from Lipschitz first derivatives. Still required:
polynomial score and gradient-difference envelopes, the population
quadratic expansion across the moving join, positive information in
the standardized coordinates, and joint compact confinement including
the half-normal limits. This is a route obstruction, not a claim
that Gaussian asymptotics fail. No row closed.

## Continuation: Huber — verified prerequisites, not a closed limit

New modules `HuberRegularBase`, `HuberClosure`, `HuberLocal` and
the generic `C1RemainderCommon` are fully checked. They establish the
global confinement, pointwise C1 local model, remainder class, and score
moments without assuming the missing local limit. These are reusable
proved results, like the earlier GED confinement checkpoint.

The confinement statement, in the reported coordinates $p=(\mu,\sigma,\epsilon)$,
is:

```lean
theorem excludes_outside_ball {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.ball p r) δ
```

Here `domain` means positive scale and epsilon. This is full-domain
confinement, also suitable for restricting to held slices. The compact
cutoff chart uses $t=\epsilon/(1+\epsilon)$,
$b=\sigma/\min(1,\epsilon)$, and location. Its two endpoints are
normalized Laplace and normal laws with effective scale $b$.
`lossExt_lower` gives loss at least $|z|-1/2$ for every chart
parameter, including both endpoints. A positive lower bound on the
chart normalizer and this loss bound give a uniform Student-style
upper envelope, so `StudentNuisance` excludes location and scale
escapes including simultaneous changes to cutoff. On compact
chart blocks there is an exponential envelope
$C\exp(-a|x|)$, a normalized continuous density at both endpoints,
and strict population Hellinger separation. Interior identification
uses the unique mode, the quadratic core, and linear-tail contrasts.
Laplace is excluded by its linear rather than quadratic core,
normal by its quadratic rather than linear tails. Compact block
Wald thus proves the displayed exclusion.

For $z=(x-\mu)/\sigma$, define $P=(z-\epsilon)_+$,
$M=(-z-\epsilon)_+$, $G=z-P+M$ and
$N=2\exp(-\epsilon^2/2)/(\epsilon^2 Z_\epsilon)$.
The actual reported score is
($G/\sigma,(-1+zG)/\sigma,N-P-M$).
The squared positive-part expression for the loss proves the
first Fréchet derivative even at both joins. The Hessian exists
off those joins. Compact positive balls have simultaneous bounds
on score norm and its parameter Lipschitz constant by
$B(1+|x|)^2$, with all powers integrable under the truth.
`gradient_independent` uses residuals $0,\pm\epsilon/2$
to force the location and scale coefficients to vanish, then
$\epsilon+1$ to force the epsilon coefficient to vanish.
Differentiation of normalization under an exponentially dominated
integral proves centering. Thus the information is the covariance
of the displayed score, equivalently its second moment, and is
positive definite; `scoreMoments` gives the CLT inputs.

```lean
theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p)
```

The generic `C1RemainderCommon.remainder_class` establishes
continuity, measurability, L4 membership and the integrated
fourth-power Lipschitz bound for the normalized first-order error,
using only first differentiability and a relative Lipschitz
bound on the derivative. The Huber specialization is
`HuberRegular.remainder_class`, with the actual log likelihood
and actual truth law. This resolves the empirical-process
remainder-class portion of the requested Chaining route.

**Unfinished:** the population quadratic expansion and second
normalization derivative (information identity) have not been
formalized. At the moving joins one must differentiate the score
expectation only almost everywhere at truth; the smooth
all-parameter derivative-under-integral lemma is not applicable.
The relative Lipschitz dominated derivative lemma
`hasFDerivAt_integral_of_dominated_loc_of_lip'` is the intended
replacement. The attempted measurable Hessian proof via a
clamped global gradient and `measurable_fderiv_with_param` ran
into elaboration heartbeat timeouts; the unchecked continuation
is outside the tree at `/tmp/asymp-heavy-scratch/HuberExpectation.lean`.
The mean expansion requires differentiating the expected gradient
at truth and integrating the resulting relative derivative estimate
along segments. After that, the exact MLE Chaining limit applies
in dimension three. The generic Chaining theorem presently
requires exact maximizers; near-maximizers require a separate
relative quadratic comparison with an additive total-likelihood
$o_P(1)$ slack. Held slices require pulling back the C1 witness
under the affine coordinate embedding, not the C2 Held wrapper.
No Huber all-free or held row is claimed closed.

## Continuation: Tukey lambda

The whole-real-line support is exactly $\lambda\le0$ under
the quantile parameterization, with logistic at zero.
For the all-free fitted domain $-1\le\lambda\le1$, the open
negative-shape stratum is $-1<\lambda<0$; the zero truth is a
support-transition point (though its own law has full support),
and minus one is a fitted boundary. A held negative shape may
be outside the free-shape interval. Restricting truth to the
negative open stratum does not authorize restricting the fit
domain to negative shape.

The precise unresolved route obligation is a differentiable
joint inverse-quantile chart with polynomial/logarithmic
tail envelopes for the reported scores and their Hessian, plus
full-domain confinement handling both bounded-support competitors
and scale-collapse corner sequences. The existing fixed-sample
escape analysis and quantile identities alone do not give
the uniform population separation/empirical envelopes necessary
for Wald. In particular positive-shape competitors have zero
density on sets of positive truth probability, so the globally
finite-log compact Wald envelope used for the other smooth
families cannot simply be imported. A support-aware upper
contrast, such as a Hellinger root-ratio contrast including
zero density, is needed, with continuity and domination at the
support boundary, and the uniform nuisance exclusion must handle
both signs of shape. No regular row is closed; no claim that the
interior Gaussian assertion is false.

## This continuation: coverage and validation

The earlier sections describe historical checkpoints. This
continuation newly closes **12** interior regular rows: nine st
and three slash (the exact regimes and theorem names are listed
above). The other remaining families have no newly closed
row. Huber has a verified global exclusion and local score/
remainder checkpoint, but no MLE limit theorem. The previous
coordinator checkpoint of 20 std/lst held and skew-normal rows
is unchanged; coverage.csv is not edited.

Last successful individual checks (GNU time wall clock and peak RSS; all exit 0):

| Module | Wall | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| StudentNuisance | 0:09.17 | 2010792 | 0 |
| FiniteNear | 0:13.30 | 1802460 | 0 |
| SlashRegular | 0:08.62 | 2027592 | 0 |
| SlashConfine | 0:09.88 | 1791760 | 0 |
| SlashLocal | 0:07.50 | 1816544 | 0 |
| SlashMoments | 0:06.54 | 1807108 | 0 |
| SlashLimit | 0:04.41 | 1708364 | 0 |
| SkewStudentCDF | 0:07.83 | 2021908 | 0 |
| SkewStudentConfine | 0:04.96 | 2016508 | 0 |
| SkewStudentClosure | 0:22.38 | 2098568 | 0 |
| SkewStudentLocal | 0:05.28 | 1798032 | 0 |
| SkewStudentRank | 0:08.24 | 2026780 | 0 |
| SkewStudentMoments | 0:11.29 | 1797736 | 0 |
| SkewStudentLimit | 0:03.38 | 1747132 | 0 |
| C1RemainderCommon | 0:05.70 | 1707392 | 0 |
| HuberRegularBase | 0:05.52 | 1978800 | 0 |
| HuberClosure | 0:26.66 | 2102124 | 0 |
| HuberLocal | 0:10.68 | 2094348 | 0 |
| Aggregate build | 0:13.06 | 1866204 | 0 |

Aggregate build: **Build completed successfully (9146 jobs)**, with temporary imports of SlashLimit, SkewStudentLimit, and HuberLocal (including their new dependencies). Imports restored, and `git diff --exit-code dev/lean/Asymptotics.lean` passed. Only Lean checks were run, with the prescribed runner, nice value and LEAN_NUM_THREADS=1. No commits, board edits, or changes to the existence library.

## Continuation after the st/slash checkpoint: Huber closed

The new `HuberExpectation.lean` resolves the previous measurable Hessian
obstruction. The joint score is continuous on the full positive
parameter domain; clamping the two positive coordinates below at half
their truth values gives a globally continuous extension that agrees
with the actual score on a neighborhood of truth. The explicit
composition type annotation avoids the earlier elaboration timeout.
The two joins are null under both Lebesgue measure and the truth law.

The differentiation lemma
`hasFDerivAt_integral_of_dominated_loc_of_lip'` permits derivatives
at truth only almost everywhere. The relative Lipschitz envelope for
the density-weighted score is
`C*(B+B^2)*(1+|x|)^4*exp(-a*|x|)`; it follows from the compact
density and score envelopes and a segment mean-value argument for
the density. Differentiating its identically zero integral gives the
information identity.

```lean
theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p)
theorem expectedScore_deriv {p : V} (hp : p∈domain) :
    HasFDerivAt (expectedScore p) (-op (information p)) p
theorem population_quadratic {p : V} (hp : p∈domain) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, ∀ q, dist q p<δ →
      |expectedLog p q-expectedLog p p+
        ⟪op (information p) (q-p),q-p⟫_ℝ/2|≤ε*‖q-p‖^2
```

The population log gradient is the expected score, obtained by
differentiating under its polynomial envelope. Adding half the
information quadratic to the criterion gives a derivative whose norm
is little-o of the distance to truth. The existing normalized remainder
bound applied to that deterministic criterion yields the displayed
quadratic expansion (no need to assume continuous sample Hessians).
The centered score then converts it exactly to the
`C1LocalLikelihood.mean_expansion` field.

`C1Near.lean` extends the relative comparison and C1 local theorem
to total-likelihood near maximizers. The extra slack is chosen as
`k*t^2/8`, where `k` is a positive quadratic lower-bound constant and
`t` the prescribed root-n comparison tolerance. All errors are still
dominated by the quadratic gap; the four failure-probability terms
are controlled exactly as for exact maximizers. No stronger
root-n consistency assumption is used.

`C1Held.lean` proves isometric affine restriction of the entire C1
witness, including its remainder class and population expansion,
and a near-maximizer consistency transfer from all-free exclusion.
The projected score covariance is the free-coordinate principal
submatrix before inversion.

The unconditional all-free statements in `HuberLimit.lean` are:

```lean
theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

`HuberHeld.lean` contains the general held exact and near limit in
the reported coordinates, with covariance equal to the inverse of
the free-coordinate principal information matrix:

```lean
theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hk : 0<k) (hk4 : k<4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Newly closed Huber rows, all point `interior`:

| Regime | Named exact theorem |
|---|---|
| all free | mle_limit |
| epsilon | hold_epsilon |
| epsilon+mu | hold_epsilon_mu |
| epsilon+sigma | hold_epsilon_sigma |
| mu | hold_mu |
| mu+sigma | hold_mu_sigma |
| sigma | hold_sigma |

The general near theorem covers every listed held slice, as well.
No Huber regular interior row remains open.

## Continuation: snorm closed (moving join)

The previous pointwise-C2 obstruction is genuine but does not obstruct
the C1 route. The new modules `TwoPieceNormalBase`,
`TwoPieceNormalConfine`, `TwoPieceNormalLocal`,
`TwoPieceNormalExpectation`, `TwoPieceNormalLimit`, and
`TwoPieceNormalHeld` prove full-domain exact and near MLE limits.

The natural coordinates are mode $m$, left width $a>0$ and
right width $b>0$. In these coordinates, writing
$L=(m-x)_+$, $R=(x-m)_+$, the log density is
`log(halfMean/(a+b)) - L^2/(2*a^2) - R^2/(2*b^2)`.
`naturalLog_eq` gives exactly the two-piece kernel of
`UnivariateML.TwoPieceNormal.logLik`. Its normalization
follows from the two half-Gaussian integrals. The actual fit
domain is the reported mean, positive SD, positive skew
$(\mu,\sigma,\xi)$. With $w=1/(1+\xi^2)$,
$T=\sigma/\sqrt{\operatorname{varianceFraction}(w)}$,
the chart is $(\mu-\operatorname{halfMean}(1-2w)T,wT,(1-w)T)$.
The reverse chart gives the mean, SD and square root of
the right-to-left width ratio. Both maps are C3 on their
positive domains and inverse there. In particular this is
not the different Azzalini skew-normal parameterization.

**Confinement.** `log_upper` bounds the log density by
`log halfMean - log(a+b) - ((x-m)/(a+b))^2/2`.
The common Student nuisance theorem then uniformly excludes
total width collapse/inflation and unbounded mode. On the
remaining bounded mode/log-total-width rectangle, both
individual width collapses are excluded by fixed empirical
left and right tail masses bounded below with probability
tending to one: e.g. on $x<-M-1$ the left penalty is at
least $1/(2a^2)$ for every allowed mode $|m|\le M$.
The two asymmetric half-normal limit laws are thus excluded
even with varying mode and width. This leaves a compact
natural-coordinate box with positive widths, whose continuous
reported image is compact. The compact density envelope
is $C\exp(-c|x|)$, so all polynomial truth moments are
integrable. The Hellinger root-ratio contrast gives strict
population separation, using the unique mode and the
quadratic contrast on either side to identify both widths.
The checked exclusion is

```lean
theorem excludes_outside_ball {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p)
      (domain \ Metric.ball p r) δ
```

**Local route.** The natural score is
`(-L/a^2+R/b^2, -1/(a+b)+L^2/a^3, -1/(a+b)+R^2/b^3)`.
The normalized squared positive part is differentiable
everywhere: the derivative agrees at the moving join.
The reported score `gradient` is the adjoint of the
chart derivative applied to this natural score.
`naturalGradient_independent` uses the mode and two
negative-side observations to eliminate the left-width
and mode coefficients, then one positive-side observation
to eliminate the right-width coefficient. The invertible
chart derivative transfers independence to the reported
coordinates, also at symmetry. The information is the
actual reported score covariance, equal to its second
moment. There are no determinants in this argument.

On compact natural-coordinate sets the score and its
Lipschitz constant are bounded by $B(1+|x|)^2$. Smooth
chart and chart-derivative bounds on compact convex balls
transfer these bounds to reported coordinates.
`C1RemainderCommon.remainder_class` therefore supplies the
L4 remainder class from the eighth truth moment. Away
from the single null join the score is differentiable;
the measurable Hessian is obtained by the same clamped
extension technique as Huber. The relative dominated
derivative theorem gives the normalization information
identity and the Hessian of the expected log at truth,
and the deterministic remainder theorem gives the
population quadratic expansion. This resolves the local
C1 route without assuming any observation-wise C2 ball.

The unconditional statements (namespace
`Asymptotics.TwoPieceNormalRegular`) are:

```lean
theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

All coordinate holds use the same full-domain exclusion and
the restriction of the C1 witness to the actual reported
affine slice. The general theorem is

```lean
theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (hk : 0<k) (hk4 : k<4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

Newly closed snorm rows, all point `interior`:

| Regime | Named exact theorem |
|---|---|
| all free | mle_limit |
| mean | hold_mean |
| mean+sd | hold_mean_sd |
| mean+xi | hold_mean_xi |
| sd | hold_sd |
| sd+xi | hold_sd_xi |
| xi | hold_xi |

The general near theorem covers all the listed slices too.

## Continuation: unresolved sstd and Tukey lambda

* **sstd:** the current C1 and shell routes have a structural
  dimension constraint. Both `Chaining.C1LocalLikelihood.mle_limit`
  and `Chaining.ShellLocalLikelihood.mle_limit` take `d < 4` (the shell
  route now takes `d < k` for moment order `k = 2, 4, 6`).
  Their empirical-process Kolmogorov step depends on the strict
  covering-exponent inequality, not merely on a convenient
  assumption in the final statement. The four reported free
  coordinates of sstd give $d=4$, so the L4 theorem cannot be
  instantiated even if the moving-join population Hessian is
  integrated as for Huber and snorm. The current shell-fields
  constructor also produces an L4 class, not a higher-moment
  process. A higher-moment chaining theorem (e.g. L6) or a
  dimension-free shrinking-ball LLN for the relative second-order
  error is required. The latter is plausible here: off the moving
  join the pointwise score derivative at truth exists, and a
  dominated modulus of the relative derivative error could
  be averaged directly, avoiding chaining. Neither replacement
  is in the present library. The remaining family-specific
  work is the joint tail/shape/skew envelope, normalization
  information identity, and natural-to-reported moment chart
  for `nu>2`. No sstd row is closed in this continuation.
  This is a limitation of the prescribed formal routes, not
  a failure of statistical regularity.
* **tlambda:** the open negative all-free stratum is
  $-1<\lambda<0$, with the full fitted competitor shape
  interval $[-1,1]$. Correction to the earlier report:
  `AE10TukeyLambda.exists_analytic_joint_inverse` and
  `AE10TukeyLambda.interior_logDensity_analytic` already
  establish joint interior inversion and log-density analyticity,
  including the logistic seam. They remove the pointwise local
  smoothness obstacle; the unresolved analytic obligation is
  a uniform integrable differentiated inverse-quantile envelope.
  The separate full-domain obstacle is that positive-shape
  competitors have bounded moving supports; the real-valued
  interior log-density default away from its inverse image is
  not the actual extended log likelihood there. The existing
  `Confine.Excludes.extended_of_dom` can transfer exclusion
  from a finite upper contrast. A further source audit found that
  `TL3HeldMu.fitted_radial_square` and `fitted_weight_bounds`
  already prove, on the entire fitted interval, the common
  standardized bound `|Q l p|^2 * weight l p ≤ 256` and
  `0 ≤ weight l p ≤ 1/2`, including shape zero and the
  uniform endpoint. Thus the nuisance envelope can be derived
  without reproving the existing escape estimates: combine the
  two bounds into `weight ≤ 513/(1+|Q|^2)` and use the
  StudentNuisance argument on an upper log contrast.
  The compact support-aware population separation still needs
  a Hellinger root-ratio upper contrast including zero density
  on the compact block, paying particular attention to the
  uniform endpoint and the moving support edges. The fitted sequence must be
  competitive for the actual likelihood, not the inverse's
  off-support default. The full limit was not completed in
  this continuation; no coverage row is claimed.

## Continuation ledger

This pass closes **14** additional regular interior rows: seven
Huber and seven snorm, including all twelve held regimes.
Previous checkpoints are unchanged. The four-dimensional sstd
and support-changing Tukey lambda problems remain open as above.

Last successful checks (GNU time, peak resident KiB):

| Module | Wall | Peak RSS | Exit |
|---|---:|---:|---:|
| HuberExpectation | 0:15.28 | 2068768 | 0 |
| C1Near | 0:04.59 | 1746308 | 0 |
| C1Held | 0:05.74 | 1735736 | 0 |
| HuberLimit | 0:03.91 | 1738828 | 0 |
| HuberHeld | 0:02.44 | 1701772 | 0 |
| TwoPieceNormalBase | 0:04.65 | 2051076 | 0 |
| TwoPieceNormalConfine | 0:09.57 | 1841368 | 0 |
| TwoPieceNormalLocal | 0:08.92 | 1838672 | 0 |
| TwoPieceNormalExpectation | 0:07.62 | 1844884 | 0 |
| TwoPieceNormalLimit | 0:03.10 | 1737876 | 0 |
| TwoPieceNormalHeld | 0:02.69 | 1707196 | 0 |
| Aggregate build | 0:08.11 | 1540612 | 0 |

Final aggregate: **Build completed successfully (9470 jobs).** Temporary imports of HuberHeld and TwoPieceNormalHeld (transitively all 11 new modules) removed; root diff check passed. All new modules are placeholder-free and below 1500 lines. No coverage.csv, board, git history or existence-source edits.

## Continuation (2026-12-05): dimension-free relative-score LLN and sstd

This supersedes the earlier unresolved sstd entry.

### Generic replacement for the four-dimensional obstruction

`Asymptotics/Families/RelativeScoreLLN.lean` provides
`RelativeScoreLLN.LocalData`, a dimension-independent local likelihood
witness. The log density is differentiable on a closed ball with continuous
score there, and the score is measurable in the observation and differentiable
at the truth almost everywhere with measurable integrable derivative H.
The only extra envelope needed is an integrable e such that
`‖g x q - g x p.truth‖ ≤ e x * ‖q - p.truth‖` on that ball a.e.
In particular the pointwise Hessian need not exist at the moving join or
be continuous across it. No fourth or higher moment of the envelope
and no dimension inequality appear.

The proof applies the compact-Wald neighborhood-envelope construction to
the relative score linearization error on a punctured ball. Its pointwise
limit is zero a.e.; its integrable upper bound is e plus the norm of H.
For any ε a measurable integrable dominating modulus on a smaller ball
has integral less than ε. An ordinary SLLN for that modulus and the
finite-dimensional Hessian average gives a uniform relative score
approximation with probability tending to one. The fundamental mean-value
bound for a C1 function then gives the sample quadratic expansion with
error bounded by ε times the square of the root-N displacement.
The C1Near comparison with the random information-scaled score supplies
the root-N rate and the asymptotic linearization for oP(1) total
likelihood slack. The CLT is `ScoreMoments.inverse_information_clt`.

The checked theorem (namespace `Asymptotics.RelativeScoreLLN`, with
`V = EuclideanSpace ℝ (Fin d)`) is:

```lean
theorem LocalData.efficient_near_mle_limit
    (h : LocalData ν p ℓ g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x,H x ∂ν)=-(J : V →L[ℝ] V))
    (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (hpos : ∀ v : V, v≠0 → 0<⟪J v,v⟫_ℝ)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin d)))
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν (fun x ↦ g x p.truth) I)
    (hI : (J : (EuclideanSpace ℝ (Fin d)) →L[ℝ] (EuclideanSpace ℝ (Fin d))) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) I)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧
    Efficient P m.estimate p.truth I
```

For TASK-669: this is directly reusable for SGED whenever the relative
score envelope is integrable. If the moving cusp prevents an integrable
pointwise relative bound, the theorem does not independently solve that
case; the shell route or a stronger averaged argument remains necessary.
`RelativeScoreHeld.lean` restricts the witness along isometric affine
charts, including Hessian compression and its integral identity.

### sstd: consistency, local moments and information

The all-free reported domain is (mean, sd, xi, nu), with sd and xi
positive and nu > 2 (including xi = 1). The natural chart uses the
mode m, the two ordinary Student scales a,b and inverse df t. In
`TwoPieceStudentBase`, w = 1/(1+xi²); the total scale is
sd / (sqrt(nu) * sqrt(varianceFraction nu w)), using the existing
`SS3HeldMomentsShape` variance and `TwoPieceStudent.halfMoment`.
The natural mode subtracts the corresponding signed first moment from
the reported mean. Both charts are smooth inverse maps on the interior.
The two-piece log law is the existing symmetric Student log law on
each half plus the normalization log(2*s/(a+b)). Its integral is one,
including the closed shape chart t ∈ [0,1/2].

`excludes_outside_ball` in `TwoPieceStudentConfine.lean` proves, with no restriction
to a held slice or local fit:

```lean
theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (domain \ Metric.ball p r) δ
```

(The declarations in these family modules share namespace
`Asymptotics.TwoPieceStudentRegular`.)
The nuisance envelope bounds the likelihood by the existing Student
scale/location penalty with total width a+b and the uniform added
log 2. This excludes mode escape and total scale inflation/collapse,
including simultaneous shape and skew drift. After these exclusions,
fixed positive-probability left and right truth tails rule out collapse
of either side scale with the uniform log bound -log(1/2)+2 log s on
the corresponding distant half. This covers skew going to zero or
infinity and the half-t / half-normal edges. The remaining natural
compact rectangle contains t=0 (two-piece normal) and t=1/2
(two-piece t2); both are normalized competitors. The density is bounded
there by C/(1+x²); the Hellinger root-ratio block Wald excludes every
closed block missing truth. Identifiability follows from the unique
mode and right log derivatives at two residuals, identifying inverse
df and the right scale; a left derivative identifies the left scale.
Continuity of the inverse reported chart at truth transfers the
exclusion, regardless of divergent reported moments on a face.

`TwoPieceStudentLocal` proves differentiability of the log at every
observation, including the join: both one-sided gradients there coincide
with the shape derivative of the log normalizer minus the differential
of log(a+b). The score is jointly continuous, differentiable away from
the mode, and has a Lipschitz envelope on each sufficiently small
reported ball. For every b>0 it and its Lipschitz constant are bounded
by B(1+x²)^b. The symmetric Student envelope is transported to each
half, the straight segment is split at the join to bound changes
across it in natural coordinates, and smooth chart derivatives
transfer to reported coordinates.

`TwoPieceStudentMoments` chooses a common ball with density upper
bound C(1+x²)^(-a), a>1/2+2b. This integrates the score and squared
score, and justifies differentiating normalization for a centered score.
Rank uses linear independence modulo constants rather than a determinant:
each analytic half-score projection that is constant on its own half
is constant on the whole line by analytic uniqueness. The existing
symmetric Student rank lemma (odd rational, even rational, log)
then kills mode, shape and that half's scale direction. Applying
both halves kills every direction, and the chart derivative is
injective. The score covariance I is therefore PD in the reported
coordinates.

`TwoPieceStudentExpectation` obtains measurability of the a.e. Hessian
via a continuous safe-domain extension and measurable Fréchet derivative.
The mode singleton has zero truth mass. Differentiating the centered
density-weighted score under the integral is justified by
C(B+B²)(1+x²)^(2b-a). The mean Hessian is minus the integral of the
score outer product, i.e. minus I. Its integrable envelope and the
relative score bound supply the dimension-free local witness.

### Full sstd theorem

`TwoPieceStudentLimit.lean` (namespace
`Asymptotics.TwoPieceStudentRegular`) proves:

```lean
theorem near_mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Here V is EuclideanSpace ℝ (Fin 4), the domain and the actual
density are as above. Near maximization means a loss of oP(1)
in total log likelihood, with domain membership with probability
tending to one; consistency alone also holds for a mean-likelihood
loss oP(1) relative to truth by `consistent_near`. Efficient
includes the positive definiteness of I and convergence in
distribution of rootNError to multivariateGaussian 0 I⁻¹.

`TwoPieceStudentHeld.lean` proves the two generic held theorems:

```lean
theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)

theorem held_mle_limit {p : V} (hp : p∈domain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample (fun x z ↦ logDensity x (slice e p z))
      (slice e p ⁻¹' domain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

The slice fixes the complement of e at the truth and inserts the
free reported coordinates, not natural-chart coordinates. Its
information is the principal submatrix of the all-free I, **before**
inversion. Confinement restricts by the isometric chart; the
relative Hessian, moments and CLT restrict by the adjoint. No
separate dimension bound or held-specific regularity assumption is
required. All fourteen nontrivial proper subsets are given named
exact theorems, including the one not represented in the coverage
table (nu+sd+xi held). Every named exact theorem also admits its
near-maximizer counterpart through the generic theorem.

### Continuation coverage ledger

These **14** coverage rows (family sstd, point interior, local_type
regular) are newly closed; the extra nu+sd+xi theorem is not a
coverage row. No face or support-change row is claimed.

| Regime | Named exact theorem |
|---|---|
| all free | mle_limit |
| mean | hold_mean |
| mean+nu | hold_mean_nu |
| mean+nu+sd | hold_mean_nu_sd |
| mean+nu+xi | hold_mean_nu_xi |
| mean+sd | hold_mean_sd |
| mean+sd+xi | hold_mean_sd_xi |
| mean+xi | hold_mean_xi |
| nu | hold_nu |
| nu+sd | hold_nu_sd |
| nu+xi | hold_nu_xi |
| sd | hold_sd |
| sd+xi | hold_sd_xi |
| xi | hold_xi |

The optional negative Tukey-lambda continuation is not closed here.
The remaining obligations are those recorded above: (i) uniform
integrable differentiated inverse-quantile envelope on balls wholly
inside -1 < lambda < 0 and rank of the resulting score, (ii) actual
support-aware likelihood definition and Hellinger compact exclusion
for the full fitted shape interval [-1,1], including the discontinuous
uniform endpoint. The dimension-free theorem does not discharge
these obligations by itself. No Tukey-lambda coverage row is claimed.

### Verification after reboot

All nine modules were rechecked individually in order with the requested
Lean command, one process at a time, LEAN_NUM_THREADS=1. GNU time
reports (peak resident KiB):

| Module | Wall | Peak RSS | Exit |
|---|---:|---:|---:|
| RelativeScoreLLN | 0:15.86 | 1764876 | 0 |
| RelativeScoreHeld | 0:11.89 | 1735272 | 0 |
| TwoPieceStudentBase | 0:06.09 | 1808676 | 0 |
| TwoPieceStudentConfine | 0:25.14 | 1815608 | 0 |
| TwoPieceStudentLocal | 0:24.38 | 1847632 | 0 |
| TwoPieceStudentMoments | 0:04.88 | 1734516 | 0 |
| TwoPieceStudentExpectation | 0:07.04 | 1782560 | 0 |
| TwoPieceStudentLimit | 0:06.92 | 1699768 | 0 |
| TwoPieceStudentHeld | 0:06.79 | 1704052 | 0 |
| Aggregate build | 0:14.31 | 1540688 | 0 |

Final aggregate: **Build completed successfully (9540 jobs).** All nine
new modules were temporarily imported explicitly from Asymptotics.lean;
the imports were then removed and `git diff --exit-code dev/lean/Asymptotics.lean`
passed. The nine modules total 2997 lines, with maximum module size
609 lines. All are placeholder-free (no sorry, admit, axiom, or
native_decide), and all family-specific analytic and probabilistic
obligations of the sstd theorem are proved, not assumed. No existing
Lean source, coverage.csv, board or git history was changed.

## Continuation (2026-12-05): Tukey lambda, negative whole-line stratum

The fitted model used here has reported coordinates (mu, sigma, lambda),
with sigma > 0 and -1 ≤ lambda ≤ 1. The truth stratum is
sigma > 0, -1 < lambda < 0. In particular competitors are **not**
restricted to this truth stratum.

### Density and global confinement

`TukeyLambdaBase.lean` uses the existence library's extended quantile Q
and reciprocal derivative weight. The physical quantile is mu+sigma*Q(u).
The physical density is the weight at the interior inverse divided by
sigma; off the positive-shape support it is zero. At lambda=1 it uses the
closed uniform support with density 1/(2*sigma), matching the graph
endpoint convention. Consequently the extended log likelihood `logE`
assigns bottom, not log zero's real-valued default, to every zero-density
observation. The usual substitution through the strictly increasing
physical quantile gives normalization and integrability; for negative
truths the quantile image is the whole real line. The law is equivalent
to Lebesgue measure. Truth log integrability follows by substitution to
the uniform probability interval and domination by a constant plus
2(|log u|+|log(1-u)|).

The global exclusion is the actual extended contrast:

```lean
theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap sample (fun x ↦ logDensity x p) logE)
      (fitDomain \ Metric.ball p r) δ
```

There are three blocks:
* Across every fitted shape, the existing TL3HeldMu fitted weight and
  radial-square estimates imply weight ≤ 513/(1+Q²). The finite
  log majorant log(513)-log(sigma)-log(1+((x-mu)/sigma)²),
  made tight at truth, satisfies the StudentNuisance upper-envelope
  conditions. The bounded truth density and bulk/away SLLNs exclude
  all location escapes, scale inflation and collapse. The real contrast
  is transferred to the extended one by Excludes.extended_of_dom.
* For every fixed positive epsilon, all lambda≥epsilon competitors
  in the remaining compact location/scale box have support bounded
  above by M+exp(H)/epsilon. The true density is positive on the
  entire line. A positive-probability upper tail and the SLLN
  ensure a sample observation outside all these supports, hence
  every such competitor has extended likelihood bottom. This
  includes the uniform face.
* The remaining compact block lambda∈[-1,1/2] includes the logistic
  seam and positive shapes arbitrarily close to zero. Its density is
  jointly continuous (zero at support edges for positive lambda<1):
  at an interior probability use the existing analytic inverse;
  at an exterior or boundary point compare the observation to a
  fixed nearby interior quantile, forcing the inverse probability
  close to 0 or 1 and use weight ≤ sqrt(min(u,1-u)).
  `TukeyLambdaCompact` proves normalization for this whole block
  by change of variable, including the two shape faces of the block.
  Equal densities imply equal physical quantiles by integrating at
  the quantile and strict monotonicity of the truth CDF. Their
  common median identifies mu; at u=1/2, the quotient of the third
  and first physical quantile derivatives is
  4(lambda-1)(lambda-2), strictly identifying lambda on the
  compact interval; the first derivative then identifies sigma.
  The common radial bound on the box is C/(1+x²); therefore the
  square-root likelihood ratio has an integrable upper envelope
  1+C/((1+x²)*density_truth). Its expected value is strictly less
  than one off truth by normalization and identifiability.
  Compact block Wald applies to this continuous ratio. The
  finite Hellinger majorant log f_truth+2(sqrt(f/f_truth)-1)
  dominates actual extended log density, so its separation
  transfers to the full extended likelihood. Union of the three
  blocks proves the displayed whole-domain theorem.

### Local differentiation and bounds

`TukeyLambdaDifferential` proves implicit differentiation of
F(x;p) in all three reported coordinates. Write u=F(x;p),
J=u^(lambda-1)+(1-u)^(lambda-1),
J_u=(lambda-1)(u^(lambda-2)-(1-u)^(lambda-2)),
J_lambda=u^(lambda-1)log u+(1-u)^(lambda-1)log(1-u), and
Q_lambda=(u^lambda log u-(1-u)^lambda log(1-u)-Q)/lambda.
Then
dF[v]=(-v_mu/sigma-(x-mu)v_sigma/sigma²-Q_lambda v_lambda)/J.
The verified reported score coordinates are
J_u/(sigma J²),
-1/sigma+J_u(x-mu)/(sigma²J²),
and -J_lambda/J+J_u Q_lambda/J².

`TukeyLambdaJets` bounds the score and its directional
derivatives using normalized factors instead of singular raw
inverse-probability derivatives. For the two tail probabilities
a_i in {u,1-u}, all T_ij=a_i^lambda/(a_j J) and R_j=1/(a_j J)
lie in [0,1] at negative lambda. If a_i≤a_j use
a_i^lambda=a_i*a_i^(lambda-1); otherwise monotonicity of the
negative power supplies the bound. This controls Q/(a_j J),
Q_lambda/(a_j J), the relative derivative dF/a_j, and dJ/J.
The scalar value-and-directional-derivative calculus then
bounds every score coordinate and derivative in any unit
direction by 4096*(50 K² L)^8, where
L=1+|log u|+|log(1-u)|, K≥1 bounds reciprocal scale and
reciprocal absolute shape. In particular no raw negative power
of F occurs in the final bound.

`TukeyLambdaLocal` obtains continuous joint gradient and
Hessian from the analytic joint log density via the Riesz map
and partial Fréchet derivatives. On a small reported ball
K also bounds |mu|. For either tail probability a, a^lambda
≤2+|Q|, hence |log a|≤K log(2+|Q|).
The log-versus-power estimate with exponent 1/64 bounds L
uniformly by a constant times (1+x²)^(1/64). After raising
to the eighth power the score and Hessian norms are both
bounded by B(1+x²)^(1/8). Their squares are integrable under
the common C/(1+x²) density envelope. This allows differentiation
of normalization and of the density-weighted score without
third derivatives. The analytic smoothness applies throughout
the negative truth stratum, not uniformly across lambda=0.

`TukeyLambdaMoments` differentiates normalization to center the
score. `TukeyLambdaRank` differentiates the actual CDF under the
integral using the same envelope. A constant score projection
must be zero by centering; the derivative of every CDF value is
then zero. Implicit differentiation and evaluating at physical
quantiles yields v_mu+v_sigma Q(u)+sigma v_lambda Q_lambda(u)=0.
At u=1/2 this kills v_mu. For u<1/2,
Q(u)<0 and Q_lambda(u)/Q(u)≤log u-1/lambda, which diverges
toward minus infinity as u decreases to zero. Consequently
v_lambda must vanish, and then v_sigma vanishes. This is a
rank proof by tail growth, not by a determinant.

`TukeyLambdaInformation` proves the score covariance I is positive
definite by the preceding rank argument and positivity of the truth
density. Differentiating the density-weighted score (which integrates
to zero at each nearby parameter) gives the information identity
E H = -I. The common derivative envelope is proportional to
(1+x²)^(-3/4) in Lebesgue integration. The score moments supply the
library's inverse-information CLT. The dimension-free RelativeScoreLLN
local theorem applies, using the mean-value inequality and the
integrable Hessian bound to provide its relative-score hypothesis.
Here the stronger ordinary C² hypotheses also hold.

### Held-location fitting-domain exception

The actual dossier exempts a held mu from the lower fitted shape
bound. Thus the all-free fitted interval [-1,1] suffices for the other
five target regimes on this truth stratum, but **not** for the
mu-held row: that row requires lambda∈(-∞,1]. The proof includes a
separate whole-domain extension, `TukeyLambdaHeldMuConfine`.

For q with the true mu held and lambda≤-1, the existing
TL3HeldMu inverse-shape density bound implies
f_q(x)≤1/(2(-lambda)|x-mu|) for x≠mu, independently of scale.
The truth has no atom at mu and log|x-mu| is integrable (bounded
truth density near zero residual, radial tail envelope outside).
This excludes lambda→-∞ uniformly over scale. The existing
uniform peak bound 1/(2*sigma) excludes scale→∞. On a bounded
shape interval [-A,-1] the existing radial-likelihood bound
2e/|x-mu|+2e^(-A-1)*sigma/|x-mu|² excludes scale→0:
choose a positive-probability fixed tail |x-mu|≥1,
make e small, then sigma≤e/e^(-A-1). The log upper envelope is
-log|x-mu|+D*indicator_tail, with D<0 chosen to give positive
population separation; on the complement use the inverse-shape
bound. The remaining box in shape and scale is compact and
disjoint from truth. Its density envelope is C/(1+x²)^(1/2),
obtained by combining the peak and residual bounds. Although
this envelope alone is not integrable on the line, the square
root of its product with the truth density is bounded by a
constant times (1+x²)^(-3/4), which is integrable; this is exactly
the root-ratio envelope under the truth law. The generalized
compact Hellinger Wald from the preceding block therefore applies.
Union with the bounded fitted chart gives

```lean
theorem held_mu_excludes_outside_ball {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (extendedMeanGap s (fun x ↦ logDensity x p) logE)
      ({q∈wideDomain | q 0=p 0} \ Metric.ball p r) δ
```

where wideDomain is sigma>0, lambda≤1. The mu-held consistency
proof is on this full unbounded domain; after consistency, the
near-maximizer lies in the bounded fitted chart with probability
tending to one and the local limit transfers. No lower shape
restriction is silently imposed on the held-location estimator.

### Full likelihood limit statements and held rows

Namespace `Asymptotics.TukeyLambdaRegular`. The theorem is for any
IIDSample and measurable EstimatorSequence, using the common
`Frechet.ExtendedNearMaximizes` convention: nonnegative total
log-likelihood slack tending to zero in probability, and the
global comparison and domain membership holding with probability
tending to one. The exact-maximizer statement uses zero slack.
The real finite log-likelihood comparison is valid only after
consistency has put the estimator in the negative whole-line
neighborhood with probability tending to one. Information I is
the score covariance in (mu,sigma,lambda), equivalently the
negative expected Hessian. The free-coordinate covariance in
the Gaussian limit is the inverse of the principal information
submatrix, not a submatrix of the all-free inverse.

```lean
theorem near_mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s logE fitDomain m slack) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)

theorem mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : ExtendedMaximizes s logE fitDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

Generic held theorem (bounded fitted chart; the held-location
exception has its own stronger statement below):

```lean
theorem held_near_mle_limit {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' fitDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e)
```

For the held-location slice eMu (free sigma,lambda):

```lean
theorem hold_mu_near {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (slice eMu p z))
      (slice eMu p ⁻¹' wideDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth eMu p) ∧
      Efficient P m.estimate (Held.freeTruth eMu p) ((information p).submatrix eMu eMu)

theorem hold_mu {p : V} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω F)
    (hm : ExtendedMaximizes s (fun x z ↦ logE x (slice eMu p z))
      (slice eMu p ⁻¹' wideDomain) m) :
    Consistent P m.estimate (Held.freeTruth eMu p) ∧
      Efficient P m.estimate (Held.freeTruth eMu p) ((information p).submatrix eMu eMu)
```

### Continuation coverage ledger

All six requested regular rows are proved **on the specified open
negative stratum -1 < lambda < 0**. The ledger records the stratum
explicitly because the existing CSV point label is broader.

| Family | Regime | Point (proved portion) | Named exact theorem |
|---|---|---|---|
| tlambda | all free | interior: -1 < lambda < 0 | mle_limit |
| tlambda | lambda | interior: -1 < lambda < 0 | hold_lambda |
| tlambda | lambda+mu | interior: -1 < lambda < 0 | hold_lambda_mu |
| tlambda | lambda+sigma | interior: -1 < lambda < 0 | hold_lambda_sigma |
| tlambda | mu | interior: -1 < lambda < 0 | hold_mu |
| tlambda | sigma | interior: -1 < lambda < 0 | hold_sigma |

The logistic seam lambda=0 is in the broader regular classification
but is **not** claimed as a truth point here. The existing joint
analytic inverse covers the seam and the compact exclusion includes
it as a competitor. The present derivative envelope, however, uses a
reciprocal absolute shape bound, and an open ball across zero would
also have positive-shape competitors whose support is not the whole
line. Proving the seam as a truth requires a separate support-aware
local expansion (or a logistic nuisance-only transfer in fixed
lambda rows). The positive-shape regular portion 0<lambda<1/2,
the negative extension lambda≤-1 where held coefficients permit
it, the active shape boundary, and moving-endpoint critical/Poisson
strata are outside this job. No claim is made on those portions.

### Final verification

The following checks are from the final sequential individual Lean run
with LEAN_NUM_THREADS=1; peak resident memory in KiB.

| Module | Wall | Peak RSS | Exit |
|---|---:|---:|---:|
| TukeyLambdaBase | 0:03.26 | 2001072 | 0 |
| TukeyLambdaCompact | 0:03.44 | 2023672 | 0 |
| TukeyLambdaConfine | 0:02.54 | 1732304 | 0 |
| TukeyLambdaWald | 0:08.10 | 1792952 | 0 |
| TukeyLambdaDifferential | 0:03.17 | 1990452 | 0 |
| TukeyLambdaJets | 0:05.13 | 1817272 | 0 |
| TukeyLambdaLocal | 0:04.42 | 1776788 | 0 |
| TukeyLambdaMoments | 0:03.59 | 1751748 | 0 |
| TukeyLambdaRank | 0:03.38 | 1994320 | 0 |
| TukeyLambdaInformation | 0:04.32 | 1792960 | 0 |
| TukeyLambdaLimit | 0:05.01 | 1748476 | 0 |
| TukeyLambdaHeld | 0:03.51 | 1721500 | 0 |
| TukeyLambdaHeldMuConfine | 0:06.64 | 2042868 | 0 |
| TukeyLambdaHeldMu | 0:02.88 | 1740328 | 0 |
| Aggregate build | 0:08.57 | 1550696 | 0 |

Final aggregate: **Build completed successfully (9736 jobs).**
All fourteen new modules were explicitly temporarily imported into
Asymptotics.lean; the imports were then removed, and
`git diff --exit-code dev/lean/Asymptotics.lean` passed.
The modules total 3612 lines, largest module 572 lines.
No sorry, admit, axiom or native_decide occurs in the new files,
and no family-specific proof obligations are left as hypotheses
of the negative-stratum likelihood limit. No existing Lean source,
coverage.csv, board or git history was changed.
