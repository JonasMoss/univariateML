# TASK-677 — written face asymptotics and free-power GB2

2026-12-05 · worktree `codex/asymp-written` · no commit

## Continuation result (supersedes the initial status below)

The continuation finished two additional original face rows, the
all-free GB2 interior, and all nine contingent finite-information
free-power faces. Two original rows remain genuinely unfinished:
the Burr Pareto corner and the beta-binomial Poisson corner. The
final status, new checked statements, mathematical details and green
validation are recorded in the **Continuation** section at the end.
The initial result below is kept as historical evidence from the
first pass (already merged by the coordinator).

## Initial scope and result

This is a partial completion of the card, not a regrading of all the
written rows. All retained declarations are kernel-checked Lean proofs;
the results below distinguish a completed optimizer limit from a
consistency-only, deterministic recovery, or finite-sample identity.
The mathematical maximizer premise is the repository's
`MaximizesInProbability`, or its product-likelihood counterpart for
lattice models with zero masses. These theorems do not assert the
existence of a measurable choice of finite-sample global maximizers.
A completed seam fit here covers the full finite positive coefficient
domain and the named target face. Competing escape paths are handled
by confinement of the finite domain; the statements do not add a
separate discrete output type for every other named limit model.

| Family | Regime | Point | Status |
|---|---|---|---|
| lomax | all free | exp [atlas limit 1] | closed (log-data seam chart, full fit) |
| burr | all free | weibull [atlas limit 3] | closed (log-data seam chart, full fit) |
| burr | all free | pareto [atlas limit 4] | partial: exact soft-width criterion, small-width bound and sharp-null joint limit; alternative PPP argmax remains open |
| binom | all free | pois [atlas limit 1] | partial: whole-domain consistency, exact supported-cell smooth extension and transverse derivative; local rate and LR remain open |
| bbinom | size | binom [atlas limit 1] | closed for fixed size at least two and interior success probability |
| bbinom | all free | negative-binomial growing-size face | partial: global finite-prefix recovery and competitive-fit consistency with truth-measure inputs; joint seam expansion and lattice limit remain open |
| bbinom | all free | Poisson growing-size corner | partial: global finite-prefix recovery and finite-competitor consistency at the Poisson law; fourth-order effective-chart localization and LR remain open |
| std | all free | norm [atlas limit 5] | closed: correct finite-variance fitted domain, consistent cone limit, exact escape probability, profiled LR |
| gb2 | all free | interior | partial: uniform exclusion of the entire large-power bounded-tail-rate family (double-Pareto); other free-power escapes remain open |

The GB2/fpareto/pareto4 free-power face follow-ups were conditional on
closing the GB2 interior. That condition is not met; no such face is
regraded. No coverage CSV, dossier, existing theorem, or existence file
was edited.

## 1. Lomax at exponential truth

Module: `Asymptotics/Families/LomaxExponentialFace.lean`,
namespace `Asymptotics.LomaxExponentialFace`.

Use logged observations $y=\log x$. The gamma seam slice fixes the
first two coordinates at one and has $b=w_2>0,t=w_3\ge0$.
The reported finite coefficients are $\kappa=1/t,\lambda=t/b$;
the face exponential rate is (1/b). The truth in the theorem has
$b=e^m$. `interior_eq`, `face_eq` and `covers` prove that
the log-data chart, after subtracting its parameter-independent
Jacobian, is exactly the original Lomax density and covers all finite
positive coefficients. There is no hold on either Lomax coefficient.

Confinement, including small or large rate/product and the exponential
seam itself, comes from the already proved beta-prime/gamma seam
confinement underlying `GammaFace.beta_mle_limit` on the held-power,
held-lower-shape-one slice. It uses the Burr shared upper envelopes,
positive-mass observation windows and compact strict separation, not
a truncation to a neighborhood of the face. The new theorem transfers
both the global optimizer result and the nuisance-profile LR from
`BurrHeldWeibullFace`; the Jacobian cancels exactly from likelihood
comparisons and LR values.

Information: `GammaFace.information p` is the score covariance on the
four-coordinate ambient seam; the argmax is over the two-dimensional
slice with coordinates 0 and 1 held and with nonnegative coordinate 3.
In the free coordinates $(b,t)$ the written information is
$\begin{pmatrix}b^{-2}&b^{-1}\\b^{-1}&2\end{pmatrix}$, giving efficient
transverse information one. The Lean result uses the covariance
definition and its proved positive definiteness, rather than
re-evaluating these entries as a second separate calculation.
The LR law is the half atom at zero plus half the law of a squared
standard Gaussian.

## 2. Burr at Weibull truth, all three coefficients free

Module: `BurrFreeWeibullFace.lean`, namespace
`Asymptotics.BurrFreeWeibullFace`.

The reciprocal-Burr seam already developed in
`InvBurrSeamConsistency` is a **log-observation** theorem, so its
unreflected version can be used without any parameter-dependent data
transform. Here $k=1/t,c=w_1,s=\exp(\log b-\log t/c)$,
$b=w_2$. The closure $t=0$ has Weibull power (c) and limiting
scale (b). Unlike the held-power Burr theorem, the new fit domain is
the entire three-coordinate free slice: $c,b>0,t\ge0$.
`covers` proves surjectivity onto all finite original coefficients.
`interior_eq` and `face_eq` identify the original log density
evaluated at $e^y$; the same Jacobian cancels from the LR.

The full-domain proof is inherited from `InvBurrWeibullFace.confines`,
`consistent` and `chart_consistent`. The low-shape branch is bounded
via a positive-mass pair of separated windows and log-density tail
penalties. The high-shape branch is bounded in shifted log-location
and power, together with inverse shape in a compact interval
containing zero. The finite compact-image union is separated using
normalized densities and the truncated population gap; the bounds
include sequences approaching competing escapes and the Weibull face.
The local route is the gamma seam's joint uniform and relative
expansions, restricted to the three-dimensional affine chart.
Information is `InvBurrWeibullFace.M p`, the principal submatrix of
`GammaFace.information p` in free coordinates (power, limiting scale,
inverse Burr shape). The written efficient transverse value is
$1-6/\pi^2$; the proof uses the full covariance and its
positive-definite halfspace projection. The profiled chi-bar law is
explicitly proved.

## 3. Burr at the Pareto corner

Module: `BurrParetoEdge.lean`, namespace `Asymptotics.BurrParetoEdge`.

In log observations use log-tail shape $a=kc$, endpoint $b=\log s$
and width $w=1/c$. `chart_mem` and `logDensity_eq` identify the
positive-width Burr density. `likelihood_increment` is the exact
finite-n likelihood increment at the unit-rate, zero-endpoint sharp
truth, with $b=t/n,w=v/n$:
$$
 n\log a-(a-1)\sum_i y_i+at
 -(1+av/n)\sum_i\mathrm{softplus}((t-ny_i)/v).
$$
It does not discard observations outside a compact window or invoke
LAN. `edgeCriterion_le_first` proves the finite point-set inequality
for $0<v\le1$: the limiting soft-width criterion cannot exceed
any designated first observed point. `sharp_null_joint` combines
the existing threshold exponential minimum, gap-mean shape CLT and
exact finite-sample independence: for log-Pareto shape $a>0$ and
endpoint zero, the null endpoint has $n$-rate exponential with rate $a$
and the null shape has root-n variance $a^2$, independently.

**Not completed:** these statements concern the exact likelihood
decomposition and the sharp null, not the unrestricted soft-width
optimizer. The written proof needs a simultaneous bound over
competitive $v\to\infty,v=o(n)$ and endpoint drift using rescaled
exponential spacings, plus an upper-semicontinuous compactification
at the sharp edge. The existing fixed-shape Burr Weibull confinement
uses a continuous positive truth density, whereas the Pareto truth
has a jump and a zero-density interval. Neither that result nor
the generic jump-endpoint theorem gives uniform positive-width
localization. The exact mixed-rate PPP objective on
$(t,v)\in\mathbb R\times[0,\infty)$, tail control of its unbounded
softplus sum and its random supremum/argmax have not been proved.
The desired LR law is the non-Gaussian
$2(\sup_{t,v}\Lambda(t,v)-Z_{(1)})$, not a chi-bar law.
The log-tail information is $1/a^2$; it is not a finite information
matrix in endpoint and width.

## 4. Binomial at the Poisson face

Module: `BinomialPoissonRecovery.lean`, namespace
`Asymptotics.BinomialPoissonRecovery`.

In $(m,t)=(Np,1/N)$, `domain` is the full closed finite-size
domain (including probability endpoints) plus the Poisson axis.
`covers` connects each positive integer-sized original binomial law.
The first three masses (q_0,q_1,q_2) recover
$t=1-2q_0q_2/q_1^2, r=q_1/q_0, m=r/(1+tr)$.
Both recovery identities and continuity at a positive Poisson
truth are proved. $q_0,q_1>0$ near the truth excludes degenerate
cells, including size one with probability zero or one; the
uniform finite-prefix KL/product argument excludes all other
parameters outside any chart neighborhood without a bound on
integer size. `consistent` therefore proves whole-domain
consistency for exact product maximizers in probability.
The normalized-law product route is important: Lean's real
`log 0` is zero, not minus infinity.

`extLog_finite` reuses the existence library's scaled log-choose
identity and Binet's log quotient. It agrees with the binomial
log PMF on every supported cell; `transverse_derivative` proves
the negative NB score $-((k-m)^2-k)/2$ at inverse size zero.
The written information in ((m,t)) is diagonal
$(m^{-1},m^2/2)$. The local theorem required to pass from these
finite-count derivatives to an optimizer limit remains open:
$t\in\{0,1,1/2,\ldots\}$ is nonconvex, and unsupported counts
prevent using the real-valued extension globally. The existing
`GrowingSizeCone` supplies recovery of the halfspace mesh, not
the needed supported-cell uniform quadratic expansion and
relative rate bound for product maximizers. In particular it is
not valid to apply the convex continuous-domain NB theorem with
a sign flip and ignore changing support. The profile LR at
positive mean remains unproved.

## 5. Beta-binomial, size held, binomial face

Module: `BetaBinomialFaceRatios.lean`. The pair chart and consistency
theorem are in `Asymptotics.BetaBinomialFaceRatios`; the analytic,
Euclidean version is in its `Smooth` namespace.

Use $x=\alpha/(\alpha+\beta)$, $t=1/(\alpha+\beta)$.
The written transverse parameter $\rho=1/(\alpha+\beta+1)$
is (t/(1+t)), with identity derivative at the seam. The true
binomial size $N\ge2$ and success probability $0<x<1$ are
explicit; the binary case $N=1$ is rank deficient and not claimed.

The adjusted adjacent ratios, using masses divided by
$\binom Nk$, are $r=x/(1-x+(N-1)t)$ and
$s=(x+t)/(1-x+(N-2)t)$. The exact inverse is
$t=(s-r)/(1+Nr-(N-2)s+rs)$,
$x=r(1+(N-1)t)/(1+r)$. Thus a neighborhood of the first three
positive masses separates every competing point away from the seam,
including shape collapse, shape divergence at a wrong fraction,
and endpoint concentration. This is uniform over the whole chart
and yields finite-prefix KL exclusion and consistency for the
alternative and null separately. No compact-domain likelihood fit
is assumed.

The smooth rational extension has rising products
$\prod_{j<k}(x+jt)$, $\prod_{j<N-k}(1-x+jt)$, and
denominator $\prod_{j<N}(1+jt)$. On the open positivity domain
the extension is normalized, including small negative (t)
(by the rising-factorial convolution); on the actual feasible
domain it equals the original beta-binomial or binomial mass.
The covariance of the analytic score is positive definite by
the first two ratio derivatives, and its negative equals the
expected Hessian (differentiate normalization twice). Finite
support provides all local integrable envelopes. The local
relative expansion is assembled via `FaceHessianCommon`;
`Smooth.mle_limit` and `Smooth.profile_lr` prove the cone and
chi-bar limits. The information in ((x,t)) is the proved score
covariance `Smooth.information N (truth x)`; the written
entries are $I_{xx}=N/[x(1-x)]$, $I_{xt}=0$,
$I_{tt}=N(N-1)/2$.

## 6. Beta-binomial, growing-size NB and Poisson faces

Module: `BetaBinomialGrowingRecovery.lean`. The low-order adjacent
ratio identity is also in `BetaBinomialFaceRatios.lean`.

The exact recovery chart is $(m,u,k)=(N\alpha/(\alpha+\beta),
1/\alpha,1/N)$. In finite positive-shape models
$$
 R_j=(j+1)p_{j+1}/p_j
 =\frac{(N-j)(\alpha+j)}{\beta+N-j-1}.
$$
With $B=\beta+N-1$, $r=N\alpha/B,s=1/B,d=(N-\alpha)/B$,
$R_j=(r+dj-sj^2)/(1-sj)$. Thus $s=(R_2-2R_1+R_0)/
[2(R_2-R_1-1)]$, and the other coordinates follow by rational
recovery. At either target truth the ratios are affine with slope
$c<1$; the exceptional denominator is separated from zero.
`nb_mass_path` proves convergence to the target coordinates from
pointwise convergence of actual finite model masses, with no
bound on $N$. Positive full-support limit cells force $N\to\infty$.
`finite_prefix_separation` upgrades this to uniform separation by
a finite truth- and neighborhood-dependent prefix, over *all*
finite positive shapes and sizes. The theorem applies to the
Poisson truth by putting $u=0$. The competitive-product version
uses the shared finite-prefix KL envelope. For the NB truth it retains
the explicit normalized-law singleton identity and integrability of
the true log mass, rather than discharging them in the growing-size
chart. Both inputs are discharged in
`finite_competitive_poisson_consistent` at the positive Poisson law. It is specialized to
the finite competitors, not an assertion about all completed
closure charts.

**Not completed:** the NB seam needs the uniform expansion,
cross information and rate localization for $k=1/N$, with
the integer mesh and zero masses actually handled. The Poisson
corner is rank deficient in ((m,u,k)): the first-order
dispersion score cancels because (u) and (k) have opposite
signs. The written effective chart
$d=u-k-(m+1)k^2$, $k^2\ge0$ uses the quadratic and cubic
Poisson-Charlier scores, with scales $\sqrt n\,d$ and
$\sqrt n\,k^2$. The uniform fourth-order expansion after
Hellinger rate localization, and the proof of removal of the
logarithmic slack, are not supplied by the rational mass
recovery theorem. The existing squared-coordinate lattice
rounding helps with mesh, but does not establish these
likelihood hypotheses. The NB projected-normal LR and the
Poisson half-$\chi^2_1$ plus half-$\chi^2_2$ LR therefore
remain unproved. No formal result here identifies asymptotic
rates of the cancelling raw coordinates.

## 7. Standardized Student at the normal face

Module: `StdNormalFace.lean`, namespace `Asymptotics.StdNormalFace`.

The previous conditional coverage statement
`Face.StudentT.mle_normal_face` requires consistency plus both
uniform and relative local expansions; the exact escape
probability also requires the efficient-score sign bridge.
`StudentTUnconditional` already proves the ingredients over
the larger ordinary-scale domain $0\le t\le1$, but standardized
Student uses precisely $0\le t<1/2$. The new proof restricts
the confinement and population gaps to *any* subset of the
larger domain containing the truth, so the standardized fit is
not assumed to be an unrestricted ordinary-scale fit. The
uniform log-density envelope is Cauchy-like globally and
quadratic in observations on compact location/log-scale
boxes. The Binet-based joint expansion is restricted to the
correct domain. The restricted tangent is exactly a halfspace.
The new gradient sign lemma uses feasible directions up to
$t<1/2$, and the efficient bridge is proved from root-n tightness,
uniform gradient error and the atomless efficient score. It does
not infer exact face membership from an atom in a weak limit.

`mle_normal` transfers arbitrary normal location and log scale
by an exact location-scale equivariance; `profile_lr_normal`
compares the normal nuisance fit against the full standardized
alternative, with the half-$\chi^2_0$, half-$\chi^2_1$ law.
`reported_chart_covers` and `reported_chart_mem` use the
existing physical standard-deviation/df mapping and prove
that no finite-variance competitor is dropped. At standard
normal truth, information in location, ordinary log-scale
and inverse df (t) has quadratic form
$h_0^2+2(h_1+h_2)^2+3h_2^2/2$.
The reported SD map is $e^{\eta}/\sqrt{1-2t}$.
`sd_limit` proves its derivative (h_1+h_2) cancels the
cone's transverse shift, giving the centered Gaussian SD
coordinate (variance (1/2) at the standard normal). In
physical $(\mu,\mathrm{SD},t)$ at a general normal truth the
corresponding information is diagonal
$(\mathrm{SD}^{-2},2\mathrm{SD}^{-2},3/2)$.
Exact escape probability tends to one half without an
additional localization, remainder, or bridge hypothesis.

## 8. GB2 interior, free power

Module: `GB2DoubleParetoEnvelope.lean`,
namespace `Asymptotics.GB2DoubleParetoEnvelope`.

New uniform exclusion, not merely a fixed-parameter limit.
For log scale (v), positive power (a), beta shapes (p,q),
set $P=ap,Q=aq$. The double-Pareto log density is
$$
 L_{P,Q,v}(y)=\log(PQ/(P+Q))-P(v-y)_+-Q(y-v)_+.
$$
The exact log-normalizer correction is
$\Delta(p,q)=\log\Gamma(1+p+q)-\log\Gamma(1+p)-
\log\Gamma(1+q)$. The gamma recurrence proves
$\log a-\log B(p,q)=\log(PQ/(P+Q))+\Delta(p,q)$.
Since softplus dominates the positive part, the GB2 log density
is bounded above by $L+\Delta$, for *all* (y,v).
$\Delta\to0$ jointly as $p,q\to0$. The bound is thus
uniform along every $a\to\infty$ path with bounded (ap,aq),
including moving (v). Normalization of the limit density is
transferred from the double-Pareto law. Strict KL separation
from interior GB2 is proved by the strict midpoint curvature of
the smooth GB2 log density as opposed to the linear right side
of the double-Pareto density. A compact Wald cover on finite
rate/location boxes and the uniform additive correction give a
positive exclusion margin. Location vanishing/escaping is covered
by the integrable upper bound
(log M-c|v|+c|y|+1); rates approaching zero are covered by
`GB2.excludes_small_tail_rates`. The final theorem
`excludes_large_power_bounded_tail_rates` excludes the full
double-Pareto branch with both tail rates bounded above, without
any other constraint on their movement.

**Remaining whole-domain obstruction.** This does not prove all-free
GB2 confinement. The small-power, both-shapes-diverging lognormal
branch has effective curvature $a^2pq/(p+q)$, not bounded
tail rates; the previous small-tail bound and the new DP bound
are both ineffective. A uniform exclusion must control the mode
$\log b+(\log p-\log q)/a$, effective curvature and normalization
uniformly when the shape fraction can approach zero or one.
The large-power branches with one or both tail rates unbounded
require different mixed/cutoff, gamma, power or Weibull envelopes;
the additive correction is not small uniformly there. In
particular the large-power theorem has a bounded-rate hypothesis,
not a theorem that all competitive paths have bounded rates.
The lognormal population gap at a fixed limiting law does not
justify a triangular-sequence uniform LLN. The compactification
and uniform exclusion of these remaining path families, and
the all-free local information calculation after confinement,
are unproved. The conditional GB2-tree face follow-ups are
therefore not closed.

## Copied Lean statements

The following are proof-body-free excerpts from the retained modules.
Section variables, abbreviations and notation are as in the named files.

### `LomaxExponentialFace.lean`

```lean
theorem mle_limit {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent alternative (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹)
```

```lean
theorem profile_lr {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### `BurrFreeWeibullFace.lean`

```lean
theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (chartLog p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (M p) : U → U)) (fun _ ↦ P)
      (multivariateGaussian 0 (M p)⁻¹)
```

```lean
theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (chartLog p) (fitDomain p) m)
    (hf : MaximizesInProbability s (chartLog p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (chartLog p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (chartLog p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### `BurrParetoEdge.lean`

```lean
theorem likelihood_increment {n : ℕ} (hn : 0<n) (y : Fin n → ℝ)
    {a v : ℝ} (ha : 0<a) (hv : 0<v) (t : ℝ) :
    (∑ i, (Burr.logDensity (y i) (chart a (t/n) (v/n))+y i)) =
      (n:ℝ)*log a-(a-1)*(∑ i,y i)+a*t-
        (1+a*v/n)*(∑ i,sp ((t-(n:ℝ)*y i)/v))
```

```lean
theorem edgeCriterion_le_first {ι : Type*} [Fintype ι] (z : ι→ℝ) (j : ι)
    {v : ℝ} (hv : 0<v) (hv1 : v≤1) (t : ℝ) :
    t-(∑ i,sp ((t-z i)/v)) ≤ z j
```

```lean
theorem sharp_null_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    (s : IIDSample P (expMeasure a)) :
    let := isProbabilityMeasure_expMeasure ha
    TendstoInDistribution
      (fun (n:ℕ) ω ↦ ((n:ℝ)*Threshold.sampleMin s n ω,
        rootNError (Threshold.exponentialShape s) a n ω))
      atTop id (fun _ ↦ P) ((expMeasure a).prod (gaussianReal 0 (a^2).toNNReal))
```

### `BinomialPoissonRecovery.lean`

```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : DiscreteGrowingSizeFace.ProductMaximizes s mass domain m) :
    Consistent P m.estimate (r,0)
```

```lean
theorem extLog_finite {N k : ℕ} (hN : 0<N) (hk : k≤N) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    extLog k ((N:ℝ)*(p:ℝ)) (N:ℝ)⁻¹=log ((binomial N p).real {k})
```

```lean
theorem transverse_derivative (k : ℕ) (m : ℝ) :
    HasDerivAt (extLog k m) (-(((k:ℝ)-m)^2-k)/2) 0
```

### `BetaBinomialFaceRatios.lean`

`mass_separation` is the pair-chart theorem; the remaining statements are in namespace `Smooth`.

```lean
theorem mass_separation {N : ℕ} (hN : 2≤N) {x ε : ℝ} (hx : 0<x) (hx1 : x<1) (hε : 0<ε) :
    ∃ δ>0, ∀ p∈domain, ε≤dist p (x,0) →
      ∃ k : Fin (N+1), δ≤|mass N p k-mass N (x,0) k|
```

```lean
theorem information_posDef {N : ℕ} (hN : 2≤N) {p : Parameter} (hp : p ∈ domain N) (ht : p 1=0) :
    (information N p).PosDef
```

```lean
theorem mean_hessian {N : ℕ} {p : Parameter} (hp : p ∈ domain N) :
    (∫ k, hessian N k p ∂law N p) = -op (information N p)
```

```lean
theorem mle_limit {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity N) alternative m) :
    let p := truth x
    let I := matrixInformation (information_posDef hN (alternative_sub N (truth_alt hx hx1)) rfl)
    let b := argmax (C:=tangent alternative p) isClosed_closure
      (zero_mem_tangent _ _ (truth_alt hx hx1)) I
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information N p) : Parameter→Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information N p)⁻¹)
```

```lean
theorem profile_lr {N : ℕ} (hN : 2≤N) {x : ℝ} (hx : 0<x) (hx1 : x<1)
    (s : IIDSample P (law N (truth x))) (m f : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s (logDensity N) alternative m)
    (hf : MaximizesInProbability s (logDensity N) null f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity N) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity N) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### `BetaBinomialGrowingRecovery.lean`

```lean
theorem nb_mass_path {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    {N : ℕ→ℕ} {a b : ℕ→ℝ}
    (ha : ∀ᶠ n in atTop,0<a n) (hb : ∀ᶠ n in atTop,0<b n)
    (h : ∀ j,Tendsto (fun n ↦ bbMass (N n) j (a n) (b n)) atTop
      (𝓝 (Face.NBinom.mass p j))) :
    Tendsto (fun n ↦ ((N n:ℝ)*a n/(a n+b n),(a n)⁻¹,((N n:ℝ))⁻¹))
      atTop (𝓝 (p 0,p 1,0))
```

```lean
theorem finite_prefix_separation {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    {ε : ℝ} (hε : 0<ε) :
    ∃ J : ℕ, ∃ δ>0, ∀ (N : ℕ) (a b : ℝ), 0<a → 0<b →
      ε≤dist ((N:ℝ)*a/(a+b),a⁻¹,(N:ℝ)⁻¹) ((p 0,p 1,0):ℝ×ℝ×ℝ) →
      ∃ j∈Finset.range J, δ≤|bbMass N j a b-Face.NBinom.mass p j|
```

```lean
theorem finite_competitive_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℕ} [IsProbabilityMeasure ν]
    {p : EuclideanSpace ℝ (Fin 2)} (hp : p∈Face.NBinom.domain)
    (hν : ∀ j,ν.real {j}=Face.NBinom.mass p j)
    (hi : Integrable (fun j ↦ log (Face.NBinom.mass p j)) ν)
    (s : IIDSample P ν)
    (N : ℕ→Ω→ℕ) (a b : ℕ→Ω→ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬(0<a n w ∧ 0<b n w ∧
      (∏ i∈Finset.range n,Face.NBinom.mass p (s.obs i w))≤
        ∏ i∈Finset.range n,bbMass (N n w) (s.obs i w) (a n w) (b n w))})
      atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ((N n w:ℝ)*a n w/(a n w+b n w),(a n w)⁻¹,(N n w:ℝ)⁻¹))
      ((p 0,p 1,0):ℝ×ℝ×ℝ)
```

```lean
theorem finite_competitive_poisson_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {m : ℝ} (hm : 0<m)
    (s : IIDSample P (poissonMeasure m.toNNReal))
    (N : ℕ→Ω→ℕ) (a b : ℕ→Ω→ℝ)
    (hfit : Tendsto (fun n ↦ P {w | ¬(0<a n w ∧ 0<b n w ∧
      (∏ i∈Finset.range n,Face.NBinom.mass (Face.NBinom.truth m) (s.obs i w))≤
        ∏ i∈Finset.range n,bbMass (N n w) (s.obs i w) (a n w) (b n w))})
      atTop (𝓝 0)) :
    Consistent P (fun n w ↦ ((N n w:ℝ)*a n w/(a n w+b n w),(a n w)⁻¹,(N n w:ℝ)⁻¹))
      ((m,0,0):ℝ×ℝ×ℝ)
```

### `StdNormalFace.lean`

```lean
theorem mle_normal {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    Consistent P est.estimate (normalTruth m η) ∧
    TendstoInDistribution (rootNError est.estimate (normalTruth m η)) atTop
      (fun z ↦ normalJacobian (-η) (projected z)) (fun _ ↦ P) gaussianScoreLaw ∧
    Tendsto (fun n ↦ P {w | est.estimate n w 2=0}) atTop (𝓝 (1/2))
```

```lean
theorem profile_lr_normal {m η : ℝ} (sample : IIDSample P (normalLaw m η))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw
```

```lean
theorem sd_limit (s : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m) :
    TendstoInDistribution
      (fun (n:ℕ) ω ↦ Real.sqrt (n:ℝ)*(sd (m.estimate n ω)-1))
      atTop (fun z : V ↦ z 1/2) (fun _ ↦ P) gaussianScoreLaw
```

```lean
theorem escape_probability (s : IIDSample P (gaussianReal 0 1)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity alternative m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2=0}) atTop (𝓝 (1/2))
```

```lean
theorem reported_chart_covers {q : V} (hq : q∈alternative) (ht : 0<q 2) :
    StudentCommon.stdReport q∈StudentCommon.stdDomain ∧
    StudentCommon.stdChart (StudentCommon.stdReport q)=q
```

### `GB2DoubleParetoEnvelope.lean`

```lean
theorem upper_envelope {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y ≤
      limitLog (a*p) (a*q) v y+correction p q
```

```lean
theorem population_gap {p : GB2.Parameter} (hp : p∈GB2.domain)
    {P Q : ℝ} (hP : 0<P) (hQ : 0<Q) (v : ℝ) :
    (∫ y,limitLog P Q v y ∂GB2.law p)<∫ y,GB2.logDensity y p ∂GB2.law p
```

```lean
theorem excludes_large_power_bounded_tail_rates {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : GB2.Parameter} (hp : p∈GB2.domain)
    (sample : IIDSample P (GB2.law p)) {M : ℝ} (hM : 0<M) :
    ∃ A>0,∃ δ>0,Excludes P (meanGap sample GB2.logDensity p)
      {q∈GB2.domain | A≤q 0 ∧ q 0*q 1≤M ∧ q 0*q 2≤M} δ
```

## Validation

All eight final standalone modules passed the required Lean command,
with one process at a time and `LEAN_NUM_THREADS=1`. The final wall
times below include any waiting for the shared CPU reservation; the
peak RSS is the maximum reported by GNU time for the command.

| Module | Wall time | Maximum RSS | Exit |
|---|---:|---:|---:|
| `LomaxExponentialFace.lean` | 5.20 s | 1828272 KiB | 0 |
| `BurrFreeWeibullFace.lean` | 3.50 s | 1832832 KiB | 0 |
| `BurrParetoEdge.lean` | 3.33 s | 1826236 KiB | 0 |
| `BinomialPoissonRecovery.lean` | 5.08 s | 2166472 KiB | 0 |
| `BetaBinomialFaceRatios.lean` | 43.19 s | 2250092 KiB | 0 |
| `BetaBinomialGrowingRecovery.lean` | 111.19 s | 2177896 KiB | 0 |
| `StdNormalFace.lean` | 101.14 s | 1942168 KiB | 0 |
| `GB2DoubleParetoEnvelope.lean` | 5.04 s | 1899576 KiB | 0 |

No `sorry`, `admit`, new `axiom` or `native_decide` occurs in any
retained Lean module. No Mathlib rebuild, cache update, C++/R/JS
build or Git write was performed.


The first aggregate invocation built the missing repository dependency
oleans but failed at the root because the temporary imports were placed
after its public section. This was corrected by inserting the imports
before the section. The **final aggregate build** with all eight new
modules imported succeeded:

```text
✔ [10172/10174] Built Asymptotics (2.5s)
Build completed successfully (10174 jobs).
Elapsed wall time: 0:55.56
Maximum resident set size: 1886688 KiB
Exit status: 0
```

The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The final
working tree contains only the eight new Lean modules and this report.
No commit or board edit was made. The four completed face rows can be
considered for coverage regrading by the coordinator; the remaining
four written face rows and GB2 interior cannot.

# Continuation — full discrete faces and free-power GB2

## Final coverage disposition

These are the statuses **after** the continuation, not the initial
status table above. The four initially closed rows stay closed.

| Family | Regime | Point | Final disposition |
|---|---|---|---|
| lomax | all free | exp [atlas limit 1] | closed (initial pass) |
| burr | all free | weibull [atlas limit 3] | closed (initial pass) |
| burr | all free | pareto [atlas limit 4] | **open**: mixed-rate objective, sharp null limit, compact-width tail envelope and Poisson window count proved; alternative argmax localization and PPP experiment not proved |
| binom | all free | pois [atlas limit 1] | **closed** |
| bbinom | size | binom [atlas limit 1] | closed (initial pass; size at least two) |
| bbinom | all free | negative-binomial growing-size face | **closed** |
| bbinom | all free | Poisson growing-size corner | **open**: finite competitive consistency, rational effective chart, Charlier information and positive-product lattice recovery proved; normalized local expansion and optimizer limit not proved |
| std | all free | norm [atlas limit 5] | closed (initial pass) |
| gb2 | all free | interior | **closed** |
| gb2 | all free | trgamma [atlas limit 4] | **closed** |
| gb2 | all free | invtrgamma [atlas limit 5] | **closed** |
| gb2 | shape3 | weibull [atlas limit 1] | **closed** |
| gb2 | shape1 | invweibull [atlas limit 2] | **closed** |
| fpareto | min | shifted trgamma [atlas limit 4] | **closed** |
| fpareto | min | shifted invtrgamma [atlas limit 5] | **closed** |
| fpareto | min+shape3 | weibull [atlas limit 1] | **closed** |
| fpareto | min+shape1 | invweibull [atlas limit 2] | **closed** |
| pareto4 | min | shifted weibull [atlas limit 3] | **closed** |

Thus six of the original eight written/conditional rows, the GB2
interior, and all nine contingent finite-information face rows are
closed. No claim about the GB2 lognormal singular face or the
support-changing power/Pareto/double-Pareto truths is made: their
exclusion at a different truth does not establish inference *at*
those truths. No moving-endpoint Feller-Pareto/Pareto IV global
optimizer claim is made. The coverage CSV is deliberately unchanged.

## 1. Binomial all free at Poisson truth

New module: `BinomialPoissonLimit.lean`.

The discrete fit domain is exactly the finite binomial probability
domain (positive integer size and probability in [0,1]), plus the
Poisson axis, including mean zero. Global confinement is the existing
`BinomialPoissonRecovery` finite-prefix separation and product
likelihood consistency; this controls size escapes, vanishing mean,
diverging mean, endpoint probabilities, and the finite-size
competitors simultaneously. No positive-rate restriction is imposed
on the original maximizer. The consistency transfer places it in the
positive finite-odds chart with high probability. In that chart the
size-inverse CMB model at exponent one is exactly binomial, at zero
inverse size it is Poisson, and the CMB mass agrees with the original
mass for every cell. The local uniform and relative expansions,
lattice cone recovery and product-argmax bound of the CMB route then
apply. The fitted null is likewise consistent on the Poisson axis.
`full_model_lr` is the LR of the original probability models, not
just of the chart objective; the probability that the two evaluated
LRs differ tends to zero. This also takes care of zero products in
the finite samples.

Information in coordinates (eta,t) = (log(N odds),1/N) at mean
mu=exp(eta):
$$
I=\begin{pmatrix}\mu&-\mu^2\\-\mu^2&\mu^3+\mu^2/2\end{pmatrix}.
$$
The profiled inverse-size information is mu²/2. The tangent is
t≥0; the LR is half the atom at zero and half chi-square-one.
The full-domain consistency coordinates are (mean, inverse size);
the root-n theorem is in the explicitly identified odds chart.

## 2. Beta-binomial all free at the growing-size negative-binomial face

New modules: `BBinomFreeGrowingLocal.lean`,
`BBinomFreeGrowingProduct.lean`, `BBinomFreeGrowingLimit.lean`.

All three coordinates are free: (alpha,q,t)=(alpha,beta/N,1/N).
The domain consists of alpha,q>0, t a reciprocal of a positive
integer, or t=0, where the law is NB with size alpha and rate q
(mean alpha/q). `finite_covers` identifies all original positive
shape and positive integer size models, and the zero-sided seam
has full NB nuisance variation. N=0, if included as a degenerate
size, is a point mass at zero; its product likelihood is zero on
any sample containing a positive count, which has probability
tending to one at the stated NB truth. The formal maximizer theorem
uses positive integer sizes.

The escape proof uses the first four successive count ratios and
an explicit rational/square-root inverse. It gives a uniform
finite-prefix separation at the true NB parameter, including both
shape escapes, small or large size, loss of mass and mean drift.
It avoids a compactness assumption on the estimator. The finite
cell contrast is clipped and then controlled by the positive
population root-ratio gap. Competitive product fits over the
entire completed domain are consistent.

The local route pulls the existing beta-negative-binomial face
through the smooth reflected chart
(alpha,1/(q+(alpha-1)t),-t/(q+(alpha-1)t)).
The differential is injective at positive alpha,q; the score
covariance `information a q` is the corresponding matrix pullback,
with positive definiteness proved. The score and mean Hessian
identities are unconditional. The clipped smooth ambient
log-ratio factors have a polynomial observation envelope under
NB; on actual supported cells they agree with the exact
likelihood and on infeasible support they give the required
one-sided contrast bound. The lattice root-n cone is t≥0, with
uniform rounding error for inverse integer sizes. The
`BBinomFreeGrowingProduct` comparison works with the actual
product likelihood, including vanishing mass, and uses the
relative expansion to establish stochastic boundedness before
argmax comparison. The LR profiles over all NB nuisance
coordinates and is the half-zero, half-chi-square-one law.

In reported chart coordinates the information is not assumed
diagonal: it is
`Held.information (pullMap a q)
(BNBinomNegativeBinomialFace.information
(BNBinomNegativeBinomialFace.truth a q⁻¹))`.
This is the covariance of the explicitly pulled-back score, not
an unevaluated Hessian hypothesis. The limiting physical beta and
size diverge, and it is the scaled beta q and inverse size which
have root-n limits.

## 3. Beta-binomial Poisson corner — remaining obstruction

New modules: `BetaBinomialPoissonEffective.lean`,
`BetaBinomialPoissonCone.lean`.

Writing m=N alpha/(alpha+beta), u=1/alpha and k=1/N, the exact
scaled ratio (j+1) p(j+1)/p(j) is
$$
R_j=m(1-kj)(1+uj)/(1+m(u-k)-muk(j+1)).
$$
The old finite-prefix competitive consistency theorem remains
valid at m>0. The new rational effective chart uses
d=u-k-(m+1)uk and s=uk, so its exact ratio is
$$
R_j=m[1+(d+(m+1)s)j-sj^2]/
       [1+m(d+(m+1)s)-ms(j+1)].
$$
There is no square-root singularity in this *ratio*. Three
ratios recover (m,d,s) continuously at the Poisson point;
`inverse_exact` recovers positive original u,k from every s>0.
`lattice_recovery_positive` proves that a positive s direction
is achievable on the actual integer-size lattice: on a scale
S→∞ the dispersion d/S² is matched exactly and S² uk→s.
Taking S=n^(1/4) gives the effective root-n scale. This improves
on an analysis that treats N as real. The deterministic bound
`cancelling_size_bound` gives u,k ≤ |u-k|+sqrt(uk), and hence
the physical n^(-1/4) bound *if* root-n localization of the
effective coordinates is established.

The Charlier polynomials C1,C2,C3 have zero Poisson means,
pairwise zero covariance and second moments mu,2mu²,6mu³,
proved using raw moments through sixth order. The first-order
adjacent log-ratio directions are respectively the mean
direction and the differences of C2/2 and -C3/3. Thus the
candidate score in (m,d,s) is (C1/m,C2/2,-C3/3), with candidate
information diag(1/m,m²/2,2m³/3). The moments and the exact
difference identities are checked; identification of these
polynomials as the scores of a *normalized, uniformly smooth*
likelihood on the feasible corner is not yet checked.

The remaining obstruction is specifically the zero-cell
normalizer and uniform tail error, not the algebra of the
cancelling directions. The finite ratios have denominators
1+m(d+(m+1)s)-ms(j+1), and numerator factors eventually
vanish at integer N. The normalized quadratic expansion cannot
be derived by differentiating an unrestricted infinite rational
product: the clipped factors define a different normalized law
and need a sufficiently small tail-normalization error. The
existing NB face ambient expansion has a positive lower shape
in a compact neighborhood and does not apply when alpha→∞.
The required missing estimate is a uniform local upper and
relative likelihood expansion in (m,d,s), through order
||(m-m0,d,s)||² (fourth order in the cancelling u,k path), with
an integrable envelope for growing supported counts and a
negligible high-count leakage bound. The restriction to
s=0 and the competing Poisson/binomial/NB axes also needs proper
treatment in an actual completed fit domain; pointwise interior
lattice recovery is not uniform compact cone recovery.
Without that estimate the product argmax boundedness theorem
does not yield root-n effective localization and the chi-bar LR
cannot be claimed. No lemma hiding that estimate as an
unproved hypothesis was retained.

## 4. Burr Pareto corner — remaining obstruction

New module: `BurrParetoTail.lean`.

The initial pass provided the exact joint log-tail/endpoint/width
criterion and independent sharp-null endpoint/shape limit.
The continuation establishes three extra results for the
alternative. First, `edge_penalty_first` bounds the endpoint
criterion by a first observed point minus a linear penalty for
every positive excursion t−z_j when a v≤1/2, with arbitrary
coefficient c≥1 multiplying the softplus sum. Second, on a
compact range t≤B and 0<v≤V and for a point z≥R≥B, the
discarded softplus term is ≤exp((B−z)/V). At a rate-a
exponential log-Pareto truth, `tail_envelope_integral` proves
that n times the one-observation expected tail envelope beyond
R/n is bounded by a V exp((B−R)/V), uniformly in n. Additivity
of expectation and Markov's inequality can use this bound
without a second-moment estimate. Third, the rare-edge
probability satisfies n P(Y≤R/n)→aR, and
`edge_count_limit` proves convergence of the actual sample
window count's probability for every discrete event to its
Poisson(aR) value, via the uniform TV upper bound.

These are compact-width and one-window statements. They do
not prove convergence of the entire marked point configuration,
jointly with the global tail score. The unresolved obstruction
is the uniform stochastic localization of competitive
positive-width fits across unbounded scaled widths v=nw,
endpoint drift and simultaneous variation of the shape.
The compact-width tail majorant grows with V and supplies no
such localization by itself. Even after localization, one needs
joint convergence of the edge configurations/shape statistic
and uniform convergence of the softplus functional, including
the v=0 upper-semicontinuous boundary at the smallest point,
plus existence/tightness or uniqueness control for the random
argmax. The Poisson count theorem alone does not identify the
shot-noise supremum or the non-Gaussian LR. Accordingly
the alternative n-rate endpoint/width limits, projected
root-n shape, and LR remain open. No conditional PPP limit
is presented as a result.

## 5. GB2 interior — whole-domain free-power confinement

New modules: `GB2UniformMode.lean`, `GB2SmallPower.lean`,
`GB2GammaCompletion.lean`, `GB2Regular.lean` (with the
initial `GB2DoubleParetoEnvelope.lean`).

The proof is on logged observations with positive raw
coefficients (a,p,q,b) in that order. The log-data density
has modal curvature lambda=a²pq/(p+q) at log-mode
log b+log(p/q)/a. These paths exhaust the complements of
a deterministic four-coordinate compact collar:

* Small tail rates ap or aq are uniformly bounded above by
  the log-rate, hence below the true population log likelihood
  as either tends to zero. This includes shape→0 at bounded
  power and avoids uniform integrability of candidate logs.
* Competitive fits have a bounded modal density and log-mode:
  separated positive-probability windows bound average absolute
  displacement; log-concavity and normalization imply
  exponential loss away from a sufficiently high mode. As
  a→infinity, slopes at mode±1 bound loss on windows on each
  side. A diverging one-sided rate therefore cannot compete,
  including the mixed and cutoff branches. The bounded-rate
  double-Pareto branch is excluded by the previous uniform
  softplus/gamma correction envelope, compact log-kink KL gap,
  and a common linear location penalty when rates are bounded
  below. `excludes_large_power` covers *all* large powers,
  not just fixed double-Pareto paths.
* As a→0, Binet's positive decreasing remainder gives the
  normal peak upper bound in lambda. Modal loss on clipped
  observations is at least
  lambda exp(-2aR)(clip_R(y)-clip_R(mode))²/2.
  Optimizing the resulting empirical envelope in lambda and
  the clipped mode gives a fitted-normal upper contrast in
  terms of the clipped variance. Clipped variance tends to
  population variance; the normal log-density has a strict
  population KL gap from the GB2 truth (derivative
  distinguishability). This uniformly excludes small a,
  including both-beta-shapes divergence along the lognormal
  family; there is no restriction on their relative rates.
  On the remaining power collar, the same peak/variance
  bound gives a uniform upper bound on min(p,q).
* If just one shape diverges while a stays in a positive
  compact collar, use the completed chart
  (power, lower shape, log-mode, inverse upper shape).
  The gamma-ratio and kernel extensions are continuous through
  zero inverse shape, normalize to one, and share the upper
  bound log(a*p). Compact normalized root-ratio contrast
  supplies uniform strict gap over the entire gamma collar;
  the reflected chart supplies the inverse-gamma collar.
  Two-shape divergence was already excluded by the smaller
  shape bound.

Combining the exclusions leaves both shapes, power, and
mode in a deterministic compact box, mapped continuously to a
compact subset of the positive physical domain. Compact strict
separation then gives consistency of every maximizing sequence.
The existing `GB2LocalDerivatives` likelihood, score/Hessian
identities and information covariance in raw (a,p,q,b)
coordinates yield the Wald interior route directly. In
particular no new local smoothness or information positivity
assumption is used. The theorem is about all finite positive
coefficients, not a fitter restricted to a compact box.

## 6. GB2, held-threshold Feller-Pareto, and Pareto IV faces

New modules: `GB2GammaTruthGeometry.lean`,
`GB2GammaTruthComparison.lean`, `GB2GammaTruthConfine.lean`,
`GB2GammaFaces.lean`, `GB2UnitShapeFaces.lean`.

The all-free gamma truth is in the generalized-gamma chart
(p,a,b0,t) with t=0 and finite positive physical GB2
(a,p,1/t,exp(log b0−log t/a)) at t>0. The lower and upper
shapes are exchanged, and the scale reciprocated, for the
inverse-gamma truth. `GB2GammaFaces.covers` shows that every
positive finite four-parameter GB2 fit is represented in
either orientation. Arbitrary held threshold h is included
via the data equivalence y↔h+exp(±y); its log-Jacobian term
is independent of the candidate. This is the Feller-Pareto
family with its lower/upper shapes and power read in the
dossier convention, with threshold fixed, not a moving
support fit.

The confinement proof at gamma truth cannot simply use the
interior theorem because a gamma escape is now the truth.
It therefore repeats the small-power Gaussian comparison,
tail-rate and mixed/cutoff geometry under the transformed
gamma law. For bounded rates at large power, the entire
double-Pareto collar is uniformly excluded using compact
normalized root-ratio comparison, the additive gamma
correction envelope, and the log-location penalty. Gamma
truth has integrable inverse root density and log observation
moments; the reflected gamma collar (including its seam)
and finite density models are strictly separated by their
log derivatives. All other candidates are confined to a
compact chart allowing inverse upper shape zero. The
continuous mode-to-seam map preserves the exact log density.
Passing along positive-t sequences extends the exclusion to
seam candidates outside the compact set, with a reduced gap.
Inside the completed compact set, the normalized root-ratio
comparison separates every candidate away from the true
gamma parameter; gamma identifiability at t=0 is required
and used. This proves consistency on the full completed fit
and on every subdomain containing the truth, in particular
the profiled null t=0.

The local route uses `GammaFace.local_limit_of_consistency`,
`joint_expansions` and `score_clt` with the newly discharged
global consistency hypotheses. The fit tangent is exactly
the halfspace h3≥0 and the null tangent h3=0. The information
`GammaFace.information p` is the positive definite covariance
of the gamma nuisance scores and the transverse
quadratic-in-powered-observation score in (shape,power,scale,
inverse diverging shape). The generic halfspace argmax LR
law gives the mixture with equal weights. Exact likelihood
and sample transfer preserve the LR in both orientations
and for all held thresholds.

For the unit-shape faces the fitting chart is the same gamma
seam with the surviving beta shape fixed at one. The exact
Burr/reciprocal Burr likelihood and surjectivity are checked
in `GB2UnitShapeFaces`, with the same arbitrary held
threshold. It inherits the existing three-coordinate
Burr/InvBurr confinement, local expansion, positive
information and profiled LR. It covers Weibull and
inverse-Weibull in GB2 and Feller-Pareto, plus Pareto IV
with a held threshold (shifted Burr); the latter also has
the direct `paretoIV_eq` density identity. The information
is the principal free-coordinate matrix `InvBurrWeibullFace.M p`
in the power/limiting-scale/inverse-shape chart. The
finite-information conclusions are not extrapolated to the
lognormal singular corner.

## Copied new theorem statements

The declarations below are copied from the retained source.
Implicit section context (sample, truth positivity and
probability-measure instances) is as in their modules.

### `BinomialPoissonLimit.lean`

```lean
theorem full_mle_limit (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
      BinomialPoissonRecovery.domain m) :
    let info := matrixInformation (information_posDef 1 one_pos η)
    let b := argmax halfspace_closed halfspace_zero info
    Consistent P m.estimate (exp η,0) ∧
    TendstoInDistribution (rootNError (transformed m).estimate (truth η)) atTop
      (b ∘ (J 1 one_pos η : V→V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information 1 one_pos η)⁻¹)
```

```lean
theorem information_eq (η : ℝ) :
    information 1 one_pos η =
      !![exp η,-(exp η)^2; -(exp η)^2,(exp η)^3+(exp η)^2/2]
```

```lean
theorem full_model_lr (m f : EstimatorSequence Ω (ℝ×ℝ))
    (hm : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass
        BinomialPoissonRecovery.domain m)
    (hf : ProductMaximizes (fullSample η s) BinomialPoissonRecovery.mass fullNull f) :
    TendstoInDistribution (fun n w ↦ 2*(sampleLogLikelihood (fullSample η s)
      (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (m.estimate n w)-
      sampleLogLikelihood (fullSample η s)
      (fun k z ↦ log (BinomialPoissonRecovery.mass k z)) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw
```

### `BBinomFreeGrowingLocal.lean`

```lean
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a q : ℝ} (ha : 0<a) (hq : 0<q)
    (s : IIDSample P (BBinomGrowingFace.law a q))
    (m : EstimatorSequence Ω V) (hm : ProductMaximizes s mass domain m) :
    Consistent P m.estimate (truth a q)
```

```lean
theorem scoreMoments {a q : ℝ} (ha : 0<a) (hq : 0<q) :
    ScoreMoments (BBinomGrowingFace.law a q) (score a q) (information a q)
```

### `BBinomFreeGrowingLimit.lean`

```lean
theorem finite_covers (N : ℕ) (hN : 0<N) {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    ∃ p∈domain, p 0=a ∧ p 1=b/(N:ℝ) ∧ p 2=(N:ℝ)⁻¹ ∧
      ∀ k, mass k p=UnivariateML.Discrete4BBinom.mass N k a b
```

```lean
theorem mle_limit (m : EstimatorSequence Ω V)
    (hm : ProductMaximizes s mass domain m) :
    let I := matrixInformation (scoreMoments ha hq).posDef
    let b := argmax halfspace_closed halfspace_zero I
    Consistent P m.estimate (truth a q) ∧
    TendstoInDistribution (rootNError m.estimate (truth a q)) atTop
      (b ∘ (J (a:=a) (q:=q) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information a q)⁻¹)
```

```lean
theorem profile_lr (m f : EstimatorSequence Ω V)
    (hm : ProductMaximizes s mass domain m) (hf : ProductMaximizes s mass nullDomain f) :
    TendstoInDistribution (fun n w ↦ 2*(log (productLikelihood s mass n w (m.estimate n w))-
      log (productLikelihood s mass n w (f.estimate n w)))) atTop id (fun _ ↦ P) chiBarLaw
```

### `BetaBinomialPoissonEffective.lean`

```lean
theorem effectiveRecover_eq {m u k : ℝ} (hm : 0<m)
    (hD : denominator m u k 0≠0)
    (h1 : denominator m u k 1≠0) (h2 : denominator m u k 2≠0)
    (he : (ratioTriple m u k).2.2-(ratioTriple m u k).2.1-1≠0) :
    effectiveRecover (ratioTriple m u k)=effectiveChart m u k
```

```lean
theorem C3_C3_moment (r : ℝ≥0) :
    (∫ x : ℕ,C3 r x*C3 r x ∂poissonMeasure r)=6*(r:ℝ)^3
```

```lean
theorem cancelling_size_bound {u k : ℝ} (hu : 0≤u) (hk : 0≤k) :
    k≤|u-k|+sqrt (u*k) ∧ u≤|u-k|+sqrt (u*k)
```

### `BetaBinomialPoissonCone.lean`

```lean
theorem chartRatio_increment {m d s j : ℝ}
    (h : 1+m*(d+(m+1)*s)-m*s*(j+1)≠0) :
    chartRatio m d s j-m =
      m*(d*quadraticScoreDifference m j+s*cubicScoreDifference m j)/
        (1+m*(d+(m+1)*s)-m*s*(j+1))
```

```lean
theorem inverse_exact {m d s : ℝ} (hs : 0≤s) :
    effectiveChart m (inverseU m d s) (inverseK m d s)=(m,d,s)
```

```lean
theorem lattice_recovery_positive {m d s : ℝ} (hm : 0<m) (hs : 0<s)
    (S : ℕ→ℝ) (hS : ∀ n,0<S n) (hlim : Tendsto S atTop atTop) :
    ∃ k u : ℕ→ℝ, (∀ n,k n∈inverseSize) ∧
      (∀ᶠ n in atTop, 0<k n ∧ 0<u n ∧ m*k n<1 ∧
        (effectiveChart m (u n) (k n)).2.1=d/(S n)^2) ∧
      Tendsto (fun n ↦ (S n)^2*(u n*k n)) atTop (𝓝 s)
```

### `BurrParetoTail.lean`

```lean
theorem edge_penalty_first {ι : Type*} [Fintype ι] (z : ι→ℝ) (j : ι)
    {a t v c : ℝ} (ha : 0<a) (hv : 0<v) (hc : 1≤c)
    (hav : a*v≤1/2) (ht : z j≤t) :
    a*t-c*(∑ i,sp ((t-z i)/v))≤a*z j-a*(t-z j)
```

```lean
theorem tail_envelope_integral {a B V R : ℝ} (ha : 0<a) (hV : 0<V) (hR : 0≤R)
    {n : ℕ} (hn : 0<n) :
    (n:ℝ)*(∫ y in Ioi (R/(n:ℝ)), exp ((B-(n:ℝ)*y)/V) ∂expMeasure a)
      ≤ a*V*exp ((B-R)/V)
```

```lean
theorem edge_count_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (T : Set ℕ) :
    Tendsto (fun n : ℕ ↦ (P.map (fun w ↦ ∑ i ∈ Finset.range n,
      Lattice.escapeMark (Ioi (R/(n:ℝ))) (s.obs i w))).real T)
      atTop (𝓝 ((poissonMeasure (a*R).toNNReal).real T))
```

### `GB2UniformMode.lean`

```lean
theorem excludes_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) :
    ∃ A>0,∃ δ>0,Excludes P (meanGap s logDensity p)
      {q∈domain | A≤q 0} δ
```

### `GB2SmallPower.lean`

```lean
theorem excludes_small_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) :
    ∃ ε>0,∃ δ>0,Excludes P (meanGap s logDensity p) {q∈domain | q 0≤ε} δ
```

### `GB2Regular.lean`

```lean
theorem confines {p : Parameter} (hp : p∈GB2.domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter,IsCompact K ∧ K⊆GB2.domain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s GB2.logDensity p) (GB2.domain\K) δ
```

```lean
theorem mle_limit {p : Parameter} (hp : p∈GB2.domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s GB2.logDensity GB2.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
```

### `GB2GammaTruthConfine.lean`

```lean
theorem confinement_completed {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) :
    ∃ K : Set GammaFace.Parameter, IsCompact K ∧ K⊆GammaFace.domain ∧ GammaFace.truth p∈K ∧
      ∃ δ>0,Excludes P (meanGap s GammaFace.logDensity (GammaFace.truth p)) (GammaFace.domain\K) δ
```

```lean
theorem consistent_restricted {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (s : IIDSample P (TrGamma.law p)) {D : Set GammaFace.Parameter}
    (hD : D⊆GammaFace.domain) (ht : GammaFace.truth p∈D)
    (m : EstimatorSequence Ω GammaFace.Parameter)
    (hm : MaximizesInProbability s GammaFace.logDensity D m) :
    Consistent P m.estimate (GammaFace.truth p)
```

```lean
theorem fit_tangent {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) :
    tangent GammaFace.domain (GammaFace.truth p) =
      {z | 0≤⟪EuclideanSpace.basisFun (Fin 4) ℝ 3,z⟫_ℝ}
```

### `GB2GammaFaces.lean`

```lean
theorem covers (reflected : Bool) {r : GB2.Parameter} (hr : r∈GB2.domain) :
    ∃ q∈GammaFace.domain, 0<q 3 ∧ reported reflected q=r
```

```lean
theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity reflected threshold) GammaFace.domain m) :
    Consistent P m.estimate (GammaFace.truth p) ∧
      let b := Face.argmax (C := Face.tangent GammaFace.domain (GammaFace.truth p)) isClosed_closure
        (Face.zero_mem_tangent _ _ (GammaFace.truth_mem hp)) (GammaFace.positiveInformation hp)
      TendstoInDistribution (rootNError m.estimate (GammaFace.truth p)) atTop
        (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (GammaFace.information p) : V → V))
        (fun _ ↦ P) (multivariateGaussian 0 (GammaFace.information p)⁻¹)
```

```lean
theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity reflected threshold) GammaFace.domain m)
    (hf : MaximizesInProbability s (logDensity reflected threshold) GB2GammaTruth.nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity reflected threshold) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity reflected threshold) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw
```

### `GB2UnitShapeFaces.lean`

```lean
theorem covers (reflected : Bool) {p : TrGamma.Parameter} (hp : p 0=1)
    {k a b : ℝ} (hk : 0<k) (ha : 0<a) (hb : 0<b) :
    ∃ z∈fitDomain p, 0<chart p z 3 ∧
      reported reflected (chart p z)=
        if reflected then !₂[a,k,1,b] else !₂[a,1,k,b]
```

```lean
theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (logDensity reflected threshold p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (M p) : U→U)) (fun _ ↦ P)
      (multivariateGaussian 0 (M p)⁻¹)
```

```lean
theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (logDensity reflected threshold p) (fitDomain p) m)
    (hf : MaximizesInProbability s (logDensity reflected threshold p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity reflected threshold p) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity reflected threshold p) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw
```

## Continuation validation

Every added module passed the standalone check, using the requested
single blocking reservation per Lean invocation:

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean <file>
```

Wall-clock times include CPU reservation waiting, where applicable;
peak resident memory is the GNU time maximum for the command.

| Module | Wall time (min:sec) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| `BinomialPoissonLimit.lean` | 0:21.75 | 2191240 | 0 |
| `BBinomFreeGrowingLocal.lean` | 0:29.34 | 2363120 | 0 |
| `BBinomFreeGrowingProduct.lean` | 0:05.43 | 1889028 | 0 |
| `BBinomFreeGrowingLimit.lean` | 0:13.86 | 2246080 | 0 |
| `BetaBinomialPoissonEffective.lean` | 0:08.35 | 1952240 | 0 |
| `BetaBinomialPoissonCone.lean` | 0:03.40 | 2150028 | 0 |
| `BurrParetoTail.lean` | 0:09.20 | 1848152 | 0 |
| `GB2UniformMode.lean` | 0:11.98 | 1905772 | 0 |
| `GB2SmallPower.lean` | 0:03.97 | 1950668 | 0 |
| `GB2GammaCompletion.lean` | 0:02.84 | 1886684 | 0 |
| `GB2Regular.lean` | 0:19.82 | 1899396 | 0 |
| `GB2UnitShapeFaces.lean` | 0:30.19 | 1842376 | 0 |
| `GB2GammaTruthGeometry.lean` | 0:04.81 | 1908832 | 0 |
| `GB2GammaTruthComparison.lean` | 0:02.77 | 1904724 | 0 |
| `GB2GammaTruthConfine.lean` | 0:17.17 | 1940612 | 0 |
| `GB2GammaFaces.lean` | 0:02.99 | 1872444 | 0 |

The final aggregate build was run once all sixteen new continuation
modules were temporarily imported before the root public section:

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

```text
Build completed successfully (10288 jobs).
Elapsed wall time: 0:18.34
Maximum resident set size: 1782284 KiB
Exit status: 0
```

The temporary root imports were removed immediately after the build;
`git diff --exit-code dev/lean/Asymptotics.lean` passed. The final
continuation consists of sixteen new family modules and this report
update. No other tracked source was edited, no commit or board edit
was made, and no non-Lean build was run. The new code contains no
proof placeholders, new axioms, or native_decide. The two unresolved
corner rows are **not** eligible for coverage regrading; their
specific missing mathematical estimates are recorded above.
