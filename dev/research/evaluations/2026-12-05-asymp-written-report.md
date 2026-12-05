# TASK-677 — written face asymptotics and free-power GB2

2026-12-05 · worktree `codex/asymp-written` · no commit

## Scope and result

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
