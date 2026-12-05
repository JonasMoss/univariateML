# TASK-678 — two-piece boundary asymptotics

## Scope and classification

The checked-out coverage table is the authority for row enumeration. It has 40
target rows (24 GED/SGED, 15 SSTD, one ST), rather than the approximate counts
in the card. No cusp rows or SSTD/ST half-family rows were included. In the
table below *closed* means either a cone limit for closure maximizers is proved, or the classification
as incompatible is proved; the two kinds of closure are distinguished.

| Family | Regime | Point | Classification | Result |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | mean | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | mean+sd | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | sd | unif [atlas limit 2] | Moving support | Open (soft edge) |
| sged | all free | unif [atlas limit 25] | Moving support | Open (soft edge) |
| sged | all free | right translated half-GED [atlas limit 26] | Moving support | Open (leakage / moving join) |
| sged | all free | left translated half-GED [atlas limit 27] | Moving support | Open (leakage / moving join) |
| sged | mean | unif [atlas limit 1] | Moving support | Open (soft edge) |
| sged | mean | right translated half-family [atlas limit 2] | Moving support | Open (leakage / moving join) |
| sged | mean | left translated half-family [atlas limit 3] | Moving support | Open (leakage / moving join) |
| sged | mean+nu | right translated half-family [atlas limit 14] | Moving support | Open (leakage / moving join) |
| sged | mean+nu | left translated half-family [atlas limit 15] | Moving support | Open (leakage / moving join) |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | Moving support | Open (leakage / moving join) |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | Moving support | Open (leakage / moving join) |
| sged | mean+sd | right translated half-family [atlas limit 12] | Moving support | Open (leakage / moving join) |
| sged | mean+sd | left translated half-family [atlas limit 13] | Moving support | Open (leakage / moving join) |
| sged | mean+xi | unif [atlas limit 17] | Moving support | Open (soft edge) |
| sged | nu | right translated half-family [atlas limit 7] | Moving support | Open (leakage / moving join) |
| sged | nu | left translated half-family [atlas limit 8] | Moving support | Open (leakage / moving join) |
| sged | nu+sd | right translated half-family [atlas limit 19] | Moving support | Open (leakage / moving join) |
| sged | nu+sd | left translated half-family [atlas limit 20] | Moving support | Open (leakage / moving join) |
| sged | sd | right translated half-family [atlas limit 5] | Moving support | Open (leakage / moving join) |
| sged | sd | left translated half-family [atlas limit 6] | Moving support | Open (leakage / moving join) |
| sged | xi | unif [atlas limit 10] | Moving support | Open (soft edge) |
| sstd | all free | two-piece t2 in ordinary scale | Finite information | Closed (cone law) |
| sstd | mean | snorm [atlas limit 9] | Finite information | Open (cone law) |
| sstd | mean | two-piece t with 2 degrees of freedom [atlas limit 10] | Finite information | Closed (cone law) |
| sstd | mean+sd | snorm [atlas limit 28] | Finite information | Open (cone law) |
| sstd | mean+sd | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | mean+sd+xi | snorm [atlas limit 50] | Finite information | Open (cone law) |
| sstd | mean+sd+xi | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | mean+xi | snorm [atlas limit 37] | Finite information | Open (cone law) |
| sstd | mean+xi | two-piece t with 2 degrees of freedom [atlas limit 38] | Finite information | Closed (cone law) |
| sstd | sd | snorm [atlas limit 15] | Finite information | Open (cone law) |
| sstd | sd | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | sd+xi | snorm [atlas limit 43] | Finite information | Open (cone law) |
| sstd | sd+xi | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | xi | snorm [atlas limit 24] | Finite information | Open (cone law) |
| sstd | xi | two-piece t with 2 degrees of freedom [atlas limit 25] | Finite information | Closed (cone law) |
| st | all free | sn [atlas limit 1] | Finite information if skew ≠ 0; singular at symmetry | Open (two strata) |

**Row tally:** 8 closed (four cone-limit rows and four incompatible
rows), 32 open. All four reachable ordinary-scale t2 regimes are
closed; the normal, uniform, half-GED and skew-normal-face MLE
argmax limits are not closed.

### Classification corrections

The ordinary-scale two-piece t2 limit has support all of ℝ and is a regular
one-sided parameter face, not a support change. Four SD-held rows cannot
reach a nondegenerate t2 law, even if skew is free. The proof is uniform in
the skew fraction. At skew-normal symmetry the location and skew scores are
dependent, so the ordinary four-dimensional cone projection does not
apply. Away from symmetry the finite-information classification is a
mathematical prediction until the four-vector covariance and local
remainder are proved.

Uniform endpoints have rate n **for a fit within the uniform family**. This
does not establish that the GED/SGED estimator selects that face, or that
its endpoint errors have the same limit. In SGED the limiting density
depends on the two endpoints, not the join; a free skew is not identified
on the uniform face. A finite-shape estimate of skew may depend on the edge
process and cannot be treated as an ordinary Gaussian nuisance.

For a half-GED, the collapsed-side width fraction is the leakage
probability. The appropriate local coordinate is that fraction, not the
raw skew. At the right half face the left fraction is 1/(1+xi²), and at
the left face the complementary fraction is xi²/(1+xi²). A fixed-join
alternative of leakage h/n gives a Poisson count. This is not the mixed
MLE argmax experiment: a moving join couples this count to the location of
the observations in the edge window. Held mean and/or SD couple endpoint
and surviving bulk parameters as well.

## Evidence and remaining work

### Two-piece Student: natural chart

The common chart is
`q = (m,a,b,t)`, where m is the join, a,b are ordinary left and right
Student widths, and t is inverse df. Both widths are positive; the fitted
closure has 0 ≤ t ≤ 1/2. For z=(x-m)/a on the left and z=(x-m)/b on the
right,

    ℓ(x;q) = -log(a+b) + log 2 + log k_t(z).

Here k_t is the unit ordinary-scale Student kernel including its normalizing
constant, continued at t=0 by the Gaussian. The original finite standardized
model is exactly the interior of the chart by `chart_report`,
`report_chart` and `chart_mem` in TwoPieceStudentBase. In particular,
these results concern the fitted domain ν>2, not an unrestricted Student
family.

#### Confinement, both endpoints

`TwoPieceStudentFaceConfine.lean` extends the existing reported-interior
confinement to a truth in the **closed** natural chart. Both endpoints are
genuine probability laws. Its key result (copied declaration):

```lean
theorem consistent {p : V} (hp : p∈chartDomain)
    {D : Set V} (hD : D⊆chartDomain) (ht : p∈D)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample chartLog D m) :
    Consistent P m.estimate p
```

There is also `consistent_near`, for comparison with the truth up to an
empirical-mean slack tending to zero in measure. No confinement assumption
is left. The escapes and envelopes are:

- Total-width collapse, total-width explosion, location escape: the
  StudentNuisance bulk/away-weight argument with the location and log total
  width projection, using the common logarithmic tail penalty
  log(1 + (x-m)^2/(2(a+b)^2)).
- Either side collapsing: positive left and right tail mass at all closed
  chart truths. On a fixed positive-mass tail, the likelihood penalty is
  at least linear in negative log side width. The empirical truth log
  likelihood is integrable; the entropy envelope uses the bound
  C(1+x²)^(-1) and the integrable 3/4 power of that bound.
- Both shape ends: included in a compact box once the preceding escapes
  are excluded. The root-density ratio and its square have integral
  strictly below one and exactly one, respectively, away from the truth.
  The common compact density envelope C(1+x²)^(-1) bounds the squared
  ratio after division by the truth density, so the ratio has an
  integrable local Wald envelope. Closed chart identifiability is reused
  from TwoPieceStudentConfine.

This gives consistency for *any* held slice of the chart containing the
truth, without requiring that slice to be convex. It does not itself
supply the limit distribution.

#### Normal face (seven rows)

`TwoPieceStudentFaceChart.lean` constructs the shape extension

```lean
def shapeExtension (z t : ℝ) : ℝ :=
  Binet.tRatioExt t - (1+t)*z^2*Binet.logQuot (t*z^2)/2

theorem chartLog_shape_derivative (m a b x : ℝ) (ha : 0<a) (hb : 0<b) :
    let z := (x-m)/(if x<m then a else b)
    HasDerivWithinAt (fun t : ℝ ↦ chartLog x (WithLp.toLp 2 ![m,a,b,t]))
      ((z^4-2*z^2-1)/4) (Icc 0 (1/2)) 0
```

The actual closed chart log density equals the extension along the
inverse-df coordinate, by `chartLog_shapeExtension`. In addition
the identity with the existing two-piece normal kernel is proved:

```lean
theorem chartLog_normal_face (m a b x : ℝ) (ha : 0<a) (hb : 0<b) :
    chartLog x (WithLp.toLp 2 ![m,a,b,0]) =
      TwoPieceNormalRegular.naturalLog x (WithLp.toLp 2 ![m,a,b])
```
 The quartic
score is independent of constants and polynomials of degree at most two
on either half (four explicit residual evaluations). The module also
gives `normalFaceScore_independent`, algebraic independence modulo
constants of all four proposed ordinary-chart scores.

In natural coordinates the scores are
(z/a or z/b, 1_left z²/a - 1/(a+b), 1_right z²/b - 1/(a+b),
(z⁴-2z²-1)/4). The shape score and rank step are Lean-checked. The full one-sided
four-vector derivative, away from the join, is also proved in
`TwoPieceStudentNormalScore.lean` by composing the Student seam's
within-domain derivative with the side coordinate maps and the
width normalization:

```lean
theorem normalFaceScore_derivative {q : V} (hq : q∈chartDomain) (ht : q 3=0)
    (x : ℝ) (hx : x≠q 0) :
    HasFDerivWithinAt (chartLog x)
      (innerSL ℝ (normalFaceScore (q 0) (q 1) (q 2) x)) chartDomain q
```

The following moment formula is written mathematics, not an
additional Lean claim. Writing S=a+b and k=√(2/π),
the candidate information matrix has entries

| | m | a | b | t |
|---|---:|---:|---:|---:|
| m | (1/a+1/b)/S | -2k/(Sa) | 2k/(Sb) | 0 |
| a | -2k/(Sa) | 3/(Sa)-1/S² | -1/S² | 2/S |
| b | 2k/(Sb) | -1/S² | 3/(Sb)-1/S² | 2/S |
| t | 0 | 2/S | 2/S | 7/2 |

This is the half-normal moment calculation, with side probabilities
a/S and b/S. The normal cone is h_t≥0. To report mean, SD and raw
skew, use the moment chart defined by
μ=m+H(t)(b-a), variance=(a²-ab+b²)/(1-2t)-H(t)²(b-a)²,
ξ=√(b/a), where H(t)=sqrt(1/t) halfMoment(1/t).
At t=0, H(0)=k and H'(0)=3k/4 from the Binet ratio expansion.
`TwoPieceStudentNormalMoments.lean` proves this identity and
derivative, the matching variance formula, and differentiability
of the four-coordinate reporting map at the normal face:

```lean
theorem halfOrdExt_identity {t : ℝ} (ht : 0<t) (ht1 : t<1) :
    halfOrdExt t=halfOrd t⁻¹

theorem halfOrdExt_derivative :
    HasDerivAt halfOrdExt (3*halfMean/4) 0

theorem normalVarianceExt_identity {t u : ℝ} (ht : 0<t) (ht2 : t<1/2)
    (hu : u∈Icc (0:ℝ) 1) :
    (factor t⁻¹ u)^2=normalVarianceExt t u

theorem reportedInverseDF_differentiableAt {q : V}
    (hq : q∈chartDomain) (ht : q 3=0) :
    DifferentiableAt ℝ reportedInverseDF q
```

The reporting map agrees with the existing finite-SSTD report
(with df replaced by inverse df) on the interior, and the existing
SNORM report at zero. The reported-coordinate information would
be the pullback of the matrix above by the inverse of this smooth
map, followed by the appropriate principal submatrix. The
remaining work is the score moment and expected Hessian identity,
joint relative-score envelope through t=0 (including moving the
join), inverse-chart/held restriction and constrained limit theorem.
These are unproved, not assumed fields in a claimed result. The already proved global confinement removes that
previous obstacle; the ordinary Student seam does not by itself
justify moving the two-piece join in the local expansion.

#### Ordinary-scale t2; fixed SD incompatibilities

`TwoPieceStudentT2Compatibility.lean` proves:

```lean
theorem fixed_sd_excludes_t2 {σ : ℝ} (p : ℕ → V)
    (hp : ∀ n, p n∈domain) (hs : ∀ n, p n 1=σ)
    (hv : Tendsto (fun n ↦ p n 3) atTop (𝓝 2)) :
    Tendsto (fun n ↦ total (p n)) atTop (𝓝 0)
```

Here the p variables in this theorem are the *reported*
(mean,SD,skew,df) variables. The proof uses continuity of halfMoment
at 2 and the uniform inequality

    varianceFraction(v,u) ≥ 1/(4(v-2)) - halfMoment(v)^2

for v>2 and u∈[0,1]. Thus both ordinary widths tend to zero at held
SD, even if skew moves to an extreme. This proves incompatibility
of the four SD-held rows in the table; a nondegenerate ordinary-scale
t2 truth is not reachable.

For free SD the t2 truth is at t=1/2. The ordinary scale is
sqrt(a*b), the raw skew sqrt(b/a), and the mean is m+H(t)(b-a)
with H(1/2) finite. Public SD diverges; there is no finite root-n
public SD estimate to report. The upper cone in inverse df is
h_t≤0, or h_ν≥0 in df coordinates.

#### t2 local proof in ordinary coordinates

The ambient domain in `TwoPieceStudentT2Local.lean` is a,b>0 and
0<t<1, which includes t=1/2. The density, score and all moment
identities are derived from the actual two-piece Student kernel, not
from a Gaussian approximation. Normalization holds throughout this
ambient domain. The log density is C1 across the join. The score is continuous and
locally Lipschitz, and its derivative at the truth exists except when
the observation equals the join; these are the exact requirements of
RelativeScoreLLN. The Hessian
need not be continuous across a moving join. Local envelopes on a
compact neighborhood are a Student tail C(1+x²)^(-a), a>1/2, and a
score and score-Lipschitz envelope B(1+x²)^b with b>0 chosen so
a-2b>1/2. The centered score, covariance identity, positive
definiteness (analytic continuation of half scores and independence
of the Student scores), and expected a.e. Hessian identity
are proved. RelativeScoreLLN supplies both the uniform LAN and
relative quadratic controls, which are assembled by Face.local_mle_limit.

The information matrix J is defined as the covariance of the four
ordinary-chart score coordinates: the full formula uses the
StudentCommon score at (m,log a,t) or (m,log b,t), plus the
normalizing width correction. On side i, for an increment v, the
score projection is

    s_m v_m + (s_logscale+1) v_i/q_i + s_t v_t
       - (v_a+v_b)/(a+b).

Thus the score variance in every direction equals vᵀJv and J is
positive definite even at t=1/2. No diagonal approximation is made.
The information in ordinary reported mean, scale, skew and df is
the pullback by the inverse reported-coordinate Jacobian; explicitly, in coordinates
(μ,s,ξ,ν) with s=√(ab), a=s/ξ, b=sξ and t=1/ν, the
inverse differential maps an increment (dμ,ds,dξ,dν) to
da=ds/ξ-s dξ/ξ², db=ξ ds+s dξ, dt=-dν/ν², and
dm=dμ-H(t)(db-da)-H'(t)(b-a)dt. If A denotes this
Jacobian, the information is AᵀJA; for a held slice take the
corresponding free-coordinate restriction. The reported limit itself
is the delta image of the J-metric cone projection, not an independent
componentwise truncation.

The cone theorem in TwoPieceStudentT2Limit is:

```lean
theorem mle_limit_restricted {p : V} (hp : p∈chartDomain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef (ambient_truth hp hshape))
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹)
```

The estimator in this theorem is a maximizer of the closed chart, including the named
limit law when the open fit escapes. It does not assert existence of an
interior finite MLE at a boundary truth. The full and skew-held restrictions are convex in (m,a,b,t).
Holding ξ imposes b=ξ²a; the cone is h_t≤0 and h_b=ξ²h_a.
Holding mean cannot be represented by holding the join (except
at symmetry). Instead the appropriate coordinates are
(μ,a,b,t) with the smooth shear m=μ-H(t)(b-a). The mean-held
and mean+skew-held sets are then convex. The corresponding
information is the score covariance in this sheared chart; the
model admits the same local relative-score and global confinement
route with the sheared coordinates. The two held-mean declarations in
TwoPieceStudentT2Mean are `hold_mean` and `hold_mean_skew`; the generic
theorem they specialize has this statement:

```lean
theorem mle_limit_restricted {p : V} (hp : p∈domain) (hshape : p 3=1/2)
    {D : Set V} (hD : D⊆chartDomain) (hd : Convex ℝ D) (ht : p∈D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity D m) :
    let I := matrixInformation (information_posDef hp)
    let b := argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ ht) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information p)⁻¹)
```

The score/Lipschitz bound is transported through the smooth shear
and its derivative. The inverse shear is continuous at the t2 truth,
so the natural-chart consistency proof transports to mean coordinates;
global continuity at the opposite shape end is not needed for this
argument. The cone sets are h_t≤0 with h_μ=0 when mean is held, and
in addition h_b=ξ²h_a when skew is held. The delta transfer uses
the ordinary reporting map (μ,√(ab),√(b/a),1/t); SD is not finite.

### Azzalini skew Student at the skew-normal face

The existing `SkewStudentClosure.chartDensity_normal` identifies the
closed chart at inverse df zero with the direct skew-normal density.
The compact fitted-family envelope already proved there is the Student
envelope times two, but its compact exclusion theorem assumes a finite
df truth. The skew-normal truth requires new compact separation against
the finite-df and ±infinite skew / half-law alternatives, and the
nuisance and shape-escape comparison needs to be re-established for
that truth. The finite-df CDF smoothness in SkewStudentCDF does not
include t=0; a normal-face local route requires a differentiated
inverse-df CDF expansion (including a uniform tail envelope for its
log). This differs from applying the ordinary Student normalizer seam:
the skewing CDF itself depends on df.

The new `SkewStudentNormalFace.lean` checks the rank obstruction:

```lean
theorem symmetry_location_skew_dependency (p : V) (hp : p 2=0) (x : ℝ) :
    scoreCoord x p 2 = (p 1*millsRatio 0)*scoreCoord x p 0
```

The coordinates p here belong to SkewNormalInterior: direct location,
scale, skew. Thus a zero-skew truth cannot have nonsingular four-vector
direct-coordinate information when inverse df is added. At nonzero
skew, the target information is the covariance of the direct
location/scale/skew scores and the derivative in reciprocal df; that
fourth score has not been constructed in Lean. At symmetry the
existing skew-normal singular limit needs a joint expansion with the
new df coordinate and possible coupled cross terms before a rate or
limit can be stated. No ST coverage row closed.

### GED uniform: four regimes

The existence library gives the following inputs:
`TwoPiece2GED.heldMeanSd_uniformTrace` distinguishes strict
containment, endpoint contact (penalty exp(-γ) per contact), and
observations outside the symmetric uniform support; the separate
all-free and mean-held criterion/failure theorems compare finite
profiles with the limiting face. The GED fitted free-shape domain is
ν≥1. The confining bounds in Ged.lean use the positive common
normalizer bound and r^ν ≥ r-1, controlling width explosion, location
escape and collapse by sample separation. The regular confinement
proof excludes ν→∞ under an interior truth, so that proof cannot
establish a uniform truth limit.

The new `GedUniformSoftEdge.lean` establishes the microscopic
soft-kernel limit rather than replacing the likelihood by a Uniform
likelihood:

```lean
theorem soft_edge_power (u tau : ℝ) (htau : 0<tau) :
    Tendsto (fun n : ℕ ↦ (1+u/(n:ℝ))^((n:ℝ)/tau)) atTop (𝓝 (exp (u/tau)))

theorem soft_edge_factor (u tau : ℝ) (htau : 0<tau) :
    Tendsto (fun n : ℕ ↦ exp (-((1+u/(n:ℝ))^((n:ℝ)/tau)))) atTop
      (𝓝 (exp (-exp (u/tau))))
```

This identifies the local edge kernel when τ=n/ν and u is the signed
standardized displacement multiplied by n. The soft factor is neither
an indicator nor determined just by the most extreme observation.

For example, with free endpoints and positive τ, let the true interval
be (L,R), W=R-L, with join strictly inside and distances a,b from that
join. Use outward displacements h_L/n, h_R/n. Formally the
log-likelihood relative to the unpenalized uniform truth has candidate
limit

    -(h_L+h_R)/W + γ τ
    - Σ_left exp(-(u_i+h_L)/(a τ))
    - Σ_right exp(-(v_i+h_R)/(b τ)),

where u_i,v_i are the inward edge point process coordinates with rate
1/W. This is written groundwork: for GED a=b=W/2. A theorem would
need uniform control of the tails of both sums, tightness of τ and
endpoint displacements on the actual maximizing set, treatment of
τ=0, and uniqueness or an appropriate set-valued argmax statement.
The standard Uniform joint limit in Threshold.Uniform proves only
the n-scaled sample-extremum law in a pure Uniform fit.

A useful profile of the candidate experiment is obtained by setting
s_L=aτ, s_R=bτ. For s>0 and inward points u_i let
A(s)=Σ exp(-u_i/s). The optimal outward displacement on that side is
h=s log(W A(s)/s), so the profiled side objective, including its
share γs/W of the normalizer gain, is

    (s/W) [γ - 1 - log(W A(s)/s)].

This is derived by differentiating the displayed candidate objective
in h, whose second derivative is strictly negative for s>0.
The hard-edge value at s=0 is the inward extreme divided by W.
For SGED with both widths free the two positive s's can vary
independently, whereas GED imposes s_L=s_R. This identifies the
specific random optimization problem a future proof must control,
rather than just a pair of exponential endpoint errors.

Holding SD changes this experiment: for GED the ordinary kernel width
is √3 σ exp(logGammaWidth(t)) with logGammaWidth'(0)=γ, so the
first-order height advantage cancels at fixed SD. With both moments
held, the leading objective for positive τ is only the negative soft
loss; it does not determine the smaller shape scale on which a
quadratic normalizer gain competes with the nearest edge observation.
For example, equating the orders n t² and exp(-d_n/t), with
t=1/ν and d_n the nearest standardized inward gap of order 1/n,
suggests t of order 1/(n log n), not 1/n, when both moments are held.
This is a rate candidate only; a proof would require uniform control
in the random gap and of the derivative of the profile. The same cancellation at held SD complicates the free-location
case. No root-n information applies to these endpoint parameters.
The four GED rows remain open at the MLE argmax stage, not at
pointwise kernel convergence.

### SGED uniform: four regimes

`SgedUniformFace.lean` proves the pointwise limit through the actual
SgedKernel density:

```lean
theorem uniform_inside {m a b x : ℝ} (ha : 0<a) (hb : 0<b)
    (hx : x∈Ioo (m-a) (m+b)) :
    Tendsto (fun v : ℝ ↦ density (v,m,a,b) x) atTop (𝓝 (a+b)⁻¹)

theorem uniform_outside {m a b x : ℝ} (ha : 0<a) (hb : 0<b)
    (hx : x<m-a ∨ m+b<x) :
    Tendsto (fun v : ℝ ↦ density (v,m,a,b) x) atTop (𝓝 0)
```

The normalizing Gamma(1+1/ν) tends to one. The same uniform interval
occurs for every join in the interval and its corresponding positive
side widths; hence a finite-information skew limit on that face is
not justified. The existing SG3Uniform/J2SGEDUniform existence proofs
provide moment-constrained uniform traces and finite-witness
comparisons. In particular the strict-inside held-moments witness
shows why identifying the closest hard uniform fit with the GED/SGED
MLE is not valid.

As with GED, the existing SgedKernelConfine excludes large ν at
interior truths, not at a uniform truth. One must confine to a
closure containing all joins of the same interval; an ordinary Wald
proof of consistency to a single skew truth is impossible on that
closure. The soft-edge criterion above depends separately on a and b,
and requires a limiting random argmax in the additional join
coordinate, including its endpoints (one side collapsing). With
skew held the join fraction is fixed, but the soft-edge argmax and
tightness problems still remain. The two held-mean regimes restrict
the endpoints and, at first order, their coupling to shape and skew.
These are four open rows with a verified pointwise density limit.

### SGED translated half-GED faces: sixteen regimes/directions

In `SgedHalfFaceMass.lean`, the actual SgedKernel law is used with
SgedSubunit.domain (all positive shapes, including held subunit ones).
The exact masses, and two Poisson total-variation theorems, are:

```lean
theorem left_side_mass {q : Parameter} (hq : q∈domain) :
    (law q).real (Iio q.2.1)=q.2.2.1/width q

theorem right_side_mass {q : Parameter} (hq : q∈domain) :
    (law q).real (Ici q.2.1)=q.2.2.2/width q

theorem left_side_poisson {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {q : Parameter} (hq : q∈domain)
    (s : IIDSample P (law q)) (n : ℕ) (hn : 0<n) (h : ℝ≥0)
    (hl : q.2.2.1/width q=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,
      Lattice.escapeMark (Ici q.2.1) (s.obs i ω))) (poissonMeasure h) ((h:ℝ)^2/n)

theorem right_side_poisson {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {q : Parameter} (hq : q∈domain)
    (s : IIDSample P (law q)) (n : ℕ) (hn : 0<n) (h : ℝ≥0)
    (hl : q.2.2.2/width q=(h:ℝ)/n) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i∈Finset.range n,
      Lattice.escapeMark (Iio q.2.1) (s.obs i ω))) (poissonMeasure h) ((h:ℝ)^2/n)
```

The normalized half-power integral and the exact finite-sample
leakage/Poisson bound are reused. These are significant local
experiment facts, but the Poisson count is under *alternatives* at a
fixed join, not the distribution of the estimate at the half truth.
The existing SGED interior confinement excludes a shrinking side
using positive tail mass on that side; that argument fails at a half
truth. Here the vanishing side must remain in the closure along with
moving join, surviving shape/width and the uniform end. The
shrinking-side likelihood has nontrivial losses from observations in
the opposite direction when the join moves into the support. Joint
edge and bulk score asymptotics require more than a fixed-set
leakage count or the jump theorem for a pure translated half law.
Held mean and SD further constrain the join and width/shape and can
eliminate independent nuisance directions. The edge coordinate has
no ordinary root-n Fisher information. None of the sixteen half rows is
closed by the leakage theorem alone.

## Validation and integration

All iteration checks used the stipulated CPU reservation, nice level,
`LEAN_NUM_THREADS=1` and `lake env lean` with a 1200 s timeout. The
following timings are elapsed time of the Lean command itself (excluding
CPU reservation waiting); peak resident memory is in KiB.

| Check | Time (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| TwoPieceStudentFaceChart (final) | 6.17 | 1,862,668 | 0 |
| TwoPieceStudentNormalMoments (reported chart) | 5.63 | 1,874,132 | 0 |
| TwoPieceStudentNormalScore (full within derivative) | 5.48 | 1,885,936 | 0 |
| TwoPieceStudentT2Compatibility (final) | 4.92 | 1,836,056 | 0 |
| TwoPieceStudentFaceConfine | 31.95 | 1,946,652 | 0 |
| TwoPieceStudentT2Local | 17.30 | 2,066,756 | 0 |
| Combined closed chart, t2 local, t2 limits and mean chart | 56.99 | 2,212,988 | 0 |
| TwoPieceStudentT2Limit (standalone after explicit Sqrt import) | 6.59 | 1,887,280 | 0 |
| TwoPieceStudentT2Mean (standalone) | 17.40 | 2,026,516 | 0 |
| SkewStudentNormalFace | 5.31 | 1,809,420 | 0 |
| GedUniformSoftEdge | 3.80 | 1,799,628 | 0 |
| SgedUniformFace | 2.50 | 1,826,944 | 0 |
| SgedHalfFaceMass (both directions; positive shape domain) | 4.90 | 1,840,140 | 0 |

The combined check was a temporary scratch module comprising the exact
four new Student modules with their existing-library imports moved to
the top. It was removed after the check; the final source modules are
separate and all below 1500 lines. This permitted checking the statements
and proofs together before new-module oleans were available. No
`sorry`, `admit`, `axiom` or `native_decide` is in the new source files.

The first aggregate build attempt was interrupted to permit direct
iteration (the baseline cache had over a hundred newly imported
modules missing). The final aggregate run temporarily imports every
new module before the root public section, and its result and the
restoration check are recorded below.

**Final aggregate:** successful, 10,226 jobs, exit 0. Elapsed 13.20 s,
peak RSS 1,595,784 KiB (incremental, after earlier builds).
The two prior integration failures identified missing explicit imports
of Mathlib's Sqrt calculus declarations in the t2 limit and mean-chart
modules. Both were corrected; both standalone checks and the final
aggregate subsequently passed. All twelve new family modules were
temporarily imported. The original root file was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` returned 0.
No tracked files, coverage table, board, or existence-library files
were changed; no commit or push was made.

The eight rows marked closed in the table are the full t2 subset of
the requested coverage (four compatible ordinary-scale cone laws
and four fixed-SD incompatibilities). The other 32 are not claimed as
closed: normal-face confinement, the full score and reporting seam,
uniform microscopic kernel laws, half-side leakage and the skew-normal
symmetry rank obstruction are proved milestones only. The precise
remaining local/argmax obligations are recorded above; in particular
the hard-support extreme-value and fixed-join Poisson laws do not
establish the full soft-boundary MLE limits.

## Continuation — normal-face information and differential theory

The eight previously closed t2 rows were incorporated into the base
commit before this continuation. Two further modules are checked:

- `TwoPieceStudentNormalInformation.lean`
- `TwoPieceStudentNormalLocal.lean`

In the chart (p=(m,a,b,t)), with side widths (a,b>0) and
(t=1/\nu=0), the law is exactly the existing reported two-piece
normal law. The information matrix is the expectation of the outer
product of the full four-coordinate score. The following statement
now proves the complete moment and positive-definiteness obligation,
without assuming it:

```lean
theorem scoreMoments {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    ScoreMoments (law p) (score p) (information p)
```

The nuisance score centering is transferred from the reported
two-piece normal score via the invertible chart derivative. The
shape centering uses the exact even moments of the standardized
side residual (the half-Gaussian integrals sum to the full Gaussian
moment). Polynomial envelopes yield square integrability of every
score coordinate and all residual powers. Positive definiteness
uses the polynomial independence of the four score coordinates on
the two open half-lines. In particular the fourth coordinate
((z^4-2z^2-1)/4) is not redundant. The matrix in reported
coordinates is obtained by the congruence of the reporting chart
Jacobian; it is not a diagonal matrix in general.

The local module proves the actual moving-join log-density
gradient (including the join, where the two side gradients agree).
It also proves exact transfer to the standardized Student gradient
on each side, and the following derivative statement at the normal
truth away from the join:

```lean
theorem hessianRow_deriv {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (x : ℝ) (hx : x≠p 0) (j : Fin 4) :
    HasFDerivAt (fun q ↦ gradient x q j) (hessianRow p x j) p
```

The row is explicitly constructed from the normalized Student
Hessian, affine parameter derivative, inverse side width and the
derivative of the normalization term (-1/(a+b)). This avoids
asserting differentiability of the Hessian across the moving join.
The join is null under the normal truth. The preceding globally
proved confinement and reported chart seam remain applicable.

These results remove the full information and pointwise Hessian
obligations, but do not by themselves give a local cone theorem.
Still required: uniform integrable relative gradient remainder
on a feasible neighborhood (including observations crossing the
join), expected Hessian identity, the corresponding relative-score
LLN and held-chart transfer. Consequently none of the seven normal
rows is newly counted as closed. The ST, GED and SGED obstructions
in the preceding sections remain unresolved. The row tally for
TASK-678 remains 8 closed and 32 open, not 40 closed.

### Continuation verification

All continuation direct checks and the aggregate build ran through
`/tmp/umvl-cpu/run4`, one command at a time, with nice 10 and
`LEAN_NUM_THREADS=1`.

| Check | Time (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| TwoPieceStudentNormalInformation | 7.09 | 1,908,620 | 0 |
| TwoPieceStudentNormalLocal (final explicit Hessian rows) | 5.26 | 1,912,796 | 0 |
| lake build Asymptotics (both new modules temporarily imported) | 13.07 | 1,625,176 | 0 |

The final aggregate completed successfully (10,292 jobs).
The root import file was restored and `git diff --exit-code
Asymptotics.lean` returned zero. No existence-library files, board
or coverage table were edited and no commit was made during this
continuation.


## Continuation — 2026-12-05, completion of the SSTD normal-face rows

**Outcome: all seven requested normal-face rows are closed.** This
supersedes the normal-face open status and 8/40 tally in the preceding
sections. The earlier eight t2 closures are unchanged. The full original
TASK-678 ledger is now 15/40 closed (eleven limit laws and four
incompatibility proofs); 25 rows remain outside this round's normal-face
scope (GED uniform, SGED uniform/half-family and ST skew-normal).

### Checked theorems

Four new modules, in their dependency order:

- `TwoPieceStudentNormalEnvelope.lean` — polynomial radial bounds,
  moving-join control, score continuity and Hessian measurability and
  integrability, vanishing relative-remainder envelope, relative-score LLN.
- `TwoPieceStudentNormalHessian.lean` — exact half-normal moments and
  direct expected Hessian identity.
- `TwoPieceStudentNormalLimit.lean` — four-dimensional relative-score
  LLN, one-sided sample likelihood expansion, local quadratic experiment
  and natural-chart cone theorem.
- `TwoPieceStudentNormalReported.lean` — inverse moment chart through
  reciprocal df zero, information congruence, transfer of localization
  and uniform contrast expansions, and all seven held-coordinate cone
  limits.

The principal checked declaration in
`Asymptotics.TwoPieceStudentNormalReported` is:

```lean
theorem mle_limit_held {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈domain) (ht : p 3=0)
    (H : Finset (Fin 4)) (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s logDensity (held p H) m) :
    let I := reportedInformation hp ht
    let b := argmax (C:=tangent (held p H) p) isClosed_closure
      (zero_mem_tangent _ _ (held_mem hp H)) I
    Consistent P m.estimate p ∧
      TendstoInDistribution (rootNError m.estimate p) atTop
        (b ∘ (A p).adjoint ∘ (op (information (decode p)) : V → V)) (fun _ ↦ P)
        (multivariateGaussian 0 (information (decode p))⁻¹)
```

Its exact feasible tangent cone is proved:

```lean
theorem tangent_held {p : V} (hp : p∈domain) (ht : p 3=0) (H : Finset (Fin 4)) :
    tangent (held p H) p={h | 0≤h 3 ∧ ∀ j∈H,h j=0}
```

The reported chart uses p = (mean, SD, skew, t), with SD and
skew positive and 0 ≤ t = 1/ν < 1/2. Its decoding into the
mode/side-width chart q = (m,a,b,t) is exact for finite df
(`decode_interior`, `logDensity_interior`), and the measure at
t = 0 is exactly the previously formalized two-piece normal law
(`law_normal`). The domain `held p H` intersects the reported
domain with the affine equalities q[j] = p[j] for j ∈ H.
It is convex. The theorem is about the closure maximizer (or a sequence
maximizing in probability in that closure), not a guaranteed finite-df
MLE on every sample.

### Escapes and confinement

The previous `TwoPieceStudentFaceConfine` proof is reused without new
hypotheses: it excludes collapse of either side width by positive
truth mass on that side, escapes to infinite total scale or diverging
mode by the corresponding likelihood penalties, and separates the
remaining compact parameter set using the population contrast.
At a normal truth the other reciprocal-df boundary t = 1/2
is separated as well. The reported SD chart excludes t = 1/2
itself, but confinement is proved in the larger natural chart
including that endpoint; hence sequences with diverging reported SD
or escaping to t = 1/2 are not silently omitted. All seven held
domains map into the same confined natural chart.

### Local proof

1. **Feasible radial score envelope including the moving join.**
   For each side the standardized chart maps the truth to the
   zero reciprocal-df ordinary Student seam. The existing ordinary
   Student polynomial radial score envelope is transported through
   this smooth side map, including the side width and total width
   normalization. At an observation whose side changes between the
   truth p and feasible q, necessarily |x-p₀| ≤ ‖q-p‖.
   At the truth the two polynomial side scores agree at the join;
   each is Lipschitz in observation on a fixed compact interval
   surrounding it. Their difference on the shrinking band is
   therefore bounded by a constant times ‖q-p‖.
   Combining this with the side-specific radial bounds proves the
   following full-vector bound, with a normal-integrable finite sum
   of polynomial weights:

   ```lean
   theorem integrable_gradient_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
       ∃ r>0, ∃ e : ℝ → ℝ, Measurable e ∧ Integrable e (TwoPieceStudentFace.law p) ∧
         ∀ x q, q∈chartDomain → ‖q-p‖≤r →
           ‖gradient x q-gradient x p‖≤e x*‖q-p‖
   ```

   Taking directional derivatives along feasible rays, reversing a
   direction if necessary, gives an integrable operator-norm bound
   on every Hessian row off the null join.

2. **Expected Hessian identity.** Direct calculation avoids
   differentiating a probability density outside the admissible
   reciprocal-df domain. For one side of width a, total width
   w = a+b, signed standardized residual z, and coordinate order
   location/own width/opposite width/reciprocal df, the score is
   (z/a, z²/a−1/w, −1/w, (z⁴−2z²−1)/4).
   The symmetric Hessian has the following upper triangular entries:

   | Entry | Value |
   |---|---|
   | 00 | −1/a² |
   | 01 | −2z/a² |
   | 02 | 0 |
   | 03 | (z−z³)/a |
   | 11 | −3z²/a²+1/w² |
   | 12 | 1/w² |
   | 13 | (z²−z⁴)/a |
   | 22 | 1/w² |
   | 23 | 0 |
   | 33 | z⁴/2−z⁶/3 |

   Each entry of H+ssᵀ has degree at most eight. The checked
   half-normal integrals use the even moments 1/2, 1/2, 3/2,
   15/2, 105/2 at orders 0, 2, 4, 6, 8 and the odd moment
   ratios M₃=2M₁, M₅=8M₁, M₇=48M₁, proved using Gamma integrals.
   Reflect the left side and swap the own/opposite-width indices
   on the right. The weighted sum of the two resulting matrices
   is zero, giving the Bartlett identity:

   ```lean
   theorem mean_hessian_row {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j : Fin 4) :
       (∫ x,hessianRow p x j ∂law p)=-(pr j).comp (op (information p))
   ```

3. **Relative-score LLN and quadratic expansion.** The existing
   `RelativeScoreLLN.LocalData` API presupposes an open ball around
   the truth and ordinary derivatives there. Rather than assume an
   artificial probability model at negative reciprocal df, the
   proof uses its dimension-free neighborhood-envelope construction
   (`exists_integrable_neighborhood_envelope`) on the punctured
   feasible ball. The score is continuous on the feasible domain;
   its derivative at the truth exists off the null join. The
   relative remainder is dominated by the radial envelope plus
   the Hessian operator norm, and its integrable neighborhood
   envelope has expectation arbitrarily small. The ordinary
   empirical-mean LLN for these envelopes and Hessian rows yields
   a uniform relative-score LLN on a sufficiently small feasible
   ball. A countable dense set in that ball supplies the
   null-measurable event used for convergence in probability.
   The same convex mean-value bound as
   `C1RemainderCommon.remainder_bound` applies with within-domain
   derivatives along the feasible segment. It proves both
   `Face.UniformExpansion` and `Face.RelativeExpansion` without
   a differentiable density at negative t.
   No sixth-moment shell estimate is needed, nor a near-stationary
   differentiability assumption across the join. The natural
   chart uses `Face.local_mle_limit` with the existing
   `ScoreMoments` and unconditional consistency.

4. **Held chart and information.** The inverse report uses
   u=(1+ξ²)⁻¹, W=σ/√V(t,u), a=uW, b=(1−u)W,
   m=μ−H(t)(1−2u)W, where H is `halfOrdExt` and V is
   `normalVarianceExt` from the already checked normal moment
   seam. The two chart identities are proved on the feasible
   domains; differentiating their composition at the face uses
   uniqueness of the within derivative on the convex half-domain
   with nonempty interior. The decoder derivative A is injective,
   with left inverse B (the derivative of the report).
   Thus the reported-coordinate information is exactly
   J=Aᵀ I_natural A, where I_natural is the covariance of the
   natural score under the two-piece normal. Its positive
   curvature is proved, not assumed. The constrained limit is the
   J-metric projection of the unrestricted Gaussian onto the cone
   stated above; equivalently the minimizer of
   ½ hᵀJh − hᵀAᵀZ with Z ∼ N(0,I_natural).

   The transfer first obtains root-n boundedness of the
   natural-chart fitted parameter by the relative expansion and
   consistency, even when the decoded held domain is nonconvex.
   Local Lipschitzness of the inverse report at the truth transfers
   that bound back. Differentiability of the decoder then transfers
   the uniform quadratic expansion on bounded root-n local
   parameters. This avoids the unjustified assumption that a
   first-order decoder alone transfers a relative quadratic
   remainder uniformly down to arbitrarily small displacements.
   `Face.mle_limit` now applies on the convex reported held set.
   This is the held-chart counterpart of `RelativeScoreHeld`;
   it uses the smooth chart chain rule but needs only the proven
   seam derivative and localization, not an open parameter
   neighborhood with a two-sided density.

### Seven newly closed coverage rows

Coordinate numbers are 0=mean, 1=SD, 2=skew, 3=reciprocal df.
Putting the indicated set H into `mle_limit_held` proves
the predicted root-n limit on the one-sided cone.

| Family | Regime | Point | Held coordinates H |
|---|---|---|---|
| sstd | mean | snorm [atlas limit 9] | {0} |
| sstd | mean+sd | snorm [atlas limit 28] | {0,1} |
| sstd | mean+sd+xi | snorm [atlas limit 50] | {0,1,2} |
| sstd | mean+xi | snorm [atlas limit 37] | {0,2} |
| sstd | sd | snorm [atlas limit 15] | {1} |
| sstd | sd+xi | snorm [atlas limit 43] | {1,2} |
| sstd | xi | snorm [atlas limit 24] | {2} |

### Updated complete TASK-678 row ledger

| Family | Regime | Point | Classification | Result |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | mean | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | mean+sd | unif [atlas limit 2] | Moving support | Open (soft edge) |
| ged | sd | unif [atlas limit 2] | Moving support | Open (soft edge) |
| sged | all free | unif [atlas limit 25] | Moving support | Open (soft edge) |
| sged | all free | right translated half-GED [atlas limit 26] | Moving support | Open (leakage / moving join) |
| sged | all free | left translated half-GED [atlas limit 27] | Moving support | Open (leakage / moving join) |
| sged | mean | unif [atlas limit 1] | Moving support | Open (soft edge) |
| sged | mean | right translated half-family [atlas limit 2] | Moving support | Open (leakage / moving join) |
| sged | mean | left translated half-family [atlas limit 3] | Moving support | Open (leakage / moving join) |
| sged | mean+nu | right translated half-family [atlas limit 14] | Moving support | Open (leakage / moving join) |
| sged | mean+nu | left translated half-family [atlas limit 15] | Moving support | Open (leakage / moving join) |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | Moving support | Open (leakage / moving join) |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | Moving support | Open (leakage / moving join) |
| sged | mean+sd | right translated half-family [atlas limit 12] | Moving support | Open (leakage / moving join) |
| sged | mean+sd | left translated half-family [atlas limit 13] | Moving support | Open (leakage / moving join) |
| sged | mean+xi | unif [atlas limit 17] | Moving support | Open (soft edge) |
| sged | nu | right translated half-family [atlas limit 7] | Moving support | Open (leakage / moving join) |
| sged | nu | left translated half-family [atlas limit 8] | Moving support | Open (leakage / moving join) |
| sged | nu+sd | right translated half-family [atlas limit 19] | Moving support | Open (leakage / moving join) |
| sged | nu+sd | left translated half-family [atlas limit 20] | Moving support | Open (leakage / moving join) |
| sged | sd | right translated half-family [atlas limit 5] | Moving support | Open (leakage / moving join) |
| sged | sd | left translated half-family [atlas limit 6] | Moving support | Open (leakage / moving join) |
| sged | xi | unif [atlas limit 10] | Moving support | Open (soft edge) |
| sstd | all free | two-piece t2 in ordinary scale | Finite information | Closed (cone law) |
| sstd | mean | snorm [atlas limit 9] | Finite information | Closed (cone law) |
| sstd | mean | two-piece t with 2 degrees of freedom [atlas limit 10] | Finite information | Closed (cone law) |
| sstd | mean+sd | snorm [atlas limit 28] | Finite information | Closed (cone law) |
| sstd | mean+sd | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | mean+sd+xi | snorm [atlas limit 50] | Finite information | Closed (cone law) |
| sstd | mean+sd+xi | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | mean+xi | snorm [atlas limit 37] | Finite information | Closed (cone law) |
| sstd | mean+xi | two-piece t with 2 degrees of freedom [atlas limit 38] | Finite information | Closed (cone law) |
| sstd | sd | snorm [atlas limit 15] | Finite information | Closed (cone law) |
| sstd | sd | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | sd+xi | snorm [atlas limit 43] | Finite information | Closed (cone law) |
| sstd | sd+xi | two-piece t2 in ordinary scale | Incompatible | Closed (incompatibility) |
| sstd | xi | snorm [atlas limit 24] | Finite information | Closed (cone law) |
| sstd | xi | two-piece t with 2 degrees of freedom [atlas limit 25] | Finite information | Closed (cone law) |
| st | all free | sn [atlas limit 1] | Finite information if skew ≠ 0; singular at symmetry | Open (two strata) |

**Current tally:** 15 closed (eleven cone laws, four incompatible
t2 rows), 25 open. No normal-face obligations remain. The other
families' outstanding mathematical obstructions are precisely those
documented in their earlier sections; they were not expanded in
this round, as the requested normal-face goal succeeded.

### Validation, 2026-12-05 continuation

All final direct module checks used
`timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1
/usr/bin/time -v /home/jonas/.elan/bin/lake env lean <file>`
from `dev/lean/`, one Lean command at a time.

| Check | Wall time (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| TwoPieceStudentNormalEnvelope | 4.67 | 1,958,608 | 0 |
| TwoPieceStudentNormalHessian | 26.00 | 2,051,376 | 0 |
| TwoPieceStudentNormalLimit | 8.78 | 1,928,696 | 0 |
| TwoPieceStudentNormalReported | 10.62 | 1,959,848 | 0 |
| Final aggregate lake build Asymptotics | 19.70 | 1,647,644 | 0 |

Final aggregate: **Build completed successfully (10,378 jobs).**
Only the four new modules were temporarily imported in the root;
the two existing normal-face imports were not added again.
The original `dev/lean/Asymptotics.lean` was restored and
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
All four files are below 1500 lines (679, 307, 377, 623).
No `sorry`, `admit`, `axiom`, or `native_decide` appears in
them. There were no commits, board edits, coverage edits,
existence-library edits or other changes to existing Lean files.


## 2026-12-05 continuation — soft edges, half-GED, and skew-Student

This round establishes sample-level local experiments at the moving-support
faces and the actual shape score at the skew-normal seam. It does **not**
establish a global or local MLE argmax limit at any of the remaining faces.
The previous fifteen closed rows remain closed. In particular the new
local-path results are not counted as coverage closures.

### GED and SGED uniform faces

The escape is the inverse shape tending to zero, with fixed positive
limiting half-widths. The limiting density is uniform on the interval
between the two endpoints. The finite-shape density has full support:
these are not smooth finite-information cone faces. In the inverse-shape
coordinate t=1/ν, the rescaled depth u=n(1-r) produces the soft penalty
exp(-u/τ) at t=τ/n. Each observation contributes this nonquadratic
penalty; the normalization contributes Euler's constant times τ.
The integrable envelope for the one-point rescaled Laplace integrand
is l exp(-u/τ) on u≥0. Independence then gives the binomial-to-exponential
limit, with separate left/right marks weighted by the relative widths.
The limit exponent is the integral over u≥0 of
1-exp(-l exp(-u/τ)). This is a fixed-path local likelihood transform,
not a normal approximation or a hard-uniform likelihood.

At held mean and SD the width depends on shape. The exact normalizing
gain is (log Γ(1+3t)-3 log Γ(1+t))/2, with derivative zero at the
boundary; the width-log derivative is Euler's constant. Thus the
n-scaled normalizing gain tends to zero at t=τ/n, and the width
correction raised to the shape tends to exp(-γ). Moreover, the
finite-witness theorem proves that at every positive sample size a
finite-shape competitor beats the uniform trace almost surely when
both moments are held. This uses the existing existence lemma, not
a claim of existence or uniqueness of a sample maximizer.

**Obstruction:** a likelihood transform at fixed endpoints and fixed
τ cannot be maximized in place of a tight uniform local likelihood
process. The missing objects are joint convergence over endpoint
displacements and inverse shape (including τ=0), localization of
maximizers and control of escapes outside the localized set, and
argmax uniqueness or a set-valued counterpart. SGED also has an
unidentified join under uniform truth. Holding moments changes the
normalization order; the held-moment calculation does not identify
the optimizing scale, which may involve logarithmic factors.
The endpoint theorem for exact uniform densities cannot substitute
for these missing steps: finite ν gives a soft rather than hard edge.
No finite covariance matrix is asserted in the inverse-shape
coordinate at these support-changing faces.

### SGED translated half-GED faces

Use left width a/n, join d/n and fixed surviving right width b and
shape v, in coordinates centered at the limiting join. The opposite
direction follows by reflection of the per-observation contrast.
The existing kernel normalizer gives the half-law peak
1/(b Γ(1+1/v)). Observations crossing the moving join incur the
penalty ((d-nx)₊/a)^v. A change of variables and dominated convergence
on the compact crossing band gives the exact sample Laplace limit
with exponent peak times the integral on [0,d] of
1-exp(-l((d-u)/a)^v). For the surviving side, the difference quotient
has an integrable bound (using a Bernoulli inequality, including
0<v<1); L1 convergence and the IID LLN yield an ordinary deterministic
drift d times peak. The normalization adds -a/b. Together these
give an actual likelihood decomposition and compound-Poisson
crossing experiment, rather than a proposed quadratic expansion.
The surviving width and shape are fixed in this proof.

The held mean/SD/shape chart is differentiated explicitly at the
half-law. With H and M2 the first and second standardized half
moments, K=M2-H²>0, and W total width, the left, right and join
derivatives in the vanishing width fraction w are W,
W(1-M2/(2K)), and H W M2/(2K), respectively. The latter is strictly
positive: the join moves into the true support. Reflected direction
has the reflected constraint.

**Obstruction:** the one-path result needs a joint local process in
(a,d) and the surviving nuisance parameters, a uniform bound for
the *moving* crossing band and joint tightness of maximizers.
Held-coordinate transfers must incorporate the derivative of the
surviving width and, where free, shape and location. The fixed
mean/SD/shape chart supplies the constrained first derivatives, not
a constrained argmax theorem. The v=1 constrained drift may cancel,
requiring a separate higher-order analysis. The two directions and
eight regimes share these issues. Hard-support endpoint and regular
score LLN theorems cannot independently dispose of the random
crossing penalty. No row is declared closed.

### ST at skew-normal

At t=1/ν=0 the ordinary Student density has a differentiable
extension using the Binet normalizer. Its derivative is
φ(z)(z⁴-2z²-1)/4. Integrating on finite intervals gives the CDF
derivative -φ(z)(z³+z)/4; the effective inverse degrees-of-freedom
for the skewing CDF is t/(1+t), and the moving CDF argument is also
differentiated. This proves the one-sided derivative of the actual
skew-Student log density, not a surrogate density. In standardized
coordinates z=(x-m)/s, α=slant, the new shape score is

    (z⁴-2z²-1)/4 + millsRatio(αz) αz (1-(2+α²)z²)/4.

A polynomial bound follows from the existing Mills ratio envelope;
all four direct-coordinate score components have finite second
moments under the skew-normal law. The new component is centered
by reflection and explicit moments. The favorable tail divided by
z⁴ first forces the shape coefficient to vanish; existing
skew-normal rank then gives full rank for α≠0. The information
matrix in (location, ordinary scale, slant, inverse df) is the
covariance of these four scores and is positive definite for
nonzero slant. Full ScoreMoments is now proved.

**Obstruction:** the remaining finite-information route requires a
uniform integrable relative-gradient remainder near the seam,
including the negative CDF tail; pointwise CDF derivative and
polynomial bounds at the seam do not bound the off-seam log-CDF
derivatives. The expected Hessian identity consequently remains
unproved, as do relative-score LLN, localization/confinement under
the skew-normal truth against the competing half-law escapes,
and the constrained argmax theorem. At α=0 the nuisance scores are
dependent; the nonzero-slant result must not be used there. The
singular stratum requires a different chart and rate. This row
therefore remains open.

### Checked theorem statements

**GedUniformExperiment.lean**

```lean
theorem ged_likelihood_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a τ l : ℝ} (ha : 0<a) (hτ : 0<τ) (hl : 0≤l)
    (sample : IIDSample P (uniformLaw (m-a) (m+a))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (l*(finLogLikelihood Ged.logDensity
      (fun i : Fin n ↦ sample.obs i w) (m,a,(n:ℝ)/τ)+(n:ℝ)*log (2*a))) ∂P)
      atTop (𝓝 (exp (l*eulerMascheroniConstant*τ-edgeExponent τ l)))

theorem sged_likelihood_transform {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m a b τ l : ℝ} (ha : 0<a) (hb : 0<b) (hτ : 0<τ) (hl : 0≤l)
    (sample : IIDSample P (uniformLaw (m-a) (m+b))) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (l*(finLogLikelihood SgedKernel.logDensity
      (fun i : Fin n ↦ sample.obs i w) ((n:ℝ)/τ,m,a,b)+(n:ℝ)*log (a+b))) ∂P)
      atTop (𝓝 (exp (l*eulerMascheroniConstant*τ-edgeExponent τ l)))

```

**GedUniformHeldMoments.lean**

```lean
theorem finite_witness_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (Threshold.uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ w ∂P, ∃ v∈Ici (1:ℝ),
      -(n:ℝ)*log (2*(sqrt 3*σ)) <
        UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)

```

**SgedHalfFaceExperiment.lean**

```lean
theorem crossing_laplace {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b a d l : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (hl : 0≤l) (sample : IIDSample P (halfLaw v b)) :
    Tendsto (fun n : ℕ ↦ ∫ w,exp (-l*∑ i : Fin n,
      crossCost v a d n (sample.obs i w)) ∂P)
      atTop (𝓝 (exp (-crossingExponent v b a d l)))

theorem path_drift {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {v b a d : ℝ} (hv : 0<v) (hb : 0<b) (ha : 0<a)
    (hd : 0<d) (sample : IIDSample P (halfLaw v b)) :
    TendstoInMeasure P (fun n w ↦
      (∑ i : Fin n,(SgedKernel.logDensity (sample.obs i w) (v,d/(n:ℝ),a/(n:ℝ),b)-
        halfLogDensity v b (sample.obs i w)))+
      ∑ i : Fin n,crossCost v a d n (sample.obs i w))
      atTop (fun _ ↦ d*peak v b-a/b)

```

**SgedHalfHeldChart.lean**

```lean
theorem join_derivative {μ v σ : ℝ} (hv : 0<v) :
    HasDerivAt (join μ v σ)
      (halfMoment v*total v σ 0*secondMoment v/(2*gap v)) 0

```

**SkewStudentNormalCDF.lean**

```lean
theorem chartLog_shape_derivative (m η α x : ℝ) :
    HasDerivWithinAt (fun t ↦ SkewStudentCDF.chartLog x (shapeChart m η α t))
      (shapeScore α ((x-m)*exp (-η))) (Icc (0:ℝ) 1) 0

theorem standardized_rank {α M S C D k : ℝ} (hα : α≠0)
    (h : ∀ y : ℝ, M*(y-α*millsRatio (α*y))+
      S*(-1+y^2-α*y*millsRatio (α*y))+C*y*millsRatio (α*y)+D*shapeScore α y=k) :
    M=0 ∧ S=0 ∧ C=0 ∧ D=0

```

**SkewStudentNormalInformation.lean**

```lean
theorem scoreMoments {p : N} (hp : p∈directDomain) (ha : p 2≠0) :
    ScoreMoments (law p) (score p) (information p)

```

### Updated row ledger

The full 40-row ledger from the preceding continuation remains in
force. The fifteen SSTD rows marked closed there are unchanged.
Here are all twenty-five remaining rows, explicitly distinguishing
the new partial results from estimator closure.

| Family | Regime | Point (atlas limit) | Status |
|---|---|---|---|
| ged | all free | unif [atlas limit 2] | Open — fixed-endpoint local experiment |
| ged | mean | unif [atlas limit 2] | Open — fixed-endpoint local experiment |
| ged | mean+sd | unif [atlas limit 2] | Open — held normalization and finite witness |
| ged | sd | unif [atlas limit 2] | Open — fixed-endpoint local experiment |
| sged | all free | unif [atlas limit 25] | Open — fixed-endpoint local experiment |
| sged | all free | right translated half-GED [atlas limit 26] | Open — crossing experiment and held chart; argmax outstanding |
| sged | all free | left translated half-GED [atlas limit 27] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean | unif [atlas limit 1] | Open — fixed-endpoint local experiment |
| sged | mean | right translated half-family [atlas limit 2] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean | left translated half-family [atlas limit 3] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+nu | right translated half-family [atlas limit 14] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+nu | left translated half-family [atlas limit 15] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+nu+sd | right translated half-family [atlas limit 22] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+nu+sd | left translated half-family [atlas limit 23] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+sd | right translated half-family [atlas limit 12] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+sd | left translated half-family [atlas limit 13] | Open — crossing experiment and held chart; argmax outstanding |
| sged | mean+xi | unif [atlas limit 17] | Open — fixed-endpoint local experiment |
| sged | nu | right translated half-family [atlas limit 7] | Open — crossing experiment and held chart; argmax outstanding |
| sged | nu | left translated half-family [atlas limit 8] | Open — crossing experiment and held chart; argmax outstanding |
| sged | nu+sd | right translated half-family [atlas limit 19] | Open — crossing experiment and held chart; argmax outstanding |
| sged | nu+sd | left translated half-family [atlas limit 20] | Open — crossing experiment and held chart; argmax outstanding |
| sged | sd | right translated half-family [atlas limit 5] | Open — crossing experiment and held chart; argmax outstanding |
| sged | sd | left translated half-family [atlas limit 6] | Open — crossing experiment and held chart; argmax outstanding |
| sged | xi | unif [atlas limit 10] | Open — fixed-endpoint local experiment |
| st | all free | sn [atlas limit 1] | Open — score/information, nonsymmetric stratum only |

**Tally:** 15/40 closed; 25/40 open with new intermediate theorems.
Delegated supplementary SSTD half-law rows 77–81, 83–87 and 89–92
remain partial from TASK-675; they were not advanced in this round.
Rows 82, 88, 93 are t2 rows already covered by the previous TASK-678
t2 work, not additional half-law targets. The half-law proof above
is specifically for the GED kernel and is not silently transferred
to the Student or normal kernels.

### Validation of this continuation

All new modules were checked individually through
`timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1
/usr/bin/time -v /home/jonas/.elan/bin/lake env lean <file>`,
one Lean command at a time, from dev/lean.

| Check | Wall time (s) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| GedUniformExperiment | 6.04 | 2173556 | 0 |
| GedUniformHeldMoments | 4.64 | 2106948 | 0 |
| SgedHalfFaceExperiment | 4.87 | 1917148 | 0 |
| SgedHalfHeldChart | 2.43 | 1874048 | 0 |
| SkewStudentNormalCDF | 3.88 | 1956868 | 0 |
| SkewStudentNormalInformation | 4.99 | 1967996 | 0 |
| Final aggregate lake build Asymptotics | 11.23 | 1656140 | 0 |

Final aggregate: **Build completed successfully (10,494 jobs).**
Only the six new modules were temporarily imported. The root was
restored and git diff --exit-code on Asymptotics.lean returned zero.
All six modules are under 1500 lines (518, 124, 544, 107, 456, 281).
No commits, board or coverage edits were made. The report records
partial mathematical evidence rather than claiming that a successful
build proves the remaining estimator limits.
