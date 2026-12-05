# TASK-679 — remaining singular, face and growing-population rows

2026-12-05 · `codex/asymp-sing2` · working copy, no commit

## Scope and result

The 31 requested rows were examined against the actual fitting masks and the
existing Lean library. This is **not a complete solution of TASK-679**.
The two incompatible rows are established, one purported face is corrected to
an ordinary regular interior and has a complete MLE theorem, and three
binomial-face rows have a law-coordinate rate (including a complete binary
quotient limit). The other rows remain open; the new local identities and
consistency results are not promoted to MLE limits. In particular, the
unit-upper-shape generalized-beta theorem must not be used as an all-free-shape
theorem on the held-scale slice.

No changes to the coverage CSV, existing existence modules, or fitting code.
All new Lean declarations are in job-specific namespaces. The exact theorem
statements, validation output summary and row-by-row ledger are below.

## Incompatible and corrected regular rows

### GEV — held minimum half tie

`Sing2Incompatible.gev_no_held_contact` proves that under any observation
law dominated by Lebesgue measure, every observation avoids a specified held
location almost surely, simultaneously over a countable sequence. The
half-contact likelihood trace in `Shape2GEV.held_minimum_half_classification`
requires positive contact multiplicity for any nonempty sample. It is
therefore impossible under a dominated truth. The collapsing scale path's
finite sample value is not itself a proper density experiment; allowing an
atom at the held minimum would change the experiment. No Fisher information
or rate at this trace is asserted. No envelope is needed for the
incompatibility argument.

### NIG — held beta and mu, oriented Lévy

The given path has delta tending to zero, alpha delta-squared tending to
positive h, and alpha minus absolute beta tending to zero.
`Sing2Incompatible.held_tilt_no_levy` rules this out for any fixed finite beta:
alpha would tend to absolute beta, forcing the product to zero.
Location and orientation do not affect the contradiction. The path and
`NIGFaces.igDensity` are the existing atlas representation; this is not an
exclusion of the unrestricted Lévy distribution, and no envelope or information
is required in this held slice.

### LST — mu held, df=1

**Correction:** the fitter's lower bound df >= 1 applies when *both* location
and df are free. The dossier explicitly exempts held location, whose
positive-df region includes values below one. Thus Cauchy truth has regular
root-n bivariate Gaussian errors in (sigma,df), not a Chernoff projection.
`LstCauchyHeldMu.mle_limit` specializes the existing
`StudentHeldRows.lst_hold_mu` theorem to df=1. The escape at df -> infinity is
normal; df -> zero is controlled by `StudentSmallDf.small_df_exclusion`
using the log-normalizer tending to minus infinity and the integrable
spike max(0,-log|x-mu|). Scale nuisance exclusion and compact separation
are in `StudentSmallDf.excludes_outside_ball`; composition yields
`excludes_fixed_location`. The local route is the positive-df Student
likelihood with reparametrization (log scale, inverse df). The submatrix of
the transformed information in the theorem is in the reported coordinates
sigma and df, and is positive definite. No artificial fit restriction is
imposed. This is a complete corrected limit and consistency theorem.

## Face and discrete targets

### Expweibull — inverse-Weibull

`ExpWeibullInverseFace` (file `ExpWeibullInverseSeam.lean`) already defines the
chart (k,m,t) with t=1/log(exponent), k=shape*log(exponent), m=log(effective
scale). It has a C² pointwise extension, exact physical coverage for the
exponent>1 branch, normalized densities, centered score moments and positive
definite 3x3 information. Writing z=k(y-m), the existing face score is
(1/k+(exp(-z)-1)(y-m), k(1-exp(-z)), z+(exp(-z)-1)z²/2).
The predicted cone is t>=0 in this chart. The competition is not confined just
by that chart: power, concentration, and small/large shape traces of the
original exponential-Weibull model must be excluded. Existing
`ExpWeibullInverseGap` and `ExpWeibullConsistency` use a *finite interior*
truth; they do not establish confinement at the inverse-Weibull law. The
pointwise smooth extension is also insufficient for the joint Hessian
expansion `FaceHessianCommon.joint_expansions`. In particular
u=exp(-exp(t z)/t) approaches one far down the left tail at any positive
t, so it is not enough to bound the analytic log quotient on a common compact
subinterval away from -1. A useful alternative is truncating the Gumbel left
tail and using the flat exp(-1/t) correction on local sample-size dependent
windows, but this also needs localization before replacing the likelihood
by the seam expansion. Neither that localization nor the uniform Hessian
bound is delivered. No new theorem for this row; existing local score
information is fully available, not the MLE projection.

### NIG — translated or reflected inverse Gaussian

In coordinates h=alpha delta², t=alpha-|beta|, physical location, and
inverse alpha (or delta²), the IG face has h,t>0 and a one-sided fourth
coordinate at zero. `NIGFaces.regular_ig_face` proves the pointwise
side-density trace. `NIGTraceCompactification`, `NIGDistinctEscape` and
`NIGFaceSeparation` distinguish the normal, Cauchy, skew-Cauchy, contact and
IG traces from a finite NIG truth with block bounds. They are not a
confinement theorem at the supported-on-one-side IG truth; in particular
both orientation and moving threshold must be accounted for. The IG density
decays exponentially in reciprocal distance at its finite endpoint, so a
finite-information face is plausible, but the derivative in delta² and
domination uniformly across the moving threshold have not been established.
A Chernoff projection requires the fourth score, its cross-information with
the three nuisance scores, and uniform local expansion. The existing
`NIGRegular` information assumes a strictly interior NIG parameter. No
new MLE theorem. Proposed LR half-chi-square mixture remains a prediction.

### Hyper — binomial large-population face (all free, k held, m held)

The finite support of a nondegenerate binomial truth enables a new route
that does not require integer-domain convexity or uniform analytic
derivatives. In `FiniteSupportCompetitiveRate.squareRoot_bound`, p denotes
truth cell probabilities on a finite support F, q competitor probabilities
and f empirical cell frequencies. The competitor may leak mass outside F.
From likelihood competition, log(q/p) <= 2(sqrt(q/p)-1), and
2ab <= a²/2+2b², the theorem shows

$$\sum_{i\in F}(\sqrt{q_i}-\sqrt{p_i})^2
\le 4\sum_{i\in F}(f_i-p_i)^2/p_i.$$

This bounds every cell error even against arbitrary alternative laws.
`empirical_cell_tight` supplies the individual frequency CLTs;
`finite_tight` takes the union bound without independence between cells;
`mle_cell_tight` proves the needed competitive event from actual product
maximization and eventual full support occupancy; and
`binomial_cell_tight` instantiates it at every interior probability
binomial truth. Hence all three fitted closures containing the binomial
truth have root-n bounded error in each cell in its support, a partial
law-coordinate rate. The conclusion assumes the closure includes truth
as a comparison law, not that a sequence of finite integer fits attains
the supremum. The estimate need not maximize an interpolated continuous
urn family. No coefficient rate or joint coefficient distribution is
asserted by that theorem.

A second result, `HyperBinaryFaceLimit.binary_mle_limit`, gives the full
binary-subcase probability quotient Gaussian limit and consistency, on
the actual integer urn domain or any enlargement that allows one of the
two one-draw orientations. For n observations in {0,1}, an urn of population
n and marked count number of ones (or the swapped orientation) realizes
the saturated Bernoulli law with the empirical success probability.
Every maximizing law must be that law; none can profit by leakage.
This exact likelihood comparison means the result covers the binary
large-population truth even if its probability is irrational and
finite-sample integer urns do not represent truth. Probability information
is 1/[p(1-p)] for interior p; the finite population and other label
are not identifiable. This subcase is not evidence of a universal
projected Gaussian in inverse population for the whole row.

For d>=2, `HyperLargePopulationChart.odds_actual` recovers exact
normalized adjacent odds
(p-j*t)/(1-p-(d-j-1)*t), t=1/N, p=K/N, with the known draw combinatorial
factor (d-j)/(j+1). The derivative in direction (u,v) at t=0 is
[u+(p(d-1)-j)v]/(1-p)^2. `odds_rank` proves the first two rows
injective, establishing local algebraic rank but not normalized
information. The remaining work is to recover the fixed draw count (or
the swapped quotient) uniformly from near-binomial finite and limiting
laws, transfer the cell rate through the inverse chart, prove a local
expansion/information identity in the actual mesh, and establish
scaled mesh approximation for the joint local argmax. A fixed draw count
integer and a positive p in the interior do not by themselves justify
ignoring the all-free margin-swap alias. Existing `HypergeometricCells3`
finite-truth recovery theorems are in the reverse direction.
All three rows are marked rate, not lean.

### Hyper — jointly growing Poisson corner

`HyperLargePopulationChart.poissonStep_actual` derives the exact recurrence
in coordinates m=Kd/(N-K-d+1), u=1/K, v=1/d, assuming positive overlapping
cells and K+d<=N. The normalized adjacent ratio is
m(1-ju)(1-jv)/(1+j m u v). Its first derivative at the simultaneous apex
is z-j*m*(u+v), with separate reciprocal margins invisible at first order.
This checks a negative-dispersion combined direction, not three
independently regular coefficients. It is not an information identity:
normalization and uniform tail control remain. The finite-support
inequality above does not apply at positive Poisson mean. Existing
growing-size product local machinery permits nonconvex domains but needs
both a local lower expansion and consistency; the all-free hyper Poisson
corner still lacks those and the joint mesh/argmax theorem. No MLE rate.

### Nhyper — shifted negative-binomial large-population face (all free, r held)

With stopping count r and offset y (total count minus r), p=m/N,
t=1/m, the normalized adjacent odds are
(1-p-p*y*t)/(1-p*(r+y)*t). `stoppedOdds_actual` derives this from
`NegHypergeometricCells.adjacent_mass_ratio`. At t=0, the derivative
in direction (u,v) is -u+p*((1-p)*r-p*y)*v. `stoppedOdds_rank` shows
the first two rows have injective derivative for p>0. This is compatible
with root-n chart (p,t), rather than proving the information matrix:
the truth has an infinite negative-binomial tail. Existing
`NegHypergeometricCells2` gives finite population recovery and leakage
bounds, not the uniform exclusion at this face. In the all-free case
one needs r recovery from lower occupied cells in addition to the
unbounded upper support and margin growth; in held-r only the latter
mesh and tail localization remain. Neither root-n local maximum nor
projection established.

## Singular targets

### Bhatt — four normal-member rows

`BhattNormalConsistency.held_consistent` packages actual global consistency
for every held mask at a=0. Unlike the old interior rank theorem,
`BhattLimit.full_domain_excludes_vector` already includes normal truth:
width and Gaussian scale cannot collapse together competitively,
large widths/scales and escaping location are excluded by
`BhattConfine`, and `BhattSeparation.compact_separation` rules out all
different finite parameters, including uniform-scale traces. Those bounds
restrict by the isometric held chart. The all-free consistency theorem
already exists as `BhattLimit.consistent_mle`; the new theorem also
takes the identity embedding. No assumption of local quadratic drift.

At width zero, physical width derivative vanishes; normal mean/scale
scores are the usual ones in (mu,sigma). The effective variance is
sigma²+a²/3 and fourth cumulant -2a⁴/15. If sigma is free, centered
scale removes the quadratic width component, leaving the candidate
a⁴ tangent, n^(1/8). If sigma is held, the candidate a² score is
H2((x-mu)/sigma)/(6 sigma²), giving n^(1/4). The normal information
in the nonzero mean and scale directions is diag(1/sigma²,2/sigma²);
width row is zero in reported coordinates. These are analytic
diagnostics, not proved new score-moment identities. The density average
over [-1,1] in `BhattEnvelopes.fitDensity_average` is the appropriate
way around the disappearing CDF interval in `BhattLocal`. A dominated
even-power Taylor remainder for the *log* of that average (through
order eight when sigma free), and the resulting joint empirical local
expansion and argmax, remain unproved. Consistency alone does not
give any of these four rates, so the rows remain open.

### Bnbinom — equal size and beta (two rows)

Ordered truth/fit consistency includes equality in `BNBinomOrdered.consistent`.
Its escape exclusion uses the first four cells to reconstruct the
ordered parameters; finite likelihood integrability uses the harmonic
tail envelope. The label-swap quotient t=(size-beta)²/4 enters each
adjacent normalized ratio linearly; `BNBinomSingularRank` (from TASK-674)
proves three ratios' derivative is injective at the diagonal. With alpha
held restrict to the two remaining directions. Hence one expects a
squared-contrast half-space and n^(1/4) label separation, not a signed
limit without a convention. Normalized mass differentiability in t
across zero does not follow from those ratio derivatives alone:
the zero-cell Gamma normalizer and its derivatives, uniform harmonic
bounds in t rather than in the labelled contrast, and the information
identity/mean drift still need proof. `BNBinomSeamLocal` treats the
negative-binomial face, not the finite equal-label seam. No new rate or
limit at equal labels.

### Bnbinom — Poisson

`BNBinomPoissonCorner` now supplies the exact recurrence in m=rb/(a+r+b),
u=1/r, v=1/b:
m(1+ju)(1+jv)/(1+j m u v).
The derivative is z+j*m*(u+v); the first two cells detect z and u+v,
not the split. Thus the combined overdispersion prediction is justified
at the adjacent-ratio level and m is the exact zero-cell ratio, not
the finite population mean. For positive mean, a uniform tail envelope,
normalizing mass expansion, accessible local cone, and consistency
distinguishing the Poisson trace from NB or escaping atoms remain.
No rate. At zero mean the existing `BinomialPoissonAtoms.poisson_zero_atom`
with `SingularDiscreteDesign.atom_parameter_argmax` gives the atom
experiment on any closure containing the atom; not a positive-mean
limit and not an assertion that finite estimates exist.

### EMG — normal

The mean/variance matched chart (mu+1/lambda, sigma²+1/lambda²,
lambda^-3) has candidate cubic skew direction given by the third
cumulant 2/lambda³. It would have normal Hermite H3 information
orthogonal to H1 and H2; the direct mu and sigma corrections have
different rates. `EMGRegular` has pointwise normal and shifted
exponential traces, peak and pair-collapse envelopes, and block Wald
for finite interior truth. `EMGLocal` gives regular local results,
not a Taylor remainder uniform through lambda=infinity. The normal
trace at the truth is not a strict gap. To close: adapt block Wald
to normal truth excluding shifted exponential and remote/collapsing
paths, then prove the cubic chart's uniform local remainder under
normal law (the exponentially tilted normal convolution has nonuniform
tail behavior). No MLE rate verified.

### Huber — normal and Laplace

For the normal end c=epsilon -> infinity, the positive-tail difference
between quadratic normal loss and Huber loss is (z-c)²/2. A new exact
calculation in `HuberNormalTailWindow.tail_scaling` shows the squared
log perturbation, apart from the factor 1/4 and the Gaussian density
constant, integrates to
exp(-c²/2)/c⁵ times the integral of u⁴ exp(-u-u²/(2c²)) over u>0.
`tail_bounds` bounds that last integral uniformly by 24 above and
the positive c=1 integral below. This verifies the stated Gaussian-tail
scale for the **unnormalized log perturbation**. It does not assert
Hellinger equivalence for the normalized densities or the optimizing
cutoff rate. The normalizer correction, nuisance projection and a
moving-tail empirical argmax need a separate proof.

At Laplace, effective scale b=sigma/epsilon and a=epsilon² give a
central-window bump of height O(a), width O(a). The previous
`HuberLaplaceWindow.weighted_window_bounds` proves squared bump size
of order a³. The n^-1/3 window width and n^-1/6 cutoff are candidate
rates, not an ordinary fixed-score limit. Both ends use
`HuberClosure` (shape compactification c/(1+c), uniform exponential
envelope over compact nuisance parameters). Its separation, density
comparison and nuisance exclusions assume a finite interior truth; need
the versions where one endpoint itself is truth. Then the triangular
moving-window process, drift and optimizer localization have to be
derived. Location/scale score information at the normal or Laplace
law is ordinary; a fixed ordinary shape information matrix does not
describe these windows. Both MLE rows open.

### NIG — normal apex (three rows)

The existing `NIGNormalConeChart` moment coordinates A=beta/(alpha
sqrt(delta gamma)), B=gamma/(delta alpha²) have
A²+B=1/(delta gamma); B>0 and the all-free shape triangle must be
rescaled jointly. Skew and fourth-cumulant contributions, after
centering and standardizing, have distinct Hermite orders. It is
not correct to transfer all-free rates to held original beta or
mu by a principal submatrix, because original holds constrain
the chart nonlinearly.

`NIGHeldNormalCompatibility.held_normal_center` proves that with finite held
beta and mu, convergence of variance and center and B->0 implies
center=mu+beta*variance. Thus an arbitrary normal truth with mismatched
mean is not compatible with this hold; the coverage point is only
the compatible curve. `held_mu_shape_ratio` proves
A/(A²+B) -> (center-mu)/sqrt(variance) for a fixed location. This is
stronger than a formal tangent guess and rules out treating A and B
as independently free here. It still assumes convergence of those
moment coordinates, not MLE consistency.

The all-free, held-location, and held-tilt/location experiments all
lack uniform confinement at the normal truth (other traces include
both IG orientations, Cauchy, skew-Cauchy and atom-contact collapses);
the existing pair-block separation for interior truth does not
establish it. Uniform Bessel expansion through the normal apex,
joint local information, feasible scaled cones and argmax transfer
are unproved. No MLE rate or LR mixture verified.

### Genbeta — held scale, unit upper shape

At q=1 there is an exact product ridge in p and power a. With scale
b held, Y=-log(X/b) is exponential with rate r=pa. For q **held at one**,
new `GenBetaUnitShapeLimit.quotient_limit` extends the exact
`GenBetaSingularRidge.held_rate_argmax` and oracle Gaussian limit
to arbitrary measurable sequences that maximize with probability
tending to one. The quotient is consistent, root-n Gaussian
variance r². The rank-one information within the two-label ridge
model is (a,p)(a,p)^T/r². No individual p or a rate exists there.
There is no separate escape gap along the exact aliases.

But the requested scale-only hold permits q to vary, and information
at one chosen ridge point has an additional q direction;
`GenBetaPowerLocal` differentiates on the positive domain and
proves rank off the ridge. The q-score depends on the unidentified
ridge power, so a single nonsingular local information block
will not handle maximization over the entire ridge. The correct
experiment needs a supremum over those score directions with
uniform control as ridge power tends to zero or infinity; neither
a shape2=1 restricted fit nor its product limit proves the requested
scale-only row. Remains open.

### Genbeta — lgamma (scale and scale+shape2)

The exact log transform Y=-log(X/b) and
`GenBetaGammaFaceChart.log_shape_factor` show the linear power term
is absorbed into effective rate r+(q-1)a/2 and the leading residual
is even in a. For q != 1 this suggests an a² one-sided tangent
with n^(1/4) a, after nuisance rate (and q if free) projection.
At q=1 the correction vanishes *exactly*, so the restricted
q=1 subcase of scale+shape2 is the preceding exponential quotient,
not a fourth-root result. The two rows as a whole remain open.
The gamma normalizer expansion needs uniform dominance in transformed
data near zero and infinity; large-power moving truncated-power
escape, constant-data collapse and the exact ridge complicate
confined charts. No finite positive information matrix in the
original diverging p coordinate is claimed; the face information
in the effective gamma-rate/shape and a² coordinates remains
unproved. The previous analytic identity does not yield the
joint MLE law.

### GB2 and Feller-Pareto with min held — lognormal cusp

Log transform (subtract held threshold first for Feller-Pareto)
reduces to scaled logit-beta, as in `GB2LogLaw` and the existence
library. Both beta shapes going to infinity allow vanishing skew
in the symmetric path; excess kurtosis is positive at order inverse
shape, while nonsymmetric paths have larger first-order skew.
Hermite H1/H2/H3/H4 score directions are plausible in moment chart,
not a proved nonsingular information matrix on the accessible cusp.
Other traces: transformed gamma, inverse transformed gamma,
power/Pareto and double Pareto, large power/scale concentration.
`GB2PowerConfine` and gamma-face geometry provide bounds for
particular regimes; not full separation at lognormal truth.
The common cusp needs uniform two-shape expansion and closed
scaled cone identification; then the held-threshold transfer is
an exact data transformation. No new statistical theorem for
these rows.

### Tukey lambda — all free and mu held uniform

The previous alias theorem Q1=2 Q2 identifies the duplicated uniform
data law with scales in ratio 2. However free lambda fit is capped
at 1, including when mu held (holding mu removes the lower bound,
not the upper bound). Lambda=2 is not a second fitted label in
these rows. The fitting experiment should target the lambda=1
representation, even if truth was generated in the other labeling.
The prior exact uniform held-scale and held-shape limits do not
cover a free scale and shape. Endpoint preserving shape directions
can have ordinary score while location/width at uniform edges have
extreme-spacing rates; mixed-rate optimization with the shape cap
is needed. Existing `TukeyLambdaConfine` and `TukeyLambdaHeldMuConfine`
assume regular whole-line truth and do not solve the mixed endpoint
problem at uniform. Competing support changes and small/large
shape/scale escape bounds must be reworked. There is no ordinary
full Fisher information in reported endpoint-moving coordinates at
uniform truth. Neither row is closed.

## Principal new theorem statements

The following are copied from the new files. Supporting definitions and
proofs are in the named modules.

### Sing2Incompatible.lean

```lean
theorem held_tilt_no_levy (u : ℕ → UnivariateML.NIG2Escape.Param) (b h : ℝ)
    (hh : 0 < h) (hb : ∀ n, (u n).2.1 = b)
    (hd : Tendsto (fun n ↦ (u n).2.2.1) atTop (𝓝 0))
    (hs : Tendsto (fun n ↦ (u n).1*(u n).2.2.1^2) atTop (𝓝 h))
    (hr : Tendsto (fun n ↦ (u n).1-|(u n).2.1|) atTop (𝓝 0)) : False
```

```lean
theorem gev_no_held_contact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (hv : ν ≪ volume) (s : IIDSample P ν) (m : ℝ) :
    ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ≠ m
```

### LstCauchyHeldMu.lean

```lean
theorem mle_limit {p : V} (hp : p ∈ lstPositiveDomain) (_hdf : p 2 = 1)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 0) (twoFree 0))
```

### BhattNormalConsistency.lean

```lean
theorem held_consistent {k : ℕ} {p : V} (hp : p ∈ vectorDomain) (_ha : p 0=0)
    (s : IIDSample P (law (physical p))) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability s
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z))
      (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' vectorDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p)
```

### GenBetaUnitShapeLimit.lean

```lean
theorem quotient_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability s (L b) UnivariateML.Beta.domain m) :
    Consistent P (productEstimate m).estimate r ∧
    TendstoInDistribution (rootNError (productEstimate m).estimate r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (r^2).toNNReal)
```

### BNBinomPoissonCorner.lean

```lean
theorem step_actual {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) (j : ℕ) :
    BNBinomOrdered.step (r,a,b) j =
      step (r*b/(a+r+b)) r⁻¹ b⁻¹ j
```

```lean
theorem step_direction (m z u v : ℝ) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ step (m+h*z) (h*u) (h*v) j)
      (z+(j:ℝ)*m*(u+v)) 0
```

```lean
theorem step_rank {m z u v : ℝ} (hm : 0<m)
    (h0 : z+0*m*(u+v)=0) (h1 : z+1*m*(u+v)=0) :
    z=0 ∧ u+v=0
```

### HyperLargePopulationChart.lean

```lean
theorem odds_actual {K N d j : ℕ} (hN : K+d≤N) (hj : j<d) (hK : j<K) :
    UnivariateML.Hypergeometric.mass K N d (j+1) /
      UnivariateML.Hypergeometric.mass K N d j =
      ((d:ℝ)-j)/((j:ℝ)+1) * odds d j ((K:ℝ)/N) (N:ℝ)⁻¹
```

```lean
theorem odds_direction (d j : ℕ) {p : ℝ} (hp : p<1) (u v : ℝ) :
    HasDerivAt (fun h : ℝ ↦ odds d j (p+h*u) (h*v))
      ( (u+(p*(d-1)-j)*v)/(1-p)^2 ) 0
```

```lean
theorem odds_rank {d : ℕ} {p u v : ℝ} (hp : p<1)
    (h0 : (u+(p*(d-1)-0)*v)/(1-p)^2=0)
    (h1 : (u+(p*(d-1)-1)*v)/(1-p)^2=0) :
    u=0 ∧ v=0
```

```lean
theorem stoppedOdds_actual {r m n y : ℕ} (hr : 0<r) (hm : r≤m) (hy : y<n) :
    UnivariateML.NegHypergeometric.mass r m n (y+1) / UnivariateML.NegHypergeometric.mass r m n y =
      ((r:ℝ)+y)/((y:ℝ)+1) * stoppedOdds r y ((m:ℝ)/(m+n)) (m:ℝ)⁻¹
```

```lean
theorem stoppedOdds_direction (r y : ℕ) (p u v : ℝ) :
    HasDerivAt (fun h : ℝ ↦ stoppedOdds r y (p+h*u) (h*v))
      (-u+p*((1-p)*r-p*y)*v) 0
```

```lean
theorem stoppedOdds_rank {r : ℕ} {p u v : ℝ} (hp : 0<p)
    (h0 : -u+p*((1-p)*r-p*0)*v=0)
    (h1 : -u+p*((1-p)*r-p*1)*v=0) :
    u=0 ∧ v=0
```

```lean
theorem poissonStep_actual {K N d j : ℕ} (hN : K+d≤N) (hj : j<d) (hK : j<K) :
    ((j:ℝ)+1)*(UnivariateML.Hypergeometric.mass K N d (j+1) /
      UnivariateML.Hypergeometric.mass K N d j) =
      poissonStep ((K:ℝ)*d/((N:ℝ)-K-d+1)) (K:ℝ)⁻¹ (d:ℝ)⁻¹ j
```

```lean
theorem poissonStep_direction (m z u v : ℝ) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ poissonStep (m+h*z) (h*u) (h*v) j)
      (z-(j:ℝ)*m*(u+v)) 0
```

### FiniteSupportCompetitiveRate.lean

```lean
theorem squareRoot_bound {ι : Type*} (F : Finset ι) (p q f : ι→ℝ)
    (hp : ∀ i∈F, 0<p i) (hq : ∀ i∈F, 0<q i)
    (hf : ∀ i∈F, 0≤f i) (hp1 : ∑ i∈F,p i=1)
    (hq1 : ∑ i∈F,q i≤1)
    (hfit : 0≤∑ i∈F,f i*log (q i/p i)) :
    ∑ i∈F,(sqrt (q i)-sqrt (p i))^2 ≤
      4*(∑ i∈F,(f i-p i)^2/p i)
```

```lean
theorem empirical_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (k : ℕ) :
    BoundedInProbability P (rootNError (empiricalMean s (fun x ↦ if x=k then (1:ℝ) else 0))
      (ν.real {k}))
```

```lean
theorem mle_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℕ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (F : Finset ℕ)
    (hp : ∀ i∈F,0<ν.real {i}) (hp1 : ∑ i∈F,ν.real {i}=1)
    (D : Set (ProbabilityMeasure ℕ)) (ht : (⟨ν,inferInstance⟩ : ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0))
    {k : ℕ} (hk : k∈F) :
    BoundedInProbability P (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k}) (ν.real {k}))
```

```lean
theorem binomial_cell_tight {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (d : ℕ) (p : I) (hp : (p:ℝ)∈Set.Ioo 0 1)
    (s : IIDSample P (binomial d p)) (D : Set (ProbabilityMeasure ℕ))
    (ht : (⟨binomial d p,inferInstance⟩:ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0))
    {k : ℕ} (hk : k≤d) :
    BoundedInProbability P (rootNError (fun n w ↦ (fit n w:Measure ℕ).real {k})
      ((binomial d p).real {k}))
```

### HyperBinaryFaceLimit.lean

```lean
theorem binary_argmax {n : ℕ} (hn : 0<n) (x : Fin n→ℕ)
    (hx : ∀ i, x i=0∨x i=1) (D : Set (ProbabilityMeasure ℕ))
    (hD : (∀ N (hN : 0<N) (K : Fin (N+1)), law N K ⟨1,by omega⟩∈D) ∨
      (∀ N (hN : 0<N) (K : Fin (N+1)), law N ⟨1,by omega⟩ K∈D))
    (q : ProbabilityMeasure ℕ) (hq : IsMaxOn (Lattice.massLikelihood x) D q) :
    (q : Measure ℕ).real {1} = (∑ i : Fin n, (x i:ℝ))/(n:ℝ)
```

```lean
theorem binary_mle_limit (p : I)
    (s : IIDSample P (Lattice.pairLaw (0:ℕ) 1 p : Measure ℕ))
    (D : Set (ProbabilityMeasure ℕ))
    (hD : (∀ N (hN : 0<N) (K : Fin (N+1)), law N K ⟨1,by omega⟩∈D) ∨
      (∀ N (hN : 0<N) (K : Fin (N+1)), law N ⟨1,by omega⟩ K∈D))
    (fit : ℕ → Ω → ProbabilityMeasure ℕ) (m : EstimatorSequence Ω ℝ)
    (hm : ∀ n w, m.estimate n w = (fit n w : Measure ℕ).real {1})
    (hfit : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
       (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (p:ℝ) ∧
    TendstoInDistribution (rootNError m.estimate (p:ℝ)) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal)
```

### NIGHeldNormalCompatibility.lean

```lean
theorem held_normal_center {α δ γ : ℕ → ℝ} {β μ c v : ℝ}
    (ha : ∀ n, 0<α n) (hd : ∀ n, 0<δ n) (hg : ∀ n, 0<γ n)
    (h : ∀ n, (α n)^2=β^2+(γ n)^2)
    (hv : Tendsto (fun n ↦ variance (α n) (δ n) (γ n)) atTop (𝓝 v))
    (hc : Tendsto (fun n ↦ center β (δ n) (γ n) μ) atTop (𝓝 c))
    (hB : Tendsto (fun n ↦ B (α n) (δ n) (γ n)) atTop (𝓝 0)) :
    c = μ+β*v
```

```lean
theorem held_mu_shape_ratio {α β δ γ : ℕ → ℝ} {μ c v : ℝ}
    (ha : ∀ n, 0<α n) (hd : ∀ n, 0<δ n) (hg : ∀ n, 0<γ n)
    (h : ∀ n, (α n)^2=(β n)^2+(γ n)^2) (hv0 : 0<v)
    (hv : Tendsto (fun n ↦ variance (α n) (δ n) (γ n)) atTop (𝓝 v))
    (hc : Tendsto (fun n ↦ center (β n) (δ n) (γ n) μ) atTop (𝓝 c)) :
    Tendsto (fun n ↦ A (α n) (β n) (δ n) (γ n) /
      ((A (α n) (β n) (δ n) (γ n))^2+B (α n) (δ n) (γ n))) atTop
      (𝓝 ((c-μ)/sqrt v))
```

### HuberNormalTailWindow.lean

```lean
theorem profile_one_integral_pos : 0<∫ u in Ioi (0:ℝ),profile 1 u
```

```lean
theorem tail_scaling {c : ℝ} (hc : 0<c) :
    (∫ t in Ioi (0:ℝ), tail c t) =
      exp (-c^2/2)/c^5*(∫ u in Ioi (0:ℝ),profile c u)
```

```lean
theorem tail_bounds {c : ℝ} (hc : 1≤c) :
    (∫ u in Ioi (0:ℝ),profile 1 u)*exp (-c^2/2)/c^5 ≤
      (∫ t in Ioi (0:ℝ),tail c t) ∧
    (∫ t in Ioi (0:ℝ),tail c t) ≤
      24*exp (-c^2/2)/c^5
```

## Individual validation

Every new module passed the requested single-file Lean command with
`LEAN_NUM_THREADS=1` and the CPU slot wrapper. The table reports the last
successful run per module (wall time and peak RSS from GNU time), including
wrapper overhead. Different modules were checked sequentially.

| Module | Wall time (m:ss) | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| BNBinomPoissonCorner | 0:03.89 | 1818424 | 0 |
| BhattNormalConsistency | 0:03.14 | 1797828 | 0 |
| FiniteSupportCompetitiveRate | 0:06.57 | 1845536 | 0 |
| GenBetaUnitShapeLimit | 0:03.25 | 2071896 | 0 |
| HuberNormalTailWindow | 0:02.90 | 1839840 | 0 |
| HyperBinaryFaceLimit | 0:02.93 | 1824208 | 0 |
| HyperLargePopulationChart | 0:06.02 | 1865204 | 0 |
| LstCauchyHeldMu | 0:03.36 | 1785332 | 0 |
| NIGHeldNormalCompatibility | 0:02.82 | 1808848 | 0 |
| Sing2Incompatible | 0:03.44 | 1778984 | 0 |

## Aggregate validation

With all ten new modules temporarily included in `Asymptotics.lean`,
the requested `lake build Asymptotics` completed successfully (10,450 jobs,
exit 0). GNU time: **5:47.54 wall**, 710.04 s user, 48.60 s system,
**2,007,512 KiB peak RSS** (per-process accounting, not the sum of concurrent
Lake children). New module build times were 1.1–3.9 s. Lean emitted style
warnings but no errors. The temporary imports were removed; the mandated
`git diff --exit-code dev/lean/Asymptotics.lean` returned zero.
A forbidden-placeholder scan of the new files returned no matches.
No Mathlib rebuild, C++/R/JS build, commit, push or board edit.

## Continuation: additional checked results

Seven further modules extend the first pass. They remove several specific consistency and feasibility gaps but do not establish the remaining full MLE limits. The ledger counts therefore do not increase. The statements below are copied from the new files (proof bodies omitted).

### Hypergeometric binomial face: recovered parameters and mesh

`Asymptotics.HyperFaceRecoveryChart`. The first three cells yield two normalized adjacent odds. The inverse map is rational and differentiable at (inverse population, marked fraction) = (0,p). This transports the existing root-n cell tightness to both physical chart coordinates for a fixed smaller margin d≥2; d=1 remains the previously proved binary law result. No Fisher projection limit is asserted.

```lean
theorem recovered_chart_rate {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {d : ℕ} (hd : 2≤d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) (D : Set (ProbabilityMeasure ℕ))
    (ht : (⟨binomial d p,inferInstance⟩:ProbabilityMeasure ℕ)∈D)
    (fit : ℕ→Ω→ProbabilityMeasure ℕ)
    (hm : Tendsto (fun n ↦ P {w | ¬ IsMaxOn
      (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) D (fit n w)}) atTop (𝓝 0)) :
    let z := fun n w ↦ cellOdds d ((fit n w:Measure ℕ).real {0},
      (fit n w:Measure ℕ).real {1},(fit n w:Measure ℕ).real {2})
    BoundedInProbability P (rootNError (fun n w ↦ invPopulation d (z n w).1 (z n w).2) 0) ∧
    BoundedInProbability P (rootNError (fun n w ↦ markedFraction d (z n w).1 (z n w).2) (p:ℝ))

theorem physical_recovery {K N d : ℕ} (hd : 2≤d) (hK : 2≤K)
    (hN : K+d≤N) :
    let z := cellOdds d (UnivariateML.Hypergeometric.mass K N d 0,
      UnivariateML.Hypergeometric.mass K N d 1,UnivariateML.Hypergeometric.mass K N d 2)
    invPopulation d z.1 z.2=(N:ℝ)⁻¹ ∧ markedFraction d z.1 z.2=(K:ℝ)/N

```

### Hypergeometric binomial face: exclusion of wrong margins

`Asymptotics.HyperBinomialMarginRecovery`. The next cell above the true support has a uniformly positive lower bound if both margins exceed d and cells 0,1,d are near the truth. Smaller margins or shifted support miss a positive true cell. Normalization turns leakage into a finite-support gap; the uniform finite-cell likelihood theorem excludes every wrong finite margin simultaneously, almost surely eventually. Other closure components still need separate exclusion.

```lean
theorem larger_margin_leakage {K N D d : ℕ} (hK : d<K) (hD : d<D)
    (hN : K+D≤N) :
    let M := UnivariateML.Hypergeometric.mass K N D
    M d*(M 1/M 0)/((d:ℝ)+1)^4 ≤ M (d+1)

theorem wrong_margin_gap (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ ε>0, ∀ N (K D : Fin (N+1)), min K.val D.val≠d →
      ∃ j≤d, ε≤|((HypergeometricCells.law N K D:ProbabilityMeasure ℕ):Measure ℕ).real {j}-
        (binomial d p).real {j}|

theorem wrong_margin_excluded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ N (K D : Fin (N+1)), min K.val D.val≠d →
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) (HypergeometricCells.law N K D) <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ)

```

### Hypergeometric binomial face: rational lattice correction

`Asymptotics.HyperRationalMesh`. At rational p=m/q and finite N,K, the scaled chart (u,v)=(sqrt(n)(K/N−p),sqrt(n)/N) satisfies q u=j v for an integer j. At v>0 these rays are discrete, not a filled halfplane. At v=0 the closed ray set includes the horizontal axis. Thus an unrestricted continuous halfplane Chernoff projection is not justified at rational p. A lattice-specific feasible-set convergence and argmax theorem, with separate irrational and held cases, remains necessary.

```lean
theorem raySet_closed (q : ℕ) : IsClosed (raySet q)

theorem raySet_not_convex {q : ℕ} (hq : 0<q) : ¬ Convex ℝ (raySet q)

```

### Poisson corners of beta-negative-binomial and hypergeometric

`Asymptotics.PoissonCornerCellConsistency`. This uses normalized masses and finite truncations of Poisson truth in the existing uniform separation theorem. Consequently every fixed cell of a competitive sequence is consistent. Ratios of positive cells recover the first normalized odds; nonnegative reciprocal labels cannot cancel, giving convergence of their sum to zero. The beta-negative-binomial specialization uses the actual normalized mass. Hyper uses a correctly charted normalized array (the chart hypotheses must be discharged for an unrestricted fit including zero cells and closure components). These are consistency results, not rate results. The infinite-support local remainder, information and joint limit remain open.

```lean
theorem bnbinom_finite_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→BNBinomOrdered.Parameter)
    (hdom : ∀ n w, fit n w∈BNBinomOrdered.domain)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,BNBinomOrdered.mass (fit n w) (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ (fit n w).1*(fit n w).2.2/
      ((fit n w).2.1+(fit n w).1+(fit n w).2.2)) (r:ℝ) ∧
    Consistent P (fun n w ↦ (fit n w).1⁻¹+(fit n w).2.2⁻¹) 0

theorem hyper_chart_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (r : ℝ≥0) (hr : 0<r)
    (s : IIDSample P (poissonMeasure r)) (fit : ℕ→Ω→ℕ→ℝ)
    (hnorm : ∀ n w, (∀ k,0≤fit n w k) ∧ HasSum (fit n w) 1)
    (hfit : Tendsto (fun n ↦ P {w | (∏ i∈Finset.range n,fit n w (s.obs i w)) <
      ∏ i∈Finset.range n,(poissonMeasure r).real {s.obs i w}}) atTop (𝓝 0))
    (m u v : ℕ→Ω→ℝ)
    (hchart : ∀ n w, 0<m n w ∧ u n w∈Icc 0 1 ∧ v n w∈Icc 0 1 ∧
      fit n w 1/fit n w 0=m n w ∧
      2*fit n w 2/fit n w 1=HyperLargePopulationChart.poissonStep (m n w) (u n w) (v n w) 1) :
    Consistent P m (r:ℝ) ∧ Consistent P (fun n w ↦ u n w+v n w) 0

```

### Huber normal and Laplace endpoints

`Asymptotics.HuberEndpointConsistency`. The compact shape closure uses chart coordinate 0 for the standardized Laplace and 1 for the normal endpoint. The normalized chart law is continuous and identifiable at each endpoint, including unknown location and scale. Uniform interval/absolute-moment bounds exclude collapsing or diverging scales and locations; on compact subsets a square-root likelihood-ratio separation gives positive uniform expected contrast. This proves global consistency for maximizers in probability in the closure, with no assumed localization. The two moving tail/window experiments and their coupling to the nuisance scores still lack uniform sample expansions and a limit law.

```lean
theorem endpoint_consistent {p : V} (hp : p∈chartDomain) (hface : p 2=0∨p 2=1)
    (sample : IIDSample P (chartLaw p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample chartLog chartDomain m) :
    Consistent P m.estimate p

```

### Tukey lambda uniform representations

`Asymptotics.TukeyUniformShapeScore`. For fixed physical endpoints m±h, the lambda=1 representation has score −1−(log u+log(1−u))/2. The integral of this score vanishes and its square is integrable with positive integral. This removes the interior-shape score calculation but not support endpoint consistency, the mixed-scale likelihood process, or competition with the lambda=2 representation. No global result for either regime.

```lean
theorem reported_fixed_endpoint_score {u h m : ℝ} (hu : u∈Ioo (0:ℝ) 1) (hh : 0<h) :
    HasDerivAt (fun l : ℝ ↦ interiorLogDensity l m (h*l) (m+h*(2*u-1)))
      (shapeScore u) 1

theorem score_centered : (∫ u in (0:ℝ)..1, shapeScore u)=0

theorem score_square_integrable : IntervalIntegrable (fun u ↦ (shapeScore u)^2) volume 0 1

theorem score_information_pos : 0<(∫ u in (0:ℝ)..1,(shapeScore u)^2)

```

### NIG normal triangle: exact inverse chart

`Asymptotics.NIGNormalChartInverse`. The moment chart is onto for arbitrary center, positive variance and A arbitrary, B positive. Held location and held tilt equations are sufficient as well as necessary, and the all-free scaled (A,A²+B) cone axis can be approached at fixed center and variance. This resolves local attainability, not the uniform Bessel density expansion, global localization, or joint Gaussian projection. No change in status for the three normal rows or the inverse-Gaussian face.

```lean
theorem moment_chart_onto (c v a b : ℝ) (hv : 0<v) (hb : 0<b) :
    ∃ α β δ γ μ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b

theorem held_location_chart_onto (c v a b μ : ℝ) (hv : 0<v) (hb : 0<b)
    (h : (c-μ)*(a^2+b)=sqrt v*a) :
    ∃ α β δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ NIGNormalConeChart.center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b

theorem doubly_held_chart_onto (c v a b β μ : ℝ) (hv : 0<v) (hb : 0<b)
    (hA : a=β*sqrt v*b) (hM : (c-μ)*(a^2+b)=sqrt v*a) :
    ∃ α δ γ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ NIGNormalConeChart.center β δ γ μ=c ∧
      A α β δ γ=a ∧ B α δ γ=b

theorem scaled_axis_accessible (c v a s : ℝ) (hv : 0<v) (hs : 0<s) :
    ∃ α β δ γ μ : ℝ, 0<α ∧ 0<δ ∧ 0<γ ∧ α^2=β^2+γ^2 ∧
      variance α δ γ=v ∧ center β δ γ μ=c ∧
      s*A α β δ γ=a ∧ s*((A α β δ γ)^2+B α δ γ)=(a^2+1)/s

```

### Continuation validation

All seven modules passed individually, sequentially, through `/tmp/umvl-cpu/run4` with `LEAN_NUM_THREADS=1`. GNU time final successful runs:

| Module | Wall seconds | Peak RSS (KiB) | Exit |
|---|---:|---:|---:|
| HyperFaceRecoveryChart | 04.74 | 2159552 | 0 |
| HyperRationalMesh | 02.83 | 2091836 | 0 |
| PoissonCornerCellConsistency | 05.54 | 1897920 | 0 |
| HuberEndpointConsistency | 08.87 | 1947892 | 0 |
| TukeyUniformShapeScore | 02.97 | 2145840 | 0 |
| NIGNormalChartInverse | 02.76 | 1844984 | 0 |
| HyperBinomialMarginRecovery | 05.92 | 2130556 | 0 |

Final aggregate: temporary imports for all seven modules, `lake build Asymptotics` through `run4`: **10,482 jobs, exit 0**, 35.06 s wall, 52.69 s user, 6.41 s system, 1,814,840 KiB peak RSS. Temporary root imports restored; `git diff --exit-code dev/lean/Asymptotics.lean` returned zero. No Mathlib rebuild or board/git writes.

## Coverage ledger

Status counts: 1 lean, 2 incompatible, 3 rate, 25 open. The three rate rows have a proved law-coordinate marginal rate; no claim about the complete reported-coordinate argmax. The unit-shape restricted theorem and the compatibility/local algebra results do not qualify as closed rows.

| family | regime | point | status | theorem |
|---|---|---|---|---|
| bhatt | all free | a=0 normal member | open | BhattNormalConsistency.held_consistent (consistency only) |
| bhatt | mu | a=0 normal member | open | BhattNormalConsistency.held_consistent (consistency only) |
| bhatt | mu+sigma | a=0 normal member | open | BhattNormalConsistency.held_consistent (consistency only) |
| bhatt | sigma | a=0 normal member | open | BhattNormalConsistency.held_consistent (consistency only) |
| bnbinom | all free | size=beta | open | existing BNBinomOrdered.consistent; quotient expansion missing |
| bnbinom | all free | pois [atlas limit 2] | open | PoissonCornerCellConsistency.bnbinom_finite_consistent (consistency only) |
| bnbinom | alpha | size=beta | open | existing BNBinomOrdered.consistent; quotient expansion missing |
| emg | all free | norm [atlas limit 1] | open | — |
| expweibull | all free | invweibull [atlas limit 4] | open | existing ExpWeibullInverseFace.scoreMoments; consistency and expansion missing |
| fpareto | min | shifted lnorm; subtract min before fitting [atlas limit 6] | open | — |
| gb2 | all free | lnorm [atlas limit 6] | open | — |
| genbeta | scale | shape2=1 | open | GenBetaUnitShapeLimit.quotient_limit (q=1 held submodel only) |
| genbeta | scale | lgamma [atlas limit 2] | open | GenBetaUnitShapeLimit.quotient_limit (q=1 held submodel only) |
| genbeta | scale+shape2 | lgamma [atlas limit 2] | open | GenBetaUnitShapeLimit.quotient_limit (q=1 held submodel only) |
| gev | mu | held-minimum half tie [atlas limit 1] | incompatible | Sing2Incompatible.gev_no_held_contact |
| huber | all free | norm [atlas limit 2] | open | HuberEndpointConsistency.endpoint_consistent; HuberNormalTailWindow.tail_bounds (no MLE rate) |
| huber | all free | laplace [atlas limit 3] | open | HuberEndpointConsistency.endpoint_consistent; existing HuberLaplaceWindow.weighted_window_bounds (no MLE rate) |
| hyper | all free | binomial large population face | rate | HyperFaceRecoveryChart.recovered_chart_rate; HyperBinomialMarginRecovery.wrong_margin_excluded; HyperBinaryFaceLimit.binary_mle_limit (binary subcase) |
| hyper | all free | Poisson jointly growing designs | open | PoissonCornerCellConsistency.hyper_chart_consistent (chart consistency only) |
| hyper | k | binomial large population face | rate | HyperFaceRecoveryChart.recovered_chart_rate; HyperBinomialMarginRecovery.wrong_margin_excluded; HyperBinaryFaceLimit.binary_mle_limit (binary subcase) |
| hyper | m | binomial large population face | rate | HyperFaceRecoveryChart.recovered_chart_rate; HyperBinomialMarginRecovery.wrong_margin_excluded; HyperBinaryFaceLimit.binary_mle_limit (binary subcase) |
| lst | mu | df=1 fitter restriction (Cauchy) | lean | LstCauchyHeldMu.mle_limit (corrected regular limit) |
| nhyper | all free | shifted negative-binomial large population face | open | HyperLargePopulationChart.stoppedOdds_rank (only local algebra) |
| nhyper | r | shifted negative-binomial large population face | open | HyperLargePopulationChart.stoppedOdds_rank (only local algebra) |
| nig | all free | norm [atlas limit 2] | open | NIGNormalChartInverse.moment_chart_onto (local geometry) |
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | open | — |
| nig | beta+mu | normal with held tilt and location [atlas limit 5] | open | NIGNormalChartInverse.doubly_held_chart_onto (compatibility and feasibility) |
| nig | beta+mu | oriented Levy rate-zero corner | incompatible | Sing2Incompatible.held_tilt_no_levy |
| nig | mu | norm [atlas limit 4] | open | NIGNormalChartInverse.held_location_chart_onto (compatibility and feasibility) |
| tlambda | all free | lambda=1 or 2 (uniform representations) | open | TukeyUniformShapeScore.reported_fixed_endpoint_score (local score only at 1) |
| tlambda | mu | lambda=1 or 2 (uniform representations) | open | TukeyUniformShapeScore.reported_fixed_endpoint_score (local score only at 1) |
