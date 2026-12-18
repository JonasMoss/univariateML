# TASK-669 — GED / SGED / GB2 / CMB

2026-12-04. Worktree `codex/asymp-ged`. This report distinguishes existing
results, mathematical route obstructions, and newly checked statements.
The coverage CSV is not modified.

## GED

The fitted all-free domain in the dossier and `Asymptotics.Ged.domain` is
positive width, shape **at least one**. It is not the entire positive-shape
model: `UnivariateML.TwoPieceGED.unrestricted_unbounded` proves that the
latter has unbounded likelihood for every nonempty data vector. The
existing `Ged.confines_at_truth`, `Ged.consistent_near_maximizers`,
`Ged.reported_confines`, and `Ged.consistent_reported_near_maximizers`
are the appropriate global results on the actual fitted domain. They
exclude large/small width, large location and large shape (the
uniform limit), and use strict compact population separation.

Let z=(x-m)/b, A(v)=log(2 Gamma(1+1/v)). In kernel coordinates the
score for v>1 is

    (v sign(z)|z|^(v-1)/b, (v|z|^v-1)/b,
     -A'(v)-|z|^v log|z|).

The existing `Ged.score_shapes_independent` gives linear independence
of these three shapes modulo constants. The physical SD is
b sqrt(Gamma(3/v)/Gamma(1/v)); inverse-information covariance must
be transformed by this map's Jacobian, not used unchanged.

### Strata and missing Lean obligations

* v>2: ordinary C² is mathematically available. In particular on a
  ball with 2<v_min≤v≤v_max, b bounded away from zero and m bounded,
  the terms |z|^(v-2), |z|^(v-1)log|z|, |z|^v log²|z| extend
  continuously at zero, and at infinity are bounded by a polynomial
  of degree greater than v_max+2. The Hessian entries are

      mm = -v(v-1)|z|^(v-2)/b²
      mb = -v² sign(z)|z|^(v-1)/b²
      mv = sign(z)|z|^(v-1)(1+v log|z|)/b
      bb = (1-v(v+1)|z|^v)/b²
      bv = |z|^v(1+v log|z|)/b
      vv = -A''(v)-|z|^v log²|z|.

  The necessary joint derivative proofs at z=0, uniform domination,
  differentiation of the density integral twice, and the reported
  coordinate local-likelihood witness remain to be formalized. This
  is a feasible mathematical route, not a demonstrated impossibility.
* 1<v≤2: the moving singularity means no ordinary continuous Hessian
  on a parameter ball; at v=2 the ball also contains shapes below 2.
  `C1LocalLikelihood.lip_remainder` demands a fourth-moment
  Lipschitz bound for the **normalized** remainder, not just
  a Lipschitz envelope for the log density. The shell route avoids
  this: `shell_fields_of_score` supplies shell fields from a
  continuous score on a closed ball dominated in L4. For v>1 the
  score can be extended continuously across the cusp. The remaining
  formal obligations are this joint score derivative/envelope and
  the integrated second-order expansion (`ShellLocalLikelihood.mean_expansion`),
  information identity and coordinate transfer.
* v=1 free: the active fitted lower shape bound creates a tangent
  cone. A centered nondegenerate unrestricted Gaussian is not the
  correct law in the free shape coordinate. Held shape one has a
  moving Laplace kink and requires a location argument allowing the
  score jump. The C1 score-field constructor does not cover it.
* 1/2<v<1: only reachable with shape held in the fitted model.
  A pointwise Lipschitz envelope on a fixed location ball is impossible:
  for every observation inside the ball the translated cusp has
  unbounded slope. Finite information at the truth is not enough
  for that envelope. A different local empirical argument is needed.
* v≤1/2: the location score square behaves as |z|^(2v-2) near zero
  under positive density. Its integral diverges (logarithmically at
  equality). Ordinary finite-information root-n efficiency is not
  the target there.

No GED regular row is newly closed. The seven current regular point
labels are all `interior (regular stratum)` (regimes all free, mean,
mean+nu, mean+sd, nu, nu+sd, sd); the point label does not distinguish
v>2 from 1<v≤2.

## SGED

In two-piece kernel widths b_L,b_R, let B=b_L+b_R. In the feasible
shape domain v≥1 the loss on either side satisfies

    (|x-m|/b_side)^v ≥ |x-m|/B - 1.

Thus a candidate two-sided envelope is
-log(B Gamma(1+1/v)) + 1 - |x-m|/B, independent of the side.
This avoids assuming comparable side scales. Once location and B
are bounded, a positive empirical fraction on the left (right)
forces b_L (b_R) away from zero using the corresponding side loss
with distance bounded below. Large shape still needs a tail
exclusion uniformly on the resulting compact nuisance rectangle.
These are analytic bounds, not a checked full SGED confinement
theorem. The physical mean/SD/skew mapping and its Jacobian also
need verification; the physical mode is not generally the reported
mean.

For v>2 the two sides both have vanishing first and second residual
derivatives at the join. For 1<v≤2 use shell score arguments; the
existing fourth-moment chaining lemma requires d<4 and this model
has d=4. The missing stronger moment/dimension argument is independent
of the moving-join issue. Held v≤1 has the same cusp qualifications
as GED; free v=1 is a boundary, and v≤1/2 has infinite location
information. No SGED regular row is newly closed (15 regimes, point
`interior (regular stratum)`).

## GB2

The reported shape order is (q,a,p), with a the power. For full-domain
confinement, TASK-662's `GB2PowerConfine.excludes_small_tail_rates`
keeps ap and aq bounded below. It does not rule out the lognormal
sequence (p=q=K, a proportional to K^(-1/2)), double-Pareto sequence
(p=P/a, q=Q/a), or large-power mixed/cutoff sequences. A gap at each
pointwise limiting law is insufficient for a uniform gap for
triangular sequences; the missing result is simultaneous likelihood
domination or a compactification with a uniform LLN. No all-free
GB2 theorem or free-power face theorem is claimed.

The two requested held rows are different: both scale and power
(shape2) are held. There is no free-power escape. Existing
`GB2.HeldPowerScale.slice_mle_limit` uses the log-data map
y↦a(y-log b), whose log likelihood adds the parameter-independent
n log a. Both shape coordinates reduce to beta-prime; its compact
Wald/regular local proof restricts to either one-coordinate slice.
The information is the corresponding principal submatrix of
`GB2.HeldPowerScale.information`, in dossier order (q,p).
Specifically the inherited `BetaPrime.confine` and `compact_excludes`
give whole-domain exclusion before taking the slice; the witness is
`BetaPrime.localLikelihood`, `mean_hessian`, `scoreMoments`.
This transfers the Hessian/score-CLT route, not just a conditional
limit assuming consistency. The existing transformation includes
the normalization/law map; scale is held so log b is fixed.

### Checked statements

`Asymptotics/Families/GB2HeldOneShape.lean`:


~~~lean
theorem held_shape3_mle_limit {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y
        (chart (includeCoordinates (oneShape 0)) w (freeTruth (oneShape 0) w) z))
      {z | chart (includeCoordinates (oneShape 0)) w (freeTruth (oneShape 0) w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth (oneShape 0) w) ∧
      Efficient P m.estimate (freeTruth (oneShape 0) w)
        ((information w).submatrix (oneShape 0) (oneShape 0))
~~~

~~~lean
theorem held_shape1_mle_limit {v a : ℝ}
    (ha : 0 < a) {w : Free} (hw : w ∈ domain)
    (sample : IIDSample P (law v a w))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity v a y
        (chart (includeCoordinates (oneShape 1)) w (freeTruth (oneShape 1) w) z))
      {z | chart (includeCoordinates (oneShape 1)) w (freeTruth (oneShape 1) w) z ∈ domain} m) :
    Consistent P m.estimate (freeTruth (oneShape 1) w) ∧
      Efficient P m.estimate (freeTruth (oneShape 1) w)
        ((information w).submatrix (oneShape 1) (oneShape 1))
~~~

## CMB

At size one, log choose(size,k)=0 for both possible observations.
The model is Bernoulli independently of dispersion, and the
reported probability has information 1/[r(1-r)] for 0<r<1.
When size is free and dispersion fixed, the first three probabilities
at N≥2 obey

    Q(0) Q(2) = ((N-1)/(2N))^nu Q(1)^2
              ≥ min(1,(1/4)^nu) Q(1)^2.

Thus a candidate matching the positive binary truth probabilities
cannot lose all mass at two. Uniform first-two-cell separation
and the finite-cell KL recovery theorem are the appropriate
global route, not continuous Hessian methods for size. Size zero
loses the positive truth cell at one.

### Checked statements

`Asymptotics/Families/CMBBinary.lean` proves binary law equality
(`binary_law_eq`), the ratio bound (`larger_size_mass_bound`), uniform
separation (`larger_size_separation`), and almost-sure eventual
exclusion of every wrong size (`size_exact`) via
`Lattice.uniform_finite_support_recovery`. The endpoint probability
atoms are also excluded almost surely eventually by full binary
occupancy, as they have zero product likelihood whenever both
outcomes occur. On the joint high-probability event the maximizing
probability is the ordinary binary MLE. Its log criterion agrees
exactly with the log product mass (`binary_log_mass_eq`,
`log_jointLikelihood`), allowing direct invocation of
`ExpFamily.Binom.mle_limit`. The resulting information is the
one-by-one diagonal matrix with entry 1/[r(1-r)]; there is no
continuous information entry for the integer size. Both the size
and probability estimators are covered on the full closed
probability domain, with dispersion held. The hfit hypotheses use
the library exact-in-probability maximization convention (no
o_P(1) total-log-likelihood near-maximizer extension claimed).


~~~lean
theorem held_nu_closed_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0/(1-r 0))) ν))
    (m : EstimatorSequence Ω V) (N : ℕ → Ω → ℕ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ ((N n ω,m.estimate n ω) ∈ closedJointDomain ∧
      IsMaxOn (closedJointLikelihood ν (fun i : Fin n ↦ sample.obs i ω)) closedJointDomain
        (N n ω,m.estimate n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | N n ω ≠ 1}) atTop (𝓝 0) ∧
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0*(1-r 0))))
~~~

~~~lean
theorem held_size_nu_closed_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (ν : ℝ) {r : V}
    (hr : r ∈ ExpFamily.Binom.domain)
    (sample : IIDSample P (lawNat 1 (log (r 0/(1-r 0))) ν))
    (m : EstimatorSequence Ω V)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω 0 ∈ Icc 0 1 ∧
      IsMaxOn (fun u : V ↦ closedJointLikelihood ν
        (fun i : Fin n ↦ sample.obs i ω) (1,u))
        {u | u 0 ∈ Icc 0 1} (m.estimate n ω))}) atTop (𝓝 0)) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r
      (Matrix.diagonal (fun _ ↦ 1 / (r 0*(1-r 0))))
~~~

## Coverage audit

| Family | Regime (held coordinates) | Point | Result |
|---|---|---|---|
| gb2 | scale+shape1+shape2 | interior | `GB2.HeldPowerScale.held_shape1_mle_limit` |
| gb2 | scale+shape2+shape3 | interior | `GB2.HeldPowerScale.held_shape3_mle_limit` |
| cmb | nu | size=1 (design stratum) | `CMBBinary.held_nu_closed_mle_limit` |
| cmb | nu+size | size=1 (design stratum) | `CMBBinary.held_size_nu_closed_mle_limit` |
| ged | all seven regular regimes | interior (regular stratum) | Open |
| sged | all fifteen regular regimes | interior (regular stratum) | Open |
| gb2 | all free | interior | Open |

The nine free-power GB2/Feller–Pareto/Pareto IV face rows from the
TASK-662 report also remain open (GB2 324, 325, 334, 337;
Feller–Pareto 253, 254, 262, 265; Pareto IV 704).
The four newly named regular-row results do not establish the
rest of TASK-669. No conditional family-limit theorem or placeholder
proof is kept for the unfinished families.

## Validation

Individual checks use the mandated CPU wrapper, nice level,
LEAN_NUM_THREADS=1 and timeout, one check at a time.

| Module | Lines | Wall seconds | Peak RSS KiB | Exit |
|---|---:|---:|---:|---:|
| GB2HeldOneShape | 49 | 4.00 | 1669752 | 0 |
| CMBBinary | 587 | 10.58 | 1763672 | 0 |

On opening this worktree, `CMBAtoms.olean` and several other
Asymptotics dependencies were absent. An initial aggregate build
populated the necessary existing-library oleans but was interrupted
to allow the individual checks; it was not counted as final
validation. The final aggregate build temporarily imports both
new modules.

Final aggregate build: **PASS**, 9316 jobs, 95.81 s wall,
1,917,784 KiB peak RSS, exit 0. The temporary imports were removed
and `git diff --exit-code dev/lean/Asymptotics.lean` passed.
No forbidden proof placeholders occur in either new file.
No Git writes, board edits, existence-library changes or coverage
CSV edits were made.

### Scope of the remaining work

This is a partial completion, not a closure of TASK-669. In particular,
the smooth GED stratum and the SGED width-envelope proof are unfinished
formalization rather than intrinsically impossible mathematical
statements. The report's concrete cusp obstructions only rule out the
specific local routes at the indicated strata, not all possible
asymptotic proofs. Uniform free-power GB2 exclusion likewise remains
a formal proof obligation. The installed Lean dependencies no longer
block checking the two retained modules.

## TASK-669 continuation — GED and SGED (4–5 December)

This section supersedes the GED and SGED entries marked open in the
checkpoint coverage audit above. GB2 and the free-power face rows were
outside the continuation scope; the earlier CMB and held GB2 results
are unchanged.

**Result:** all-free and every nonempty reported-coordinate slice of
GED and SGED have consistency and root-`n` Gaussian efficiency for
both exact maximizers in probability and total-log-likelihood
near-maximizers with error tending to zero in probability, at every
truth with shape `nu > 1`. Separate ordinary-Hessian theorems apply
at `nu > 2`; separate shell theorems apply at `1 < nu <= 2`. The
full competitor domain still includes shape one whenever shape is
free. The `NearMaximizes` hypothesis requires probability tending to
one of membership and comparison against **all** competitors to
within each fixed positive total-log-likelihood tolerance. It is not
merely a mean-log-likelihood error tending to zero. The consistency
lemmas themselves allow the weaker vanishing mean-gap slack.

### GED

Modules: `GedKernel`, `GedRegularDerivatives`,
`GedRegularEnvelope`, `GedRegularLaw`, `GedRegularMoments`,
`GedRegularLimit`, `GedShellScore`, `GedShellLimit`.

The fitted criterion and observation law are definitionally
`Ged.reportedLogDensity` and `Ged.reportedLaw` from TASK-664,
transported to the Euclidean vector in order (mean, SD, shape).
`GedRegular.consistent_gap` uses
`Ged.consistent_reported_near_maximizers`, so no localization
or bounded-parameter assumption is added to the estimator theorem.
The previously checked whole-domain `Ged.confines_at_truth`
has a deterministic compact set and a strictly positive uniform
`Excludes` gap. In kernel width coordinates, writing $d=|x-y|$,
and $c>0$ for the global lower bound of the Gamma normalizer on
shape at least one, the exclusions are:

* Width to infinity: a constant envelope from the peak bound
  $-\log(2cb)$.
* Width to zero: a two-observation block envelope
  $-2\log(cd/2)-d/(2B)$ for widths at most $B$. Positive
  expected distance, integrable log distance, and absence of ties
  give an arbitrarily low mean envelope.
* Unbounded location at bounded width: $K-M/B+|x|/B$,
  with $K=1-\log(2ca)$ when widths lie in $[a,B]$.
* Shape to infinity, including the uniform-face escape:
  $K-2^V 1_{\{|x|\ge M+2B\}}$ at bounded width and location;
  the truth has positive probability in that tail.
* Shape below one is outside the free-shape fitted domain. Shape one
  is retained in the compact set; there is no artificial exclusion
  of competing Laplace models.

For the local smooth route, set $z=(x-\mu)/s$, where $s$
is reported SD, $F=\tfrac12(\log\Gamma(3/v)-\log\Gamma(1/v))$,
$A=\log 2+\log\Gamma(1+1/v)-F$, $C=\exp(vF)$.
The checked bridge `logDensity_formula` identifies the criterion
with $-\log s-A-C|z|^v$. This incorporates the width-to-SD
Jacobian analytically by differentiating the reported-coordinate
criterion itself; the derivatives include those of $A,C$ in shape.
`GedKernel.small_bound`, `continuousAt_term`,
`term_deriv_zero`, `power_deriv` and `logpower_deriv` prove
joint continuity and differentiability in residual and shape,
including zero residual: the powers with exponent reduced by one
or two and all relevant log factors vanish at the join when their
exponents are positive. The second derivative theorem has the
strict hypothesis $v>2$.

`GedRegular.log_deriv` and `gradient_deriv` give
explicit scores and Hessian; `compact_derivative_envelopes`
gives uniform polynomial envelopes for the Hessian and squared
score on compact sets with shape lower bound greater than two.
`compact_score_envelope` requires only a shape lower bound greater
than one. `compact_density_envelope` gives $C_0\exp(-c_0|x|)$,
with positive constants, on compact full-domain parameter sets.
Consequently all polynomial moments needed below are finite.
The smooth local witness `localLikelihood` uses a closed ball
inside the smooth stratum. The density derivative is the density
times the score; differentiating normalization once and then
differentiating the vector score times density under the integral
gives centered score and
$E[H]=-E[SS^T]=-I$ (`centered_score`,
`mean_hessian_rankOne`, `mean_hessian`).
The information is the covariance matrix of the three explicitly
defined reported-coordinate scores. The mean-zero score identity
identifies it with their second moment. In the notation above the
three score coordinates are
$Cv\operatorname{sign}(z)|z|^{v-1}/s$,
$(-1+Cv|z|^v)/s$, and
$-A'-C'|z|^v-C|z|^v\log|z|$,
with the continuous zero-residual conventions for the power terms.
The covariance is taken under the truth law, including these shape
derivatives of the reported SD conversion. Positive definiteness
uses the existing GED linear independence of score shapes modulo
constants after the invertible triangular chart factors, not
a determinant computation. `scoreMoments` proves the projection
moments and supplies `inverse_information_clt`.
`wald_local_witness` assembles the smooth witness and full-domain
truth comparison. Exact held slices use `Held.mle_limit_of_consistent`;
near held slices use `Held.local_restrict`,
`Held.mean_hessian_restrict`, `Held.scoreMoments_restrict` and the
near-local theorem. All slice information matrices are principal
submatrices of the **reported-coordinate** information, not blocks
of its inverse.

At $1<v\le2$, the score is continuous in the parameters even
when a fixed-neighborhood Hessian fails to be bounded. The
polynomial score envelope is now checked in $L^6$ (and hence
$L^4,L^2$); `GedShellScore` differentiates normalization once,
checks score moments and rank for every $v>1$.
`GedRegular.shell_witness` (in `GedShellLimit`) obtains the population information
identity as the second-order expansion of the expected
log-likelihood contrast, as detailed below. This avoids claiming
pointwise twice differentiability at the moving join. It does not
require a separate DQM assumption. The shell theorem compares the
full-domain estimate (after consistency) against a local
quadratic approximation in reported coordinates; the same proof
with the score projected onto each coordinate slice gives the
held result.

### Shared normalized population expansion and sixth-moment shell route

`Chaining.normalized_mean_expansion` (in `NormalizedShellMean`) obtains the
second-order expected log contrast from normalization rather than
from a uniform empirical Hessian. For $\Delta_h(x)=\ell(x,p+h)- \ell(x,p)$, use $E\exp(\Delta_h)=1$, centered score, and the
continuous divided difference
$(\exp(u)-1-u)/u^2$ (with the value $1/2$ at zero), reusing
`SkewNormal.expQuotient`. With score envelope $B(x)$, the
integrable dominating function bounds
$((1+e^{\Delta_h})/2)B^2+B^2/2$. In GED and SGED this is
obtained by bounding both densities on a common compact set by
$C_0e^{-c_0|x|}$, then dividing the weighted polynomial bound
by the strictly positive truth density. Dominated convergence
yields the actual `mean_expansion` field with quadratic form
$I$; there is no unproved population curvature hypothesis.

The fourth-moment direction-shell proof in `Chaining/Shell`
requires dimension strictly less than four. SGED has dimension
four. The new generic modules `SixthMoment`, `SixthChaining` (since merged
into `Chaining/Moments` and `Chaining/Equicontinuity`),
`SixthShell`, and `NormalizedShellSix` (since merged into `Chaining/Shell` and
`NormalizedShellMean`) discharge this obstacle
rather than assuming stochastic equicontinuity. The sixth-moment
sum estimate for centered independent real variables with
common moments $m_2,m_4,m_6$ is
$E(\sum_{i<n}Y_i)^6\le100 n^3 m_6$.
The mixed odd power is bounded using
$(S^2Y-SY^2)^2\ge0$; the moment product bounds
$m_2m_4\le m_6$, $m_2^3\le m_6$ follow from integrating
nonnegative polynomials in $Y^2-m_2$. Centering costs at most
64, giving the uniform Kolmogorov increment constant $6400L^6$.
The compact-subtype covering-exponent theorem and continuous-path
chaining then give a sixth-moment bound for anchored shell suprema
in dimensions $0<d<6$. The score-envelope construction
`shell_fields_of_score_six` (now `shell_fields_of_score 6`) directly shows the rescaled shell
Lipschitz constants vanish in $L^6$. Dyadic peeling includes
the innermost radius $1/\sqrt n$, giving a remainder relative
to $1+\|\sqrt n h\|^2$. The new near-maximizer comparison
allocates half the quadratic-comparison tolerance to the
objective slack; it proves the same asymptotic linear
representation for near-maximizers as for exact ones.
`Chaining.normalized_shell_witness_six` (now `normalized_shell_witness 6`) assembles the
fields from the verified score and normalization bounds, and
`ShellSixLocalLikelihood.efficient_near_mle_limit` (now `ShellLocalLikelihood 6`
with `PeelingLocalLikelihood.efficient_near_mle_limit`) uses
`ScoreMoments.inverse_information_clt`. Both families use this
stronger generic route; GED would also fit the original fourth
moment dimension bound. `NearLocalAnyDim` (now `Local/Near.lean`) also generalizes the
smooth near-local route to arbitrary Euclidean dimension, including
the four-dimensional SGED and its lower-dimensional slices.

### SGED

Modules: `SgedKernelLaw`, `SgedKernelMoments`,
`SgedKernelConfine`, `SgedKernelConsistency`,
`SgedReportedChart`, `SgedPower`, `SgedLocalDerivatives`,
`SgedLocalEnvelope`, `SgedScoreRank`, `SgedLocalMoments`,
`SgedRegularLimit`, `SgedCuspDerivatives`,
`SgedCuspScore`, `SgedCuspLimit`, `SgedReportedMoments`.

The kernel chart is ($v,c,l,r$), shape, join, positive left and
right widths. Its criterion
$-\log(l+r)-\log\Gamma(1+1/v)-  ((c-x)_+/l)^v-((x-c)_+/r)^v$
is proved exactly to equal the existence-library
`AE4SGED.logLik` when summed on a sample with unit weights
(`finLogLikelihood_eq`). The density integrates to one by
half-line substitution and the Gamma integral. Its law is
equivalent to Lebesgue measure.

**Two-sided confinement.** Let $W=l+r$. Since both widths are
at most $W$, `total_loss_bound` and `logDensity_le_ged`
give the pointwise comparison with symmetric GED using kernel
width $W$, plus `log 2` in log likelihood. In particular
`law` is dominated by twice that GED law at the truth; its
positive tails, integrable single and pair envelopes, including
the log of pair distance, are checked in `SgedKernelMoments`.
Four exclusions for width collapse, width divergence, join
divergence, and shape divergence use the GED envelopes just
described, adding `log 2` per observation (twice that in
the two-observation block). Unlike the previous attempted
symmetric-only argument, this controls simultaneous escapes with
unequal side widths, not merely a fixed-skew path.

The remaining two exclusions `excludes_small_side` are new.
Once total width has a positive lower bound and join is bounded
by $M$, use the positive truth mass in $x\le-M-1$ or
$x\ge M+1$. If the corresponding width is at most $b$,
the power penalty on that tail is at least $1/b-1$, uniformly
for $v\ge1$. The constant peak bound minus a tail-indicator
penalty can thus be made smaller in expectation than the
true log likelihood. This rules out each of the half-GED
limits and mixed shape/side escapes uniformly; neither side
needs to be tied to the other. `SgedKernel.confines_at_truth`
unites the six `Excludes` statements, yielding a compact
rectangle in kernel coordinates with both widths bounded away
from zero. `SgedKernelConsistency` proves identifiability from
the strict log-density peak (join), the residual at unit loss on
each side (widths), and the loss at twice a width (shape).
Normalization and this identification give strict population KL
separation on compact sets. The resulting compact Wald argument
is transported to reported coordinates in
`SgedRegular.consistent_gap`.

**Reported chart.** With $H=\Gamma(2/v)/\Gamma(1/v)$,
$V=\Gamma(3/v)/\Gamma(1/v)$ and $w=1/(1+\xi^2)$,
the variance factor is
$D=Vw(1-w)+(V-H^2)(1-2w)^2>0$.
The explicit chart out of the reported vector (mean, SD, shape,
skew) is $W=s/\sqrt{D}, l=Ww,r=W(1-w),c=\mu-H(r-l)$.
The inverse has mean $c+H(r-l)$, SD $W\sqrt D$,
shape $v$, and skew $\sqrt{r/l}$.
The existing SGED half-moment and Gamma variance gap are reused.
`report_chart` and `chart_report` verify both inverse identities;
the two maps are measurable and (C^2), and
`chart_fderiv_injective` establishes the invertible Jacobian.
`SgedKernel.centered_kernel_moment` (in `SgedReportedMoments`) verifies every
integer signed moment about the join by the Gamma integral;
`SgedRegular.reported_moments` verifies the mean and variance
are exactly the first two reported coefficients (variance is
the square of SD). Thus the score is differentiated in actual
reported coordinates, not merely in an arbitrary chart.

**Local smooth route.** The one-sided power/log-power functions
are half the sum or difference of the even and signed GED
power terms. `SgedPower` proves the correct derivatives at the
join and the (C^1), (C^2) strata. The key uniform-envelope
step in `SgedLocalDerivatives` factors the penalty into
$R(x)^v$ times a smooth normalized penalty, where
$R(x)=1+|x|$ and the normalized observation
($x/R,1/R$) lies in a fixed compact rectangle. The two
side coefficients $l^{-v},r^{-v}$ and their derivatives are
handled on the compact **reported** parameter ball, including
the derivative of the moving join. The normalized penalty
derivatives through order two are jointly continuous for $v>2$;
bounds on the compact product leave only polynomial growth
from $R^v$ and its log factors. `SgedLocalEnvelope` checks
the uniform polynomial Hessian and squared-score bounds and
the compact exponential density bound by GED domination.
`SgedLocalMoments` differentiates the normalization twice,
proves (E[H]=-I), and constructs `ScoreMoments`.
`SgedScoreRank` proves linear independence modulo constants:
on a half-line the powers $t^{v-1},t^v,t^v\log t$
have independent growth (checked via values at 1, 2, 4 and
the constant at the join); the other half-line isolates the
remaining side-width direction. The injective reported-chart
Jacobian then gives full rank. The information is the four-by-four
covariance matrix of the reported scores; held information
is its corresponding principal submatrix.
The explicit directional score `score_direction_C1` is the
derivative of the log peak minus the sum of the two penalty
derivatives: for side sign $\epsilon$, coefficient $a=b^{-v}$,
and one-sided power $U_k=(\epsilon(x-c))_+^v
\log^k|x-c|$ (extended at zero), the terms are
$Da[h]U_0-a\epsilon v(\epsilon(x-c))_+^{v-1}Dc[h]+a U_1h_v$.
The derivatives $Da,Dc$ are in the reported chart. This formula
is valid on the cusp stratum as well as the smooth stratum.

**Cusp route.** `SgedCuspDerivatives` builds the (C^1)
normalized penalty and the continuous score in the entire
$v>1$ domain. `SgedCuspScore` checks the joint compact score
envelope (both side coefficients) and differentiates the
density integral once, proves centered score, finite covariance
and full rank using the same half-line argument. The local
population information identity is the normalized contrast
expansion above. `SgedCuspLimit` constructs the $L^6$
shell witness, so that $d=4<6$ really holds. It invokes the
exact and near shell theorems on the whole all-free fitted
domain after the proven global consistency step. The held
slices restrict the chart and score via the isometric coordinate
inclusion and adjoint, with the same integrable envelopes.
The smooth held limit likewise uses the generic held machinery.

### Checked family theorem statements

In the following statements the namespace is indicated explicitly; the sample-space variables are implicit section variables `{Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]`. `Efficient` includes positive-definite information and convergence in distribution to the centered multivariate Gaussian with inverse information. The exact versions are included too.

#### `Asymptotics.GedRegular`

`Families/GedRegularLimit.lean`:

~~~lean
theorem near_mle_limit_smooth {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/GedRegularLimit.lean`:

~~~lean
theorem mle_limit_smooth {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/GedRegularLimit.lean`:

~~~lean
theorem held_mle_limit_smooth {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (chart (includeCoordinates e) p (freeTruth e p) t))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
~~~

`Families/GedRegularLimit.lean`:

~~~lean
theorem wald_local_witness {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) :
    ∃ J : V ≃L[ℝ] V,
      (J : V →L[ℝ] V) = op (information p) ∧
      Nonempty (WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
        sample (parameter p hp) logDensity (fun x ↦ gradient x p) J id)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem held_near_mle_limit_smooth {p : V} (hp : p ∈ domain) (hv : 2 < p 2)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (chart (includeCoordinates e) p (freeTruth e p) t))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem held_near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (chart (includeCoordinates e) p (freeTruth e p) t))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GedRegular.information p).submatrix e e)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem held_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (chart (includeCoordinates e) p (freeTruth e p) t))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GedRegular.information p).submatrix e e)
~~~

`Families/GedShellLimit.lean`:

~~~lean
theorem shell_witness {p : V} (hp : p ∈ domain) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) ∧
      Nonempty (ShellSixLocalLikelihood (law p) (parameter p hp) logDensity
        (fun x ↦ gradient x p) J)
~~~

#### `Asymptotics.SgedRegular`

`Families/SgedRegularLimit.lean`:

~~~lean
theorem near_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/SgedRegularLimit.lean`:

~~~lean
theorem mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/SgedRegularLimit.lean`:

~~~lean
theorem held_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
~~~

`Families/SgedRegularLimit.lean`:

~~~lean
theorem wald_local_witness {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) :
    ∃ J : V ≃L[ℝ] V,
      (J : V →L[ℝ] V) = op (information p) ∧
      Nonempty (WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
        sample (parameter p hp) logDensity (fun x ↦ score x p) J id)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem held_near_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem held_near_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : NearLocal.NearMaximizes sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem held_mle_limit_cusp {p : V} (hp : p ∈ domain) (hv : p 2 ≤ 2)
    (sample : IIDSample P (law p)) {k : ℕ} (hk : 0 < k) (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((SgedRegular.information p).submatrix e e)
~~~

`Families/SgedCuspLimit.lean`:

~~~lean
theorem shell_witness {p : V} (hp : p ∈ domain) :
    ∃ J : V ≃L[ℝ] V, (J : V →L[ℝ] V) = Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) ∧
      Nonempty (ShellSixLocalLikelihood (law p) (cuspParameter p hp) logDensity
        (fun x ↦ score x p) J)
~~~

### Continuation coverage ledger

Every row below is `local_type=regular` in the current CSV; the regime lists held coordinates. **Closed on the entire requested open regular stratum `nu > 1`**, combining the smooth and shell theorems (exact and near). Where a row is interpreted more broadly than that stratum, this is a stratum closure only, not a claim at shape one or below. In particular the explicit nonsmooth-DQM, critical-cusp and subcritical-cusp point rows are not closed by this work.

| Family | Regime | Point | Smooth nu > 2 | Cusp 1 < nu <= 2 |
|---|---|---|---|---|
| ged | all free | interior (regular stratum) | Closed | Closed |
| ged | mean | interior (regular stratum) | Closed | Closed |
| ged | mean+nu | interior (regular stratum) | Closed | Closed |
| ged | mean+sd | interior (regular stratum) | Closed | Closed |
| ged | nu | interior (regular stratum) | Closed | Closed |
| ged | nu+sd | interior (regular stratum) | Closed | Closed |
| ged | sd | interior (regular stratum) | Closed | Closed |
| sged | all free | interior (regular stratum) | Closed | Closed |
| sged | mean | interior (regular stratum) | Closed | Closed |
| sged | mean+nu | interior (regular stratum) | Closed | Closed |
| sged | mean+nu+sd | interior (regular stratum) | Closed | Closed |
| sged | mean+nu+xi | interior (regular stratum) | Closed | Closed |
| sged | mean+sd | interior (regular stratum) | Closed | Closed |
| sged | mean+sd+xi | interior (regular stratum) | Closed | Closed |
| sged | mean+xi | interior (regular stratum) | Closed | Closed |
| sged | nu | interior (regular stratum) | Closed | Closed |
| sged | nu+sd | interior (regular stratum) | Closed | Closed |
| sged | nu+sd+xi | interior (regular stratum) | Closed | Closed |
| sged | nu+xi | interior (regular stratum) | Closed | Closed |
| sged | sd | interior (regular stratum) | Closed | Closed |
| sged | sd+xi | interior (regular stratum) | Closed | Closed |
| sged | xi | interior (regular stratum) | Closed | Closed |

**22 regular rows** (7 GED, 15 SGED) are covered on this stratum.
The all-free shape parameter has fitted lower bound one; a truth at
that endpoint cannot use an open full-dimensional quadratic theorem.
Held unit or subunit shapes, including Laplace median or higher
singularity regimes, are not addressed by this continuation. Some
held slices at subunit shapes can have smooth reduced likelihoods
when the moving feature is removed; no such result is claimed here.
The uniform and one-sided limiting laws themselves are different
point rows and remain open as local experiments; they are excluded
as competitors at finite interior truth by the confinement proofs.
No assumption replacing an unfinished claim occurs in the new
estimator theorems; all stated distribution, truth-domain, estimator
measurability and optimization hypotheses are explicit. GB2 all-free
and the nine GB2 / Feller–Pareto / Pareto IV free-power faces have
been deliberately left unchanged, per the continuation instruction.

### Continuation validation

The workstation shut down during the first aggregate build on
December 4. On December 5 the two temporary imports left by the
interruption were removed and the root file checked against Git.
All new modules are rechecked in dependency order on the restarted
machine with the required one-process, single-thread Lean command.

| Module | Lines | Wall seconds | Peak RSS KiB | Exit |
|---|---:|---:|---:|---:|
| GedKernel | 235 | 7.00 | 1438584 | 0 |
| GedRegularDerivatives | 383 | 16.75 | 1870204 | 0 |
| GedRegularEnvelope | 376 | 34.13 | 1818644 | 0 |
| GedRegularLaw | 156 | 5.63 | 1718896 | 0 |
| GedRegularMoments | 389 | 8.99 | 1785892 | 0 |
| GedRegularLimit | 269 | 7.15 | 1724724 | 0 |
| GedShellScore | 171 | 7.30 | 1729136 | 0 |
| NormalizedShellMean | 270 | 9.03 | 1753796 | 0 |
| SixthMoment | 215 | 7.10 | 1739012 | 0 |
| SixthChaining | 218 | 3.47 | 1704772 | 0 |
| NearLocalAnyDim | 484 | 16.80 | 1781760 | 0 |
| SixthShell | 841 | 10.69 | 1850680 | 0 |
| NormalizedShellSix | 76 | 3.67 | 1709632 | 0 |
| GedShellLimit | 462 | 5.37 | 1795908 | 0 |
| SgedKernelLaw | 190 | 6.15 | 1963260 | 0 |
| SgedKernelMoments | 154 | 4.16 | 1726168 | 0 |
| SgedKernelConfine | 319 | 3.91 | 1743168 | 0 |
| SgedKernelConsistency | 236 | 3.63 | 1720064 | 0 |
| SgedReportedChart | 273 | 5.47 | 2003152 | 0 |
| SgedPower | 130 | 5.45 | 1451684 | 0 |
| SgedLocalDerivatives | 310 | 5.70 | 1795188 | 0 |
| SgedLocalEnvelope | 242 | 10.64 | 1776568 | 0 |
| SgedScoreRank | 196 | 5.14 | 1755724 | 0 |
| SgedLocalMoments | 357 | 9.39 | 1784936 | 0 |
| SgedRegularLimit | 241 | 5.19 | 1726180 | 0 |
| SgedCuspDerivatives | 179 | 8.27 | 1753960 | 0 |
| SgedCuspScore | 226 | 5.64 | 1749624 | 0 |
| SgedCuspLimit | 465 | 5.58 | 1801008 | 0 |
| SgedReportedMoments | 178 | 4.52 | 1749964 | 0 |

All 29 modules passed their individual checks. The envelope module was
rechecked after a comment-only cleanup; the table gives its final check.
There are 8,241 new Lean source lines, with the largest module 841
lines. Individual peak RSS was 2,003,152 KiB and the longest
individual check in this restart was 35.27 seconds (the final
check of that module was 34.13 seconds).

Final aggregate build: **PASS**, 9,466 jobs, 58.21 s wall,
1,634,976 KiB peak RSS, exit 0. It temporarily imported the
terminal modules `Asymptotics.Families.GedShellLimit` and
`Asymptotics.Families.SgedReportedMoments`; the other 27 new
modules enter transitively. The imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` passed again.
There are no `sorry`, `admit`, `axiom`, or `native_decide` tokens
in the 29 new Lean files. No existing Lean sources, existence-library
files, coverage CSV, or board entries were changed; no commits were
made.

**Disposition:** all three requested continuation targets are
proved on their stated strata, including both all-free SGED (the
dimension-four shell obstruction is resolved) and every nonempty
held regular slice. There are no named unfinished proof steps
inside this continuation's two strata.
