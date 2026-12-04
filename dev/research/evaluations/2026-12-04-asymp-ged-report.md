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
