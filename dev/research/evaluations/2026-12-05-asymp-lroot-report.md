# TASK-676 — local roots in unbounded-likelihood families

2026-12-05 · `codex/asymp-lroot` · working-copy report (no commit)

## Interpretation

A local-root theorem is not an existence theorem for a global MLE.
There are two necessary qualifications to the requested generic statement.

* Total log-likelihood slack must tend to zero, not just slack in the
  average log likelihood. Even with total slack tending to zero, an
  approximate maximizer need not be a score root or local maximum.
  For the quadratic criterion `-n θ²`, the point `1/n` loses `1/n`
  yet has derivative `-2`. The limit theorem can include approximate
  fits; the stationarity theorem must use exact fits.
* A compact neighbourhood in the *interior of parameter space* is not
  a common-support neighbourhood. If an endpoint moves, every fixed
  open neighbourhood of truth includes parameters whose support excludes
  an interval of positive true probability. The actual log-density is
  minus infinity on that interval, and its expectation is minus infinity.
  Replacing it by Lean's real-valued `Real.log 0 = 0` would change the
  statistical criterion. Thus the real continuous, integrably dominated
  log-density hypothesis cannot be instantiated for these rows as written.
  The appropriate alternative is extended-real compact separation using
  an upper truncation, then feasible-ball clearance and a moving-support
  quadratic expansion (not a fixed-ball smooth log-density argument).
  No regular moving-support row is awarded merely for its edge exponent.

## Result and scope

The generic compact, root-selection and one-step transfer machinery is
implemented. The extended-real continuation closes all 52 moving-support
regular rows, in addition to the eleven fixed-support rows. **All 63
requested regular rows now have local Gaussian theorems**, not global
MLE theorems. The support-change rows outside the regular regime
remain separate optional targets, as do the family-specific pilot
constructions not checked in the earlier rounds.

| Family | Regular rows requested | Closed as lean-local | Remaining |
|---|---:|---:|---:|
| fpareto | 21 | 21 | 0 |
| nsbeta | 12 | 12 | 0 |
| genbeta | 11 | 11 | 0 |
| pareto4 | 8 | 8 | 0 |
| fatigue | 7 | 7 | 0 |
| pareto3 | 4 | 4 | 0 |
| **Total** | **63** | **63** | **0** |

The geometric obstruction in `LocalRootSupport` proves that no
finite-real log likelihood exists on the entire fixed neighbourhood,
even allowing the representational identity to hold almost everywhere
under the truth. Its support assumptions follow here from positive
interior densities on (min,∞), (min,max), (0,scale), or (mu,∞)
respectively, and zero density outside those intervals (the dossiers
specify these supports). Increasing a free lower endpoint or decreasing
a free upper endpoint removes a positive-probability interval of truth.
The result applies irrespective of the edge exponent, including the
candidate regular exponent > 2. It is not an argument against a
different likelihood route using extended-real values.

## Generic results

The compact route uses `Confine.compact_excludes_of_continuous` (the
finite-cover compact Wald argument) or an existing positive compact gap
in `Excludes`, followed by `NearLocal.efficient_near` (`Local/Near.lean`) on the interior
of K. It makes no call to confinement outside K.

A root nearest to a tight pilot is consistent whenever a consistent
reference root is available and the distance comparison holds with
probability tending to one. The local small-score route then supplies
the limit. Root selection and its measurability are separate obligations.

The oracle one-step lemma uses the relative-score uniform LLN. The
plug-in transfer takes a consistent inverse-information operator.
For a smooth local Hessian, `LocalRootObservedStep` derives the
relative-score data, reuses `LocalLikelihood.observed_information_consistent`,
and proves consistency of the inverse observed information by continuous
matrix inversion. Thus its `observed_one_step_limit` is feasible:
it no longer assumes that the empirical inverse information is
consistent. The expected-information version follows from the generic
transfer when the chosen expected information is continuous at truth.
The held-scale fatigue RMS is proved to be a root-n pilot; the other
family-specific pilots remain unproved.

## Family analysis

### Feller–Pareto (`fpareto`)

With threshold fixed, `GBTFellerPareto.logLik_positive_excess` and
`GBTGB2.logLik_log_chart` give the log-excess chart exactly.
For fixed threshold, scale and power, `GB2.HeldPowerScale.poweredSample`
then gives beta-prime data. The two free coordinates are (shape1, shape3);
the information is its principal submatrix with reversed beta coordinates,
`GB2.HeldPowerScale.information`. Use a small closed ball in the positive
quadrant; the existing compact beta-prime square-root ratio exclusion
proves separation without global attainment. The held-beta-shapes route
uses `LocScale` in inverse-scale coordinates:
q = (power, power*log scale), report(q) = (power, exp(q₁/q₀)).
Its Jacobian is
[[1, 0], [-exp(q₁/q₀) q₁/q₀², exp(q₁/q₀)/q₀]].
Information is the inverse-Jacobian congruence of source information.
The source convex argmin proof is restricted to a convex compact
neighbourhood; its local expansion uses the bounded second derivative
of the log-GB2 base loss, finite fourth moments and the existing
score-curvature identities. The actual log-excess observation law
equals the normalized GB2 law (`law_eq`).
The physical compact set is the image of a small source closed ball;
the source domain is open and the report map is a diffeomorphism.
The full GB2 log-excess likelihood now has the smooth local data in
`GB2LocalDerivatives.lean`. The physical-coordinate chart is
(shape2, shape3, shape1, scale). Explicit score/Hessian derivatives,
continuity, a polynomial-in-(2+|y|) envelope with all log-observation
moments, and a bounded likelihood ratio to a reference with smaller
positive tail rates discharge the local regularity via `LocalDensity`.
Rank follows by differentiating a constant score combination and
evaluating at standardized log-excess arguments 0, log 2, -log 2,
2 log 2. The resulting four linear equations force all four
coefficients to vanish. Identifiability uses the two tail limits of
the observation derivative to recover both tail rates, then the
sigmoid to recover power and scale. Compact separation uses the
strict square-root-ratio expectation gap and a uniform log-density
upper bound on the compact set. `GB2.CompactSlice.compact_slice_limit`
therefore closes all five target fixed-threshold regimes, including
the joint four-parameter row and both single-beta-shape-held rows.
For a selected injection e into these physical coordinates, the
information is the principal submatrix of the full score covariance.
The identity `fellerPareto_log_excess_identity` gives the dossier
criterion exactly up to the common Jacobian. No confinement against
the unrestricted GB2 exterior has been asserted.
The all-free threshold spike is `Endpoint2FellerPareto.threshold_spike`;
`structural_unbounded` also treats allowed collapse. The lower edge is
shape2*shape3, hence on moving-threshold regular rows the clearance
probability for an O(n^-1/2) window should vanish. It does not establish
the needed uniform local quadratic comparison or expanded Hessian moments.
The compact beta-prime route avoids escape envelopes outside K.

### Nonstandard beta (`nsbeta`)

Both endpoints held: existing `NSBetaHeld` is the affine beta transfer,
not the target here. Every requested regular row moves at least one
endpoint. The endpoint exponents are shape1 and shape2 (for the respective
moving endpoints). `NonstandardBeta.joint_unbounded` and
`Endpoint2NonstandardBeta.free_endpoints_unbounded` prove the unrestricted
failure; endpoint spikes are in `Base9NonstandardBeta`.
A box of positive width and shapes bounded away from two could be used
for density continuity and upper truncations, but the log is not finite
throughout it. The extended-real expected gap, envelope on the box, and
joint derivative/edge remainder and information rank in each held slice
remain to be supplied. No pilot is proved.

### Generalized beta (`genbeta`)

The free upper endpoint spike is `Endpoint2GeneralizedBeta.endpoint_spike`
and `free_second_shape_unbounded`. At fixed scale and power the exact
beta transfer is in `GenBetaHeld`. The three target fixed-scale rows also
vary power, so the fixed beta-data transfer alone is insufficient.
The new `GenBetaPowerLocal` uses the parameter-independent inverse
data map x = scale*exp(-exp z). Its log-density in z is
log c - log B(p,q) - cp exp z + (q-1) log(1-exp(-c exp z)) + z,
with c=shape3, p=shape1, q=shape2. `density_normalized` is the beta
change of variables with u=exp(-c exp z); `dossier_identity` checks the
original criterion and the common Jacobian.
The left tail rate is q and the right double-exponential rate cp.
Kumar's log-base bounds, bounded first and second base derivatives,
and finite tilted moments give the score/Hessian envelope; reference
density ratios are bounded by choosing smaller positive tail rates.
The score rank proof shows that a constant score combination v has
v₂=0, p*v₀+c*v₁=0 and (q-1)*v₀=0. Hence the full-rank chart excludes
q=1 (the known generalized-beta alias); the slice holding q=1 is
also not regular if p and c are both free. In the held-p slice a
separate two-dimensional proof includes q=1 because v₁=0 implies
v₀=0. Tail bounds identify q and cp; when q≠1 the log-base shape
identifies c and p, while in the held-p chart q and cp suffice.
Compact Wald uses the strict square-root likelihood-ratio gap and
the integrable upper envelope max(leftUpper,rightUpper)+|z|.
The information is the score covariance in reported physical
coordinates (c,p,q), restricted by the coordinate injection, or
the corresponding two-dimensional score covariance when p is
held. The moving-scale rows still need the extended-support argument
with upper exponent shape2>2. No moment pilot for the free-power
multi-parameter model is claimed.

### Pareto IV (`pareto4`)

`Endpoint2ParetoIV.threshold_spike` and
`Endpoint3ParetoIV.structural_spike_and_collapse` supply the all-free
failure paths. Fixed threshold is the Burr transfer (`ParetoIVHeld`),
but none of the target rows fixes it. With shape2>2 the lower-edge
clearance can be expected; the moving-threshold score introduces a
reciprocal excess and its derivative a squared reciprocal. Need the
actual extended likelihood compact gap and local envelope/score moments
including threshold, not just a Burr principal submatrix.

### Fatigue (`fatigue`)

`Shape2Fatigue.all_free_unbounded` is the all-free escape;
`FatigueObstruction.no_finite_slack` shows no globally competitive
finite-slack fit. Every non-fixed-threshold row has the moving-support
obstruction. At fixed threshold, `Fatigue.heldScale_unbounded` and
`constant_unbounded` concern constant samples, not regular truth.
The held-scale (beta) and held-threshold (mu) row is closed.
For the positive excess t, residual z = (t-b)/sqrt(tb) is strictly
increasing with inverse b((z+sqrt(z²+4))/2)². The derivative is
(t+b)/(2t sqrt(tb)), and its log is the parameter-independent
Jacobian remainder. `law_eq_density` proves the pushforward of the
centered Gaussian precision model is exactly the normalized dossier
density on positive excesses.
The source natural precision is q=1/(2 alpha²); the reported coordinate
is alpha=sqrt(1/(2q)). Source information is the covariance of the
negative squared residual, and the report information is its
inverse-derivative congruence (equal mathematically to 2/alpha²; the
Lean statement uses the congruence). The source regular exponential
family has the required local quadratic expansion and score moments.
A small closed precision interval suffices for K. No exterior escape
comparison is made.
The moment pilot is qhat=n/(2 sum z_i²), equivalently alphahat=RMS(z);
`precisionPilot_max` and `moment_pilot_limit` prove its exact attainment
with high probability and its Gaussian limit. The latter uses measurable
observations. The pilot-selected and one-step constructions have not
been instantiated separately.
The other fixed-threshold rows are also closed by
`FatigueFixedThresholdLocal`. It uses y=log(x-mu), with the two
reported coefficients (alpha,beta). The normalized log-excess density
comes from the proved positive-excess Gaussian residual pushforward.
All powers of 1+exp(y)+exp(-y) are integrable: both excess and inverse
excess are bounded by constant multiples of (1+|z|)^2 under the
normal residual. Score and Hessian envelopes are polynomial in this
profile; a reference with smaller positive rates
A=1/(2 alpha² beta), D=beta/(2 alpha²) bounds the likelihood ratios.
Rank follows by clearing denominators in a constant score combination
and evaluating a cubic polynomial at four positive excesses.
Identifiability follows from the observation derivative, clearing
denominators and evaluating a quartic at five positive excesses
to recover A and D. Compact separation uses the strict expected
gap and the integrable upper envelope exp(y)+|y|/2+B+M for compact
bounds B on beta and M on the intercept. `CompactSlice.compact_slice_limit`
covers the joint regular row and both held shape/scale rows, with
information as the appropriate principal submatrix of score covariance.
The fatigue lower endpoint density vanishes faster than powers, so
inverse excess moments are promising for a moving threshold, but the
feasible comparison and joint threshold information are not proved here.

### Pareto III (`pareto3`)

`Endpoint2ParetoIII.threshold_spike` and `free_threshold_unbounded`
give the threshold path; the held threshold log-logistic transfer is
`ParetoIIIHeld`. Every requested row has free threshold, and exponent
shape>2 identifies only the candidate regular regime. The same required
extended-real compact separation, clearance, threshold Hessian and
information rank as in Pareto IV are not discharged.

## Coverage ledger

### fpareto

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | min+scale+shape1+shape2+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| min | scale+shape1+shape2+shape3 | interior | lean-local (full GB2 compact coordinate slice) |
| min+scale+shape2 | shape1+shape3 | interior | lean-local (compact beta shapes) |
| min+shape1 | scale+shape2+shape3 | interior | lean-local (full GB2 compact coordinate slice) |
| min+shape1+shape3 | scale+shape2 | interior | lean-local (compact convex log-GB2 chart) |
| min+shape3 | scale+shape1+shape2 | interior | lean-local (full GB2 compact coordinate slice) |
| scale | min+shape1+shape2+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1 | min+shape2+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1+shape2 | min+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1+shape2+shape3 | min | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1+shape3 | min+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape2 | min+shape1+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape2+shape3 | min+shape1 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape3 | min+shape1+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1 | min+scale+shape2+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1+shape2 | min+scale+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1+shape2+shape3 | min+scale | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1+shape3 | min+scale+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape2 | min+scale+shape1+shape3 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape2+shape3 | min+scale+shape1 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape3 | min+scale+shape1+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |

### nsbeta

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | max+min+shape1+shape2 | edge exponent >2 | lean-local (joint two-edge compact slice; reported affine transfer) |
| max | min+shape1+shape2 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| max+shape1 | min+shape2 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| max+shape1+shape2 | min | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| max+shape2 | min+shape1 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| min | max+shape1+shape2 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| min+shape1 | max+shape2 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| min+shape1+shape2 | max | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| min+shape2 | max+shape1 | edge exponent >2 | lean-local (one-edge affine/reflected generalized-beta transfer) |
| shape1 | max+min+shape2 | edge exponent >2 | lean-local (joint two-edge compact slice; reported affine transfer) |
| shape1+shape2 | max+min | edge exponent >2 | lean-local (joint two-edge compact slice; reported affine transfer) |
| shape2 | max+min+shape1 | edge exponent >2 | lean-local (joint two-edge compact slice; reported affine transfer) |


### genbeta

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | scale+shape1+shape2+shape3 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| scale | shape1+shape2+shape3 | interior (regular stratum) | lean-local (fixed-scale power-beta chart) |
| scale+shape1 | shape2+shape3 | interior (regular stratum) | lean-local (held-lower chart, including shape2=1) |
| scale+shape2 | shape1+shape3 | interior (regular stratum) | lean-local (fixed-scale power-beta chart) |
| shape1 | scale+shape2+shape3 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape1+shape2 | scale+shape3 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape1+shape2+shape3 | scale | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape1+shape3 | scale+shape2 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape2 | scale+shape1+shape3 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape2+shape3 | scale+shape1 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |
| shape3 | scale+shape1+shape2 | edge exponent >2 | lean-local (moving log-scale compact slice; reported-scale delta) |

### pareto4

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | min+scale+shape1+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale | min+shape1+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1 | min+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape1+shape2 | min | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape2 | min+shape1 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1 | min+scale+shape2 | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape1+shape2 | min+scale | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape2 | min+scale+shape1 | edge exponent >2 | lean-local (joint extended-real compact slice) |

### fatigue

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | alpha+beta+mu | interior | lean-local (joint extended-real compact fatigue slice) |
| alpha | beta+mu | interior | lean-local (joint extended-real compact fatigue slice) |
| alpha+beta | mu | interior | lean-local (joint extended-real compact fatigue slice) |
| alpha+mu | beta | interior | lean-local (joint fatigue log-excess chart) |
| beta | alpha+mu | interior | lean-local (joint extended-real compact fatigue slice) |
| beta+mu | alpha | interior | lean-local (normal residual; RMS pilot) |
| mu | alpha+beta | interior | lean-local (joint fatigue log-excess chart) |

### pareto3

| Held regime | Free | Truth point | Status |
|---|---|---|---|
| all free | min+scale+shape | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale | min+shape | edge exponent >2 | lean-local (joint extended-real compact slice) |
| scale+shape | min | edge exponent >2 | lean-local (joint extended-real compact slice) |
| shape | min+scale | edge exponent >2 | lean-local (joint extended-real compact slice) |

Support-change targets are not graded closed; none follows from the
regular theorem. Remaining optional support-change rows marked none:
fpareto 35, nsbeta 24, genbeta 17, pareto4 19, fatigue 0, pareto3 8.
Endpoint/edge processes would additionally require the family-specific
edge law, uniform local comparisons and joint nuisance-score limit.

## Copied theorem statements

The surrounding namespace, local notation, and section variables are as in the named module. Statements omit proof bodies only.

### `LocalRootCommon.compact_near_limit`

```lean
theorem compact_near_limit (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {p : InteriorPoint V} (hK : IsCompact K)
    (ht : p.truth ∈ interior K)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ L x q))
    (hi : ∀ q ∈ K, Integrable (fun x ↦ L x q) ν)
    (hc : ∀ x, ContinuousOn (L x) K)
    (hu : ∃ e : X → ℝ, Integrable e ν ∧ ∀ᵐ x ∂ν, ∀ q ∈ K, L x q ≤ e x)
    (hg : ∀ q ∈ K, q ≠ p.truth →
      (∫ x, L x q ∂ν) < ∫ x, L x p.truth ∂ν)
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x, H x p.truth ∂ν) = -Matrix.toEuclideanCLM (𝕜 := ℝ) J)
    (m : EstimatorSequence Ω V) (hf : NearLocal.NearMaximizes s L K m) :
    Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth J ∧
    Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0)
```

### `LocalRootCommon.compact_root_event`

```lean
theorem compact_root_event (s : IIDSample P ν) {L : X → V → ℝ}
    {K : Set V} {p : InteriorPoint V} (ht : p.truth ∈ interior K)
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    (m : EstimatorSequence Ω V) (hc : Consistent P m.estimate p.truth)
    (hf : MaximizesInProbability s L K m) :
    Tendsto (fun n ↦ P {w | ¬ (IsLocalMax (sampleLogLikelihood s L n w) (m.estimate n w) ∧
      ∑ i ∈ Finset.range n, g (s.obs i w) (m.estimate n w) = 0)}) atTop (𝓝 0)
```

### `LocalRootCommon.pilot_root_limit`

```lean
theorem pilot_root_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x, H x p.truth ∂ν) = -(J : V →L[ℝ] V))
    (pilot reference selected : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (hr : Consistent P reference.estimate p.truth)
    (hn : Tendsto (fun n ↦ P {w | ¬ (dist (selected.estimate n w) (pilot.estimate n w) ≤
      dist (reference.estimate n w) (pilot.estimate n w))}) atTop (𝓝 0))
    (hz : Tendsto (fun n ↦ P {w | ∑ i ∈ Finset.range n,
      g (s.obs i w) (selected.estimate n w) ≠ 0}) atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop Z (fun _ ↦ P) Q) :
    Consistent P selected.estimate p.truth ∧
    TendstoInDistribution (rootNError selected.estimate p.truth) atTop Z (fun _ ↦ P) Q
```

### `LocalRootCommon.one_step_limit`

```lean
theorem one_step_limit {Ω' : Type*} [MeasurableSpace Ω']
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → V}
    [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V →L[ℝ] V}
    (h : RelativeScoreLLN.LocalData ν p L g H) (J : V ≃L[ℝ] V)
    (hmean : (∫ x,H x ∂ν) = -(J : V →L[ℝ] V))
    (A : ℕ → Ω → V →L[ℝ] V) (pilot oracle step : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      J.symm (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      A n w (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hA : TendstoInMeasure P (fun n w ↦ A n w-(J.symm : V →L[ℝ] V))
      atTop (fun _ ↦ 0))
    (hCLT : TendstoInDistribution
      (fun n w ↦ J.symm (normalizedScore s (fun x ↦ g x p.truth) n w))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (rootNError step.estimate p.truth) atTop Z (fun _ ↦ P) Q
```

### `LocalRootObservedStep.observed_inverse_consistent`

```lean
theorem observed_inverse_consistent {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H) (s : IIDSample P ν)
    (m : EstimatorSequence Ω V) (hc : Consistent P m.estimate p.truth)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x,H x p.truth ∂ν) = -op J) :
    TendstoInMeasure P
      (fun n w ↦ op (((op).symm (observedInformation s H m.estimate n w))⁻¹))
      atTop (fun _ ↦ op J⁻¹)
```

### `LocalRootObservedStep.observed_one_step_limit`

```lean
theorem observed_one_step_limit [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {p : InteriorPoint V} {L : X → V → ℝ}
    {g : X → V → V} {H : X → V → V →L[ℝ] V}
    (h : LocalLikelihood (ν := ν) p L g H)
    (hm : ∀ q∈Metric.closedBall p.truth h.radius, Measurable (fun x ↦ g x q))
    {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments ν (fun x ↦ g x p.truth) J)
    (hmean : (∫ x,H x p.truth ∂ν) = -op J)
    (pilot oracle step : EstimatorSequence Ω V)
    (hp : BoundedInProbability P (rootNError pilot.estimate p.truth))
    (horacle : ∀ n w, oracle.estimate n w = pilot.estimate n w +
      op J⁻¹ (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w))
    (hstep : ∀ n w, step.estimate n w = pilot.estimate n w +
      op (((op).symm (observedInformation s H pilot.estimate n w))⁻¹)
        (empiricalMean s (fun x ↦ g x (pilot.estimate n w)) n w)) :
    Efficient P step.estimate p.truth J
```

### `LocalRootSupport.no_common_lower_log`

```lean
theorem no_common_lower_log {ν : Measure ℝ} {K : Set V} {p : V}
    (hp : p ∈ interior K) (i : Fin d) {f : ℝ → V → ℝ}
    (hpos : ∀ t > p i, ν (Ioo (p i) t) ≠ 0)
    (hz : ∀ q ∈ K, ∀ x < q i, f x q = 0) :
    ¬ ∃ L : ℝ → V → ℝ, ∀ q ∈ K, ∀ᵐ x ∂ν, Real.exp (L x q) = f x q
```

### `LocalRootSupport.no_common_upper_log`

```lean
theorem no_common_upper_log {ν : Measure ℝ} {K : Set V} {p : V}
    (hp : p ∈ interior K) (i : Fin d) {f : ℝ → V → ℝ}
    (hpos : ∀ t < p i, ν (Ioo t (p i)) ≠ 0)
    (hz : ∀ q ∈ K, ∀ x > q i, f x q = 0) :
    ¬ ∃ L : ℝ → V → ℝ, ∀ q ∈ K, ∀ᵐ x ∂ν, Real.exp (L x q) = f x q
```

### `LocalRootConcave.efficient_compact_limit`

```lean
theorem efficient_compact_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint V}
    {logDensity : X → V → ℝ} {score : X → V} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter logDensity score J)
    {K : Set V} (hK : Convex ℝ K) (hKD : K ⊆ parameter.domain)
    (ht : parameter.truth ∈ interior K) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity K m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J
```

### `FellerParetoLocal.compact_beta_shapes_limit`

```lean
theorem compact_beta_shapes_limit {v a : ℝ} (ha : 0 < a) {w : V} (hw : w ∈ domain)
    (s : IIDSample P (law v a w)) {K : Set V}
    (hK : IsCompact K) (hKD : K ⊆ domain) (ht : w ∈ interior K)
    (m : EstimatorSequence Ω V) (hf : NearLocal.NearMaximizes s (logDensity v a) K m) :
    Consistent P m.estimate w ∧ Efficient P m.estimate w (information w) ∧
      Tendsto (fun n ↦ P {ω | m.estimate n ω ∉ interior K}) atTop (𝓝 0)
```

### `FellerParetoLocal.exists_compact_neighborhood`

```lean
theorem exists_compact_neighborhood {w : V} (hw : w ∈ domain) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ domain ∧ w ∈ interior K
```

### `FellerParetoFixedShapesLocal.compact_limit`

```lean
theorem compact_limit {p r : ℝ} (hp : 0 < p) (hr : 0 < r)
    {t : V} (ht : t ∈ LocScale.domain)
    (s : IIDSample P (LocScale.law (GB2.HeldBetaShapes.loss p r) t))
    {K : Set V} (hK : Convex ℝ K) (hKD : K ⊆ LocScale.sourceDomain)
    (hKtruth : LocScale.toSource t ∈ interior K)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (LocScale.sourceLogDensity (GB2.HeldBetaShapes.loss p r)) K m) :
    Consistent P (fun n ↦ report ∘ m.estimate n) (report (LocScale.toSource t)) ∧
      Efficient P (fun n ↦ report ∘ m.estimate n) (report (LocScale.toSource t))
        (Reparam.targetInformation (jacobian (LocScale.toSource t))
          (LocScale.sourceInformation (GB2.HeldBetaShapes.loss p r) t))
```

### `GB2LocalDerivatives.regularDensity`

```lean
theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian
```

### `GB2LocalDerivatives.scoreMoments`

```lean
theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p)
```

### `GB2LocalDerivatives.mean_hessian`

```lean
theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ y, hessian y p ∂law p) = -op (information p)
```

### `GB2LocalDerivatives.fellerPareto_log_excess_identity`

```lean
theorem fellerPareto_log_excess_identity {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) {p : Parameter} (hp : p ∈ domain) :
    UnivariateML.ShapeFacesFellerPareto.logLikelihood x μ (p 0) (p 3) (p 1,p 2) +
      ∑ i,log (x i-μ) = ∑ i, logDensity (log (x i-μ)) p
```

### `GB2LocalDerivatives.CompactSlice.compact_slice_limit`

```lean
theorem compact_slice_limit {p : Parameter} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 4) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : NearLocal.NearMaximizes s
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GB2.information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0)
```

### `GB2LocalDerivatives.CompactSlice.exists_compact_slice`

```lean
theorem exists_compact_slice {p : Parameter} (hp : p ∈ domain) (e : Fin k ↪ Fin 4) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K
```

### `FatigueHeldAlphaLocal.law_eq_density`

```lean
theorem law_eq_density {b : ℝ} (hb : 0 < b) {q : V} (hq : 0 < q 0) :
    law b q = (volume.restrict (Ioi 0)).withDensity
      (fun t ↦ ENNReal.ofReal (exp (UnivariateML.Fatigue.logDensity ((report q) 0) b t)))
```

### `FatigueHeldAlphaLocal.excess_compact_limit`

```lean
theorem excess_compact_limit {q : V} (hq : 0 < q 0) {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law b q)) {K : Set V}
    (hK : Convex ℝ K) (hKD : K ⊆ model.domain) (ht : q ∈ interior K)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s
      (fun t u ↦ UnivariateML.Fatigue.logDensity ((report u) 0) b t) K m) :
    Consistent P (fun n ↦ report ∘ m.estimate n) (report q) ∧
      Efficient P (fun n ↦ report ∘ m.estimate n) (report q)
        (Reparam.targetInformation (jacobian q) (model.information q))
```

### `FatigueHeldAlphaLocal.moment_pilot_limit`

```lean
theorem moment_pilot_limit {q : V} (hq : 0 < q 0)
    (s : IIDSample P (model.law q)) (hm : ∀ i, Measurable (s.obs i)) :
    Efficient P (fun n ↦ report ∘ (precisionPilot s hm).estimate n) (report q)
      (Reparam.targetInformation (jacobian q) (model.information q))
```

### `FatigueFixedThresholdLocal.regularDensity`

```lean
theorem regularDensity : LocalDensity.RegularDensity domain L S H
```

### `FatigueFixedThresholdLocal.scoreMoments`

```lean
theorem scoreMoments {p : V} (hp : p∈domain) :
    ScoreMoments (νlaw p) (fun y ↦ S y p) (information p)
```

### `FatigueFixedThresholdLocal.mean_hessian`

```lean
theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ y,H y p ∂νlaw p) = -op (information p)
```

### `FatigueFixedThresholdLocal.CompactSlice.compact_slice_limit`

```lean
theorem compact_slice_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (νlaw p)) (e : Fin k ↪ Fin 2) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : NearLocal.NearMaximizes s
      (fun y z ↦ L y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((FatigueFixedThresholdLocal.information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0)
```

### `FatigueFixedThresholdLocal.CompactSlice.exists_compact_slice`

```lean
theorem exists_compact_slice {p : V} (hp : p ∈ domain) (e : Fin k ↪ Fin 2) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K
```

### `FatigueFixedThresholdLocal.log_excess_identity`

```lean
theorem log_excess_identity {p : V} (hp : p∈domain) {x μ : ℝ} (hx : μ<x) :
    L (log (x-μ)) p =
      UnivariateML.Fatigue.logDensity (p 0) (p 1) (x-μ)+log (x-μ)
```

### `GenBetaPowerLocal.regularDensity`

```lean
theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian
```

### `GenBetaPowerLocal.scoreMoments`

```lean
theorem scoreMoments {p : V} (hp : p∈domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p)
```

### `GenBetaPowerLocal.mean_hessian`

```lean
theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ y,hessian y p ∂law p) = -op (information p)
```

### `GenBetaPowerLocal.CompactSlice.compact_slice_limit`

```lean
theorem compact_slice_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (e : Fin k ↪ Fin 3) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : NearLocal.NearMaximizes s
      (fun y z ↦ logDensity y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((GenBetaPowerLocal.information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0)
```

### `GenBetaPowerLocal.CompactSlice.exists_compact_slice`

```lean
theorem exists_compact_slice {p : V} (hp : p ∈ domain) (e : Fin k ↪ Fin 3) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K
```

### `GenBetaPowerLocal.dossier_identity`

```lean
theorem dossier_identity (b z : ℝ) (hb : 0<b) (p : V) :
    UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ b*exp (-exp z)) b (p 1) (p 2) (p 0) +
      (log b+z-exp z) = logDensity z p
```

### `GenBetaPowerLocal.HeldLower.regularDensity`

```lean
theorem regularDensity {b : ℝ} (hb : 0<b) :
    LocalDensity.RegularDensity domain (L b) (S b) (H b)
```

### `GenBetaPowerLocal.HeldLower.compact_limit`

```lean
theorem compact_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {b : ℝ} (hb : 0<b) {p : U} (hp : p∈domain) (s : IIDSample P (law b p))
    {K : Set U} (hK : IsCompact K) (hKD : K⊆domain) (ht : p∈interior K)
    (m : EstimatorSequence Ω U) (hf : NearLocal.NearMaximizes s (L b) K m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information b p) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0)
```

### `GenBetaPowerLocal.HeldLower.exists_compact_neighborhood`

```lean
theorem exists_compact_neighborhood {p : U} (hp : p∈domain) :
    ∃ K : Set U, IsCompact K ∧ K⊆domain ∧ p∈interior K
```

## Validation

All times and RSS below are from /usr/bin/time -v, using the prescribed
CPU reservation and LEAN_NUM_THREADS=1. Wall time includes waiting for
the shared CPU slot. Earlier iteration failures were fixed before
integration. No Mathlib rebuild was requested.

| Check | Wall time | Peak RSS (KiB) | Result |
|---|---:|---:|---|
| Generic compact/pilot/oracle initial check | 4.46 s | 1,862,916 | pass |
| Feller compact fixed-shape transfer standalone | 4.44 s | 1,864,528 | pass |
| Fatigue held-alpha (incl. density identity and pilot) | 4.99 s | 1,908,240 | pass |
| GB2 full regularity and compact slices | 15.78 s | 2,143,964 | pass |
| Fatigue full regularity and compact slices | 23.94 s | 2,272,804 | pass |
| Generalized beta full/slice and held-lower chart | 45.97 s | 2,064,208 | pass |
| Observed one-step wrapper | 20.31 s | 1,850,380 | pass |
| Integration with nine new modules | 2 min 43.31 s | 1,959,516 | pass, 10082 jobs |
| **Final integration (ten new modules)** | **14.34 s** | **1,587,976** | **pass, 10084 jobs** |

The final integration was run with temporary imports at the umbrella
header and returned exit status 0: `Build completed successfully
(10084 jobs).` All temporary imports were removed; `git diff --exit-code
dev/lean/Asymptotics.lean` exited 0. New Lean sources contain no
`sorry`, `admit`, `axiom`, or `native_decide`. No git writes,
commits or board edits were made.

## Remaining obligations at the first checkpoint

The 52 moving-endpoint regular rows cannot instantiate the fixed-ball
real-log assumptions; their correct extended-real local-root theorem
requires a separate proof. The route is specifically (1) compact
extended-real separation in a regular stratum excluding the spike,
(2) root-n localization using a one-sided likelihood comparison even
near observed extremes, (3) shrinking-ball clearance and uniform local
score/Hessian expansion, and (4) projected information identity and
rank including the endpoint coordinate. The edge exponent alone does
not supply these arguments. The optional support-change rows with
critical/Poisson rates likewise remain unproved. Pilot-selected roots
are proved for measurable selections that meet the reference-root
comparison; a multivariate measurable nearest-root selector and
family-specific moment pilots beyond fatigue are not supplied.

The 11 fixed-support rows can be assigned **lean-local**, with
the regular-stratum exclusion of the generalized-beta alias understood.
Nothing in this work claims existence of a global MLE in an unbounded
all-free likelihood.

## Continuation: extended-real compact route

The continuation does not assume a finite real logarithm for a lost-support
competitor. New module `LocalRootExtended.lean` separates two issues.

* `ratio_integral_lt_one` proves strict separation from an integrable
  square-root ratio whose second moment is **at most** one. The strict
  inequality follows from the positive integral of the square of the
  ratio minus one. Mass of a competing density outside the truth support
  may be lost, so equality of the second moment to one is not imposed.
* `log_le_surrogate` holds also at ratio zero (extended logarithm
  bottom). `compact_excludes` uses the real upper surrogate
  t(x)+2(r(x,q)-1), compact Wald and `Excludes.extended_of_dom`.
  Its explicit assumptions are measurability, integrability, continuity
  of the square-root ratios in the compact parameter, an integrable
  upper envelope, second moments at most one, and distinguishability.
* `consistent_of_exclusion` turns the resulting compact gap into
  consistency for measurable extended-log near-maximizers. The truth
  log is only required to be finite almost everywhere. Slack is
  nonnegative total-likelihood slack tending to zero in probability.
* `polynomial_clearance` uses a power bound on lower-edge probability.
  With 0 < beta < 1/2 and beta*alpha > 1, it supplies a positive
  deterministic clearance a(n) tending to zero, with sqrt(n)*a(n)
  tending to infinity and the probability of any observation within
  the clearance tending to zero. Reflection handles upper edges.
  This is a union-bound result and requires no independence beyond the
  IID interface. The polynomial bound is a hypothesis and has not been
  instantiated in these six families.

The next analytic requirement is not an assumption of finite real log
likelihood on K. Rather, construct a real upper comparison that agrees
with the genuine likelihood at the tight quadratic oracle. For the
Pareto clan, on positive excess d the common kernel is

    A + m log d - b log(1 + c d^gamma).

Its gap derivative is

    (m - b c gamma d^gamma / (1+c d^gamma))/d.

The regular stratum gives m>1. Take a fixed neighbourhood small enough to
bound m away from zero and the other parameters away from their singular
faces, then choose a small cutoff R with b c gamma R^gamma <= m.
On (0,R] the kernel is increasing. This allows the smooth-gap extension
from `FrechetMajorant` to dominate all feasible competitors near the
endpoint and all infeasible (bottom) competitors, while agreeing with
the log likelihood at parameter perturbations smaller than the clearance.
The derivative envelope and endpoint information identity must still be
verified; mere small-gap monotonicity does not prove them.

The analogous calculations for the other families use the following
gap behaviour (these are analytic observations, not assertions of new
Lean family instances):
 
| Family | Moving-edge log singularity | Expected score / curvature order |
|---|---|---|
| fpareto | (shape2*shape3-1) log d | d^-1 / d^-2 |
| pareto4 | (shape2-1) log d | d^-1 / d^-2 |
| pareto3 | (shape-1) log d | d^-1 / d^-2 |
| nsbeta | (shape1-1) log lower gap and (shape2-1) log upper gap | inverse respective gap / squared inverse gap |
| genbeta | (shape2-1) log upper gap | inverse respective gap / squared inverse gap |
| fatigue | -beta/(2 alpha^2 d) - (3/2) log d | d^-2 / d^-3; inverse moments needed |

The fixed-support shape information already proved is insufficient
for a free endpoint; the endpoint score must be appended before
taking a principal submatrix in reported coordinates. Boundary terms
in normalization differentiation must also vanish, and a continuous,
integrable envelope for the *majorant* Hessian must be proved over
the whole fixed local ball, not merely on the final feasible
shrinking ball. None of the moving-support rows is promoted by these generic steps alone; the concrete proofs below supply additional hypotheses.

### Concrete moving-threshold Pareto-clan progress

The extended-real route is now implemented for the common Feller–Pareto
law with physical threshold `mu`, scale `s`, power `gamma`, lower
beta shape `p` (dossier shape3), and upper beta shape `q` (dossier
shape1). Pareto IV is the restriction p=1, and Pareto III is p=q=1.
The density is zero on x<=mu, and agrees on x>mu with the existing
GB2 log-excess objective minus log(x-mu). The normalized physical
law is the pushforward of the GB2 log-observation law by
y -> mu+exp(y), checked by the one-dimensional change of variables.
This uses the existence-library log-likelihood formulas rather than
a different density.

`ParetoClanMovingLaw` proves normalization, continuity across the
moving edge when the lower exponent is >2, identifiability (support
identifies mu, and the GB2 log law identifies the remaining
parameters), integrability of the truth log, and an integrable
physical-density envelope on **every compact subset of the regular
domain**. The envelope is constant on a bounded interval containing
all thresholds, zero to its left, and C(2/x)^(1+epsilon) for
sufficiently large x, choosing epsilon as the positive minimum
upper-tail rate on the compact. Near the edge the density is bounded
by C d^(p*gamma-1), giving mass <= C t^(p*gamma) in a truth-edge
window of size t. This discharges the polynomial-clearance assumption
for the entire Pareto clan.

`LocalRootDensityRatio` derives the surrogate second moment bound,
integrability and distinguishability directly from normalized
nonnegative densities and their integrable common density envelope.
The ratio is totalized as one outside the truth support, which is a
true null set. This also avoids falsely equating the truncated ratio
second moment to one.

`ParetoClanMovingConsistency.compact_consistent_slice` is a fully
proved consistency theorem for any continuous injective chart of
held-coordinate slices of this clan. `compact_interior_slice` and
`exact_localMax_event` prove interiority and (for exact fits)
positive likelihood and a local maximum of the actual real
log-likelihood on its feasible open region. These parts apply to
all 28 regular moving-threshold Feller/Pareto III/Pareto IV rows;
the joint Gaussian limit is a separate issue.

For the threshold-only slice, `ParetoClanThresholdScore` adds the
threshold score and Hessian in the log-excess observation y:

    A(y) = gamma*(p-(p+q)*sigmoid(gamma*(y-log s)))
    k(y) = gamma^2*(p+q)*u*(1-u)
    S_mu(y) = (1-A(y))*exp(-y)
    H_mumu(y) = (1-A(y)-k(y))*exp(-2*y)
    I_mu = E[S_mu^2] > 0.

The mean score and Bartlett identity are proved by integration by
parts of exp(-y) times the log-excess density, and of
(A(y)-1)*exp(-2*y) times the density respectively. The tail boundary
terms vanish at both infinities by the strict lower-exponent condition
and the positive upper rate. This supplies the actual physical
threshold information, not an information parameter postulated by
hypothesis. The Gaussian score theorem is `scoreMoments`.

`LocalRootClip.smoothGap_relative_bounds` proves global logarithmic
derivative bounds for the Frechet smooth gap. In contrast to the old
absolute derivative bounds, the new bounds only require inverse-gap
second moments in the Pareto clan. The first derivative in absolute
value is <= (88/h)*smoothGap h y, and the second <= (64/h^2)*smoothGap h y.
The smooth-gap kernel majorizes the extended log and agrees once the
candidate gap is above cutoff. The observation-dependent cutoff is
min(exp(y)/2,R), where R is a small deterministic radius in the
increasing part of the log kernel. The threshold Hessian envelope is
C*(4 exp(-2y)+R^(-2)), integrable exactly under p*gamma>2.
`ParetoClanThresholdMajorant.localLikelihood` constructs all the
LocalLikelihood data from these facts.

`LocalRootMovingLimit.compact_limit_of_majorant` compares an arbitrary
consistent compact near fit with the tight quadratic oracle: the
majorant need only agree with the actual likelihood within the
clearance, and dominate competitors throughout K. It uses
RelativeScoreLLN and the existing vanishing-slack moving-support
quadratic comparison. This is the missing generic bridge from compact
extended-real consistency to the local Gaussian limit.

The resulting threshold-only theorem is:

```lean
theorem compact_limit {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (s : IIDSample P (GB2.law p)) {K : Set U} (hK : IsCompact K)
    (ht : (truth t).truth∈interior K) (m : EstimatorSequence Ω U) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fitLog t p) K m slack) :
    Consistent P m.estimate (truth t).truth ∧ Efficient P m.estimate (truth t).truth (information p) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0)
```

Here U=EuclideanSpace ℝ (Fin 1), V=GB2.Parameter, truth t is the
physical threshold, and information is the 1x1 matrix I_mu. For example
one may choose any positive-radius closed ball of the threshold about
truth. The score equation for exact restricted maximizers is proved by
`ParetoClanThreshold.exact_root_event` and the pilot-root transfer by
`ParetoClanThreshold.pilot_root_limit`: a measurable selected score root
whose distance to a root-n tight pilot is no greater than that of a
measurable exact compact reference fit with probability tending to one
has the same limit. The reference and selected estimates are required to
be measurable, as in the original generic theorem.


### Joint moving-threshold theorem (final continuation result)

The full physical-coordinate information is the covariance of
the five-dimensional score (S_mu, S_gamma, S_p, S_q, S_s),
where the last four components are the existing GB2 reported-coordinate
scores at log-excess y. The order is (min, shape2, shape3, shape1,
scale) for Feller–Pareto. Pareto IV holds p=1 and Pareto III holds
p=q=1; select the remaining coordinates, including the threshold.
The information of each held slice is the principal submatrix on
its free coordinates, in that order. This is not a diagonal approximation.

* `ParetoClanJointScore`: the inverse-gap pole in S_mu as y tends to
  negative infinity cannot be cancelled by the remaining GB2 scores;
  this proves full rank, and integration by parts proves the mixed
  Bartlett identity.
* `ParetoClanJointMajorant`: differentiates the clipped physical log
  density twice, including all mixed entries.
* `ParetoClanJointEnvelope`: bounds the matrix norm by a constant times
  1 + |y|^2 + exp(-2y), with mixed terms controlled by the arithmetic–
  geometric mean inequality. These moments are genuinely integrable
  under gamma*p>2.
* `ParetoClanJointLocal`: constructs local regularity and the mean
  Hessian identity. `ParetoClanJointLimit` constructs a positive compact
  radius with uniform upper domination, applies extended compact
  consistency and shrinking-ball clearance, and restricts the
  information and score to an arbitrary coordinate embedding.

The checked joint statement (W=EuclideanSpace ℝ (Fin 5),
F=EuclideanSpace ℝ (Fin k), V=GB2.Parameter) is:

```lean
theorem compact_slice_limit {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1)
    (t : ℝ) (e : Fin k ↪ Fin 5) (s : IIDSample P (GB2.law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p)) ((information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0)
```


`exists_compact_slice` supplies K, and `exact_localMax_event`
in the moving consistency module proves actual feasible local maxima
for exact compact maximizers. The joint limit is conditional only on
the specified measurable compact near fit and its vanishing total
log-likelihood slack, not on consistency or rank assumptions.
The joint score-equation event, joint pilot selector and joint observed
one-step specialization have not separately been packaged as theorems.
The threshold-only observed-one-step transfer requires measurable
auxiliary score and information sequences satisfying the stated
evaluation identities; construction of those auxiliary sequences
is not yet checked. The generic fixed-support transfer is available,
but no Pareto-clan moment pilot is claimed.

## Outstanding targets after Pareto continuation (historical checkpoint)

The ledger above now records 39 lean-local rows. The unresolved 24
regular rows are the 12 nsbeta moving-endpoint rows, 8 genbeta
moving-upper-endpoint rows and 4 fatigue moving-threshold rows.
The generic extended-real comparison does not by itself prove their
family-specific compact separation, majorant envelopes, mean Hessian
identities and information rank. For nsbeta the fixed opposite edge
may have exponent below 1, requiring a singular but integrable
density envelope; for genbeta a free power requires differentiating
the upper gap 1-(x/scale)^power and excluding the power alias; for
fatigue the threshold curvature contains an inverse-cube gap and
the proof needs inverse moments and mixed threshold/shape identities.
These are outstanding proofs, not counterexamples to local
normality. The optional support-change rows remain open.

## Continuation validation

Each check was run singly through `/tmp/umvl-cpu/run4`,
with nice -n 10 and LEAN_NUM_THREADS=1. Wall times include wrapper
queue time; memory is peak RSS in KiB from GNU time.

| Module | Wall seconds | Peak RSS KiB |
|---|---:|---:|
| LocalRootExtended | 38.86 | 1,854,152 |
| LocalRootDensityRatio | 26.10 | 1,855,412 |
| LocalRootClip | 6.00 | 1,913,408 |
| LocalRootMovingLimit | 6.10 | 1,899,088 |
| ParetoClanMovingLaw | 3.08 | 1,931,136 |
| ParetoClanMovingConsistency | 5.80 | 1,852,288 |
| ParetoClanThresholdScore | 4.06 | 1,901,380 |
| ParetoClanThresholdMajorant | 4.40 | 1,933,824 |
| ParetoClanThresholdLimit | 4.46 | 1,939,576 |
| ParetoClanJointScore | 3.34 | 1,910,200 |
| ParetoClanJointMajorant | 8.73 | 2,054,376 |
| ParetoClanJointEnvelope | 6.33 | 1,917,012 |
| ParetoClanJointLocal | 7.84 | 1,943,024 |
| ParetoClanJointLimit | 3.65 | 1,909,304 |
| Integrated Asymptotics build | 11.43 | 1,600,112 |

The integrated build with all fourteen continuation modules temporarily
imported succeeded: `Build completed successfully (10284 jobs).`


## Continuation 2026-12-05: fatigue moving threshold

Four new modules complete every regular fatigue row, with all-free
coordinate order (mu, alpha, beta). The excess law is the existing
fatigue law on log-excess y, pushed forward by mu+exp(y); the
density is checked against the existence library's physical
log-density. `FatigueMovingLaw` proves all inverse-gap moments
using the already checked normal-residual profile moments. In
particular the fourth inverse moment gives
P(X<=mu+a) <= a^4 E[(X-mu)^(-4)], enabling n^(-1/3)
clearance wider than root-n. There is no artificial polynomial
edge restriction on alpha or beta.

The score is (S_mu, S_alpha, S_beta), with
S_mu=(1-A(y))*exp(-y), A=the observation derivative of the
fixed-threshold log-excess density. The physical threshold
Hessian is (1-A+A')*exp(-2y), containing the inverse-cube
gap term. The mixed entries are minus the observation
derivative of each shape score times exp(-y).
The threshold score has an inverse-square pole with nonzero
coefficient -beta/(2 alpha^2); clearing denominators in a purported
linear score relation and evaluating the polynomial at five
distinct positive gaps proves this pole cannot cancel the shape
scores. Hence joint information is positive definite. Integration
by parts with the exponentially weighted log-excess density
proves both threshold and mixed Bartlett identities, using
superexponential tails to evaluate all boundary terms.

`FatigueMovingLocal` constructs the smooth-gap majorant,
joint Hessian and a compact-uniform polynomial envelope in
1+exp(y)+exp(-y), using its finite moments of every order.
`FatigueMovingConsistency` proves the extended physical density is
continuous at the moving edge, normalized, identifiable, and has
an integrable compact envelope (bounded central part and x^-2
tail). It proves compact extended-real near consistency and
actual strictly feasible local maxima for exact compact fits.
`FatigueMovingLimit` constructs the compact slice and applies
the extended comparison using uniform near-edge monotonicity,
shrinking-ball clearance and projected relative score LLN.

The checked statement is:

```lean
theorem compact_slice_limit {p : V} (hp : p∈domain)
    (t : ℝ) (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ fitLog t y (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
      Efficient P m.estimate (Held.freeTruth e (report t p)) ((jointInformation p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w∉interior K}) atTop (𝓝 0)
```


Here the information is the actual covariance of the physical
score vector, restricted to free coordinates; all four held
regimes with mu free follow without further assumptions.
No global MLE, measurable nearest-root construction, or new
full-coordinate moment pilot is claimed.

The four-module integrated `lake build Asymptotics` passed
(10406 jobs), 21.81 s and peak RSS 1,626,324 KiB; intermediate
builds (10400, 10402, 10404 jobs) passed in 29.70, 12.71, 9.90 s.
The final limit standalone check took 9.12 s, 1,913,288 KiB.
All checks used /tmp/umvl-cpu/run with LEAN_NUM_THREADS=1 and
nice -n 10. At this checkpoint 43 regular rows are lean-local;
the 8 genbeta and 12 nsbeta rows remain to be closed.


## Continuation 2026-12-05: genbeta and one-edge nsbeta

For generalized beta, transform fixed observations by Y=-log X,
write the threshold t=-log(scale), and let z=log(Y-t) at truth.
The existing GenBetaPowerLocal law in z has coordinates (power,
lower shape, upper shape). The candidate log-density on Y is zero
density outside Y>t and, within, the log-excess criterion minus z.
The checked physical likelihood identity `dossier_fitLog` adds
the observation-only constant Y to recover the original existence
library likelihood. `dossier_near_iff` proves this preserves the
extended compact near maximizer comparison.

The lower-edge exponent on Y is exactly the upper beta shape q>2.
The law, compact density envelope (bounded central and inverse-square
tail), support identifiability and clearance are proved. The power
alias q=1 is excluded automatically by q>2. The threshold score
is (1-A(z))*exp(-z), with A=1-power*lower*exp(z)+
(q-1)*power*r(power,z); the threshold curvature is
-(q-1)*power^2*h(power,z)*exp(-2z). The mixed entries are the
negative observation derivatives of the three nuisance scores times
exp(-z). All Bartlett identities, rank and integrability are checked.
The uniform joint Hessian bound is C*(1+exp(z)+exp(-2z)); the
absolute smooth-gap derivative bounds control the potentially
dangerous exp(clipped-log-gap) factors, preserving the sharp q>2
condition. The four modules GenBetaMovingLaw/Local/Consistency/Limit
instantiate the extended compact route and its definite joint
information. The reported scale uses exp(-t) and the checked
Jacobian congruence from Reparam.Delta.

The checked reported theorem is:

```lean
theorem reported_dossier_limit {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    (t : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (law p))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog t y (freeChart t p e q)) K m slack) :
    Efficient P (fun n ↦ reportedMap e ∘ m.estimate n)
      (reportedMap e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e))
```


For nsbeta with one endpoint fixed, the shifted unit-power generalized
beta (power=1 held) gives the required slice, including an arbitrary
positive shape at the opposite fixed edge. With the upper endpoint
held, reflection interchanges beta shapes. `NSBetaOneEdgeLocal`
checks beta pushforward normalization, affine/reflected datum law,
dossier likelihood equality, and the physical endpoint Jacobian
(-width for a moving upper endpoint, +width for a moving lower
endpoint). Thus the singular fixed opposite-edge density need not
be bounded in physical x; the transformed Y density envelope from
GenBetaMovingConsistency is integrable. No restriction on the fixed
opposite shape beyond positivity is imposed. The eight one-edge
rows inherit the compact theorem and information congruence; the
four two-edge rows still require a joint argument.

The integrated genbeta build passed (10414 jobs, 10.77 s,
1,626,984 KiB). The NSBetaOneEdgeLocal standalone check passed.
No existing Lean files were permanently changed.


## Continuation 2026-12-05: both endpoints free in nsbeta

The last four rows (all free; held shape1; held shape2; held both
shapes) are handled in a fixed affine truth chart with standardized
endpoints 0,1. Use the logit observation y of the standardized beta
variate u=sigmoid(y); the exact law is GB2 log law with power and
scale one and beta shapes a,b. Both a,b>2 are required, exactly the
regular two-moving-edge condition.

The actual standardized score in order (min,max,shape1,shape2) is

    S_min = b - (a-1)*exp(-y)
    S_max = (b-1)*exp(y) - a
    S_a   = psi(a+b)-psi(a)+log(sigmoid(y))
    S_b   = psi(a+b)-psi(b)+log(1-sigmoid(y)).

The first two scores have distinct inverse-gap poles at opposite
ends. Multiplying a purported constant linear combination by
exp(y) at negative infinity and exp(-y) at positive infinity
eliminates both endpoint coefficients; the existing beta-shape
score rank eliminates the rest. The score has finite second moments
since the logit law has both exponential moments of order two.

`NSBetaJointScore` proves normalization of the score and both
mixed Bartlett identities by integration by parts. With f the
logit truth density, the transport functions are
(1+exp(-y))*f and (1+exp(y))*f; their derivatives are respectively
-S_min*f and -S_max*f. Multiplying by each score and integrating
gives the mixed identities; all boundary terms vanish under a,b>2.
The remaining shape block reuses GB2's beta-shape identities.

`NSBetaJointLocal` clips both observed gaps at half the respective
truth gaps. The normalized width is unmodified; the positive
shape-minus-one coefficients guarantee that replacing either log
gap by its smooth majorant only increases the objective.
The Hessian's endpoint block is explicitly differentiated. The
whole matrix is dominated on any compact strict-domain
neighbourhood by a constant times
1+(1+exp(-y))^2+(1+exp(y))^2. This is an integrable envelope under
the sharp shape restrictions. The relative score local data and
the full negative expected Hessian identity are checked.

`NSBetaJointLaw` uses a continuous clamped-power physical density
equal to the normalized beta affine density. Its support endpoints
identify min/max, and the logit law identifies the shapes.
Compact density separation uses an integrable bounded interval
envelope (both moving-edge densities vanish continuously).
The actual log likelihood is extended by bottom outside the
positive density region. Exact compact maximum feasibility and
local maximality are formally proved.

`NSBetaJointLimit` proves both polynomial marginal edge bounds,
chooses the smaller of two clearance radii wider than root-n,
and applies the common extended-real compact comparison.
The reported coordinates are recovered by multiplying the endpoint
increments by the physical width and keeping the shapes unchanged.
The physical information is the inverse-Jacobian congruence of
the standardized score covariance, restricted to the free entries.

The checked final statement in reported coordinates is:

```lean
theorem reported_dossier_limit {a b : ℝ} (ha : 2<a) (hb : 2<b)
    (l w : ℝ) (hw : 0<w) (e : Fin k ↪ Fin 4) (s : IIDSample P (law a b))
    {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (truth a b)) (regularRadius ha hb))
    (ht : Held.freeTruth e (truth a b)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ→Ω→ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog l w y (freeChart a b e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (truth a b)) ∧
    Efficient P (fun n ↦ reportedMap l w e ∘ m.estimate n)
      (reportedMap l w e (Held.freeTruth e (truth a b)))
      (Reparam.targetInformation (reportedJacobian w e) ((information a b).submatrix e e))
```

For completeness the final one-edge transfer statement is:

```lean
theorem compact_slice_limit {p : V} (hp : p∈GenBetaPowerLocal.positiveDomain)
    (hreg : 2<p 2) (hpow : p 0=1)
    (h t : ℝ) (reflect : Bool) (e : Fin k ↪ Fin 4) (hheld : (1:Fin 4)∉range e)
    (s : IIDSample P (GenBetaPowerLocal.law p)) {K : Set F} (hK : IsCompact K)
    (hKD : K⊆Metric.closedBall (Held.freeTruth e (report t p)) (regularRadius hp hreg t))
    (ht : Held.freeTruth e (report t p)∈interior K)
    (m : EstimatorSequence Ω F) (slack : ℕ→Ω→ℝ)
    (hs0 : ∀ n w,0≤slack n w) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (fun y q ↦ dossierLog h t y reflect (freeChart t p e q)) K m slack) :
    Consistent P m.estimate (Held.freeTruth e (report t p)) ∧
    Efficient P (fun n ↦ reportedMap h reflect e ∘ m.estimate n)
      (reportedMap h reflect e (Held.freeTruth e (report t p)))
      (Reparam.targetInformation (reportedJacobian reflect e (Held.freeTruth e (report t p)))
        ((jointInformation p).submatrix e e))
```


The eight one-edge rows need only the moving-edge shape >2; the
two-edge theorem requires both shapes >2. The affine/reflected
and log-scale information congruences are checked, rather than
interpreting a chart information matrix as a physical one.

### Final validation of the 24-row continuation

All thirteen new modules have checked without prohibited proof
placeholders. The integration build included all thirteen new modules
and all already merged Pareto and generic local-root modules.
Intermediate integration builds and final peak RSS (GNU time,
KiB; wall times include reservation wait):

| Integrated checkpoint | Jobs | Wall seconds | Peak RSS KiB |
|---|---:|---:|---:|
| Fatigue all four modules | 10406 | 21.81 | 1,626,324 |
| Genbeta law and score | 10408 | 18.17 | 1,769,120 |
| Genbeta local data | 10410 | 17.01 | 1,735,484 |
| Genbeta consistency | 10412 | 9.73 | 1,626,280 |
| Genbeta reported limit | 10414 | 10.77 | 1,626,984 |
| NSBeta one-edge transfer | 10416 | 10.87 | 1,604,532 |
| NSBeta joint score | 10418 | 12.78 | 1,653,596 |
| NSBeta joint local data | 10420 | 26.96 | 1,780,304 |
| NSBeta joint law / compact separation | 10422 | 9.24 | 1,659,108 |
| **Final integration** | **10424** | **10.42** | **1,627,844** |

The final two-edge limit standalone check took 3.56 s, peak RSS
1,950,452 KiB. All final build and iteration commands used
`/tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1`,
one Lean command at a time. The final build returned status 0:
`Build completed successfully (10424 jobs).` Temporary umbrella
imports were removed again, and the umbrella diff is empty.
No commit, board edit, or coverage CSV edit was made.

The current report ledger records **63/63 lean-local regular rows**.
These are compact local-root/near-maximizer results. Exact compact
maxima are local maxima on the feasible open region; the score
equations follow from the differentiable log kernels. No theorem
here asserts an all-free global MLE for an unbounded likelihood.
The optional support-change regimes and additional family-specific
pilot-selection or one-step specializations are not promoted by
this regular-row continuation.

## Continuation (2026-12-05): nonregular moving support

Scope: the **96** status-none CSV entries at `edge exponent =2` and
`0<edge exponent <2` in the five families below, not the separate exact
submodels or other face points. There are 48 held/free patterns, each with
two original CSV entries. Fatigue has no such entries. The prior 63
regular rows are unchanged. The subcritical entry is split into three
truth strata in this ledger; a partial split is not a closure of the
original entire CSV entry.

### Common edge statements and correction

Write the inward distance from the true edge as D, and use
`F_D(d) ~ c d^alpha` at zero (c positive). The new common module
`SupportEdgeCommon` proves the density-to-CDF implication for density
asymptotic to C d^(alpha-1), with c=C/alpha, and the minimum extreme
law. The survival limit of n^(1/alpha) min(D_i) is exp(-c t^alpha)
for t >= 0. In physical upper-endpoint coordinates the error is the
negative of this inward distance; for a lower endpoint it is positive.
These statements require no second moments or regular nuisance score
assumptions.

The finite-sample contact mechanism is different on the three
subcritical strata.

* alpha < 1: the positive-density likelihood diverges as the endpoint
  approaches the extreme observation from the feasible side. For each
  fixed positive nuisance value with fitted exponent <= 1, the endpoint
  likelihood is strictly increasing toward contact. This excludes any
  positive-likelihood interior local maximum in a sufficiently small
  neighbourhood of a subunit truth (continuity of the fitted exponent).
  The generic checked `SupportEdgeCommon.not_joint_local_max`
  transfers strictly improving endpoint slices to exclusion of a joint local maximum.
  The extreme statistic instead has the Weibull extreme law above.
* alpha = 1: **the fixed-nuisance likelihood does not diverge**; the
  contact supremum is finite. The strict monotonicity still excludes an
  interior local maximum at fitted exponent one. If the exponent is
  held, this excludes a local root regardless of the remaining free
  coefficients. If the exponent is free, this argument does **not**
  exclude a sequence of local maxima with fitted exponent > 1
  converging to a unit-edge truth. The all-free likelihood can still
  diverge at nearby subunit nuisance values. No general assertion of
  nonexistence of a local root at a unit truth is made for these slices.
* 1 < alpha < 2: a held-nuisance endpoint local maximum exists and the
  canonical scaled outward estimate converges to the Poisson score
  root, the argmax of the existing Endpoint Poisson likelihood. The
  analogous critical endpoint law is Gaussian.

The conditional nuisance prescription needs care: in the strict-support
density representatives of these Lean modules, fixing the endpoint
exactly to any sample observation gives an identically zero product
over all nuisance values (the checked contact-zero lemmas). The dossier
endpoint convention instead gives infinite contact density below one,
and a finite positive one at one. Neither the raw strict-support
product nor an infinite contact product gives an informative conditional
maximization problem below one. One must specify a conditional density
given the extremal observation (or explicitly remove the extremal
observation and specify the objective). Its nuisance consistency and
asymptotic law are not proved here. The corrected rows below certify
the failure of the predicted positive-likelihood interior root and
the replacement **endpoint** estimator; they do not assert a conditional
nuisance estimator theorem.

### Feller–Pareto, Pareto III, Pareto IV

New modules: `ParetoClanEdge`, `ParetoClanEdgeScore`,
`ParetoClanEdgeFit`, `ParetoClanFractionalScore`,
`ParetoClanFractionalResidual`, `ParetoClanFractionalFit`.
Use the already merged physical law, with (s,gamma,p,q) =
(scale,shape2,shape3,shape1) for Feller–Pareto; restrict p=1 for
Pareto IV, and p=q=1, gamma=shape for Pareto III. Thus alpha=p gamma
and

    f(mu+d) = C d^(alpha-1) / (1+s^(-gamma) d^gamma)^(p+q),
    C = gamma / (B(p,q) s^alpha), c=C/alpha.

The checked `positive_gap_formula`, `edge_law`, `edge_density`,
`likelihood_spike`, `likelihood_strictMono`, `unit_likelihood_bound`,
and `physical_minimum_limit` give the actual physical density, contact
escape and endpoint extreme distribution. The denominator tends to one,
which supplies the edge envelope/ratio even for arbitrarily small
positive gamma. These complement the existence-library
`AE6ParetoContact`, `Endpoint2FellerPareto*`,
`Endpoint3FellerPareto*`, `Endpoint2ParetoIII/IV` and
`Endpoint3ParetoIII/IV`; no existing law or escape file was edited.

For the critical root, decompose the actual outward score into
(alpha-1)/d minus the positive residual R(d). The checked first
Bartlett identity centers this score. At alpha=2, R is square
integrable, and the shifted residual is negligible with derivative
envelope K d^(beta-2), beta=min(gamma,1). The actual normalized
score has Gaussian mean -cv and variance c at outward displacement
v/sqrt(n log n). A negative score at the right bracket, positive
score at the left and strict negative curvature provide a feasible
local maximum and score root. A countable first-good bracket selector
makes the statistic measurable.

For the fractional root, the inverse-distance term has the Poisson
crossing law. R need not be square-integrable (notably some
Feller–Pareto truths with small gamma). The new truncation/residual
modules split at M/r_n; the near term has negligible first moment,
the centered far term has negligible second moment using the
truncated power bound, and the shifted residual uses the same
derivative envelope away from near-contact events. There is
**no extra restriction alpha+min(gamma,1)>2** in the final root
theorem. The finite-sample score is strictly decreasing on suitable
brackets to the right of contact with probability tending to one;
the selected root maximizes the actual log likelihood locally,
not a substituted inverse-gap objective.

Checked final endpoint statements (V is the existing GB2 chart,
ordered gamma,p,q,s; `fit` is the outward shift, so the physical
reported min is mu0-fit):

**ParetoClanEdgeFit.fit_localMax_prob**

```lean
theorem fit_localMax_prob {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ ((∀ i : Fin n,0<sample.obs i w+fit hp ha sample n w) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) (fit hp ha sample n w) ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+fit hp ha sample n w))=0)}) atTop (𝓝 0)
```

**ParetoClanEdgeFit.critical_fit_limit**

```lean
theorem critical_fit_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (sample : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*fit hp ha sample n w)
      atTop id (fun _ ↦ P)
      (gaussianReal 0 ((ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)/2)⁻¹).toNNReal)
```

**ParetoClanFractionalFit.fit_localMax_prob**

```lean
theorem fit_localMax_prob {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) :
    Tendsto (fun n : ℕ ↦ P.real {w | ¬ ((∀ i : Fin n,0<sample.obs i w+fit hp ha sample n w) ∧
      IsLocalMax (localLogLikelihood p (fun i : Fin n ↦ sample.obs i w)) (fit hp ha sample n w) ∧
      (∑ i : Fin n,outwardScore p (sample.obs i w+fit hp ha sample n w))=0)}) atTop (𝓝 0)
```

**ParetoClanFractionalFit.fractional_fit_limit**

```lean
theorem fractional_fit_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (sample : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n w ↦ rate p n*fit hp ha sample n w)
      atTop (Endpoint.poissonRoot (exponent p)) (fun _ ↦ P) (Endpoint.poissonLaw (exponent p))
```

### Nonstandard beta

The edge law is exactly the affine beta law on (L,U), with width
W=U-L. At the lower edge alpha=a=shape1, c=1/(a B(a,b) W^a);
at the upper edge use b=shape2 and swap a,b. The opposite exponent
can be any positive number, including below one when that edge is
held. The checked normalized density ratio supplies the envelope
without needing a bounded density at the fixed opposite endpoint.
The reflected density identity gives the upper-contact results from
the lower ones. The contact spikes and monotonicity are checked in
`NSBetaEdge.leftLikelihood_spike` and
`leftLikelihood_strictMono`; `unit_likelihood_bound` establishes
the finite unit-contact bound. `lower_minimum_limit` and
`upper_minimum_limit` are physical sample-extreme laws.

When only one endpoint is free, with both shapes fixed, set d to
the distance from the opposite fixed edge. The normalized width
criterion is exactly a positive multiple of the existing
power-beta width criterion with pseudo-shape 1+(alpha-1)/b,
where b is the fixed opposite-edge shape (swapped at the upper
edge). The criterion has a unique feasible strict maximum for
alpha>1, not just an asymptotic score approximation.
`widthFit_physical_max`, `lowerFit_max`, `upperFit_max`,
and both `Fit_data_only` lemmas identify the actual estimator.
Use the true-width-normalized data for the limit, then multiply
the increment by W, with a minus sign for the lower edge.
The critical variance in physical coordinates is W²/c_unit,
where c_unit=1/(2 B(2,b)); the fractional rate is
(c_unit n)^(1/alpha) with c_unit=1/(alpha B(alpha,b)),
and the limit is the existing Poisson root multiplied by ±W.

**NSBetaEdge.lower_fit_fractional**

```lean
theorem lower_fit_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : 1<z 2) (ha2 : z 2<2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Endpoint.poissonLaw_probability (z 2)
    TendstoInDistribution (fun n w ↦ Edge.scale (coefficient (z 2) (z 3)/z 2) (z 2) n*
      (lowerFit hz sample n w-z 0)) atTop
      (fun w ↦ -(z 1-z 0)*Endpoint.poissonRoot (z 2) w) (fun _ ↦ P) (Endpoint.poissonLaw (z 2))
```

**NSBetaEdge.upper_fit_fractional**

```lean
theorem upper_fit_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : 1<z 3) (ha2 : z 3<2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := Endpoint.poissonLaw_probability (z 3)
    TendstoInDistribution (fun n w ↦ Edge.scale (coefficient (z 3) (z 2)/z 3) (z 3) n*
      (upperFit hz sample n w-z 1)) atTop
      (fun w ↦ (z 1-z 0)*Endpoint.poissonRoot (z 3) w) (fun _ ↦ P) (Endpoint.poissonLaw (z 3))
```

**NSBetaEdge.lower_fit_critical**

```lean
theorem lower_fit_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : z 2=2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(lowerFit hz sample n w-z 0))
      atTop (fun x ↦ -(z 1-z 0)*x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 3)/2)⁻¹).toNNReal)
```

**NSBetaEdge.upper_fit_critical**

```lean
theorem upper_fit_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {z : W} (hz : z 0<z 1 ∧ 0<z 2 ∧ 0<z 3)
    (ha : z 3=2) (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(upperFit hz sample n w-z 1))
      atTop (fun x ↦ (z 1-z 0)*x) (fun _ ↦ P)
      (gaussianReal 0 ((coefficient 2 (z 2)/2)⁻¹).toNNReal)
```

### Generalized beta

Use inward log distance d=log(S/X), with gamma=shape3,
p=shape1 and q=shape2=alpha. The exact log-distance density is

    gamma/B(p,q) exp(-gamma p d) (1-exp(-gamma d))^(q-1).

Its edge density coefficient is gamma^q/B(p,q).
The contact spike, monotonicity and finite unit bound apply also
to the physical likelihood, because the log-data Jacobian is
independent of the fitted parameters. `reported_extreme_limit`
transfers the inward log-distance extreme to the physical scale
ratio. At q=1 the shape1/shape3 alias is present if both are free;
the kernel depends only on their product. This is not a
regular identifiable nuisance problem.

With power and both beta shapes held, the exact transformed
distance 1-(X/S)^gamma is Beta(q,p). The existing width estimator
therefore applies exactly, as established by
`logDensity_power_width`, `thresholdFit_max` and
`scaleRatio_eq_thresholdFit`. Transform the ratio back by
raising it to 1/gamma. The physical scale increment is S times
the displayed ratio increment, so the critical physical variance
is S²/(gamma² c_unit), c_unit=1/(2 B(2,p)). The fractional
canonical limit for that physical increment is S/gamma times
the Poisson root using c_unit=1/(q B(q,p)). This reuses the
beta width theorem, with no new numerical approximation.

**GenBetaEdge.reported_fractional**

```lean
theorem reported_fractional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (hb : p 2<2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    TendstoInDistribution (fun n w ↦ Edge.scale (NSBetaEdge.coefficient (p 2) (p 1)/p 2) (p 2) n *
      (scaleRatio hp sample n w-1)) atTop
      (fun w ↦ (p 0)⁻¹*Endpoint.poissonRoot (p 2) w) (fun _ ↦ P) (Endpoint.poissonLaw (p 2))
```

**GenBetaEdge.reported_critical**

```lean
theorem reported_critical {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (sample : IIDSample P (physicalLaw 0 p)) :
    TendstoInDistribution (fun n w ↦ Endpoint.criticalRate n*(scaleRatio hp sample n w-1))
      atTop (fun z ↦ (p 0)⁻¹*z) (fun _ ↦ P)
      (gaussianReal 0 ((NSBetaEdge.coefficient 2 (p 1)/2)⁻¹).toNNReal)
```

### Remaining joint-estimator obligations

The held nuisance local-root theorem must not be used as a joint
estimator theorem. There are 42 patterns with other coordinates free.
For those patterns the edge law, finite-sample escape and extreme
statistic are checked, but neither the critical mixed-rate fit nor
the fractional mixed-rate fit is closed. Specifically, the regular
score blocks from the earlier modules need a joint limit with the
nonregular endpoint score/crossing process, and uniform control on
the moving feasible region in a mixed-rate neighbourhood. The
critical triangular array must retain the Gaussian endpoint variance
and zero limiting cross covariance with the regular block. The
fractional fit requires the joint Poisson/normal limit and stability
of the score-root crossing under nuisance perturbations. The
one-dimensional bracket curvature/selection theorem does not
supply either of these facts. For two moving beta endpoints the
two distinct edge processes/rates and their interaction must also
be handled; a designation of one critical edge does not force the
other moving edge to have exponent >1. These are unproved claims,
not hypotheses silently promoted to a family theorem. No joint
information matrix or independence assertion is certified here.

### Support-change ledger

Each line is a split of an original CSV row; `corrected` denotes
the checked monotonic-contact correction plus the endpoint extreme
law, not a nuisance fit theorem. An `open` line may still have
a checked endpoint extreme law. In the NSBeta two-moving-edge
patterns, the point is understood for whichever edge is designated;
a subunit moving edge alone excludes a positive-density interior
local maximum. For a unit edge with free exponent, the theorem
only rules out a root at fitted exponent <=1.

| Family | Regime | Point | Status | Theorem / remaining obligation |
|---|---|---|---|---|
| fpareto | all free | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | all free | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | all free | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | all free | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape1 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale+shape1 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1+shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape1+shape2 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale+shape1+shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1+shape2+shape3 | alpha=2 | lean-local | ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<alpha<2 | lean-local | ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape1+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape1+shape3 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale+shape1+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape2 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale+shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape2+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape2+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape2+shape3 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape2+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | scale+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | scale+shape3 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | scale+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape1 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | shape1 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape1+shape2 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | shape1+shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape2+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape2+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape1+shape2+shape3 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape1+shape2+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape1+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape1+shape3 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | shape1+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape2 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape2+shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape2+shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape2+shape3 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape2+shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape3 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| fpareto | shape3 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| fpareto | shape3 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| fpareto | shape3 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| genbeta | all free | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | all free | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | all free | alpha=1 | open | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open |
| genbeta | all free | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape1 | alpha=1 | open | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open |
| genbeta | shape1 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1+shape2 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1+shape2 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape1+shape2 | alpha=1 | corrected | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape1+shape2 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1+shape2+shape3 | alpha=2 | lean-local | GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | alpha=1 | corrected | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<alpha<2 | lean-local | GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape1+shape3 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape1+shape3 | alpha=1 | open | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open |
| genbeta | shape1+shape3 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape2 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape2 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape2 | alpha=1 | corrected | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape2 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape2+shape3 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape2+shape3 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape2+shape3 | alpha=1 | corrected | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape2+shape3 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape3 | alpha=2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| genbeta | shape3 | 0<alpha<1 | corrected | GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit; conditional nuisance open |
| genbeta | shape3 | alpha=1 | open | GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open |
| genbeta | shape3 | 1<alpha<2 | open | GenBetaEdge.reported_extreme_limit; joint mixed-rate local fit open |
| nsbeta | all free | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | all free | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | all free | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | all free | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | max | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | max | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max+shape1 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max+shape1 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | max+shape1 | alpha=1 | corrected | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | max+shape1 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max+shape1+shape2 | alpha=2 | lean-local | NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | alpha=1 | corrected | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<alpha<2 | lean-local | NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | max+shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | max+shape2 | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | max+shape2 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | min | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | min | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min+shape1 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min+shape1 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | min+shape1 | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | min+shape1 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min+shape1+shape2 | alpha=2 | lean-local | NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | alpha=1 | corrected | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<alpha<2 | lean-local | NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | min+shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | min+shape2 | alpha=1 | corrected | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | min+shape2 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape1 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape1 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | shape1 | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | shape1 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape1+shape2 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape1+shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | shape1+shape2 | alpha=1 | corrected | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | shape1+shape2 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape2 | alpha=2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| nsbeta | shape2 | 0<alpha<1 | corrected | NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open |
| nsbeta | shape2 | alpha=1 | open | NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| nsbeta | shape2 | 1<alpha<2 | open | NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open |
| pareto3 | all free | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto3 | all free | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto3 | all free | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto3 | all free | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto3 | scale | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto3 | scale | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto3 | scale | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto3 | scale | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto3 | scale+shape | alpha=2 | lean-local | ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<alpha<2 | lean-local | ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto3 | shape | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto3 | shape | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto3 | shape | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | all free | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | all free | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | all free | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto4 | all free | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | scale | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto4 | scale | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale+shape1 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale+shape1 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | scale+shape1 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto4 | scale+shape1 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale+shape1+shape2 | alpha=2 | lean-local | ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<alpha<2 | lean-local | ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | scale+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | scale+shape2 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | scale+shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape1 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape1 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | shape1 | alpha=1 | open | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open |
| pareto4 | shape1 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape1+shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape1+shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | shape1+shape2 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | shape1+shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape2 | alpha=2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |
| pareto4 | shape2 | 0<alpha<1 | corrected | ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | shape2 | alpha=1 | corrected | ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open |
| pareto4 | shape2 | 1<alpha<2 | open | ParetoClanEdge.physical_minimum_limit; joint mixed-rate local fit open |

Split ledger totals: 67 corrected, 12 lean-local, 113 open. 192 split entries (96 original CSV rows). Six critical held-endpoint rows close outright; six subcritical held-endpoint rows have a checked root law above one and an endpoint correction at or below one. No joint mixed-rate row is counted as lean-local.

### Validation for this continuation

All ten new modules were included in the final integration build;
the earlier merged modules were not re-added. The final run used
`/usr/bin/time -v timeout 1200 /tmp/umvl-cpu/run nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics`.
Only Lean checks were run. Intermediate integration checkpoints
and final run (GNU time, wall including reservation wait):

| Checkpoint | Jobs | Wall seconds | Peak RSS KiB |
|---|---:|---:|---:|
| Initial support edges | 10578 | 17.03 | 1,881,444 |
| Beta width and transfer | 10580 | 19.27 | 1,880,476 |
| Physical estimator transfer | 10580 | 30.81 | 1,942,236 |
| Critical Pareto fit | 10584 | 17.61 | 1,856,640 |
| Fractional fit and truncation | 10588 | 23.42 | 1,864,280 |
| Unrestricted fractional residual and contact zeros | 10590 | 43.27 | 1,941,552 |
| **Final integration, including joint slice exclusion** | **10590** | **46.53** | **1,938,628** |

Final output: `Build completed successfully (10590 jobs).`
Exit status 0. The temporary umbrella imports have been removed;
`git diff --exit-code dev/lean/Asymptotics.lean` succeeds.
No board/coverage edits or commits. The proof-placeholder audit
of the ten new files is clean.


## Continuation (2026-12-05): mixed-rate joint local maxima

This round establishes joint local fits for the three Pareto families, in
both the critical and fractional regimes. The result is for an actual
measurably selected local likelihood maximum (with probability tending to
one), not merely the joint score limit, nor a global MLE theorem. The
selection is truth-centred, as in the Cramér local-root result; it is not
a proposed operational fitting algorithm. No claim is made for convergence
of every possible local root.

### Generic layer

* `SupportMixed`: finite-dimensional critical mixed-score CLT
  (`critical_mixed_rows`), compensated fractional crossing limit jointly
  with an arbitrary square-integrable regular score
  (`fractional_mixed_crossing`). The proof factors characteristic functions,
  using truncation of the endpoint layer and the existing Poisson crossing
  machinery; it does not assume independence of scores on the same observation.
* `SupportMixedFit`: compact product gap, error transfer and joint limit
  transfer; uses the vendored continuous mapping theorem.
* `SupportCompactSelector.exists_measurable_argmax`: exact measurable
  selection on a compact metric parameter set with jointly continuous
  objective, via countable dense centres, measurable compact supremum
  comparisons and a Cauchy construction.
* `SupportRegularQuadratic.uniform_quadratic`: uniform root-n likelihood
  contrast expansion from the existing local Hessian LLN.
* `SupportQuadraticSelection.selected_max_limit_prob` and
  `SupportFractionalSelection.selected_max_limit`: transfer from separated
  oracle to selected compact maximum, allowing failure events and, in the
  fractional case, a random radius and curvature bounded below in probability.

### Feller Pareto, Pareto III and Pareto IV

In the existing physical-excess chart the nuisance vector is the positive
GB2 vector p, and the edge exponent is p[0] p[1]. Held coordinates are
represented by arbitrary injections e into Fin 4. Pareto III and IV are the
existing fixed-coordinate slices. The endpoint is μ; the excess sample is
IID under distanceLaw p. The information in the original free nuisance
coordinates is the principal submatrix
`freeInformation p e = (GB2.information p).submatrix e e`, not a
conditional information with an endpoint Schur complement. In the critical
case the endpoint variance is the reciprocal of `critCoefficient p`
(the small-edge density coefficient divided by two). In the fractional
case the physical endpoint law is the image of the compensated Poisson law
by minus the crossing root, with the existing coefficient-normalized
`rate p n`. Both joint laws are product measures.

The existing escape and likelihood-spike theorems are unchanged. The fit
does not use global confinement: on a shrinking region with positive
sample gaps it maximizes the actual log likelihood. The cross-score envelope
is inverse gap times logarithmic growth, integrable for exponent >1;
`ParetoClanMixed.cross_integrable` and
`ParetoClanMixedUniform.uniform_mixedContrast` prove that cross-contrast
terms disappear. In the critical case
`ParetoClanCriticalQuadratic.uniform_critical_quadratic` gives the
endpoint quadratic uniformly on bounded scaled windows;
`ParetoClanCriticalJoint.uniform_joint_quadratic` adds the regular block.
In the fractional case the held endpoint fit is the exact crossing root.
`ParetoClanFractionalClearance.fit_clearance` bounds its scaled distance
from sample contact away from zero in probability via a derivative bound
and tightness of the endpoint score. The random compact window is centred
at the crossing root and the regular inverse-information score, with radius
at most half the scaled clearance.
`ParetoClanFractionalJoint.uniform_separated` compares the actual contrast
to the held endpoint contrast plus regular quadratic; the endpoint curvature
on this window yields the required probabilistic gap. The selected
compact maximum is interior with high probability and feasible, so it is a
genuine local maximum of the positive likelihood in the affine free chart.

Checked main statements (Lean, verbatim):

`ParetoClanCriticalFit.joint_fit_limit`:

```lean
theorem joint_fit_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fit p e s) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬ IsLocalMax (jointContrast p e s n w) (fit p e s n w)})
        atTop (𝓝 0)
```

`ParetoClanCriticalFit.feasible_fit_probability`:

```lean
theorem feasible_fit_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (fit p e s n w).2∈GB2.domain ∧
        ∀ i : Fin n,0<s.obs i w+(fit p e s n w).1/Endpoint.criticalRate n)})
      atTop (𝓝 0)
```

`ParetoClanCriticalFit.reported_fit_limit`:

```lean
theorem reported_fit_limit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=2)
    (μ : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    TendstoInDistribution (fun n w ↦
      (Endpoint.criticalRate n*((reportedFit μ p e s n w).1-μ),
        sqrt (n:ℝ)•((reportedFit μ p e s n w).2-Held.freeTruth e p)))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹))
```

`ParetoClanFractionalJoint.joint_fit_limit`:

```lean
theorem joint_fit_limit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    TendstoInDistribution (fit hp ha e s) atTop id (fun _ ↦ P)
      (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (fit hp ha e s n w)})
        atTop (𝓝 0)
```

`ParetoClanFractionalJoint.feasible_fit_probability`:

```lean
theorem feasible_fit_probability {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (fit hp ha e s n w).2∈GB2.domain ∧
        ∀ i : Fin n,0<s.obs i w+(fit hp ha e s n w).1/rate p n)})
      atTop (𝓝 0)
```

`ParetoClanFractionalJoint.reported_fit_limit`:

```lean
theorem reported_fit_limit {p : V} (hp : p∈GB2.domain) (ha : 1<exponent p) (ha2 : exponent p<2)
    (μ : ℝ) (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (fun x ↦ -Endpoint.poissonRoot (exponent p) x)
    TendstoInDistribution (fun n w ↦
      (rate p n*((reportedFit hp ha μ e s n w).1-μ),
        sqrt (n:ℝ)•((reportedFit hp ha μ e s n w).2-Held.freeTruth e p)))
      atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹))
```


### Remaining obligations

* **GenBeta:** moving upper endpoint with nuisance free is not yet
  instantiated. With power held a reciprocal-power transformation gives a
  Pareto-type excess, but the scale is linked to the transformed endpoint;
  the unconstrained Pareto joint theorem does not directly prove the
  constrained local fit. The induced scale shift must be included in the
  uniform contrast and the compact selection. With power free the upper
  gap derivative and its mixed power/shape remainder must additionally
  be controlled. At shape2=1 the power/shape1 alias must be excluded.
* **NSBeta:** one-free-endpoint fits require the corresponding beta
  uniform expansion and selector (or reciprocal transformation with linked
  scale). Both-free-endpoint fits require separate edge rates and a joint
  two-edge limit; the exponent of the opposite free edge matters, and a
  subunit opposite edge makes an unconditional local maximum prediction
  false. A one-edge theorem alone cannot close such a row.
* **Conditional nuisance, subunit exponent:** existing sample-extreme
  laws and spike corrections stand, but no conditional nuisance CLT is
  proved this round. At contact the original strict-support likelihood
  cannot simply be evaluated as an ordinary likelihood. The extremal
  observation must be removed and the conditional model specified. The
  nuisance root-n contrast must account for the log-gap shift in the
  remaining observations, including the near-contact observations and
  small spacing events. The inverse-gap envelope used above only applies
  for exponent >1 and cannot be invoked in this regime.
* **Unit exponent:** held-exponent monotonicity and extreme-estimator
  conclusions remain, but conditional nuisance is outstanding. A free
  fitted exponent can cross above one even when the true exponent equals
  one; the previous monotonicity result for fitted exponent ≤1 is not
  a proof of nonexistence of a local root in that case. A boundary-layer
  coupled score analysis is required.

### Split ledger (this continuation)

All 192 split entries are included for continuity. Previous closed entries
are retained; only the 50 new completed joint rows are promoted here.
Open subunit entries retain the earlier mathematical correction, but are
not counted as fully closed while conditional nuisance inference is missing.

| Family | Regime | Point | Status | Theorem |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | all free | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | all free | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape2+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | scale+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape1+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape1+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape2+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| fpareto | shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | all free | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | all free | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | all free | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape1 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1+shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape1+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape1+shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape1+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape1+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape1+shape3 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape2+shape3 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape2+shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape2+shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape2+shape3 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape3 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| genbeta | shape3 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| genbeta | shape3 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| genbeta | shape3 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | all free | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | all free | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | all free | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | all free | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | max | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | max | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max+shape1 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max+shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | max+shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | max+shape1 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | max+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | max+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | max+shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | min | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | min | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min+shape1 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min+shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | min+shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | min+shape1 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | min+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | min+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | min+shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape1 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | shape1 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape1+shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | shape1+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape2 | edge exponent =2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| nsbeta | shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| nsbeta | shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| nsbeta | shape2 | 1<edge exponent <2 | open | GenBetaEdge or NSBetaEdge extreme limit; actual joint mixed-rate fit open |
| pareto3 | all free | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto3 | all free | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto3 | all free | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto3 | scale | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto3 | scale | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto3 | shape | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto3 | shape | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | all free | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | all free | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | scale | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | scale | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | scale+shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | scale+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | shape1 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | shape1+shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | open | Prior spike/contact correction and extreme limit; conditional nuisance CLT open |
| pareto4 | shape2 | edge exponent =1 | open | Prior unit contact/monotonicity and extreme limit; conditional nuisance and, if edge exponent free, coupled root analysis open |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Totals: 62 lean-local (50 new), 12 previously
corrected-and-closed, 118 open. Of the newly closed entries, Feller
Pareto contributes 30, Pareto III 6, Pareto IV 14. The 118 outstanding
entries comprise 34 mixed-rate beta-family entries and 84 subunit/unit
nuisance entries. No support-change row is promoted to a global MLE theorem.

### Validation

All thirteen new modules were checked individually, and the final
integration build included all thirteen (without re-adding merged imports).
Only Lean checks were used, one command at a time, with
`LEAN_NUM_THREADS=1`, `nice -n 10`, and `/tmp/umvl-cpu/run`.
Intermediate integration and final checkpoints:
 
| Build | Jobs | Wall seconds | Peak RSS KiB |
|---|---:|---:|---:|
| 1 | 10702 | 12.31 | 1868504 |
| 2 | 10706 | 11.86 | 1862112 |
| 3 | 10712 | 15.70 | 1850172 |
| 4 | 10712 | 12.54 | 1864744 |
| 5 | 10716 | 14.10 | 1845544 |
| 6 | 10718 | 9.43 | 1617172 |
| 7 | 10718 | 21.82 | 1847792 |
| 8 | 10724 | 17.90 | 1885016 |
| **Final** | **10726** | **31.46** | **2008588** |

Final output: `Build completed successfully (10726 jobs).` Exit status 0.
Temporary imports removed; `git diff --exit-code dev/lean/Asymptotics.lean`
succeeds. No coverage or board edits and no commits.

## Continuation — 2026-12-05 (beta mixed fits and conditional nuisance)

This round adds 19 modules. It starts from the merged 125 lean-local
entries (63 regular and 62 split edge entries), and 12 corrected-closed
edge entries. It closes 18 more mixed-rate entries and eight corrected
conditional entries. The remaining 92 of the 118 initially open entries
are **not** claimed closed. No global MLE result is asserted.

### NSBeta: one moving endpoint, arbitrary held/free shape slice

Normalize the truth to endpoints 0 and 1, reflect for the upper endpoint.
The moving-edge exponent is a and opposite exponent b. The physical
likelihood is exactly the beta log contrast
in NSBetaMixedContrast.physical_eq, with terms
(a−1) sum log(d+u), (b−1) sum log(1−d+v),
−n(a+b−1) log(1+u+v), and −n log B(a,b).
The shape interaction is exact; the two-endpoint interaction in the
width term is bounded by a constant times |uv| on a fixed small box.
For a>1 the mixed shape-displacement bound uses the integrable
inverse-distance weight (beta(a−1,b) density identity). This works even
when b<1: the opposite support is held and its log score remains square
integrable. The free-shape information is the principal submatrix of
Beta.information (diagonal trigamma differences, off-diagonal minus
trigamma of a+b); positive definite by the existing beta score moments.
The critical score has endpoint coefficient 1/(2B(2,b)); endpoint outward
displacement is measured in units of the true width W. Convert to
physical lower endpoint by −W, or upper by +W. Fractional normalization
is Edge.scale(1/(a B(a,b)),a); the limit is the compensated Poisson
score root, independent of the Gaussian nuisance block.

The critical uniform joint expansion is proved in NSBetaCriticalJoint:
inverse-square log Taylor using relative clearance, concave regular
quadratic uniformization, and a vanishing mixed contrast. The fractional
proof does not assume uniform separation from the contact boundary:
NSBetaFractionalClearance proves probabilistic clearance at the exact
held-shape root from the score equation; NSBetaFractionalJoint proves
uniform separation of the additive contrast on an adaptive window and
a curvature lower bound there. NSBetaCriticalFit and NSBetaFractionalFit
use SupportWindowSelector to choose a measurable actual compact
maximizer, show clipping is inactive and the maximizer is interior with
probability tending to one. The joint product limits use the existing
endpoint score limit machinery, not separate marginal limits.

Both-endpoint-free rows remain open: the width interaction bound is
available, but the opposite endpoint may itself have critical,
fractional, regular or subunit behavior; the joint two-tail process,
selection on both support boundaries, and the appropriate stratified
information must still be proved.

### GenBeta: held power

For power c>0 and lower and upper shapes b,a the chart D=1−(X/scale0)^c
has beta(a,b) law. The outward displacement u changes the original scale
ratio to (1+u)^(1/c). GenBetaHeldPowerMixed.physical_eq proves likelihood
equality up to a parameter-independent Jacobian, and local_max_transfer
proves local maximality in the physical likelihood chart. The joint delta
theorem reported_scale_delta gives the actual joint limit after
multiplying the endpoint coordinate by 1/c (and by scale0 to obtain
absolute scale); information for the shape slice is the same beta
submatrix in reversed shape order. The three held-power slices at each
of the two exponents are closed. GenBetaMixedContrast supplies the
bounded residual of the upper-gap score and the O((1+1/d)|u|) mixed
nuisance shift, including free power, but the full free-power uniform
expansion and fractional root/curvature transfer remain outstanding.
In particular the proof must establish rank away from the exact
unit-upper-shape power alias, not assume it. No extra coverage credit is
taken for the contrast lemmas.

### Subunit and unit corrections

For the corrected endpoint procedure the extremal observation is removed
before fitting the remaining observations; evaluating the strict-support
density at contact would not define the conditional fit. The endpoint is
the sample extreme, with the previously established endpoint limit.
SupportExtremePlugIn proves its root-n displacement negligible for all
a<2, but this alone does not control the moving-edge logarithm. When
the moving shape is held, NSBetaConditionalScore proves the exact
opposite-log statistic perturbation and its CLT. NSBetaConditionalFit
proves the analytic partition derivative/positive variance and constructs
a measurable moment inverse giving the actual deleted-extreme likelihood
maximizer over the positive opposite shape with probability tending to
one. The nuisance limit has variance 1/Var(log(1−D)). This closes the
two reflected one-moving-endpoint held-edge-shape slices at subunit and
unit truth. GenBetaConditionalTransfer gives the same result in the
exact powered chart for held power and held upper shape.

At GenBeta upper shape 1 the model reduces exactly to a power law with
rate r=c b. GenBetaUnitConditional constructs the remaining-sample rate
maximizer and proves a joint product of Exp(r/scale0) for n times the
endpoint error and N(0,r²) for root-n rate error. Holding one factor
fixed gives variance (r/held factor)². If both are free only the
product is identified, so this corrected entry is a quotient theorem,
not an individual two-coordinate Gaussian claim. The raw density law
and remaining likelihood identity are formalized.

The remaining conditional slices are open: free moving exponent
requires an estimate of the deleted-extreme log-gap perturbation even
when inverse first moments are infinite, including close first/second
order statistics and a uniform nuisance likelihood expansion. The
Pareto clan needs corresponding conditional expansions for its
non-beta factors. None of these follows merely from root-n negligibility
of the sample extreme. At unit truth with free edge exponent, a
stationary interior root can only have fitted exponent >1 on the
one-moving beta slice; NSBetaMixedContrast.unit_root_clearance_lower and
unit_root_gap_identity establish the exact constraint and isolate the
extremal inverse gap. They do not establish a root existence probability,
a mixture limit or absence of roots; the unit free-exponent rows remain
open. The earlier escape/spike and extreme theorems remain unchanged.
There are no fatigue split rows in this ledger.

### Checked theorem statements


NSBetaCriticalFit

```lean
theorem exists_joint_fit {p : V} (ha : p 0=2) (hb : 0<p 1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1+(m n w).1/rate n ∧ ∀ i : Fin n,0<s.obs i w+(m n w).1/rate n ∧ s.obs i w<1)}) atTop (𝓝 0)
```


NSBetaFractionalFit

```lean
theorem exists_joint_fit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧ 0<nuisance p e n (m n w).2 1 ∧
        0<1+(m n w).1/rate (p 0) (p 1) n ∧
        ∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n ∧ s.obs i w<1)}) atTop (𝓝 0)
```


GenBetaHeldPowerMixed

```lean
theorem critical_fit {p : V} (hp : p∈positiveDomain) (ha : p 2=2)
    (s : IIDSample P (physicalLaw 0 p)) (e : Fin k ↪ Fin 2) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (NSBetaCriticalJoint.coefficient (betaTruth p))⁻¹.toNNReal).prod
          (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (logLik p e NSBetaCriticalJoint.rate s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e NSBetaCriticalJoint.rate s hp n w (m n w)}) atTop (𝓝 0)
```


GenBetaHeldPowerMixed

```lean
theorem fractional_fit {p : V} (hp : p∈positiveDomain) (ha : 1<p 2) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) (e : Fin k ↪ Fin 2) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    let r := NSBetaFractionalClearance.rate (p 2) (p 1)
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (L.prod (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (logLik p e r s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e r s hp n w (m n w)}) atTop (𝓝 0)
```


GenBetaHeldPowerMixed

```lean
theorem reported_scale_delta {c : ℝ} (hc : 0<c)
    (r : ℕ→ℝ) (hr : Tendsto r atTop atTop) {m : ℕ→Ω→ℝ×F}
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure F} [IsProbabilityMeasure R]
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P) (Q.prod R)) :
    TendstoInDistribution (fun n w ↦ (r n*((1+(m n w).1/r n)^c⁻¹-1),(m n w).2))
      atTop (Prod.map (fun x ↦ c⁻¹*x) id) (fun _ ↦ P) (Q.prod R)
```


NSBetaConditionalFit

```lean
theorem physical_conditional_fit {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    ∃ m : ℕ→Ω→ℝ, (∀ n,AEMeasurable (m n) P) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈Ioi 0 ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w ∧ s.obs i w<1) ∧
          IsMaxOn (fun q : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (WithLp.toLp 2 ![a,q]))
            (Ioi 0) (m n w))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-b))
        atTop id (fun _ ↦ P) (gaussianReal 0 (info a b)⁻¹.toNNReal)
```


GenBetaConditionalTransfer

```lean
theorem conditional_fit {p : V} (hp : p∈positiveDomain) (ha2 : p 2<2)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→ℝ, (∀ n,AEMeasurable (m n) P) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈Ioi 0 ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun q : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,q,p 2]) (s.obs i w)))
            (Ioi 0) (m n w))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-p 1)) atTop id (fun _ ↦ P)
        (gaussianReal 0 (NSBetaConditionalScore.info (p 2) (p 1))⁻¹.toNNReal)
```


GenBetaUnitConditional

```lean
theorem conditional_limit {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*(conditionalRate s n w-r)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal))
```


GenBetaUnitConditional

```lean
theorem conditional_held_limit {b r c : ℝ} (hb : 0<b) (hr : 0<r) (hc : 0<c)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n:ℝ)*(b-(powerFit s n w).1),sqrt (n:ℝ)*(conditionalRate s n w/c-r/c)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 ((r/c)^2).toNNReal))
```


GenBetaUnitConditional

```lean
theorem conditional_fit_ae {b r : ℝ} (hb : 0<b) (hr : 0<r)
    (s : IIDSample P (powerLaw b r)) {n : ℕ} (hn : 2≤n) :
    ∀ᵐ w ∂P, ∃ j : Fin n, s.obs j w=sampleMax s n w ∧
      (∀ i : Fin n, i≠j → s.obs i w<sampleMax s n w) ∧
      conditionalRate s n w∈Ioi 0 ∧
      IsMaxOn (fun z : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
        (log z-z*log (sampleMax s n w/s.obs i w))) (Ioi 0) (conditionalRate s n w)
```


NSBetaMixedContrast

```lean
theorem unit_root_gap_identity {n : ℕ} (d : Fin n → ℝ) (j : Fin n)
    {a b u v : ℝ} (hg : 0<d j+u) (hW : 0<1+u+v)
    (hscore : (a-1)*(∑ i, (d i+u)⁻¹)=(n:ℝ)*(a+b-1)/(1+u+v)) :
    (d j+u)*((n:ℝ)*(a+b-1)/(1+u+v) -
      (a-1)*(∑ i ∈ Finset.univ.erase j, (d i+u)⁻¹))=a-1
```


### Split ledger

Previously closed entries retain their CSV evidence; new corrections are marked corrected (closed).

| family | regime | point | status | theorem |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | all free | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape2+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | scale+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape1+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape1+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape2+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| fpareto | shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | open | Free-power joint expansion and selection |
| genbeta | all free | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | all free | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| genbeta | all free | 1<edge exponent <2 | open | Free-power joint expansion and selection |
| genbeta | shape1 | edge exponent =2 | open | Free-power joint expansion and selection |
| genbeta | shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| genbeta | shape1 | 1<edge exponent <2 | open | Free-power joint expansion and selection |
| genbeta | shape1+shape2 | edge exponent =2 | open | Free-power joint expansion and selection |
| genbeta | shape1+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | open | Free-power joint expansion and selection |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | shape1+shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | open | Free-power joint expansion and selection |
| genbeta | shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | shape2 | edge exponent =1 | corrected | GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | open | Free-power joint expansion and selection |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| genbeta | shape3 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | Two-tail joint fit |
| nsbeta | all free | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | all free | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | all free | 1<edge exponent <2 | open | Two-tail joint fit |
| nsbeta | max | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | max | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | max | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | max+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | min | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | min | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | min+shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | Two-tail joint fit |
| nsbeta | shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | shape1 | 1<edge exponent <2 | open | Two-tail joint fit |
| nsbeta | shape1+shape2 | edge exponent =2 | open | Two-tail joint fit |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | shape1+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | Two-tail joint fit |
| nsbeta | shape2 | edge exponent =2 | open | Two-tail joint fit |
| nsbeta | shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| nsbeta | shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| nsbeta | shape2 | 1<edge exponent <2 | open | Two-tail joint fit |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto3 | all free | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto3 | scale | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto3 | shape | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | all free | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | scale | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | scale+shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | scale+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | shape1 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | shape1+shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | open | Deleted-extreme conditional nuisance expansion |
| pareto4 | shape2 | edge exponent =1 | open | Unit-free root analysis or remaining conditional nuisance |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

New ledger counts: {'open': 92, 'corrected': 8, 'lean-local': 18}.


### Validation

All nineteen new modules were included in the final integrated build. Only Lean checks were run, one at a time, with `LEAN_NUM_THREADS=1`, `nice -n 10`, and `/tmp/umvl-cpu/run`. The first integration attempt exposed incorrect import placement; the temporary imports were moved before the public section. Successful checkpoints and the final build follow.

| Build | Jobs | Wall time | Peak RSS KiB |
|---|---:|---:|---:|
| build2 | 10840 | 0:11.21 | 1622964 |
| build3 | 10848 | 0:13.90 | 1811036 |
| build4 | 10850 | 0:10.57 | 1814584 |
| build5 | 10860 | 0:25.83 | 1884752 |
| build6 | 10864 | 0:14.37 | 1630552 |
| build7 | 10868 | 0:24.57 | 1846692 |
| build8 | 10870 | 0:27.78 | 1912476 |
| build9 | 10872 | 0:11.18 | 1624508 |
| final | 10874 | 0:10.71 | 1626692 |

Final: **Build completed successfully (10874 jobs).** Exit status 0. Temporary umbrella imports removed. No commits, board changes, or coverage edits.

## Continuation (2026-12-05, round 6): free power, deleted extremes and two critical edges

This continuation closes eight mixed-rate GenBeta rows and six corrected conditional beta rows. The two-critical NSBeta result covers the double-critical stratum, not the entire CSV point with unspecified opposite exponent. The other outstanding entries are not claimed closed. No global all-free MLE is asserted.

### Proofs and coordinates

**GenBeta, free power.** In physical log-distance coordinates the upper gap is `1-exp(-c*d)`. Its pole is `c*exp(-c*d)/(1-exp(-c*d))`, with derivative `-pole²-c*pole`. Subtracting the universal inverse-distance pole leaves a derivative bounded by `3*c/d`, and the power-score factor is Lipschitz. This makes the free-power mixed remainder negligible on bounded cleared windows by the integrable first inverse moment, including the fractional regime. The powered beta sample at the *true* power supplies the endpoint oracle; the regular block uses the actual free-power score, not the held-power score. Full rank follows from GenBetaPowerLocal.domain (upper shape different from one); the fixed-endpoint alias at one is excluded. The information is the free principal score covariance `GenBetaFreeNuisance.freeInformation p e`. The endpoint coordinate is a powered scale displacement, so the reported scale displacement has multiplier true scale / true power. The existing reported-scale delta transfer applies unchanged. Critical and fractional fits are local maximizers of the original moving-support likelihood, with clipping removed on the high-probability clearance event. The same all-free escape and envelope restrictions as in the preceding sections remain; no global escape exclusion is used.

**Deleted extremes.** For a subunit or unit edge, the probability that any retained observation lies closer than a fixed arbitrarily small fraction of its original gap after deletion of the minimum can be made arbitrarily small. The proof is an iid pair-spacing bound, integrating the singular density envelope on intervals inside a bounded scaled endpoint window. Far observations are controlled by fractional inverse moments of order q strictly between alpha/2 and alpha; the deleted logarithm is negligible at root-n scale. This proves the deleted-sample log-gap score perturbation even when the first inverse moment diverges. NSBeta with one fixed opposite endpoint then has a uniform quadratic conditional shape contrast and a genuine global conditional maximum on the positive shape slice by concavity. Reflection covers upper endpoints. The fixed-power GenBeta chart transfers this conditional maximum exactly. These six subunit rows are corrected, not local-root likelihood claims. Free-power GenBeta has a local conditional nuisance fit with the full inverse-information limit, but its nonconcave positive slice is not confined globally here. At unit exponent the conditional shape theorem does not settle the existence or limit of the original free-exponent root.

**NSBeta two moving endpoints.** The width interaction is bounded by a constant times n/(r_left*r_right), with shape coefficients bounded on local windows. At a=b=2 the two critical score sums and the regular free-shape score have a joint product limit, using integrable cross products and a triangular characteristic-function bound. Each edge information is the critical coefficient and the shape information is the free principal beta score covariance. The clipped joint contrast is uniformly quadratic and agrees with the feasible original likelihood on bounded windows with probability tending to one. The resulting independent Gaussian blocks refer to outward left and right displacements in unit-width coordinates (multiply by the true width for reported endpoint displacements, reverse sign for the lower endpoint). This is a double-critical result only: the CSV permits an opposite exponent outside the double-critical regime. Mixed critical/fractional and two fractional edge process limits and selection are still missing.

### Checked theorem statements

**`Asymptotics.GenBetaFreeCriticalFit.exists_joint_fit`**

```lean
theorem exists_joint_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2=2)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e r s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e r s n w (m n w)}) atTop (𝓝 0)
```

**`Asymptotics.GenBetaFreeFractionalFit.exists_joint_fit`**

```lean
theorem exists_joint_fit {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e (rate p) s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e (rate p) s n w (m n w)}) atTop (𝓝 0)
```

**`Asymptotics.SupportConditionalLog.deleted_change_negligible`**

```lean
theorem deleted_change_negligible (he : Edge.EdgeLaw ν c α) {p : ℝ→ℝ}
    (hp : Edge.EdgeDensity ν c α p) (hα : α≤1) (s : IIDSample P ν)
    (hties : ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      ε≤|(sqrt (n:ℝ))⁻¹*(∑ i ∈ Finset.univ.erase j,
        (log (s.obs i w-Threshold.sampleMin s n w)-log (s.obs i w)))|})
      atTop (𝓝 0)
```

**`Asymptotics.NSBetaConditionalJointFit.physical_fit`**

```lean
theorem physical_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w ∧ s.obs i w<1) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (Threshold.sampleMin s n w) 1 (s.obs i w) (nuisance p e n v))
            (domain p e n) (m n w))}) atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalJointTransfer.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈positiveDomain) (ha : p 2≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈NSBetaConditionalJointFit.domain (betaTruth p) e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (candidate p e n v) (s.obs i w)))
            (NSBetaConditionalJointFit.domain (betaTruth p) e n) (m n w))}) atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalFreeFit.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(scaledNuisance p e n (m n w)∈positiveDomain ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (m n w))})
        atTop (𝓝 0)
```

**`Asymptotics.NSBetaTwoCriticalFit.exists_joint_fit`**

```lean
theorem exists_joint_fit (s : IIDSample P (betaMeasure 2 2)) (e : Fin k ↪ Fin 2) :
    ∃ m : ℕ→Ω→Z, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 coefficient⁻¹.toNNReal).prod ((gaussianReal 0 coefficient⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo truth e)⁻¹))) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast s e n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible s e n w (m n w)}) atTop (𝓝 0)
```

### Remaining obligations

- Pareto clan: 25 subunit conditional rows. The shared deleted logarithm theorem controls the singular term, but the family-specific shifted nuisance scores and uniform quadratic approximation, followed by selection/confinement on the conditional slice, are not yet established.
- GenBeta: four free-power subunit rows have a conditional local Gaussian maximizer, not a global conditional MLE; global confinement or an appropriate concavity argument remains.
- NSBeta: four two-endpoint subunit rows need simultaneous deletion of the two extremes and conditional shape fit transfer (or classification if only one edge is subunit). Eight two-endpoint mixed rows need classification and joint layer limits for the opposite edge, including fractional Poisson layers; the double-critical subset is proved.
- Unit edge: 25 Pareto, four GenBeta and eight NSBeta rows remain. The conditional fixed-endpoint shape results at alpha=1 do not settle the original free-exponent root. GenBeta additionally has a fixed-endpoint power alias when the upper shape equals one; the rank of the other slices and the free-exponent endpoint equation require separate treatment. No unconditional existence assertion at alpha=1 is made.

### Split coverage ledger (all 192 split points)

| Family | Regime | Point | Status | Theorem / remaining obligation |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | all free | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape2+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | scale+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape1+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape1+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape2+shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| fpareto | shape3 | edge exponent =1 | open | Free-exponent root analysis open |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | all free | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local conditional maximum); global confinement open |
| genbeta | all free | edge exponent =1 | open | Free-exponent root analysis open |
| genbeta | all free | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1 | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local conditional maximum); global confinement open |
| genbeta | shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| genbeta | shape1 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1+shape2 | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local conditional maximum); global confinement open |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | corrected | GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape3 | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit GenBetaConditionalJointTransfer.physical_fit |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape2 | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local conditional maximum); global confinement open |
| genbeta | shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | corrected | GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape3 | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit GenBetaConditionalJointTransfer.physical_fit |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | NSBetaTwoCriticalFit.exists_joint_fit (a=b=2 only); other opposite-edge regimes open |
| nsbeta | all free | 0<edge exponent <1 | open | Two-edge deletion and conditional shape fit open; SupportConditionalLog.deleted_change_negligible |
| nsbeta | all free | edge exponent =1 | open | Free-exponent root analysis open |
| nsbeta | all free | 1<edge exponent <2 | open | NSBetaTwoEdgeInteraction.scaled_split_bound; two-edge stochastic layer and selection open |
| nsbeta | max | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | corrected | NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit NSBetaConditionalJointFit.physical_fit |
| nsbeta | max | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | corrected | NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max+shape2 | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit NSBetaConditionalJointFit.physical_fit |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | corrected | NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit NSBetaConditionalJointFit.physical_fit |
| nsbeta | min | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | corrected | NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min+shape1 | edge exponent =1 | open | Free-exponent root analysis open; conditional shape fit NSBetaConditionalJointFit.physical_fit |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | NSBetaTwoCriticalFit.exists_joint_fit (a=b=2 only); other opposite-edge regimes open |
| nsbeta | shape1 | 0<edge exponent <1 | open | Two-edge deletion and conditional shape fit open; SupportConditionalLog.deleted_change_negligible |
| nsbeta | shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| nsbeta | shape1 | 1<edge exponent <2 | open | NSBetaTwoEdgeInteraction.scaled_split_bound; two-edge stochastic layer and selection open |
| nsbeta | shape1+shape2 | edge exponent =2 | open | NSBetaTwoCriticalFit.exists_joint_fit (a=b=2 only); other opposite-edge regimes open |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | open | Two-edge deletion and conditional shape fit open; SupportConditionalLog.deleted_change_negligible |
| nsbeta | shape1+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | NSBetaTwoEdgeInteraction.scaled_split_bound; two-edge stochastic layer and selection open |
| nsbeta | shape2 | edge exponent =2 | open | NSBetaTwoCriticalFit.exists_joint_fit (a=b=2 only); other opposite-edge regimes open |
| nsbeta | shape2 | 0<edge exponent <1 | open | Two-edge deletion and conditional shape fit open; SupportConditionalLog.deleted_change_negligible |
| nsbeta | shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| nsbeta | shape2 | 1<edge exponent <2 | open | NSBetaTwoEdgeInteraction.scaled_split_bound; two-edge stochastic layer and selection open |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto3 | all free | edge exponent =1 | open | Free-exponent root analysis open |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto3 | scale | edge exponent =1 | open | Free-exponent root analysis open |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto3 | shape | edge exponent =1 | open | Free-exponent root analysis open |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | all free | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | scale | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | scale+shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | scale+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | shape1 | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | shape1+shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | open | SupportConditionalLog.deleted_change_negligible; family-specific conditional uniform nuisance expansion and selection open |
| pareto4 | shape2 | edge exponent =1 | open | Free-exponent root analysis open |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Split ledger totals: {'lean-local': 88, 'open': 78, 'corrected': 26}. Of the 92 initially open entries: {'open': 78, 'lean-local': 8, 'corrected': 6}. Regular rows unchanged.

### Validation

All 26 new modules were included in the final umbrella build, with the temporary imports removed afterwards. Individual Lean checks and intermediate builds were sequential. Timed checkpoints:

| Build | Jobs | Wall time | Peak RSS KiB |
|---|---:|---:|---:|
| 2 | 11304 | 0:24.71 | 1785384 |
| 3 | 11306 | 0:14.49 | 1795996 |
| final | 11344 | 0:17.90 | 1677020 |

Final: **Build completed successfully (11344 jobs), exit status 0.** No coverage, board or commit changes.

New modules:

- `GenBetaConditionalFreeContrast`
- `GenBetaConditionalFreeFit`
- `GenBetaConditionalJointTransfer`
- `GenBetaFreeCriticalFit`
- `GenBetaFreeCriticalJoint`
- `GenBetaFreeFractionalFit`
- `GenBetaFreeFractionalJoint`
- `GenBetaFreeMixedClip`
- `GenBetaFreeMixedJoint`
- `GenBetaFreeMixedUniform`
- `GenBetaFreeNuisance`
- `GenBetaGapCurvature`
- `GenBetaPoweredNuisance`
- `NSBetaConditionalJoint`
- `NSBetaConditionalJointFit`
- `NSBetaConditionalStatistics`
- `NSBetaTwoCriticalFit`
- `NSBetaTwoCriticalJoint`
- `NSBetaTwoCriticalScores`
- `NSBetaTwoEdgeInteraction`
- `SupportConditionalFar`
- `SupportConditionalLog`
- `SupportDeletedExtreme`
- `SupportEdgeSpacing`
- `SupportFractionalInverseMoment`
- `SupportTwoCritical`

## Continuation (round 7) — 2026-12-05: subunit conditional MLEs

Scope: only the 25 Pareto-clan subunit rows, the four remaining free-power GenBeta subunit rows, and the four two-moving-endpoint NSBeta subunit rows. Unit-exponent and mixed two-endpoint fit work is unchanged. This continuation establishes 25 full Pareto-clan corrections and three full GenBeta corrections; the four NSBeta rows are corrected on the double-subunit stratum. One requested GenBeta stratum (all three nuisance shapes free) remains open. Since the CSV point for NSBeta does not constrain the *other* exponent, the conservative full-CSV ledger below leaves those four rows open pending classification of the asymmetric strata. The dedicated double-subunit subledger is corrected. No theorem is about the non-existent all-free original MLE.

### Pareto clan: all 25 subunit hold masks

The shared chart is `GB2.Parameter` in the order (power, lower beta shape, upper beta shape, scale). For Feller–Pareto this is (shape2, shape3, shape1, scale); Pareto IV fixes the lower beta shape at 1; Pareto III fixes both beta shapes at 1. The physical density and lower-edge coefficient remain those in the preceding edge section, with exponent alpha = power × lower beta shape. The contact spike and threshold monotonicity are unchanged. The endpoint estimate is the sample minimum; the observation at the minimum is deleted before the nuisance likelihood is maximized. The free information is the principal submatrix `ParetoClanMixed.freeInformation p e` of the GB2 score covariance, in the actual reported nuisance order specified by the embedding e. `ParetoClanConditionalGlobal.held_eq` shows that every excluded coordinate is held exactly; the theorem needs no restriction on which of the remaining coordinates are free. Thus the same theorem covers all 15 Feller–Pareto masks, three Pareto III masks, and seven Pareto IV masks.

**Shift and expansion:** `ParetoClanConditionalScore.obsScore_bounded` removes the unnecessary polynomial log-tail loss in the older moving-window bound: the derivative of the sigmoid is bounded by exp(-|z|), and |z sigmoid(z)(1-sigmoid(z))| ≤ 1. All four GB2 nuisance scores are therefore uniformly Lipschitz in the log-gap on compact positive parameter sets. `ParetoClanConditionalContrast.difference_bound` bounds the retained mixed contrast by the sum of the deleted log shifts (all have the same sign) plus the deleted minimum log term; the root-n uniform difference tends to zero by the existing SupportConditionalLog result. `ParetoClanConditionalFit.uniform_quadratic` combines this with the fixed-support score expansion. The measurable window selector gives a local maximizer of the actual deleted-observation likelihood with inverse-information Gaussian limit.

**Global confinement, not merely local selection:** Under the subunit truth the physical gap density decreases. For a nonnegative shift m its unnormalised retained tail, shifted by -m, is measure-dominated by the original gap distribution. For a bad event A of a residual vector of size n, restrict the minimum of n+1 observations to (0,b]; split off each possible deleted index, use Fubini and product domination, and sum the n+1 bounds. The bound is (n+1) × P(0<D≤b) × P_iid,n(A). Choosing b at the extreme scale with a sufficiently large fixed multiplier makes the omitted tail probability arbitrarily small and keeps the multiplier in the comparison bounded. This proves one-sided contiguity of vanishing iid events under the deleted/shifted experiment, not independence or equality of laws. The theorem handles arbitrary bad sets by measurable hulls. The entire GB2 regular confinement event, the compact population likelihood gap outside a small truth ball, and the uniform observed Hessian event transfer to the residuals. On the good event the selected local fit lies in the curvature ball, dominates the truth by concavity on the held slice, and dominates every point outside the ball by the strict gap. Hence the conditional maximizer is global on the whole positive slice. The separate simpler convex-chart proof in `ParetoClanConditionalGlobal` also works when both beta shapes or both power and scale are held, but no such holds are needed by the final theorem.

### GenBeta

The physical coordinate is log-distance below the unknown upper endpoint: D = -log(X/scale). The nuisance order is (power, lower beta shape, upper beta shape) = (shape3, shape1, shape2); the true upper shape is subunit and the unit alias is excluded at the truth. After taking the sample maximum of X and deleting that observation, the nuisance criterion is the log-distance likelihood at the shifted minimum. Parameter-independent Jacobian terms cancel. The Gaussian covariance is `GenBetaFreeNuisance.freeInformation p e` inverse, with no power held implicitly. The existing endpoint contact escape and extreme theorem give the correction to the original local-root prediction.

- **Both shapes held (regime shape1+shape2):** `GenBetaConditionalPowerMLE.curvature_le` sharpens the kernel second derivative bound from 2/a² to 1/a², via sinh(t) ≥ t for t≥0. With c<1, the scalar power log-likelihood has second derivative at most -c/a²; the global conditional MLE follows from concavity on its full positive slice.
- **Lower beta shape held (regime shape1):** `GenBetaConditionalHeldLowerBounds.uniform_box` makes the existence-library finite-data bounds uniform by using the empirical mass in a fixed low-distance window rather than a single observation of weight 1/n. Small and large power and small and large upper shape are excluded by uniform beta-normalizer and log-gap bounds. The compact expected likelihood separation includes candidate upper shape one: equality with the nonunit truth would force identical upper exponents by tail identification, so the candidate seam is not an alias of the truth. Decreasing-density domination transfers confinement and curvature to the residual experiment. `GenBetaConditionalHeldLowerMLE.physical_fit` achieves the global conditional fit.
- **Upper beta shape held (regime shape2):** `GenBetaConditionalHeldUpperBounds.rate_majorant` uniformly bounds the log likelihood by C + c log r + (1-c) log(1+r) - r exp(z) + (1-c)|z| + z, where r=power × lower shape. This excludes small and large r. At bounded positive r, the small-power gamma face and the large-power exponential face are uniformly separated from the truth: their normalized log-density laws are distinct and have strictly positive expected KL gaps. The gamma collar error is bounded by the log-gamma-ratio remainder plus (1-c) power exp(z); the exponential collar error uses the small-shape normalizer ratio and the integrable monotone log-gap penalty. These bounds and stable empirical means exclude both collars uniformly. The same deleted-experiment transfer produces the full conditional MLE.
- **All free:** `GenBetaConditionalFreeFit.physical_fit` from round 6 still supplies the full local conditional Gaussian fit. The new `GenBetaConditionalAllFreeShape.three_point_gap` separates the entire upper-shape-at-least-one candidate region from the subunit truth at three physical distances (strict opposite curvature). It is only a deterministic separation, not a uniform empirical-likelihood exclusion. The held-upper-shape gamma/exponential collar estimates have constants dependent on the held shape; they do not exclude a varying upper shape tending to zero, one, infinity, or coupled moving-power escapes. A uniform three-shape confinement argument is still required, so this row stays open.

### NSBeta: simultaneous deletion of two subunit extremes

In the normalized interval (0,1), let m be the sample minimum, M the sample maximum. Reflection identifies the opposite-edge gap 1-M as the minimum of the reflected beta sample. For both shape exponents strictly below one, the width 1-m-(1-M) differs from one by o_P(n^-1/2), and each shifted log-gap sum differs from its original statistic by o_P(sqrt n) even without a first inverse moment. Because the two discarded observations are distinct, the retained log likelihood has n-2 log-partition terms. The index-free retained log-statistics contain n-1 times log(width): the opposite extreme contributes exactly one log(width) before deletion. `NSBetaConditionalTwoStatistics.sum_eq` and `NSBetaConditionalTwoFit.physical_contrast` prove these identities. The resulting uniform quadratic and measurable selection have covariance `NSBetaMixedScores.freeInfo p e` inverse. Concavity makes the selected maximum global on the positive shape slice, including the zero-dimensional held-both-shapes case. The result is in normalized endpoint coordinates; the physical affine map changes the log likelihood by a shape-independent Jacobian and multiplies endpoint distances by the true interval width. The previously proved two marginal extreme limits apply. Joint independence of the two extremes and the shape fit is not asserted here.

This proof requires **both** exponents strictly below one, as requested for simultaneous subunit deletion. If the CSV point instead means only one free endpoint is subunit and leaves the opposite shape unrestricted, it is not a complete row theorem: an opposite exponent greater than two makes its extreme displacement slower than root-n, and the double-deletion expansion does not apply. Those asymmetric mixed-edge fits were deliberately left out of round 7, as were all unit-edge and other mixed NSBeta points.

### Checked theorem statements

**`Asymptotics.SupportDeletedDomination.comparison`**

```lean
theorem comparison {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hshift : ∀ m≥0,((ν.restrict (Ioi m)).map (fun x ↦ x-m))≤ν)
    (n : ℕ) (b : ℝ) (A : Set (Fin n→ℝ)) :
    (Measure.pi (fun _ : Fin (n+1) ↦ ν))
      {d | ∃ j : Fin (n+1),d j∈Ioc 0 b ∧
        (∀ i : Fin n,d j<d (j.succAbove i)) ∧ residual j d∈A}
    ≤ (n+1:ℕ) * ν (Ioc 0 b) * (Measure.pi (fun _ : Fin n ↦ ν)) A
```

**`Asymptotics.SupportDeletedDomination.transfer_events`**

```lean
theorem transfer_events {c α : ℝ} (he : Edge.EdgeLaw ν c α)
    (hshift : ∀ m≥0,((ν.restrict (Ioi m)).map (fun x ↦ x-m))≤ν)
    (s : IIDSample P ν) (A : (n : ℕ)→Set (Fin n→ℝ))
    (hA : Tendsto (fun n ↦ (Measure.pi (fun _ : Fin n ↦ ν)) (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin (n+1),
      (∀ i : Fin n,s.obs j w<s.obs (j.succAbove i) w) ∧
      residual j (fun i : Fin (n+1) ↦ s.obs i w)∈A n}) atTop (𝓝 0)
```

**`Asymptotics.ParetoClanConditionalContrast.uniform_difference`**

```lean
theorem uniform_difference {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1<1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤|conditionalContrast p e s n w v-fixedContrast p e s n w v|})
      atTop (𝓝 0)
```

**`Asymptotics.ParetoClanConditionalMLE.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1<1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (ParetoClanMoving.density (Threshold.sampleMin s n w) (scaledNuisance p e n v 3)
              (scaledNuisance p e n v 0) (scaledNuisance p e n v 1)
              (scaledNuisance p e n v 2) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalPowerMLE.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he1 : (1:Fin 3)∉range e) (he2 : (2:Fin 3)∉range e)
    (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w)))
            (domain p e n) (m n w))})
        atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalHeldLowerMLE.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he1 : (1:Fin 3)∉range e) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalHeldUpperConfine.confines_held_upper`**

```lean
theorem confines_held_upper {p : V} (hp : p∈domain) (ha : p 2<1) (s : IIDSample P (law p)) :
    ∃ K : Set V,IsCompact K ∧ K⊆positiveDomain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ q 2=p 2 ∧ q∉K} δ
```

**`Asymptotics.GenBetaConditionalHeldUpperMLE.physical_fit`**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (he2 : (2:Fin 3)∉range e) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

**`Asymptotics.GenBetaConditionalAllFreeShape.three_point_gap`**

```lean
theorem three_point_gap {p : V} (hp : p∈positiveDomain) (ha : p 2<1) :
    ∃ ε>0,∀ q∈positiveDomain,1≤q 2 →
      ε≤max |log (density 0 q 1)-log (density 0 p 1)|
        (max |log (density 0 q 2)-log (density 0 p 2)|
          |log (density 0 q 3)-log (density 0 p 3)|)
```

**`Asymptotics.NSBetaConditionalTwoFit.physical_fit`**

```lean
theorem physical_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0<1) (hb1 : p 1<1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j k : Fin n,j≠k ∧ s.obs j w=Threshold.sampleMin s n w ∧
          s.obs k w=Threshold.sampleMax s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          (∀ i : Fin n,i≠k → s.obs i w<Threshold.sampleMax s n w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ (Finset.univ.erase j).erase k,
            NSBeta.logDensity (Threshold.sampleMin s n w) (Threshold.sampleMax s n w)
              (s.obs i w) (nuisance p e n v)) (domain p e n) (m n w))}) atTop (𝓝 0)
```

### Split coverage ledger (literal CSV point strings)

The full ledger is conservative: the four unspecified-opposite-exponent NSBeta points remain open as whole CSV rows, with the completed double-subunit component explicitly identified. The subledger immediately below marks those four components corrected. Other rows outside round 7 are carried forward unchanged.

| Family | Regime | Point | Status | Theorem / obligation |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | all free | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 (check product in parameterization); only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | all free | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local); GenBetaConditionalAllFreeShape.three_point_gap; whole-slice confinement open |
| genbeta | all free | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape2 at scale; only free endpoint(s).; TASK-676: GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| genbeta | all free | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldLowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape2 at scale; only free endpoint(s).; TASK-676: GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| genbeta | shape1 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1+shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalPowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape2 at scale; only free endpoint(s).; TASK-676: GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldUpperMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape3 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape2 at scale; only free endpoint(s).; TASK-676: GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | all free | 0<edge exponent <1 | open | NSBetaConditionalTwoFit.physical_fit (both exponents <1, corrected component); asymmetric opposite exponent not in round scope |
| nsbeta | all free | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | all free | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | max | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | max | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | min | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min+shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1 | 0<edge exponent <1 | open | NSBetaConditionalTwoFit.physical_fit (both exponents <1, corrected component); asymmetric opposite exponent not in round scope |
| nsbeta | shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | shape1 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | open | NSBetaConditionalTwoFit.physical_fit (both exponents <1, corrected component); asymmetric opposite exponent not in round scope |
| nsbeta | shape1+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; conditional nuisance open; not in round 7 scope |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | 0<edge exponent <1 | open | NSBetaConditionalTwoFit.physical_fit (both exponents <1, corrected component); asymmetric opposite exponent not in round scope |
| nsbeta | shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| nsbeta | shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | all free | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | scale | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | shape | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | all free | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; free-exponent root analysis open; conditional nuisance open; not in round 7 scope |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1+shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape2 | edge exponent =1 | open | Exponent of small-edge probability, not necessarily a named coefficient: inverse shape; only free endpoint(s).; TASK-676: ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit; conditional nuisance open; not in round 7 scope |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Double-subunit component subledger (literal CSV point, both exponents strictly below one):

| Family | Regime | Point | Status | Theorem |
|---|---|---|---|---|
| nsbeta | all free | 0<edge exponent <1 | corrected | NSBetaConditionalTwoFit.physical_fit; previous lower and upper extreme theorems; both exponents <1 |
| nsbeta | shape1 | 0<edge exponent <1 | corrected | NSBetaConditionalTwoFit.physical_fit; previous lower and upper extreme theorems; both exponents <1 |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | corrected | NSBetaConditionalTwoFit.physical_fit; previous lower and upper extreme theorems; both exponents <1 |
| nsbeta | shape2 | 0<edge exponent <1 | corrected | NSBetaConditionalTwoFit.physical_fit; previous lower and upper extreme theorems; both exponents <1 |

Round 7: {'corrected': 28, 'open': 1, 'double-subunit corrected component': 4}. The conservative full-CSV split ledger is {'lean-local': 88, 'corrected': 54, 'open': 50}. Regular coverage unchanged. Counting the requested double-subunit components separately gives 32 requested-stratum corrections and one requested GenBeta stratum open.

### Validation

All files are new modules; existing existence, vendored, umbrella and coverage files are unchanged. The proof scripts were checked one at a time under the specified Lean wrapper and thread limit. Intermediate successful builds (job counts, not timed by /usr/bin/time):

| Build | Jobs |
|---|---:|
| 1 | 8833 |
| 2 | 8847 |
| 3 | 8855 |
| 4 | 8861 |
| 5 | 8941 |
| 6 | 8895 |
| 7 | 8905 |
| 8 | 8999 |
| 9 | 9001 |
| 10 | 9003 |
| 11 | 9007 |
| 12 | 8867 |
| 13 | 8869 |

Final integrated builds (wall time, peak RSS):

| Build | Jobs | Wall time | Peak RSS KiB |
|---|---:|---:|---:|
| final | 11532 | 0:17.52 | 1686412 |
| final2 | 11534 | 0:09.20 | 1687704 |

New modules (all individually checked and temporarily included in the integrated umbrella build):

- `GenBetaConditionalAllFreeShape`
- `GenBetaConditionalHeldLower`
- `GenBetaConditionalHeldLowerBounds`
- `GenBetaConditionalHeldLowerMLE`
- `GenBetaConditionalHeldUpperBounds`
- `GenBetaConditionalHeldUpperConfine`
- `GenBetaConditionalHeldUpperFaces`
- `GenBetaConditionalHeldUpperMLE`
- `GenBetaConditionalPowerMLE`
- `NSBetaConditionalTwoContrast`
- `NSBetaConditionalTwoFit`
- `NSBetaConditionalTwoStatistics`
- `ParetoClanConditionalConfine`
- `ParetoClanConditionalContrast`
- `ParetoClanConditionalFit`
- `ParetoClanConditionalGlobal`
- `ParetoClanConditionalMLE`
- `ParetoClanConditionalScore`
- `SupportDeletedDomination`

Final check via `/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 ... lake build Asymptotics`: **Build completed successfully (11534 jobs), exit status 0.** Temporary umbrella imports removed and `git diff --exit-code dev/lean/Asymptotics.lean dev/research/asymptotics-coverage/coverage.csv` succeeded. No forbidden proof placeholders in the 19 new modules; no commits or board edits.


## Continuation (round 8) — 2026-12-05: unit edge and asymmetric conditional shape fits

### Pareto clan, unit edge

The shared GB2 chart remains (power, lower beta shape, upper beta shape, scale).
The edge exponent is the product of the first two coordinates. The physical edge
coefficient and extreme limit are unchanged from round 7.

ParetoClanConditionalUnitContrast.uniform_difference and
ParetoClanConditionalUnitFit.uniform_quadratic extend the deleted-extreme
root-n contrast argument from strictly subunit to **at most unit**. The proof
does not assume an integrable first inverse moment at the unit edge.
The fractional inverse moment in SupportConditionalLog is q=3 alpha/4,
strictly between alpha/2 and alpha. Relative clearance controls the nearest
nondeleted observations and the deleted minimum's own log divided by sqrt(n)
vanishes in probability. The same uniform log-gap Lipschitz bound on the
nuisance score works at alpha=1.

ParetoClanConditionalUnitConfine.density_antitone, shift_dominated and
residual_good extend shifted-sample domination and global confinement
to alpha<=1. The unit density is still decreasing in the gap because the
denominator increases strictly even though the numerator is constant.
No additional probability assumption on the residual sample is needed.
The conclusion of ParetoClanConditionalUnitMLE.physical_fit is:

```lean
theorem physical_fit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1≤1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (ParetoClanMoving.density (Threshold.sampleMin s n w) (scaledNuisance p e n v 3)
              (scaledNuisance p e n v 0) (scaledNuisance p e n v 1)
              (scaledNuisance p e n v 2) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

This is a global maximum of the **deleted conditional slice**, not of the
original likelihood. Information is the principal submatrix of ordinary
GB2 information in reported nuisance ordering (round 7 embeddings).
The endpoint estimator is the sample minimum with the previously proved
extreme limit.

ParetoClanUnitRoot.exponent_gt_one proves a deterministic necessary condition:
a positive-likelihood interior local maximizer along the threshold line
has edge exponent strictly greater than one. Consequently, when the exponent
is held at one there is no interior local maximizer of the original likelihood.
The deleted global conditional MLE and extreme estimator close those masks.

**Free exponent caveat.** This necessary condition does not prove that
local maximizers approaching a unit truth from the superunit side do not
exist. The original likelihood is unbounded when an allowed subunit candidate
approaches contact, but this is a global escape statement, not a proof about
interior local maxima on the other side. A nuisance fluctuation of order
n^-1/2 can make the fitted exponent superunit. The endpoint score then
includes the fitted exponent minus one divided by the minimum clearance,
and the deleted contrast does not approximate that term. Probability and
clearance-rate classification of such roots requires control of the original
joint score and Hessian on the shrinking superunit side, not just the deleted
score. No such conclusion is claimed here. Free-exponent unit rows remain open
even though their alternative global deleted nuisance fit is proved.

### GenBeta and NSBeta at unit edge

BetaUnitRoot.genBeta_exponent_gt_one and BetaUnitRoot.nsBeta_exponent_gt_one
give the analogous necessary condition for positive interior threshold-line
maxima. The NSBeta upper edge follows by reflection. The held-power GenBeta
global deleted fit GenBetaConditionalJointTransfer.physical_fit and the
one-endpoint NSBeta global deleted fit NSBetaConditionalJointFit.physical_fit
already include unit truth. They have beta principal-information inverse
in shape coordinates. The free-edge-exponent root question is not settled
by those conditional results.

BetaUnitRoot.genBeta_unit_alias proves an exact obstruction at unit upper
shape: for every different positive power a, the parameter
(a, p0*p1/a, 1) is distinct and induces the same physical gap law as p.
The distribution is exponential with rate p0*p1. When both power and lower
shape are free the full vector cannot be identified at unit; the quotient
rate is the meaningful parameter. The existing unit quotient theory
does not yield joint root theory with upper shape free. When lower shape
is held the alias is broken, but the existing full-rank conditional
confinement theorem excludes unit and is not used to claim closure.

### NSBeta asymmetric opposite edge

For alpha>=1 the edge density envelope increases in gap power, so the
previous lower-cutoff bound for pair spacings cannot be used.
SupportEdgeSpacingAboveOne.interval_mass_bound instead uses upper cutoff L
and obtains envelope 2*c*alpha*L^(alpha-1). Its relative_clearance theorem
proves the corresponding high-probability spacing bound.
SupportConditionalLogBelowTwo.deleted_change_negligible combines that
with fractional inverse moment q=(alpha/2+1)/2 for 1<alpha<2 (delegating
alpha<=1 to the previous theorem). The root-n scaled deleted log change
vanishes for every 0<alpha<2.

Both normalized beta sufficient statistics are treated in
NSBetaConditionalTwoBelowTwoStatistics.left_error and right_error,
including the width normalization; the uniform quadratic step is in
NSBetaConditionalTwoBelowTwoContrast.uniform_quadratic. The following
global shape fit holds:

```lean
theorem physical_fit {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0<2) (hb1 : p 1<2)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInfo p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j k : Fin n,j≠k ∧ s.obs j w=Threshold.sampleMin s n w ∧
          s.obs k w=Threshold.sampleMax s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          (∀ i : Fin n,i≠k → s.obs i w<Threshold.sampleMax s n w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ (Finset.univ.erase j).erase k,
            NSBeta.logDensity (Threshold.sampleMin s n w) (Threshold.sampleMax s n w)
              (s.obs i w) (nuisance p e n v)) (domain p e n) (m n w))}) atTop (𝓝 0)
```

The fit is measurable and root-n Gaussian with inverse principal beta
shape information. Both sample extremes are plugged in and deleted.
For a subunit endpoint with opposite subunit or held-unit exponent, this
provides the deleted shape estimator. For a fractional opposite exponent
it proves a **double-extreme plug-in shape estimator**, not that the
opposite endpoint maximizes the conditional likelihood: the opposite
local fit needs its fractional argmax theorem with the subunit endpoint
plugged in. For critical and regular opposite exponents the sample-extreme
plug-in does not have a negligible root-n displacement. These strata need
the correct critical/regular opposite-endpoint estimator and joint
expansion. Accordingly the four asymmetric CSV rows remain open as whole rows.

### GenBeta all-free subunit confinement

The previous local deleted fit and three-point separation from candidates
with upper shape at least one remain valid. No new all-free global
confinement result is established. A uniform empirical contrast gap over
simultaneous escapes of power, lower shape, and upper shape is still needed.
The held-lower and held-upper compactness results do not supply this gap
uniformly over the formerly held parameter.

### Split ledger

The ledger carries forward the previous full split ledger, one entry per
CSV key. Partial strata are identified in the theorem column.

| Family | Regime | Point | Status | Theorem / obligation |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | all free | 0<edge exponent <1 | open | GenBetaConditionalFreeFit.physical_fit (local deleted fit); GenBetaConditionalAllFreeShape.three_point_gap; uniform global confinement over all three nuisance coefficients open |
| genbeta | all free | edge exponent =1 | open | BetaUnitRoot.genBeta_exponent_gt_one; genBeta_unit_alias, product-only identification at unit; full free-exponent root and nuisance quotient analysis open |
| genbeta | all free | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldLowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1 | edge exponent =1 | open | BetaUnitRoot.genBeta_exponent_gt_one; held lower, free power; full-rank conditional fit at unit and joint root open |
| genbeta | shape1 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1+shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalPowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape3 | edge exponent =1 | open | BetaUnitRoot.genBeta_exponent_gt_one; GenBetaConditionalJointTransfer.physical_fit (held power); joint free-upper-shape root analysis open |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldUpperMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape3 | edge exponent =1 | open | BetaUnitRoot.genBeta_exponent_gt_one; GenBetaConditionalJointTransfer.physical_fit (held power); joint free-upper-shape root analysis open |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | all free | 0<edge exponent <1 | open | NSBetaConditionalTwoBelowTwoFit.physical_fit: both subunit or opposite unit, fractional (<2) double-extreme plug-in shape MLE; fractional opposite original local fit and opposite critical/regular joint fits open |
| nsbeta | all free | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | all free | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | max | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | max | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | min | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min+shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1 | 0<edge exponent <1 | open | NSBetaConditionalTwoBelowTwoFit.physical_fit: both subunit or opposite unit, fractional (<2) double-extreme plug-in shape MLE; fractional opposite original local fit and opposite critical/regular joint fits open |
| nsbeta | shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape1 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | open | NSBetaConditionalTwoBelowTwoFit.physical_fit: both subunit or opposite unit, fractional (<2) double-extreme plug-in shape MLE; fractional opposite original local fit and opposite critical/regular joint fits open |
| nsbeta | shape1+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | 0<edge exponent <1 | open | NSBetaConditionalTwoBelowTwoFit.physical_fit: both subunit or opposite unit, fractional (<2) double-extreme plug-in shape MLE; fractional opposite original local fit and opposite critical/regular joint fits open |
| nsbeta | shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | shape | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; global deleted nuisance fit proved; joint superunit-side root probability and rate open |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Round 8 closes 7 held-exponent Pareto-clan unit CSV rows as corrected. Full split ledger: {'lean-local': 88, 'corrected': 61, 'open': 43} (192 rows). No new lean-local claim.


### Validation

New modules: ParetoClanConditionalUnitContrast, ParetoClanConditionalUnitFit,
ParetoClanConditionalUnitConfine, ParetoClanConditionalUnitMLE,
ParetoClanUnitRoot, BetaUnitRoot, SupportEdgeSpacingAboveOne,
SupportConditionalLogBelowTwo, NSBetaConditionalStatisticsBelowTwo,
NSBetaConditionalTwoBelowTwoStatistics, NSBetaConditionalTwoBelowTwoContrast,
and NSBetaConditionalTwoBelowTwoFit.

Sequential targeted Lean builds used /tmp/umvl-cpu/run nice -n 10 env
LEAN_NUM_THREADS=1. Final integration, with temporary umbrella imports, used
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1
/home/jonas/.elan/bin/lake build Asymptotics.
**Build completed successfully (11672 jobs), exit status 0.** Wall time
0:08.94; peak RSS 1691740 KiB. The umbrella was restored; coverage CSV and
umbrella have no diff. No commits or board edits.


## Continuation (round 9) — 2026-12-06: quotient and asymmetric endpoint fits

### GenBeta: unit quotient

At upper shape one the GenBeta law depends on power and lower shape only through their product r. The corrected experiment restricts the upper shape to one, uses the sample maximum as endpoint and deletes it for the rate fit. This is a global maximizer on the identifiable quotient, not a global MLE of the original unrestricted family. The endpoint deficit multiplied by n converges to an exponential law of rate r/b, independently of the root-n quotient error with variance r². The same data law has a distinct parameter representative for every different positive power. With a held partner c, the identified coefficient has variance (r/c)². When the lower shape is held and upper shape remains free, the two-dimensional deleted local fit is full rank; the original free-upper root and global conditional confinement are not established. Held-power rows retain their earlier deleted fit.

### NSBeta: both endpoints moving, one subunit

Use the exact reflected Beta chart. Plug in and delete the designated subunit extreme. For opposite exponent ≤1 use the previous double-extreme global deleted shape fit. For opposite exponent >1 retain that extreme and maximize locally in the opposite endpoint and free shapes. The difference from the known-endpoint contrast is the explicit correction bounded by C(6|v|+4nm|v|), where m is the plugged subunit clearance and v is the opposite endpoint shift. Since √n m tends to zero in probability, this correction is uniformly negligible on root-n and faster windows. The critical case transfers the quadratic selector with variance 2 B(a,b) in normalized endpoint coordinates, independent of the root-n shape block (inverse free information). The fractional case transfers the Poisson argmax window selector, with scale Edge.scale and independent Gaussian shape block. Above two, the ordinary joint root-n information includes the opposite endpoint and its shape cross terms: it is the inverse free principal block of GenBetaMoving.jointInformation in the chart with power held at one. The smooth endpoint coordinate change has derivative one at the standardized truth. The subunit extreme has its previous marginal rate and limit; joint independence of that plug-in extreme from the other block is not asserted. The conditional fit for opposite exponent >1 is a local max, not an unrestricted global MLE. Reflection handles either designated subunit edge. These are corrected alternatives to the original all-free likelihood, which is unbounded.

### Pareto clan: unit free-exponent boundary

At fitted exponent ≤1 the existing monotonicity excludes an interior root. In the other direction, for each fixed positive finite sample and arbitrarily small contact neighborhood, all sufficiently nearby superunit nuisance parameters have a held-nuisance endpoint local maximum in that neighborhood. The proof compares a fixed interior point to the outer boundary using strict unit monotonicity and then invokes the zero density at superunit contact. This rules out extending unit monotonicity to the superunit side. Separately the deleted global nuisance fit has a nondegenerate Gaussian delta-method limit for the fitted exponent whenever an exponent factor is free; the probability of its exponent being at most one tends to one half. The variance is the free gradient quadratic form in the inverse information. Neither conclusion establishes a joint original-likelihood root: the undeleted contact log-gap term can be arbitrarily large in magnitude. A uniform profile comparison on a shrinking superunit branch is needed for existence, and uniform control of the joint score down to arbitrarily small clearance is needed for nonexistence. The deleted-fit sign probability is not a joint-root existence probability. No unconditional joint unit-root classification or endpoint rate is claimed; all 18 rows remain open.

### GenBeta: all-free subunit nuisance confinement

The log-Gamma ratio bounds, beta monotonicity and exponential majorant give simultaneous confinement for every positive candidate with upper shape ≤1, including rate/shape/power escapes and the gamma face. The iid uniform likelihood gap and local Hessian event transfer to residual data via SupportDeletedDomination. The selected local fit is consequently a global deleted conditional MLE on that entire restricted slice, not just on a compact cap. The information is the inverse free block of GenBetaPowerLocal.information. Candidates with upper shape >1 are still not controlled uniformly; hence the unrestricted all-free row remains open.

### Checked theorem statements

**GenBetaUnitQuotientFit.corrected_fit**

```lean
theorem corrected_fit {p : GenBetaPowerLocal.V}
    (hp : p ∈ GenBetaPowerLocal.positiveDomain) (hu : p 2 = 1)
    {b : ℝ} (hb : 0 < b) (s : IIDSample P (GenBetaMoving.physicalLaw 0 p)) :
    let t := unitSample hp hu b s
    let r := p 0 * p 1
    let := isProbabilityMeasure_expMeasure (div_pos (mul_pos hp.1 hp.2.1) hb)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * (b - (powerFit t n w).1), sqrt (n : ℝ) * (conditionalRate t n w - r)))
      atTop id (fun _ ↦ P) ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal)) ∧
    (∀ n ≥ 2, ∀ᵐ w ∂P, ∃ j : Fin n, t.obs j w = sampleMax t n w ∧
      (∀ i : Fin n, i ≠ j → t.obs i w < sampleMax t n w) ∧
      conditionalRate t n w ∈ Ioi 0 ∧
      IsMaxOn (fun z : ℝ ↦ ∑ i ∈ Finset.univ.erase j,
        (log z - z * log (sampleMax t n w / t.obs i w))) (Ioi 0) (conditionalRate t n w)) ∧
    (∀ a > 0, a ≠ p 0 →
       ∃ q ∈ GenBetaPowerLocal.positiveDomain, q ≠ p ∧ q 2 = 1 ∧
        GenBetaMoving.physicalLaw 0 q = GenBetaMoving.physicalLaw 0 p)
```

**GenBetaUnitHeldLower.physical_fit**

```lean
theorem physical_fit {b : ℝ} (hb : 0<b) {u : U} (hu : u∈GenBetaPowerLocal.HeldLower.domain)
    (hunit : u 1=1) (s : IIDSample P (physicalLaw 0 (embed b u))) :
    ∃ m : ℕ→Ω→U, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (multivariateGaussian 0 (info b u)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(scaledNuisance (embed b u) inc n (m n w)∈positiveDomain ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsLocalMax (fun v : U ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance (embed b u) inc n v) (s.obs i w))) (m n w))})
        atTop (𝓝 0)
```

**NSBetaConditionalOppositeFractional.physical_fit**

```lean
theorem physical_fit {p : V} (ha : 1<p 0) (ha2 : p 0<2) (hb : 0<p 1) (hb1 : p 1≤1)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (e : Fin k ↪ Fin 2) :
    let ha0 : 0<p 0 := by linarith
    let := Endpoint.poissonLaw_probability (p 0)
    let L := (Endpoint.poissonLaw (p 0)).map (Endpoint.poissonRoot (p 0))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧
        0<nuisance p e n (m n w).2 1 ∧
        ∃ j : Fin n,s.obs j w=1-(data p ha0 hb s n w).2.2 ∧
          (∀ i : Fin n,i≠j → s.obs i w<s.obs j w) ∧
          (∀ i : Fin n,0<s.obs i w+(m n w).1/rate (p 0) (p 1) n) ∧
          IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-(v.1/rate (p 0) (p 1) n)) (s.obs j w) (s.obs i w) (nuisance p e n v.2))
            (m n w))}) atTop (𝓝 0)
```

**NSBetaConditionalOppositeCriticalFit.physical_fit**

```lean
theorem physical_fit {p : V} (ha2 : p 0=2) (hb : 0<p 1) (hb1 : p 1≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1))) :
    let ha : 0<p 0 := by linarith
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        ((gaussianReal 0 (coefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInfo p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬(0<nuisance p e n (m n w).2 0 ∧
        0<nuisance p e n (m n w).2 1 ∧
        ∃ j : Fin n,s.obs j w=1-(data p ha hb s n w).2.2 ∧
          (∀ i : Fin n,i≠j → s.obs i w<s.obs j w) ∧
          (∀ i : Fin n,0<s.obs i w+(m n w).1/rate n) ∧
          IsLocalMax (fun v : ℝ×F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-(v.1/rate n)) (s.obs j w) (s.obs i w) (nuisance p e n v.2))
            (m n w))}) atTop (𝓝 0)
```

**NSBetaRegularOppositePhysical.physical_fit**

```lean
theorem physical_fit {a b : ℝ} (ha : 2<a) (hb : 0<b) (hb1 : b≤1)
    (e : Fin k ↪ Fin 4) (hheld : (1:Fin 4)∉range e)
    (s : IIDSample P (GenBetaPowerLocal.law (truth a b))) :
    let ha0 : 0<a := by linarith
    let t := betaSample ha0 hb s
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (NSBetaRegularOppositeFit.information a b e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(0<candidate a b e n (m n w) 3 ∧
        0<candidate a b e n (m n w) 2 ∧
        ∃ j : Fin n,t.obs j w=1-
          (NSBetaConditionalOppositeCritical.data (betaTruth a b) ha0 hb t n w).2.2 ∧
          (∀ i : Fin n,i≠j → t.obs i w<t.obs j w) ∧
          (∀ i : Fin n,0<t.obs i w+displacement (candidate a b e n (m n w))) ∧
          IsLocalMax (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            NSBeta.logDensity (-displacement (candidate a b e n v)) (t.obs j w)
              (t.obs i w) (betaShape (candidate a b e n v))) (m n w))}) atTop (𝓝 0)
```

**ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit**

```lean
theorem endpoint_local_max_near_unit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {m : ℝ} (hm : ∀ i,m≤x i)
    (hj : ∃ j,x j=m) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ q in 𝓝 p, q∈GB2.domain → 1<q 0*q 1 →
      ∃ t∈Ioo (0:ℝ) ε,
        IsLocalMax (fun u ↦ ∏ i, ParetoClanMoving.density (m-u) (q 3) (q 0) (q 1) (q 2) (x i)) t
```

**ParetoClanUnitExponentLimit.conditional_subunit_probability**

```lean
theorem conditional_subunit_probability {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) (m : ℕ→Ω→F)
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) :
    Tendsto (fun n ↦ P {w | scaledNuisance p e n (m n w) 0*scaledNuisance p e n (m n w) 1≤1})
      atTop (𝓝 (1/2:ℝ≥0∞))
```

**GenBetaConditionalAllFreeConfine.confines_non_superunit**

```lean
theorem confines_non_superunit {p : V} (hp : p∈domain) (ha : p 2<1) (s : IIDSample P (law p)) :
    ∃ K : Set V,IsCompact K ∧ K⊆positiveDomain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ q 2≤1 ∧ q∉K} δ
```

**GenBetaConditionalAllFreeResidualMLE.physical_fit**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

### Split ledger

One row per split CSV key; regular rows unchanged. Partial strata remain open unless the corrected experiment covers the entire split point.

| Family | Regime | Point | Status | Theorem / obligation |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape3 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | all free | 0<edge exponent <1 | open | GenBetaConditionalAllFreeResidualMLE.physical_fit: global deleted fit restricted to upper shape ≤1; superunit candidate confinement open |
| genbeta | all free | edge exponent =1 | corrected | GenBetaUnitQuotientFit.corrected_fit: identified product, unit-restricted deleted quotient MLE; separate power/lower shape non-identified |
| genbeta | all free | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldLowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1 | edge exponent =1 | open | GenBetaUnitHeldLower.physical_fit: full-rank deleted local fit; global confinement and original joint root open |
| genbeta | shape1 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1+shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalPowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape3 | edge exponent =1 | open | GenBetaConditionalJointTransfer.physical_fit (held power); GenBetaUnitQuotientFit.held_partner_fit on unit stratum; original free-upper root open |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldUpperMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape3 | edge exponent =1 | open | GenBetaConditionalJointTransfer.physical_fit (held power); GenBetaUnitQuotientFit.held_partner_fit on unit stratum; original free-upper root open |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | all free | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | all free | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | all free | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | max | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | max | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | min | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min+shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape1 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape1+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open |
| nsbeta | shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | shape | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | all free | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1 | edge exponent =1 | open | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanUnitEndpointProfile.endpoint_local_max_near_unit; ParetoClanUnitExponentLimit.conditional_subunit_probability; joint original root existence and rate open |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Round 9 ledger: {'lean-local': 88, 'corrected': 66, 'open': 38} (192 rows). Five newly corrected rows. No new original-likelihood lean-local claim.


### Validation

New modules: GenBetaConditionalAllFreeBounds, GenBetaConditionalAllFreeConfine, GenBetaConditionalAllFreeResidual, GenBetaConditionalAllFreeResidualMLE, GenBetaUnitHeldLower, GenBetaUnitQuotientFit, NSBetaConditionalOpposite, NSBetaConditionalOppositeCritical, NSBetaConditionalOppositeCriticalFit, NSBetaConditionalOppositeFractional, NSBetaRegularOpposite, NSBetaRegularOppositeFit, NSBetaRegularOppositePhysical, ParetoClanUnitEndpointProfile, ParetoClanUnitExponentLimit, SupportRelativeQuadratic.

All new modules passed the final integrated build with temporary imports, using\n
```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Build completed successfully (11704 jobs), exit status 0.** Wall time 0:24.96; peak RSS 1694508 KiB (GNU time). The umbrella was restored. No commits, board or coverage edits.

## Continuation (round 10) — 2026-12-06: unit-edge branch classification and full GenBeta conditional confinement

### Pareto clan: unit exponent free

A correction to the proposed dichotomy is necessary. The sample-extreme plus deleted conditional fit is **not a global MLE of the original likelihood** if either factor of the edge exponent is free. At every finite sample with a minimum, fixing all other nuisance coefficients and decreasing one free exponent factor arbitrarily little produces a subunit candidate. Approaching sample contact at that candidate makes the likelihood arbitrarily large. ParetoClanUnitUnbounded.spike_every_neighborhood proves this on the actual arbitrary coordinate hold mask, in every positive nuisance radius and left-contact radius. It applies even if the true exponent is exactly one. Thus original global existence cannot follow from absence of a local root in any neighborhood. The global conditional MLE of round 8 is sound only as an alternative deleted experiment.

The positive branch is now a genuine *joint* original-likelihood local maximum, not just an endpoint profile. Let m be the sample minimum, t=m−threshold the contact clearance, d_i=x_i−m, j the unique minimum, δ(q)=q0*q1−1, C(q) the logarithm of the edge coefficient, and H_q(d)=log(1+q3^(−q0)d^q0). The exact undeleted likelihood identity is the retained log likelihood plus C(q)+δ(q) log t+δ(q) times the retained log shift, minus (q1+q2) times H_q(t) and the sum of smooth shifts. The upper comparison is uniform down to arbitrarily small positive t≤m; the singular retained shift is negligible because the exponent deviation is O(1/√n) and the deleted log-shift statistic is o_p(√n). A lower comparison is furnished by the explicit trial t=m/n², using the relative-clearance event, a W/n bound on its retained log shift, the existing log-minimum theorem, and continuity of the contact smooth term. On an interior observation window the smooth derivative has a strictly positive uniform minimum. Hence the outer clearance face at any fixed fraction of m loses a fixed positive amount when n*m and the window count are bounded below. Compact selection on the superunit nuisance ball and clearance interval gives an interior joint maximum; the likelihood is zero at contact on this branch. The theorem allows arbitrarily small fixed root-n distance from the Gaussian oracle and arbitrarily small fixed fraction of the sample clearance.

For every hold mask with either exponent factor free, ParetoClanUnitJointProbability.positive_probability_joint_root proves that, eventually, the probability of existence of such a joint root in a bounded root-n nuisance window is at least 1/8. The constant is deliberately nonsharp: the exponent delta-method normal has positive variance, and the probability bound uses a Gaussian right-tail cutoff plus tightness, a small-minimum union bound and the fixed-window LLN. This disproves the proposed universal high-probability absence of joint local maxima, without claiming high-probability existence. The positive-branch nuisance approximation is to the usual Gaussian oracle with inverse free information; a measurable selected-root joint law conditional on branch is not yet proved.

The opposite direction is also proved on the bounded root-n inward window. The full nuisance score at contact has leading term log(t) times the exponent gradient and a uniformly bounded remainder on compact parameter sets. No lower bound on t is required. The normalized retained score at every 0≤t≤m has the ordinary first-order linearization, using the log-shift and log-minimum estimates, compact score Lipschitz bound and uniform Hessian LLN. Take the free direction I_free⁻¹ times the exponent gradient, embedded in the clan chart. On the negative oracle branch bounded away from zero, the retained directional score is strictly negative for every superunit candidate in a bounded root-n box. The potentially arbitrarily negative contact logarithm has a positive coefficient in that direction and therefore cannot reverse the sign. The actual original local maximum would have directional derivative zero, a contradiction. ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch formalizes the vanishing probability of such roots on this branch. The inverse-mean lemma also proves that the empirical inverse-distance mean divided by √n tends to zero in probability at unit truth, despite the infinite first inverse moment, using an integrable 3/4 inverse moment and the small-minimum bound.

The full unrestricted local classification remains open: the negative-branch result covers the root-n inward window, not all feasible consistent roots with slower nuisance rates or outward thresholds; a localization theorem for all such roots and a measurable conditional mixed-limit selection are outstanding. It would be incorrect to call all 18 free-exponent rows lean-local or corrected under the requested criterion. The two branch theorems are shared over the clan hold mask, and the exact spike theorem excludes an original global MLE under every such mask.

### GenBeta: all-free subunit nuisance confinement (closed)

The missing superunit separation is now uniform over the entire candidate region, including simultaneous arbitrary escapes of all three nuisance coefficients. In physical distance the log density is strictly convex for subunit truth, concave for every candidate with upper shape at least one. Three fixed disjoint positive-distance windows have a uniform strict Jensen gap; every log-concave candidate must differ from the truth by a fixed log-density tolerance throughout at least one window. The normalized square-root density ratio therefore has affinity bounded strictly below one, uniformly in all superunit candidates. The halfline log-concave normalization argument bounds candidate peaks on every competitive mean-likelihood superlevel using empirical absolute deviation from two positive data windows. It requires neither an attained mode nor bounded candidate parameter coordinates. On a fixed compact distance interval the square-root ratio has convex bounded superlevel sets; the vendored Glivenko–Cantelli theorem controls their empirical masses uniformly, and layer cake gives the uniform integral bound. Outside this interval, the log-likelihood contrast is bounded by the common log-peak bound plus the integrable true log density, and the tails are arbitrarily small by dominated convergence. This gives a positive uniform empirical contrast gap on the whole superunit region.

Combine with round 9 non-superunit confinement and compact exclusion, transfer the bad event to deleted-minimum residual data through SupportDeletedDomination, and use the negative Hessian event on the local ball. GenBetaConditionalFullResidualMLE.physical_fit is a global deleted nuisance maximizer on the entire positive held/free slice, including all three free coefficients, with root-n Gaussian inverse free information. There is no artificial cap on upper shape. In original coordinates the endpoint is the sample maximum (equivalently the sample minimum of the reflected log chart); its extreme limit was proved earlier. This is a corrected estimator, never an original MLE.

### Remaining GenBeta and NSBeta unit rows

The original likelihood is unbounded in every nuisance/contact neighborhood if the unit-edge exponent is free. BetaUnitUnbounded.genBeta_spike_every_neighborhood changes only the upper shape and the physical-gap threshold, preserving both other coefficients; BetaUnitUnbounded.nsBeta_spike_every_neighborhood changes only the lower shape and lower endpoint, with reflection for the upper edge and the other endpoint held at its feasible value. These rule out the original global MLE conclusion. The earlier identifiable quotient and deleted conditional fits remain valid. The beta-specific positive/negative joint branch expansions, in particular asymmetric and simultaneous two-edge unit configurations, are not completed. No additional beta unit row is closed by the spike theorem alone. The eight remaining NSBeta two-moving-endpoint critical/fractional rows are unchanged and out of this round’s unit-edge scope.

### Checked theorem statements

**ParetoClanUnitUnbounded.spike_every_neighborhood**

```lean
theorem spike_every_neighborhood {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    {k : ℕ} (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m : ℝ} (hm : ∀ i,m≤x i) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ v : EuclideanSpace ℝ (Fin k), ‖v‖<r ∧
      ∃ d∈Ioo (0:ℝ) ε, let q := p+Held.includeCoordinates e v
        q∈GB2.domain ∧
        B < ∏ i, ParetoClanMoving.density (m-d) (q 3) (q 0) (q 1) (q 2) (x i)
```

**ParetoClanUnitJointEvent.joint_on_positive_branch_small**

```lean
theorem joint_on_positive_branch_small {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M a b η : ℝ}
    (hM : 0<M) (ha0 : 0<a) (hb : 0<b) (hη : 0<η)
    {rmax lam : ℝ} (hrmax : 0<rmax) (hlam : 0<lam) (hlam1 : lam≤1) :
    ∃ r>0,r≤rmax ∧ Tendsto (fun n ↦ P {w |
      ‖oracle p e s n w‖≤M ∧
      a≤sqrt (n:ℝ)*edgeDelta (scaledNuisance p e n (oracle p e s n w)) ∧
      b≤(n:ℝ)*Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1/2 ∧
      η≤empiricalMean s (BurrSeamConfine.window 1 2) n w ∧
      ¬∃ v∈Metric.ball (oracle p e s n w) r,∃ t∈Ioo 0 (lam*Threshold.sampleMin s n w),
        IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)})
      atTop (𝓝 0)
```

**ParetoClanUnitJointProbability.positive_probability_joint_root**

```lean
theorem positive_probability_joint_root {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) :
    ∃ M>0,∀ᶠ n : ℕ in atTop,
      (1/8:ℝ≥0∞)≤P {w | ∃ v : F,‖v‖≤M ∧
        ∃ t∈Ioo 0 (Threshold.sampleMin s n w),
          IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
            (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)}
```

**ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch**

```lean
theorem no_superunit_root_on_negative_branch {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) {M a : ℝ} (hM : 0<M) (ha0 : 0<a) :
    Tendsto (fun n ↦ P {w | ⟪gradient p e,oracle p e s n w⟫≤ -a ∧
      ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j→Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ 1<scaledNuisance p e n v 0*scaledNuisance p e n v 1 ∧
      ∃ t∈Ioc 0 (Threshold.sampleMin s n w),
        IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)})
      atTop (𝓝 0)
```

**ParetoClanUnitOuterClearance.inverse_mean_negligible**

```lean
theorem inverse_mean_negligible {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (s : IIDSample P (distanceLaw p)) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ε≤(sqrt (n:ℝ))⁻¹*empiricalMean s (fun x ↦ x⁻¹) n w}) atTop (𝓝 0)
```

**GenBetaSuperunitConfine.excludes_superunit**

```lean
theorem excludes_superunit {p : V} (hp : p∈positiveDomain) (ha : p 2<1)
    (s : IIDSample P (law p)) :
    ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ 1≤q 2} δ
```

**GenBetaConditionalFullResidualMLE.physical_fit**

```lean
theorem physical_fit {p : V} (hp : p∈GenBetaPowerLocal.domain) (ha : p 2<1)
    (e : Fin k ↪ Fin 3) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (freeInformation p e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈domain p e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (scaledNuisance p e n v) (s.obs i w))) (domain p e n) (m n w))})
        atTop (𝓝 0)
```

**BetaUnitUnbounded.genBeta_spike_every_neighborhood**

```lean
theorem genBeta_spike_every_neighborhood {p : GenBetaPowerLocal.V}
    (hp : p∈GenBetaPowerLocal.positiveDomain) (ha : p 2=1)
    {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m : ℝ} (hm : ∀ i,m≤x i) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ q : GenBetaPowerLocal.V,q∈GenBetaPowerLocal.positiveDomain ∧
      q 0=p 0 ∧ q 1=p 1 ∧ ‖q-p‖<r ∧
      ∃ d∈Ioo (0:ℝ) ε,B<∏ i,GenBetaMoving.density (m-d) q (x i)
```

**BetaUnitUnbounded.nsBeta_spike_every_neighborhood**

```lean
theorem nsBeta_spike_every_neighborhood {n : ℕ} {b U m : ℝ} (hb : 0<b)
    (x : Fin n→ℝ) (j : Fin n) (hm : ∀ i,m≤x i) (hU : ∀ i,x i<U) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ a∈Ioo (0:ℝ) 1,|a-1|<r ∧
      ∃ d∈Ioo (0:ℝ) ε,B<∏ i,NSBetaEdge.leftDensity a b U (x i) (m-d)
```

### Split ledger

One line per split CSV key (192 distinct keys); regular rows unchanged. Partial results are marked open.

| Family | Regime | Point | Status | Theorem / obligation |
|---|---|---|---|---|
| fpareto | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | all free | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape2 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| fpareto | scale+shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| fpareto | scale+shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| fpareto | scale+shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape1+shape3 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale+shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | scale+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | scale+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | scale+shape3 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | scale+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape1+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape1+shape3 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape2+shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape2+shape3 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| fpareto | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| fpareto | shape3 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| fpareto | shape3 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| fpareto | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| genbeta | all free | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | all free | 0<edge exponent <1 | corrected | GenBetaConditionalFullResidualMLE.physical_fit: global deleted conditional MLE on entire positive free slice; sample extreme marginal limit |
| genbeta | all free | edge exponent =1 | corrected | GenBetaUnitQuotientFit.corrected_fit: identified product, unit-restricted deleted quotient MLE; separate power/lower shape non-identified |
| genbeta | all free | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldLowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1 | edge exponent =1 | open | GenBetaUnitHeldLower.physical_fit: full-rank deleted local fit; global confinement and original joint root open; BetaUnitUnbounded.genBeta_spike_every_neighborhood (free exponent, original global MLE impossible) |
| genbeta | shape1 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape1+shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalPowerMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape1+shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape1+shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_critical |
| genbeta | shape1+shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_spike; GenBetaEdge.likelihood_strictMono; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaEdge.likelihood_strictMono; unit bound; GenBetaEdge.reported_extreme_limit |
| genbeta | shape1+shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) GenBetaEdge.reported_fractional |
| genbeta | shape1+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape1+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape1+shape3 | edge exponent =1 | open | GenBetaConditionalJointTransfer.physical_fit (held power); GenBetaUnitQuotientFit.held_partner_fit on unit stratum; original free-upper root open; BetaUnitUnbounded.genBeta_spike_every_neighborhood (free exponent, original global MLE impossible) |
| genbeta | shape1+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape2 | edge exponent =2 | lean-local | GenBetaFreeCriticalFit.exists_joint_fit |
| genbeta | shape2 | 0<edge exponent <1 | corrected | GenBetaConditionalHeldUpperMLE.physical_fit; previous endpoint extreme theorem |
| genbeta | shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_limit (identified product only) |
| genbeta | shape2 | 1<edge exponent <2 | lean-local | GenBetaFreeFractionalFit.exists_joint_fit |
| genbeta | shape2+shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape2+shape3 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) GenBetaConditionalTransfer.conditional_fit |
| genbeta | shape2+shape3 | edge exponent =1 | corrected | lean (TASK-676 corrected) GenBetaUnitConditional.conditional_held_limit; conditional_fit_ae |
| genbeta | shape2+shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| genbeta | shape3 | edge exponent =2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.critical_fit |
| genbeta | shape3 | 0<edge exponent <1 | corrected | lean (TASK-676) GenBetaConditionalJointTransfer.physical_fit; previous endpoint extreme theorem |
| genbeta | shape3 | edge exponent =1 | open | GenBetaConditionalJointTransfer.physical_fit (held power); GenBetaUnitQuotientFit.held_partner_fit on unit stratum; original free-upper root open; BetaUnitUnbounded.genBeta_spike_every_neighborhood (free exponent, original global MLE impossible) |
| genbeta | shape3 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) GenBetaHeldPowerMixed.fractional_fit |
| nsbeta | all free | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | all free | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | all free | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | all free | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | max | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | max | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | max+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | max+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_critical |
| nsbeta | max+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | max+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.lower_fit_fractional |
| nsbeta | max+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | max+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | max+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | max+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | min | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape1 | 0<edge exponent <1 | corrected | lean (TASK-676) NSBetaConditionalJointFit.physical_fit (reflection for maximum); previous endpoint extreme theorem |
| nsbeta | min+shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalJointFit.physical_fit; global deleted shape MLE, joint free-shape root analysis open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | min+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | min+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_critical |
| nsbeta | min+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_spike (reflection for upper); NSBetaEdge.leftLikelihood_strictMono (reflection for upper); NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaEdge.leftLikelihood_strictMono (reflection for upper); unit bound; NSBetaEdge.lower_minimum_limit / upper_minimum_limit |
| nsbeta | min+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) NSBetaEdge.upper_fit_fractional |
| nsbeta | min+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676) NSBetaCriticalFit.exists_joint_fit |
| nsbeta | min+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) NSBetaConditionalFit.physical_conditional_fit (reflection as needed) |
| nsbeta | min+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676) NSBetaFractionalFit.exists_joint_fit |
| nsbeta | shape1 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape1 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | shape1 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape1+shape2 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape1+shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | shape1+shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | edge exponent =2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| nsbeta | shape2 | 0<edge exponent <1 | corrected | Opposite ≤1: NSBetaConditionalTwoBelowTwoFit.physical_fit; fractional: NSBetaConditionalOppositeFractional.physical_fit; critical: NSBetaConditionalOppositeCriticalFit.physical_fit; regular: NSBetaRegularOppositePhysical.physical_fit; conditional local fit for opposite >1 |
| nsbeta | shape2 | edge exponent =1 | open | BetaUnitRoot.nsBeta_exponent_gt_one (reflect for upper); NSBetaConditionalTwoBelowTwoFit.physical_fit when both exponents <2; free-exponent root analysis and opposite edge >=2 open; BetaUnitUnbounded.nsBeta_spike_every_neighborhood (reflection as needed; free exponent, original global MLE impossible) |
| nsbeta | shape2 | 1<edge exponent <2 | open | Exponent of small-edge probability, not necessarily a named coefficient: shape1 at min, shape2 at max; only free endpoint(s).; TASK-676: NSBetaEdge.lower_minimum_limit / upper_minimum_limit; joint mixed-rate local fit open; not in round 7 scope |
| pareto3 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | all free | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto3 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | scale | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto3 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | scale+shape | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto3 | scale+shape | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto3 | scale+shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto3 | shape | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto3 | shape | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto3 | shape | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto3 | shape | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | all free | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | all free | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto4 | all free | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto4 | scale | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape1 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto4 | scale+shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 edge) ParetoClanEdgeFit.critical_fit_limit |
| pareto4 | scale+shape1+shape2 | 0<edge exponent <1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_spike; ParetoClanEdge.likelihood_strictMono; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | edge exponent =1 | corrected | lean (TASK-676 corrected) ParetoClanEdge.likelihood_strictMono; unit bound; ParetoClanEdge.physical_minimum_limit |
| pareto4 | scale+shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 edge) ParetoClanFractionalFit.fractional_fit_limit |
| pareto4 | scale+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | scale+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | scale+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | scale+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1 | edge exponent =1 | open | ParetoClanUnitJointProbability.positive_probability_joint_root; ParetoClanUnitJointEvent.joint_on_positive_branch_small; ParetoClanUnitNegativeBranch.no_superunit_root_on_negative_branch (bounded root-n inward window); full root localization and selected joint limit open |
| pareto4 | shape1 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape1+shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape1+shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape1+shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | edge exponent =2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanCriticalFit.joint_fit_limit / feasible_fit_probability / reported_fit_limit |
| pareto4 | shape2 | 0<edge exponent <1 | corrected | ParetoClanConditionalMLE.physical_fit; previous endpoint extreme theorem |
| pareto4 | shape2 | edge exponent =1 | corrected | ParetoClanConditionalUnitMLE.physical_fit; ParetoClanEdge.physical_minimum_limit; ParetoClanUnitRoot.exponent_gt_one; exponent held, no interior local maximum |
| pareto4 | shape2 | 1<edge exponent <2 | lean-local | lean-local (TASK-676 mixed-rate) ParetoClanFractionalJoint.joint_fit_limit / feasible_fit_probability / reported_fit_limit |

Round 10 ledger: {'lean-local': 88, 'corrected': 67, 'open': 37} (192 rows). One newly corrected complete row. No new unconditional original-likelihood lean-local claim.


### Validation

New modules: BetaUnitUnbounded, GenBetaConditionalFullResidual, GenBetaConditionalFullResidualMLE, GenBetaSuperunitConfine, GenBetaSuperunitShape, ParetoClanUnitJointBounds, ParetoClanUnitJointContrast, ParetoClanUnitJointEvent, ParetoClanUnitJointProbability, ParetoClanUnitJointProfile, ParetoClanUnitJointSelection, ParetoClanUnitNegativeBranch, ParetoClanUnitNegativeScore, ParetoClanUnitOuterClearance, ParetoClanUnitRetainedScore, ParetoClanUnitUnbounded, SupportEmpiricalIntervals, SupportIntervalUniform, SupportLogConcaveExclusion, SupportLogConcavePeak, SupportLogConvexSeparation.

Sequential targeted Lean checks and builds used the CPU wrapper, nice -n 10 and LEAN_NUM_THREADS=1. Final integration used temporary imports of only the new modules:

```sh
timeout 1200 /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

**Build completed successfully (11824 jobs), exit status 0.** Wall time 0:32.55, user time 42.60 s, system time 7.70 s, peak RSS 1840160 KiB (GNU time). The final source scan found no proof placeholders. The umbrella was restored; both umbrella and coverage CSV have no diff. No commits or board edits.
