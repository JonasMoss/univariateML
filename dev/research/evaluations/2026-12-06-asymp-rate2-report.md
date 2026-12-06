# TASK-690 — uniform-face and held Tukey rate-to-limit continuation

## Outcome

**No complete coverage row is promoted by this continuation.** The symmetric
`xi=1` stratum of the SGED mean+xi-held row now has an actual closed-fit
physical limit, by an exact likelihood and reported-SD transfer. This stratum
does not exhaust the CSV row. All seven rows retain their previous rate
status. The new lemmas eliminate several distinct local-experiment
obligations for the uniform rows, but are not a proof of estimator selection
across the hard and soft components.

All new Lean declarations are in job-specific `Asymptotics.Rate2*`
namespaces. The pre-existing existence models, coverage CSV, and shared
asymptotics machinery have not been edited.

## GED, all free, uniform face

The atlas escape is `nu -> infinity` with finite mean and SD. Kernel
half-width is the convenient coordinate, reciprocal shape zero denotes the
hard uniform distribution. The existing global finite-fit localization is
`Twopiece3FreeUniformTight.finite_fit_rate`, using the global shape cutoff,
shape confinement, and endpoint witnesses. It is not a theorem about
selection from the closure; the hard competitor must also be retained.

### Moving marks and envelopes

The previous continuation proved pointwise local log-power convergence
away from zero temperature. The following new bound supplies the missing
finite-sample displacement envelope, including observations which cross the
join.

```lean
theorem displaced_power_bound {N D a R u d t : ℝ}
    (hN : 0<N) (hD : 0≤D) (hND : 4*D≤N)
    (hu : 0≤u) (hd : |d|≤D) (ha : 0<a) (ht : t∈Icc a R) :
    |exp (-u/N)+d/N|^(N/t) ≤
      exp (2*D/a)*exp (-u/R)+(3/4:ℝ)^(N/R)
```

`Rate2MovingTail.displaced_tail_sum` sums this over any subset of the
finite sample, and `Rate2MovingTail.crossing_vanishes` proves that the
second term, even multiplied by n, tends to zero. In the outer half-radius
the displaced power is bounded by a fixed multiple of the old exponential
mark; the inner half-radius has a base bounded by 3/4 and may cross the
join.

A more useful envelope for both GED and SGED works directly in physical
endpoint units. Write y for inward depth from the true edge, d for outward
displacement, w for the side-width fraction, N for sample size and t for
the total local reciprocal shape. All displacements and depths are in
units of the full uniform width. The one-sided normalized kernel is
the positive part of 1-(y+d)/(N*w). This is not a fixed-join approximation.

```lean
theorem physical_tail_bound {N w t R y d D : ℝ}
    (hN : 0<N) (hw : 0<w) (ht : 0<t) (hR : 0<R)
    (hwt : w*t≤R) (hd : -D≤d) (hy : D≤y) :
    (max (1-(y+d)/(N*w)) 0)^(N/t) ≤ exp (-(y-D)/R)
```

```lean
theorem physical_mark_limit {u w t : ℕ→ℝ} {U W T : ℝ}
    (hu : Tendsto u atTop (𝓝 U)) (hw : Tendsto w atTop (𝓝 W))
    (ht : Tendsto t atTop (𝓝 T)) (hW : 0<W) (hT : 0<T) :
    Tendsto (fun n : ℕ ↦ (max (1-u n/((n:ℝ)*w n)) 0)^((n:ℝ)/t n))
      atTop (𝓝 (exp (-U/(W*T))))
```

These are `Rate2PhysicalTail` theorems. The first does not require a
lower bound on w or t: only the upper bound on their product. The
second requires a strictly positive limiting width fraction and temperature.
It uses the analytic log quotient at zero from Binet. No omission of
central observations is required in either theorem.

### Joint count experiment and hard trace

In normalized support (0,1), the marked boxes are intervals
`(a_j/n,b_j/n] ∩ (-∞,1/2)` for the left edge, and their reflections
for the right edge. The midpoint truncation ensures joint disjointness
even at small n. The eventual exact cell masses are `(b_j-a_j)/n`.
The following theorem uses the pre-existing rare-box multinomial limit;
thus independence is between two sets of boxes in the *same sample*,
not assumed from marginal laws.

```lean
theorem marked_box_counts (s : IIDSample P (uniformLaw 0 1))
    {J : Type*} [Fintype J] (a b : J→ℝ) (ha : ∀ j,0≤a j)
    (hab : ∀ j,a j≤b j)
    (hdis : Pairwise (fun j k ↦ Disjoint (Ioc (a j) (b j)) (Ioc (a k) (b k))))
    (k : Bool×J→ℕ) :
    Tendsto (fun n ↦ P.real {ω | ∀ j : Bool×J,
      ((Finset.range n).filter (fun i ↦ s.obs i ω∈box a b n j)).card=k j})
      atTop (𝓝 (∏ j : Bool×J,(poissonMeasure (b j.2-a j.2).toNNReal).real {k j}))
```

This is `Rate2UniformCounts.marked_box_counts`. It identifies the
joint finite-cell count limit of the physical edge processes as the
independent unit-rate Poisson experiment. The path-valued consequence
is not yet proved.

The stochastic truncation envelope is now available as well. For
`tail n M R x = (Ioi (M/n)).indicator (fun y ↦ exp (-n/R*y)) x`,
the exact uniform-law integral is bounded by its integral on the
whole half-line (M/n,∞). Markov then gives:

```lean
theorem sample_tail_probability (s : IIDSample P (uniformLaw 0 1))
    {n : ℕ} (hn : 0<n) {R ε : ℝ} (hR : 0<R) (hε : 0<ε) (M : ℝ) :
    P.real {ω | ε≤∑ i∈Finset.range n,tail n M R (s.obs i ω)}≤R*exp (-M/R)/ε
```

This is `Rate2UniformTailProbability.sample_tail_probability`. The
right-edge bound follows by reflection. Multiplying by exp(D/R) controls
the entire discarded tail uniformly over the displacement and effective
temperature box of the physical-tail bound.

The hard candidate, before selection against finite shapes, already has
an exact reported-coordinate limit. Uniform endpoint errors have the
joint exponential limit from `Threshold.uniform_joint_limit`.
The midpoint and range divided by sqrt(12) are the actual uniform mean
and SD.

```lean
theorem hard_candidate_limit {a b : ℝ} (hab : a<b)
    (s : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((sampleMin s n ω+sampleMax s n ω)/2-(a+b)/2),
       (n:ℝ)*((sampleMax s n ω-sampleMin s n ω)/sqrt 12-(b-a)/sqrt 12)))
      atTop (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,-(z.1+z.2)/sqrt 12)) (fun _ ↦ P)
      ((expMeasure (1/(b-a))).prod (expMeasure (1/(b-a))))
```

`Rate2UniformHard.hard_candidate_limit` is unconditional as a candidate
law, not its law conditional on winning the comparison.

### Limit optimization

In full-width units the effective temperatures are p=w*t and
q=(1-w)*t; GED has w=1/2. At positive p, if A is the exponential sum of
the left marks, the local criterion contribution for outward displacement d
is `edge p A d = -d+p*eulerMascheroniConstant-A*exp (-d/p)`.

```lean
theorem edge_unique {p A : ℝ} (hp : 0<p) (hA : 0<A) (d : ℝ) :
    edge p A d≤edge p A (optimalDisplacement p A) ∧
      (edge p A d=edge p A (optimalDisplacement p A) →
        d=optimalDisplacement p A)

theorem edge_profile {p A : ℝ} (hp : 0<p) (hA : 0<A) :
    edge p A (optimalDisplacement p A)=
      p*(eulerMascheroniConstant-1+log p-log A)
```

`Rate2EdgeBalance.optimalDisplacement p A = p*log (A/p)`.
Strictness follows from the strict exponential tangent inequality, not
from an unproved log-likelihood concavity assertion. The prior
`Twopiece4TwoEdgeProfile.fixedRatioGlobal_unique` proves global
uniqueness for the scalar two-edge combined profile at fixed ratio.
The local route is thus a non-Gaussian compact-window argmax, not Fisher
information or inverse Hessian.

**Remaining obstruction:** joint weak convergence of the complete
profile path and the hard extrema, followed by comparison of the actual
closed sample optimizer on the hard versus positive-temperature
components. The finite-cell count theorem and deterministic bounds do not
by themselves provide this joint path convergence; in particular the
finite-cell paths must be approximated by a common compact grid and the
profile/log operation must be justified uniformly. The new exponential
tail probability estimate provides the required tail error control. The held-centre path-law theorem is not a
free-centre theorem.

## SGED, held xi, held mean+xi, held mean, all free

The uniform atlas escapes for these four masks are the large-shape
escape with retained finite reported mean and SD where held.
`Twopiece3SgedUniformTight.competitive_coordinates_tight` provides
n-rate endpoint and reciprocal-shape localization, uniformly in the
width fraction. It does not localize the fraction away from 0 or 1.
The physical-tail envelope above remains valid even at sequences of
small width fractions. We also proved the following exact decomposition
and hard violation lower bound.

```lean
theorem split_power {w W v z : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) (hW : 0<W) (hv : 0<v) :
    ((max (-z) 0/w+max z 0/(1-w))/W)^v =
      (max (-z) 0/(w*W))^v+(max z 0/((1-w)*W))^v

theorem hard_edge_violation {N w t s : ℝ}
    (hN : 0<N) (hw : 0<w) (ht : 0<t) (hNt : t≤N) (hs : 0<s) :
    1+s/(w*t)≤(max (1+s/(N*w)) 0)^(N/t)
```

Both in `Rate2PhysicalTail`. In particular a fixed inward violation
diverges if the effective temperature tends to zero. At an exact
contact the limiting value still needs a recovery/upper-semicontinuity
argument; evaluating a pointwise zero-temperature power does not settle
the limit at the boundary.

### Held xi

The two widths have ratio fixed by `w=1/(1+xi^2)`.
The fixed-ratio scalar Poisson-profile uniqueness and the exact
positive-temperature displacement optimization are available. The
physical tail and count theorems apply independently of the width
fraction. **Remaining obstruction:** the same joint full-path to
closed-fit comparison as GED all free, with the unequal effective
temperatures.

### Held mean+xi

For symmetric held skew xi=1, the whole closed-fit problem is exactly
the held-mean GED problem with kernel half-width W/2. The following
theorems use the actual existing SGED and GED likelihoods and the
Gamma-moment chart, including shape zero in reciprocal coordinates.

```lean
theorem symmetric_logLik {n : ℕ} (x : Fin n→ℝ) (μ : ℝ) {v W : ℝ}
    (hv : 0<v) (hW : 0<W) :
    freeShapeLogLik x (1/2) v μ W=kernelLogLik v x μ (W/2)

theorem symmetric_sd_eq {W t : ℝ} (hW : 0<W) (ht : 0≤t) :
    W*sqrt (Twopiece3SgedUniformChart.varianceExt t (1/2))=reportedSD (W/2) t
```

The fit event compares the finite SGED likelihood against all shapes
v≥1 and all feasible hard uniform widths.

```lean
theorem symmetric_mle_physical_limit (hρ : 0<ρ)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {ω | ¬symmetricClosedFit
      (fun i : Fin n ↦ s.obs i ω) μ (m.estimate n ω).1 (m.estimate n ω).2}) atTop (𝓝 0)) :
    TendstoInDistribution (physicalTuple ρ (halfWidth m)) atTop
      (fun z ↦ (globalShape z,(ρ/sqrt 3)*(-globalShape z-globalProfile z (globalShape z))))
      (fun _ ↦ P) law
```

These are in `Rate2SgedSymmetric`. The pair m estimates (total width,
reciprocal shape); the output pair is n times reciprocal shape and n
times reported SD error. The proof transfers maximization in probability
to the actual GED closure predicate and invokes
`Twopiece4GedHeldMLE.mle_physical_limit`. No additional asymptotic
hypothesis is imposed. This is a full subcase law, not a closure of the
arbitrary held-xi row.

For the non-symmetric stratum the fixed *reported mean* imposes a
nonzero first-order centre correction. The prior
`centreCorrection_derivative` in `Twopiece3SgedUniformChart` describes
the coupling. **Remaining obstruction:** construct the limiting
mean-constrained optimization and prove that its global maximizer is
almost surely unique, including the hard branch, then transfer the
actual sample fit. Unconstrained profile uniqueness is not sufficient.

### Held mean, free xi

The same mean constraint now couples the variable ratio and reciprocal
shape. **Remaining obstruction:** joint constrained argmax with
recovery for vanishing side temperatures, not just endpoint and shape
tightness. At a double hard trace the raw skew is unidentified.

### All free

The unconstrained limiting edge profiles are truly separable once
expressed in effective temperatures p and q. The previous scalar
global existence/uniqueness theorem proves the following joint
optimization result on a product of the scalar Poisson laws.

```lean
theorem freeRatioGlobal_unique :
    ∀ᵐ z ∂law.prod law,∃ p∈Ici (0:ℝ) ×ˢ Ici (0:ℝ),
      IsMaxOn (freeRatioProfile z) (Ici (0:ℝ) ×ˢ Ici (0:ℝ)) p ∧
      ∀ q∈Ici (0:ℝ) ×ˢ Ici (0:ℝ),
        IsMaxOn (freeRatioProfile z) (Ici (0:ℝ) ×ˢ Ici (0:ℝ)) q → q=p
```

`Rate2IndependentEdges.freeRatioGlobal_unique` concerns
`freeRatioProfile z p = globalProfile z.1 p.1 + globalProfile z.2 p.2`.
The proof takes product marginal laws and applies uniqueness against
one-coordinate competitors. It includes single-zero effective
temperatures. This formalizes the limiting unconstrained profile
optimization, not the weak convergence of the sample optimizers.

**Remaining obstruction:** an epi/argmax transfer uniform through
vanishing side widths and one-hard-edge contacts. A raw xi limit at
the double hard trace would require an identification/tie convention;
the effective p,q and endpoint coordinates are the meaningful
unconstrained targets. For reported mean and SD the existing moment
corrections have first-order derivatives (no skew contribution to the
first-order variance correction); the stochastic reported-coordinate
transfer remains unproved for arbitrary skew.

## Tukey lambda held shape and scale

### 1/2 < lambda < 1

The bounded support moves by the location; the density vanishes at
both endpoints with exponent 1/lambda-1. The existing
`TukeyFractionalLocation.fractionalLocation_tight` gives location
localization in n^lambda units. The actual score is a signed sum of
two endpoint contributions; each has leading reciprocal-distance
pole with coefficient 1/lambda-1. The previous residual derivative
bounds and folded mark law do not give the law of the signed shifted
sum. The radius fit uses the sum, not the difference, of the poles.
Its existing `fractionalRadius_fit_limit` cannot be used as a
location theorem. The new `Rate2TukeySignedResidual` module removes both poles,
without folding away the sign. Define
`signedResidual l hl x = fractionalLocScore l hl x + (1/l-1)/x - (1/l-1)/(2-x)`.
It is antisymmetric across the midpoint, differentiable on the whole
feasible interior, and has the weaker-pole envelope at both endpoints.
The exact shifted-score decomposition is

```lean
theorem shifted_score_split {l N x v : ℝ} (hl : 0<l) (hN : 0<N) :
    fractionalLocScore l hl (x-v/N)/N =
      (1/l-1)*((N*(2-x)+v)⁻¹-(N*x-v)⁻¹)+
      signedResidual l hl (x-v/N)/N

theorem signedResidual_near_bound {l : ℝ} (hl : 1/2<l) (h1 : l<1) :
    ∃ C>0,∃ δ>0,∀ x∈Ioo (0:ℝ) δ,
      |signedResidual l (by linarith) x|≤C*x^(1/l-2) ∧
      |signedResidual l (by linarith) (2-x)|≤C*x^(1/l-2)
```

No new location limit theorem in this range.
**Remaining obstruction:** joint compensated shifted signed crossing
law with atom control for the crossing event. The exact finite-sample
root crossing theorem already reduces the estimator distribution to
this one stochastic experiment.

### lambda >= 1 away from uniform aliases

The support has nonzero edge density for lambda>1. At fixed scale and
shape there are two endpoint contacts separated by O(1/n).
For lambda>2 the existing `heldScale_bv_contact_limit` proves the
contact-selection law and `held_scale_location_interval_limit`
gives the interval distribution. In 1<lambda<2 strict convexity of the
log density gives actual selection of one of the two endpoints
(`heldScale_ushaped_endpoint_selection`); it does not specify which
one.

The new calculation uses the actual quantile weight denominator and
log slope from the existing Tukey theory.

```lean
theorem left_score_pole {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ u^(2-l)*(-jumpLogSlope l u)) (𝓝[>] 0) (𝓝 (l-1))

theorem left_score_diverges {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ -jumpLogSlope l u) (𝓝[>] 0) atTop
```

`Rate2TukeyContactPole` thus shows why the bounded score-variation
argument for lambda>2 is not transferable verbatim. In quantile
coordinates this pole has square exponent 2(lambda-2), indicating
the L2 threshold lambda=3/2 (the square-integrability classification
itself was not formalized here). **Remaining obstruction:** limiting
signed contact-height difference in the U-shaped range, jointly with
the endpoint distances; a zero-probability tie or corresponding
explicit selection law is then needed. In particular the finite
endpoint-selection disjunction is not a distributional result.

## Verification

Direct checks used the required serial Lean command with timeout 1200,
nice 10 and LEAN_NUM_THREADS=1; no non-Lean builds or updates.
The worktree initially lacked the recently merged olean objects.
An initial umbrella prerequisite build populated the dependencies
needed by this job; it was interrupted after those objects became
available (not a successful full build). This was necessary before
the individual module checks. All final individual module checks
passed, with the following wall/peak-RSS observations (KiB).

| Module | seconds | peak RSS KiB |
|---|---:|---:|
| Rate2EdgeBalance | 2.48 | 1514948 |
| Rate2IndependentEdges | 3.89 | 1936308 |
| Rate2MovingTail | 5.86 | 1958852 |
| Rate2PhysicalTail | 3.44 | 1717720 |
| Rate2SgedSymmetric | 3.61 | 2190820 |
| Rate2TukeyContactPole | 3.13 | 2118944 |
| Rate2UniformCounts | 3.89 | 2159608 |
| Rate2UniformHard | 2.39 | 1794664 |
| Rate2TukeySignedResidual | 3.06 | 2223500 |
| Rate2UniformTailProbability | 2.37 | 2080496 |

The printed axiom audits for the checked main theorems report only
`propext`, `Classical.choice`, and `Quot.sound`. No sorry, admit,
axiom declarations, or native_decide are used.

The first integrated build, with eight new modules temporarily imported,
completed successfully (12010 jobs), exit 0, 753.81 s wall, 2007896 KiB
peak RSS. This restored the remaining missing previously merged olean
objects. The umbrella was restored and its git diff check passed.

The final integrated build with **all ten** new modules temporarily
imported completed successfully (**12014 jobs**, exit 0, **12.66 s** wall,
**1823016 KiB** peak RSS). The umbrella was restored byte-for-byte and
`git diff --exit-code dev/lean/Asymptotics.lean` passed. No git-writing
commands, board edits, coverage edits, or changes to existing source
files remain. The largest observed direct-check RSS was 2223500 KiB.

## Coverage ledger

| family | regime | point | status | theorem / outstanding obligation |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | rate | Twopiece3FreeUniformTight.finite_fit_rate; Rate2UniformCounts.marked_box_counts, Rate2PhysicalTail.physical_tail_bound; joint full path and hard/soft argmax transfer open |
| sged | xi | unif [atlas limit 10] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; fixed-ratio full path and hard/soft argmax transfer open |
| sged | mean+xi | unif [atlas limit 17] | rate | Rate2SgedSymmetric.symmetric_mle_physical_limit closes xi=1 only; arbitrary held-xi mean-constrained argmax open |
| sged | mean | unif [atlas limit 1] | rate | Twopiece3SgedUniformTight.competitive_coordinates_tight; mean-constrained argmax including vanishing side temperatures open |
| sged | all free | unif [atlas limit 25] | rate | Rate2IndependentEdges.freeRatioGlobal_unique; epi/argmax transfer through one-hard-edge contacts and ratio boundaries open |
| tlambda | lambda+sigma | 1/2<lambda<1 | rate | TukeyFractionalLocation.fractionalLocation_tight; signed shifted compensated crossing and root distribution open |
| tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | rate | held_scale_location_interval_limit and heldScale_bv_contact_limit cover lambda>2; Rate2TukeyContactPole.left_score_pole; contact height comparison open for 1<lambda<2 |

**Accounting:** 0 whole-row closures, 7 rate rows retained. One new
symmetric subcase full limit. The listed obstructions are specific
unfinished mathematical claims, not asserted impossibilities.

## Continuation

The continuation starts from the merged first pass (7d04a88a).
The stochastic joint-path obstruction has been substantially reduced:
the complete two-edge exponential-mark paths and the actual hard extrema
now have a joint distributional limit, on every compact strictly positive
temperature interval. No marginal-to-joint inference or assumed
independence of the empirical edges is used.

### GED all free and SGED fixed xi

The new count-grid construction in Rate2JointGrid obtains convergence on
every event of the integer-valued vector of disjoint left and right cell
counts. It identifies those counts in the canonical exponential-race
construction, and approximates marked sums by grid quadrature with norm
error bounded by mesh times a Lipschitz constant times the count.
Rate2JointHardWindow extends this construction to the clipped first
arrival in each window using a deterministic mesh bound, and
Rate2WindowTransfer provides the converging-together step.
Rate2FullEdgePath removes both the mark truncation and the clipping of
the extrema, using the existing endpoint envelopes and the exponential
tail probability estimate. Its main statement is:

```lean
theorem full_edge_limit {a R : ℝ} (ha : 0<a) (hR : 0<R)
    (s : IIDSample P (uniformLaw 0 1)) :
    TendstoInDistribution (fun n ω ↦
      ((laplaceSample (R:=R) ha s n ω false,depthMin s n ω false),
       (laplaceSample (R:=R) ha s n ω true,depthMin s n ω true)))
      atTop (fun z : RacePair ↦
        ((laplaceRace (R:=R) ha z.1,arrivalMark z.1 0),
         (laplaceRace (R:=R) ha z.2,arrivalMark z.2 0)))
      (fun _ ↦ P) racePairLaw
```

The canonical limit uses the two independent exponential arrival
sequences, not independent copies of the paths and their minima.
The exact physical likelihood chart in Rate2EndpointCriterion is:

```lean
theorem likelihood_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {dL dR w t : ℝ}
    (hw : w∈Ioo (0:ℝ) 1) (ht : 0<t)
    (hW : 0<totalWidth n dL dR) :
    UnivariateML.TwoPiece2SGED.freeShapeLogLik x w ((n:ℝ)/t)
      (join n dL dR w) (totalWidth n dL dR)=
    -(n:ℝ)*log (totalWidth n dL dR)+gammaTerm n t-
      ∑ i, (edgePower n (w*totalWidth n dL dR) dL t ((n:ℝ)*x i)+
        edgePower n ((1-w)*totalWidth n dL dR) dR t ((n:ℝ)*(1-x i)))
```

Here the outward displacements are in n-scaled normalized physical
coordinates, t=n/shape, w is the left width fraction, and W is total
width. The exact competitive temperature gap excludes 0<t<1; the hard
endpoints theorem supplies the minimal enclosing range. The tail escape
is controlled by the first-pass physical tail envelope, now applied
uniformly over both endpoint displacements, as well as by the tightness
theorems already in the library. Rate2EdgePowerApprox proves the actual
power penalty approximation (also applicable to the reflected sample):

```lean
theorem sample_power_uniform (s : IIDSample P (uniformLaw 0 1))
    {w D a R ε : ℝ} (hw : 0<w) (hD : 0≤D) (ha : 0<a) (haR : a≤R) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {ω | ∃ d∈Icc (-D) D,∃ e∈Icc (-D) D,∃ t∈Icc a R,
      ε<abs ((∑ i∈Finset.range n,edgePower n (w*totalWidth n d e) d t ((n:ℝ)*s.obs i ω))-
        (∑ i∈Finset.range n,exp (-((n:ℝ)*s.obs i ω+d)/(w*t))))}) atTop (𝓝 0)
```

On bounded marks this uses uniform deterministic power convergence
times the count, whose expectation is the mark-window length. Outside
the window the bound is a constant times the empirical exponential
tail. The result holds for the actual sample, not just deterministic
point arrays.

**Remaining GED and fixed-xi obstruction:** comparison of the actual
closed global sample optimizer with the limiting hard/positive
temperature argmax, jointly in the reported endpoint and temperature
coordinates. In particular the above joint law is for the Laplace
path; the continuous evaluation and uniform-error transfer to the
complete optimized likelihood path, followed by the hard/soft
comparison, is not yet a theorem. The held-mean result remains the
worked model for this step. No whole row is claimed closed.

### SGED mean+xi, mean, all free

Rate2MeanConstraint proves exact mean-held recovery, without dividing
by the skew fraction, and its first-order tangent. In normalized
coordinates:

```lean
theorem mean_recovery {n : ℕ} (hn : 0<n) (D τ w : ℝ) :
    let L := left n D τ w
    let R := right n D τ w
    let W := 1+(L+R)/n
    let c := -L/n+w*W
    c+halfExt (τ/n)*(1-2*w)*W=1/2

theorem difference_limit {D τ w : ℕ→ℝ} {d a b : ℝ}
    (hD : Tendsto D atTop (𝓝 d)) (hτ : Tendsto τ atTop (𝓝 a))
    (hw : Tendsto w atTop (𝓝 b)) :
    Tendsto (fun n ↦ difference n (D n) (τ n) (w n)) atTop
      (𝓝 (eulerMascheroniConstant*a*(1-2*b)))
```

Thus the actual mean is recovered on the tangent chart even as w
approaches 0 or 1. This is a constraint identity, not a proof of
constrained argmax uniqueness. Rate2SoftminStability gives finite
softmin stability under sup-norm mark perturbations including t=0,
and the deterministic bounds min−t log N ≤ softmin ≤ min. The
fixed-ratio positive-temperature path theorem does not cover a
vanishing side temperature. Existing reciprocal-shape localization
and endpoint tightness continue to provide the escape bounds.
For mean+xi the arbitrary fixed-ratio constrained maximizing
temperature uniqueness and comparison remain open; for mean and
all free the missing step is the uniform epi/argmax transfer at
one-hard-edge contacts, with the mean constraint in the former.
No new distributional theorem in reported mean/skew/SD coordinates
has been proved. The xi=1 symmetric subcase remains closed.

### Tukey held lambda+sigma

For the fractional branch the prior signed residual decomposition and
near-contact bounds remain available; the signed shifted compensated
crossing distribution, including the joint edge processes and random
feasible interval, remains unproved. The location localization is
unchanged. For the upper branch Rate2TukeyScoreEnvelope strengthens
the score pole to the exact two-sided square envelope:

```lean
theorem square_envelope {l : ℝ} (hl : 1<l) (h2 : l<2) :
    ∃ δ>0,∀ u∈Ioo (0:ℝ) δ,
      ((l-1)/2)^2*u^(2*(l-2)) ≤ (jumpLogSlope l u)^2 ∧
      (jumpLogSlope l u)^2 ≤ (2*(l-1))^2*u^(2*(l-2))
```

This makes the variance threshold 3/2 explicit at the left contact;
the integration classification and signed endpoint-height comparison
are not formalized. The earlier bounded-variation result for l>2
and U-shaped endpoint-selection disjunction are unchanged.

### Continuation verification

All nine added modules passed Lean checking. The key theorem axiom
audits report only propext, Classical.choice and Quot.sound.
The final serial integrated build with the nine new modules temporarily
imported completed successfully (12032 jobs, exit 0, 14.32 seconds,
1743288 KiB peak RSS). The umbrella was restored and its git diff check
passed. No commits, board or coverage edits were made.

### Continuation ledger

| family | regime | point | status | theorem / precise remaining obstruction |
|---|---|---|---|---|
| ged | all free | unif [atlas limit 2] | rate | Rate2FullEdgePath.full_edge_limit; Rate2EdgePowerApprox.sample_power_uniform; actual closed optimizer hard/positive argmax comparison |
| sged | xi | unif [atlas limit 10] | rate | Rate2FullEdgePath.full_edge_limit; Rate2EdgePowerApprox.sample_power_uniform; fixed-ratio actual closed optimizer argmax comparison |
| sged | mean+xi | unif [atlas limit 17] | rate | Rate2MeanConstraint.mean_recovery, difference_limit; general fixed-ratio constrained maximizing-temperature uniqueness and comparison |
| sged | mean | unif [atlas limit 1] | rate | Rate2MeanConstraint.difference_limit; mean-constrained epi/argmax transfer at vanishing side temperature |
| sged | all free | unif [atlas limit 25] | rate | Rate2SoftminStability.softmin_lipschitz; epi/argmax transfer at one-hard-edge contacts |
| tlambda | lambda+sigma | 1/2<lambda<1 | rate | TukeyFractionalLocation.fractionalLocation_tight; signed shifted compensated crossing and root distribution |
| tlambda | lambda+sigma | lambda>=1 (away from uniform aliases) | rate | Rate2TukeyScoreEnvelope.square_envelope; signed contact-height comparison for 1<lambda<2 |

Accounting: zero new whole-row closures; seven rate rows retained.
