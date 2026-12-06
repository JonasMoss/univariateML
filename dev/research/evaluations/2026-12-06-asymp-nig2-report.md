# TASK-689: NIG boundary asymptotics, third pass

The target is the twelve previously open NIG entries in the coverage map.
The positive-rate inverse Gaussian face has priority. The finite-information
and stable-tail experiments must not be conflated: the former has a
one-sided inward coordinate at root-n scale; the latter has an infinite-mean
observation law and a different normalization.

The inherited evidence is in the TASK-685 report
[2026-12-05-asymp-nig-report.md](2026-12-05-asymp-nig-report.md).
The new work uses the detailed competitive-escape subsequence theorem in
`UnivariateML.NIG3Failure`, not merely the less informative trace theorem
in `NIG2Escape`. In particular, a competitive four-point block rules out
both contact branches by the strict mass-safe condition. Rational density
evaluations provide a route to chart recovery: the true IG density has a
zero at the threshold, whereas interior, normal, and positive-scale
closed-cone traces are strictly positive there. The oriented IG trace then
has the unique parameters established in TASK-685.

The local approach retains the existing joint score and quadratic jet.
A fixed root-n window can be controlled by reciprocal moments; this is
distinct from the relative expansion on all shrinking shells needed to
prove tightness of maximizing sequences. The real-valued logarithm at a
support-crossing face point must not be treated as an extended log
likelihood.


## Remaining experiments (independent of the IG local jet)

The following are unresolved obligations identified from the inherited proofs.
This pass did not produce a new complete normal, Cauchy or skew-Cauchy
experiment theorem.

* **Normal apex, all free.** The tangent shape coordinates are `A,B`
  (with the limit constraint B >= 0); the standardized limiting information
  quadratic is m² + v²/2 + 3A²/2 + 3B²/8. The Bessel seam has a uniform cubic
  bound in A²+B. The elementary rationalized exponent still has a pole
  when 1+A x changes sign and B tends to zero. A proof must bound the
  contribution of those observations in the empirical upper criterion
  across the localization shells, rather than simply use the fixed-window
  denominator bound. The existing detailed normal trace identifies center,
  variance and shape in this chart once the trace is selected.
* **Normal apex, beta+mu held.** Here the information in (q,z) is
  (k q-k³ z)² + q²/2 + (3k²/2+3/8)z², k = beta sqrt(v0).
  The held identity A=O(B) removes the all-free pole; what remains is a
  uniform empirical Taylor bound for the exact curved slice, including
  its second-order center correction.
* **Normal apex, mu held.** The pulled-back information in (m,v,z)
  is m²+v²/2+(3k²/2+3/8)z². The small-root branch supplies the tangent
  constraint, not the uniform feasible-set approximation or the
  relative criterion bound required for a cone argmax.
* **Cauchy edge.** Existing exact contrast and pointwise tail-penalty
  bounds concern the rescaling alpha*delta. A two-sided extremal point
  process with the joint tangential nuisance fit is required. In the
  doubly held regime nonzero beta is impossible; beta=0 is compatible
  and must not be classified as incompatible. In the location-held
  regime the even and odd tail directions are still present.
* **Skew-Cauchy sides.** The exact free-tilt contrast has normalization
  d sqrt(t(2a-t))-t y for inward gap t. The stable normalized sum on
  the power-law side, its coupling with the finite tangential scores,
  and uniform control when a and d vary are needed for the free and
  location-held fits. With beta fixed, a changes in the Bessel factor
  too, so the cancellation in the free-tilt formula is not the
  fixed-beta contrast.
* **Levy corner.** The exact subface criterion in the scale k=n²t is
  sqrt(2hk)-k S_n, with S_n the normalized sample sum. The shape/threshold
  and inward-noise nuisance directions are not part of this scalar
  maximization. A joint localization theorem is still needed for both
  regimes; a scalar result on the IG subface is not a global NIG result.


## Checked results of this pass

### Positive-rate oriented inverse Gaussian

The new `NIGSecondIGTrace` module closes the specific **global finite-chart
confinement and consistency** obligation from the previous report.
This is for finite feasible NIG competitors (including approximate
maximizers with vanishing average slack), not for a measurable selector
over the entire extended closed model. Four distinct positive rational
points make the detailed escape classification competitive; collapse
traces are disallowed by their multiplicity. Positive-at-threshold
traces are excluded by continuous density identification. The bad
chart image has compact closure in the existing rational-density trace
space. That closure is separated from the truth, allowing the inherited
support-aware block envelope to give positive-margin exclusion. The
explicit IG face path shows that finite global maximizers are
competitive against the face.

The chart coordinates are (alpha delta², alpha-|beta|, mu, 1/alpha);
the theorem is for the positive orientation with true threshold zero.
It establishes consistency of all four coordinates, and the exclusion
includes incorrect orientation. The local score covariance and its
positive definiteness remain those established by
`NIGContinuationIGScoreMoments.scoreMoments`; no different information
matrix has been asserted.

`NIGSecondIGWindow` upgrades the prior deterministic Bessel estimate
to an almost-sure uniform sample remainder of order n^(-1/2) on each
fixed root-n chart window. All observations eventually have distance
at least 2R/sqrt(n) from the threshold. This is a probabilistic
moving-support-window result, but not a full uniform LAN theorem:
the elementary smooth proxy still needs a joint empirical Taylor
estimate. For localization outside fixed root-n windows, a uniform
upper relative expansion that handles threshold-crossing observations
is needed. The correct extended-real likelihood and measurable
closed-model argmax transfer consequently remain unproved. This
prevents promotion of the IG coverage row.

More precisely, an upper relative expansion would need to bound
the empirical criterion from above by its score-linear and
information-quadratic terms plus o(||q-q0||²), uniformly as the chart
radius shrinks. The fixed-root-n event proved here cannot be used
for larger random radii merely from consistency: consistency gives
no such rate. A possible route is to split observations at a constant
times the square root of the chart radius, use a polynomial Taylor
envelope on the good side, and dominate the bad side from above with
higher reciprocal moments. This is an unproved route, not a
replacement hypothesis in any of the new theorems.

### Levy corner

`NIGSecondLevyLaplace` gives the exact negative-argument Laplace
transform and the matching transform for the n^-2 normalized iid sum.
This reuses the positive-rate IG mass identity by exponential tilting.
Unlike a tail-asymptotic argument, the identity holds for every
positive integer sample size. It is an exact fixed-tangential
experiment result; it does not assert the joint law of the globally
fitted shape, noise, threshold and tempering coordinates. The missing
joint nuisance transfer prevents either Levy row from being closed.

### Theorem statements

**NIGSecondIGTrace**

```lean
theorem rational_recovery {u : ℕ → Param} {h t : ℝ}
    (hh : 0<h) (ht : 0≤t) (hu : ∀ n,u n∈feasible)
    (hr : ∀ r : ℚ,Tendsto (fun n ↦ observationDensity (u n) r) atTop (𝓝 (igDensity h t r))) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      Tendsto (chart ∘ u ∘ φ) atTop (𝓝 (h,t,0,0)) ∧
      ∀ᶠ n in atTop, 0≤(u (φ n)).2.1
```

```lean
theorem bad_trace_separated {h t ε : ℝ} (hh : 0<h) (ht : 0<t) (hε : 0<ε)
    {z : TraceSpace}
    (hz : z ∈ closure (traceEmbed '' {p ∈ feasible |
      ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1<0})) :
    ∃ r : ℚ,z.2 r ≠ (igDensity h t r : EReal)
```

```lean
theorem global_chart_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t ε : ℝ}
    (hh : 0<h) (ht : 0<t) (hε : 0<ε)
    (s : IIDSample P (NIGContinuationIGLaw.law h t)) :
    ∃ δ>0, Excludes P (meanGap s (NIGBoundaryConfinement.boundaryLog (igDensity h t)) none)
      {q : Option Param | ∃ p∈feasible,q=some p ∧
        (ε ≤ dist (chart p) (h,t,0,0) ∨ p.2.1<0)} δ
```

```lean
theorem competitive_chart_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ}
    (hh : 0<h) (ht : 0<t)
    (s : IIDSample P (NIGContinuationIGLaw.law h t))
    (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω∈feasible ∧
      meanGap s (NIGBoundaryConfinement.boundaryLog (igDensity h t)) none
        n ω (some (m.estimate n ω))≤slack n ω)}) atTop (𝓝 0)) :
    Consistent P (fun n ω ↦ chart (m.estimate n ω)) (h,t,0,0)
```

```lean
theorem finite_max_dominates_face {n : ℕ} {h t : ℝ} (hh : 0<h) (ht : 0<t)
    (x : Fin n → ℝ) (hx : ∀ i,0<x i) {p : Param}
    (hm : IsMaxOn (fun q ↦ ∑ i, nigLog (x i) q) feasible p) :
    (∑ i,log (igDensity h t (x i)))≤∑ i,nigLog (x i) p
```

```lean
theorem finite_mle_consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t : ℝ}
    (hh : 0<h) (ht : 0<t)
    (s : IIDSample P (NIGContinuationIGLaw.law h t))
    (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability s nigLog feasible m) :
    Consistent P (fun n ω ↦ chart (m.estimate n ω)) (h,t,0,0)
```

**NIGSecondIGWindow**

```lean
theorem safe_window {h t R : ℝ} (hh : 0<h) (ht : 0<t) (hR : 0<R)
    (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ i : ℕ, i<n → 2*R/sqrt (n:ℝ)≤s.obs i ω
```

```lean
theorem uniform_bessel_bound {h t R : ℝ} (hh : 0<h) (ht : 0<t) (hR : 0<R)
    (s : IIDSample P (law h t)) :
    ∃ C>0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ H r m : ℝ, 0<H → 0<r → r≤R/sqrt (n:ℝ) → |m|≤R/sqrt (n:ℝ) →
      |∑ i : Fin n, (log (UnivariateML.NIGBessel.normalized
        ((1/r)*NIGBoundaryIGSeam.Q H r (s.obs i ω-m)))-
        (3*r/(8*NIGBoundaryIGSeam.Q H r (s.obs i ω-m))-
          3*r^2/(16*(NIGBoundaryIGSeam.Q H r (s.obs i ω-m))^2)))|
        ≤ C/sqrt (n:ℝ)
```

**NIGSecondLevyLaplace**

```lean
theorem levy_mgf {h s : ℝ} (hh : 0<h) (hs : s<0) :
    mgf id (law h 0) s=exp (-sqrt (2*h*(-s)))
```

```lean
theorem normalized_sum_mgf {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h s : ℝ} (hh : 0<h) (hs : s<0)
    (sample : IIDSample P (law h 0)) {n : ℕ} (hn : 0<n) :
    mgf (fun ω ↦ ((n:ℝ)^2)⁻¹*(∑ i∈Finset.range n,sample.obs i ω)) P s =
      exp (-sqrt (2*h*(-s)))
```


## Direct Lean validation

All direct checks ran from `dev/lean` through the CPU wrapper,
under `nice -n 10` with `LEAN_NUM_THREADS=1`. Each new module passed.

| Module | Wall seconds | Peak RSS (KiB) |
|---|---:|---:|
| NIGSecondIGTrace | 3.04 | 2115352 |
| NIGSecondIGWindow | 5.04 | 2102548 |
| NIGSecondLevyLaplace | 2.64 | 2088264 |

The printed axioms of all principal new statements are
`propext`, `Classical.choice`, and `Quot.sound` only.
The initial umbrella build was needed because the inherited TASK-685
modules were absent from this worktree's compiled cache. It was
interrupted after those dependencies became available, to permit
serial direct checking of the new modules. No Mathlib rebuild or
package update was requested.

### Final integrated build

The final prescribed umbrella build temporarily included all three
new modules. It completed successfully. Measured output:

```text
Build completed successfully (11964 jobs).
Elapsed (wall clock) time (h:mm:ss or m:ss): 11:23.34
Maximum resident set size (kbytes): 2004148
Exit status: 0
```

The temporary imports were removed; `git diff --exit-code dev/lean/Asymptotics.lean`
passed. No tracked pre-existing source files were changed, no coverage map
or board edit was made, and no commit was created. The ledger was checked
against the 12 distinct status-none NIG CSV keys.

## Ledger

No complete asymptotic coverage row is promoted. The newly proved
finite-chart consistency and root-n Bessel window are inputs to, not
substitutes for, the IG cone limit.

| family | regime | point | status | theorem / outstanding |
|---|---|---|---|---|
| nig | all free | translated or reflected inverse Gaussian [atlas limit 3] | open | NIGSecondIGTrace.global_chart_exclusion, finite_mle_consistent; NIGSecondIGWindow.uniform_bessel_bound; smooth-proxy relative LAN on shrinking shells with extended likelihood remains |
| nig | all free | norm [atlas limit 2] | open | NIGContinuationNormalQuadratic.actual_joint_expansion; pole-tail upper remainder across all rate shells remains |
| nig | beta+mu | normal with held tilt and location [atlas limit 5] | open | NIGContinuationHeldInformation.held_both_information; uniform empirical expansion along the curved slice remains |
| nig | mu | norm [atlas limit 4] | open | NIGContinuationHeldInformation.held_mu_information; uniform curved-chart relative expansion and feasible-set transfer remain |
| nig | all free | Cauchy top edge | open | NIGBoundaryCauchy.log_ratio; joint two-sided extreme-process argmax remains |
| nig | beta+mu | Cauchy top edge | open | NIGBoundaryProfiles.cauchy_held_tilt; zero-held-tilt experiment remains |
| nig | mu | Cauchy top edge | open | NIGBoundaryCauchy.log_ratio; location-held extreme-process argmax remains |
| nig | all free | skew-Cauchy sides | open | NIGBoundaryProfiles.skew_scaled_contrast; stable-tail/tangential joint maximizer transfer remains |
| nig | beta+mu | skew-Cauchy sides | open | actual fixed-tilt Bessel contrast must be controlled when alpha varies |
| nig | mu | skew-Cauchy sides | open | NIGBoundaryProfiles.skew_scaled_contrast; scale-nuisance stable joint transfer remains |
| nig | all free | oriented Levy rate-zero corner | open | NIGSecondLevyLaplace.normalized_sum_mgf; joint threshold, noise and shape localization remains |
| nig | mu | oriented Levy rate-zero corner | open | NIGSecondLevyLaplace.normalized_sum_mgf; joint noise and shape localization remains |
