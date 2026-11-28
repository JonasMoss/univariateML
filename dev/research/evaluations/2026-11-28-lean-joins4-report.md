# TASK-535 · Audit 5 joined Lean statements

The audit flagged 47 proof registrations across 44 distinct atlas cells.
[Audit report](2026-11-28-atlas-audit5-report.md) · [Registration fragment](../existence-atlas/lean-map.d/lean-joins4.csv)

The 41 public family theorems address all 44 cells, with three declarations
each serving two questions. The beta-negative-binomial cell remains open.
The registration fragment leaves every coverage grade blank for independent
review.

## Verification

- Workstation Lean baseline passed with 8,854 jobs.
- All 21 J4 modules passed their standalone Lean checks, each with one slot
  and `LEAN_NUM_THREADS=1`.
- With all J4 modules temporarily imported, `lake build` passed with 8,896
  jobs. The root module was restored and its Git diff was empty. The build
  emitted linter warnings, including one long line in `J4Student.lean`.
- `python3 dev/tools/existence_atlas.py --check` passed, including the map
  references and the saved atlas checks.

## Scope and source wording

- The fixed-design hypergeometric table uses a rational affine band covering
  the candidate residues. The written proof describes the sharper interval
  between adjacent offsets. The certified table covers that interval and the
  theorem tests every listed ray against the same tail cutoff. Fractions can be
  left unreduced in the witness.
- The PGW boundary statement uses the transformed log-observation chart.
  Escape is a property of the sequence. A finite fit at the same height may
  coexist with a genuine escaping sequence.
- The SGED statement uses reciprocal shape and full width. The fixed width
  fraction `w` represents signed skew `1 - 2*w`. The tight range fixes the
  location and the width of the uniform trace. Constants give unbounded
  concentration.
- The skew-Student classification records exact positive-scale limits and
  finite critical atom limits. At a negative floor exponent or at infinite
  df with constant data it records the geometry of the infinite envelope.
  Particular finite approach rates within those infinite-envelope layers are
  outside the statement.
- The unrestricted GPD clause records unbounded likelihood along finite
  interior points approaching the support contact for shape below minus one.
  The held-rate EMG statement supplies the sample minimum by an index.
  The GEV statement supplies the minimum by a lower bound attained by a
  sample observation and gives a fixed-scale path at the maximum.
- The inverse paralogistic result works directly with the inverse score in the
  positive chart. Both almost-everywhere statements use arbitrary fixed
  positive integer counts and Lebesgue volume on the observation coordinates.
  The two-level examples have 9,999 copies of the separated observation.

## Open · beta-negative-binomial, all free, uniqueness

`J4BNBinom.winning_orbits` proves invariance of the winning set under the
size–beta swap, one label on the seam, two off the seam, exactly one canonical
representative per orbit, and an empty winning set on all-zero data. The
generic proofs below establish the supporting inequality for adjacent counts,
a strict log-likelihood comparison for an integrable mixture with a
positive-measure strict set, and the reduction to the endpoint and finitely
many positive critical roots.

A model-specific proof still needs the beta-prime–Gamma Poisson mixture
identity, positivity of the mixing law on a strict interval, and comparison
with a reachable Poisson height in the same likelihood chart.
`Base8bBNBinom.gamma_likelihood_eq_exp_averageLogMass` provides a Gamma-mass
bridge to the exposed `FinishBNBinom` objective. The `Discrete3BNBinom`
point-mass definition used by the orbit proof has `@[no_expose]`, and transferring its
objective to the exposed Gamma chart remains open. The endpoint/root
theorem compares real values exactly. To obtain the written terminating
comparison via interval refinement, the equality exclusion at a non-mean
algebraic candidate still requires Hermite–Lindemann. The cached Mathlib
Lindemann module contains the analytical part. Universal orbit cardinality
and comparisons outside the supporting test remain open in the written
source as well.

## Family theorems

Effort is described under each module. Timings are measured wall time across
standalone checks and include shared CPU slot waits. Each theorem lists its
atlas wording, written evidence when present, the audit gap, and a plain
reading of its Lean statement.

### J4BBinom

Joined the two-shape dispersion profile, endpoint limits, binary ray and flat size-zero case. Standalone effort was one check and 62 seconds.

#### `UnivariateML.J4BBinom.held_size`

bbinom · size · criterion

Mixed binary data attain on the empirical-proportion ray, with the higher-size dispersion test and the flat size-zero case included.

**Atlas criterion.** At size at least two, attainment requires an interior count and empirical variance strictly above binomial variance. At size one only mixed binary samples attain, on the empirical-proportion shape ray. At size zero all compatible samples attain.

[Written proof](../../../dev/research/evaluations/2026-11-25-bbinom-math-report.md#global-necessity-proof)

**Audit gap.** The attainment equivalence covers all sizes but omits the empirical-proportion shape ray on mixed binary data at size one.

```lean
theorem held_size {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m) :
    ((∃ q ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik m x q.1 q.2) domain q) ↔
      m = 0 ∨
      (m = 1 ∧ (∃ i, x i = 0) ∧ ∃ i, x i = 1) ∨
      (2 ≤ m ∧ (∃ i, 0 < x i ∧ x i < m) ∧
        (m : ℝ) * proportion m x * (1 - proportion m x) < variance x)) ∧
    (m = 1 → (∃ i, x i = 0) → (∃ i, x i = 1) → ∀ q ∈ domain,
      IsMaxOn (fun t : ℝ × ℝ ↦ logLik m x t.1 t.2) domain q ↔
        q.1 / (q.1 + q.2) = proportion 1 x)
```

#### `UnivariateML.J4BBinom.held_size_ends`

bbinom · size · failure

The excluded heights at sizes two and above, the size-one point masses, and the flat attained size-zero case are in one statement.

**Atlas failure.** For size at least two and an interior count with nonpositive dispersion excess, the binomial strictly wins. Constant endpoints have excluded point-mass suprema, and mixed endpoints have an excluded saturated two-point supremum. At size one only endpoint constants have excluded point-mass suprema. At size zero the compatible likelihood is flat and attained.

[Written proof](../../../dev/research/evaluations/2026-11-25-bbinom-math-report.md#global-necessity-proof)

**Audit gap.** The hypothesis fixes size at two or above. It omits both excluded endpoint-constant branches at size one and the attained flat likelihood at size zero.

```lean
theorem held_size_ends {m n : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m) :
    let L := fun q : ℝ × ℝ ↦ logLik m x q.1 q.2
    let Excluded := fun v ↦ IsLUB (L '' domain) v ∧ ∀ q ∈ domain, L q < v
    (m = 0 → (∀ q ∈ domain, L q = 0 ∧ IsMaxOn L domain q)) ∧
    (m = 1 → (((∀ i, x i = 0) ∨ (∀ i, x i = 1)) → Excluded 0)) ∧
    (2 ≤ m →
      ((∃ i, 0 < x i ∧ x i < m) →
      variance x ≤ (m : ℝ) * proportion m x * (1 - proportion m x) →
      Excluded (binomialLogLik m x (proportion m x)) ∧
      Tendsto (fun s : ℝ ↦ logLik m x (proportion m x / s)
        ((1 - proportion m x) / s)) (𝓝[>] 0) (𝓝 (binomialLogLik m x (proportion m x)))) ∧
    ((∀ i, x i = 0) → Excluded 0 ∧
      ∀ b > 0, Tendsto (fun a ↦ L (a,b)) (𝓝[>] 0) (𝓝 0)) ∧
    ((∀ i, x i = m) → Excluded 0 ∧
      ∀ b > 0, Tendsto (fun a ↦ L (a,b)) atTop (𝓝 0)) ∧
    ((∀ i, x i = 0 ∨ x i = m) → (∃ i, x i = 0) → (∃ i, x i = m) →
      let y : Fin n → ℕ := fun i ↦ if x i = 0 then 0 else 1
      let p := proportion 1 y
      let B := binomialLogLik 1 y p
      Excluded B ∧
        Tendsto (fun s : ℝ ↦ logLik m x (p*s) ((1-p)*s)) (𝓝[>] 0) (𝓝 B)))
```

### J4BNBinom

Proved the swap and canonical label count directly, derived all-zero exclusion from a held-face limit, and investigated the model transfer, Poisson mixture and exact root comparisons. Standalone effort was 3 checks and 22 seconds.

#### `UnivariateML.J4BNBinom.winning_orbits`

bnbinom · all free · uniqueness

The winning labels are invariant under interchange of size and beta. The orbit contains one label on the seam and two off the seam.

**Atlas uniqueness.** The exact Poisson supporting test excludes finite winners when it passes, including samples on adjacent counts. Each winning canonical orbit gives one label on the size-beta seam and two off the seam.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-discrete-math-report.md#bnbinom-held-all-free)

**Audit gap.** Size-beta symmetry gives the seam and off-seam orbit labels. It does not include the exact Poisson supporting test or exclude finite winners on the adjacent-count branch.

```lean
theorem winning_orbits {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ × ℝ ↦ logLikelihood x p.1 p.2.1 p.2.2
    let W := {p ∈ D | IsMaxOn L D p}
    let swap := fun p : ℝ × ℝ × ℝ ↦ (p.2.2,p.2.1,p.1)
    (∀ p, p ∈ W ↔ swap p ∈ W) ∧
    (∀ p ∈ W,
      (p.1 = p.2.2 ↔ {p, swap p} = ({p} : Set (ℝ × ℝ × ℝ))) ∧
      (p.1 ≠ p.2.2 → p ≠ swap p) ∧
      ∃! q, q ∈ ({p, swap p} : Set (ℝ × ℝ × ℝ)) ∧ q.1 ≤ q.2.2) ∧
    ((∀ i, x i = 0) → W = ∅)
```

### J4CMP

Joined the strict finite bound, limit and dispersion divergence on zero-one data. Standalone effort was 2 checks and 15 seconds.

#### `UnivariateML.J4CMP.held_rate`

cmp · lambda · failure

The Bernoulli height is strictly unattained and is approached at infinite dispersion.

**Atlas failure.** For positive lambda with counts only zero or one, dispersion diverges and supremum is unattained.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/cmp/README.md#existence.reason)

**Audit gap.** The strict Bernoulli least upper bound gives nonattainment, but the declaration omits convergence to it as dispersion tends to positive infinity.

```lean
theorem held_rate {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {r : ℝ} (hr : 0 < r) :
    let D := {ν : ℝ | (r, ν) ∈ CMP.rateDomain}
    let b := ∏ i, r ^ x i / (1 + r)
    Tendsto (fun ν ↦ CMP.likelihood x r ν) atTop (𝓝 b) ∧
    IsLUB (CMP.likelihood x r '' D) b ∧ ∀ ν ∈ D, CMP.likelihood x r ν < b
```

### J4DoublePareto

Joined the finite kink decisions with the constant-data nonattainment and the limiting right-rate path. Standalone effort was one check and 5 seconds.

#### `UnivariateML.J4DoublePareto.held_left`

dblpareto · left_rate · criterion

An eligible kink can tie the power face. Constant data have only the excluded face height.

**Atlas criterion.** Exactly when a finite eligible kink beats or ties the one remaining excluded power face, with constant data selecting the power face.

[Written proof](../../../dev/research/evaluations/2026-11-25-dblpareto-math-report.md#one-held-rate)

**Audit gap.** The equivalence excludes finite winners on constants through the empty eligible list. It does not identify the power height as their supremum.

```lean
theorem held_left {z : Fin n → ℝ} (hn : 0 < n) {a : ℝ} (ha : 0 < a)
    {u : Fin n} (hu : ∀ i, z i ≤ z u) :
    ((∃ c b, 0 < b ∧ ∀ d r, 0 < r → logLik z d a r ≤ logLik z c a b) ↔
      ∃ i b, 0 < right z (z i) ∧ 0 < b ∧
        IsMaxOn (objective (left z (z i)) (right z (z i)) a) (Ioi 0) b ∧
        log a - a*left z (z u) ≤ logLik z (z i) a b) ∧
    Tendsto (logLik z (z u) a) atTop (𝓝 (log a - a*left z (z u))) ∧
    ((∀ i, z i = z u) →
      (∀ c b, 0 < b → logLik z c a b < log a - a*left z (z u)) ∧
      IsLUB {v | ∃ c b, 0 < b ∧ v = logLik z c a b} (log a - a*left z (z u)))
```

#### `UnivariateML.J4DoublePareto.held_right`

dblpareto · right_rate · criterion

An eligible kink can tie the pareto face. Constant data have only the excluded face height.

**Atlas criterion.** Exactly when a finite eligible kink beats or ties the one remaining excluded Pareto face, with constant data selecting the Pareto face.

[Written proof](../../../dev/research/evaluations/2026-11-25-dblpareto-math-report.md#one-held-rate)

**Audit gap.** The equivalence excludes finite winners on constants through the empty eligible list. It does not identify the Pareto height as their supremum.

```lean
theorem held_right {z : Fin n → ℝ} (hn : 0 < n) {b : ℝ} (hb : 0 < b)
    {l : Fin n} (hl : ∀ i, z l ≤ z i) :
    ((∃ c a, 0 < a ∧ ∀ d r, 0 < r → logLik z d r b ≤ logLik z c a b) ↔
      ∃ i a, 0 < left z (z i) ∧ 0 < a ∧
        IsMaxOn (fun t ↦ objective (left z (z i)) (right z (z i)) t b) (Ioi 0) a ∧
        log b - b*right z (z l) ≤ logLik z (z i) a b) ∧
    Tendsto (fun a ↦ logLik z (z l) a b) atTop (𝓝 (log b - b*right z (z l))) ∧
    ((∀ i, z i = z l) →
      (∀ c a, 0 < a → logLik z c a b < log b - b*right z (z l)) ∧
      IsLUB {v | ∃ c a, 0 < a ∧ v = logLik z c a b} (log b - b*right z (z l)))
```

#### `UnivariateML.J4DoublePareto.held_left_scale`

dblpareto · left_rate+scale · failure

At zero right deviation the right rate tends to infinity at the excluded power height.

**Atlas failure.** If zero, the free right rate goes to infinity at a finite unattained power face.

[Written proof](../../../dev/research/evaluations/2026-11-25-dblpareto-math-report.md#all-eight-masks)

**Audit gap.** The least upper bound and exact existence criterion give the finite unattained power height at zero right deviation. The statement omits convergence as the free right rate tends to infinity.

```lean
theorem held_left_scale {L a : ℝ} (ha : 0 < a) :
    Tendsto (objective L 0 a) atTop (𝓝 (log a - a * L)) ∧
      IsLUB (objective L 0 a '' Ioi 0) (log a - a * L) ∧
      ∀ b > 0, objective L 0 a b < log a - a * L
```

### J4EMG

Assembled the matched face heights, equality decisions, constant branch and compact positive levels from their sibling declarations. Standalone effort was one check and 7 seconds.

#### `UnivariateML.J4EMG.held_lambda`

emg · lambda · criterion

Reaching the full moving exponential height suffices, including equality.

**Atlas criterion.** A finite joint location and scale fit attains iff it reaches the full moving exponential likelihood at the sample minimum.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#emg-held-lambda)

**Audit gap.** The direction from nonattainment to strict loss is covered. The statement alone permits an attained maximum below the moving exponential height because the upper-bound clause is conditional on nonattainment. The missing reachability gives the reverse direction.

```lean
theorem held_lambda {n : ℕ} (x : Fin n → ℝ) {i : Fin n}
    (hi : ∀ j, x i ≤ x j) {rate : ℝ} (hr : 0 < rate) :
    ((∃ p ∈ (univ ×ˢ Ioi (0 : ℝ)),
      IsMaxOn (fun p : ℝ × ℝ ↦ ∏ j, density rate p.1 p.2 (x j)) (univ ×ˢ Ioi 0) p) ↔
      ∃ μ s : ℝ, 0 < s ∧ (∏ j, rate*exp (-rate*(x j-x i))) ≤
        ∏ j, density rate μ s (x j)) ∧
    Tendsto (fun t : ℝ ↦ ∏ j, density rate (x i-t⁻¹) ((t⁻¹)^2) (x j)) atTop
      (𝓝 (∏ j, rate*exp (-rate*(x j-x i))))
```

#### `UnivariateML.J4EMG.held_lambda_mu`

emg · lambda+mu · criterion

The matched face is reachable and an equal finite likelihood suffices for attainment.

**Atlas criterion.** A finite scale attains iff it reaches the rate-and-location-matched exponential product with half density at every tied contact.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#emg-held-lambdamu)

**Audit gap.** The nonattainment equivalence does not rule out an attained height below the named trace on its own. The scale-zero limit supplies reachability and the direct attainment criterion supplies the missing implication.

```lean
theorem held_lambda_mu {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {rate μ : ℝ} (hr : 0 < rate) :
    ((∃ σ ∈ Ioi (0 : ℝ), IsMaxOn (fun s ↦ ∏ i, density rate μ s (x i)) (Ioi 0) σ) ↔
      ∃ σ > 0, exponentialTrace x rate μ ≤ ∏ i, density rate μ σ (x i)) ∧
    (Tendsto (fun s ↦ ∏ j, density rate μ s (x j)) (𝓝[>] 0) (𝓝 (exponentialTrace x rate μ)) ∧
      Tendsto (fun s ↦ ∏ j, density rate μ s (x j)) atTop (𝓝 0))
```

#### `UnivariateML.J4EMG.held_mu_sigma`

emg · mu+sigma · criterion

The matched face is reachable and an equal finite likelihood suffices for attainment.

**Atlas criterion.** A finite positive rate attains iff a finite rate reaches the matched normal product, including exact equality.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#emg-held-musigma)

**Audit gap.** The nonattainment equivalence does not rule out an attained height below the normal height on its own. The infinite-rate limit supplies reachability and the direct attainment criterion supplies the missing implication.

```lean
theorem held_mu_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {μ σ : ℝ} (hσ : 0 < σ) :
    ((∃ rate ∈ Ioi (0 : ℝ), IsMaxOn (fun r ↦ ∏ i, density r μ σ (x i)) (Ioi 0) rate) ↔
      ∃ rate > 0, (∏ i, φ ((x i-μ)/σ)/σ) ≤ ∏ i, density rate μ σ (x i)) ∧
    (Tendsto (fun rate ↦ ∏ j, density rate μ σ (x j)) (𝓝[>] 0) (𝓝 0) ∧
      Tendsto (fun rate ↦ ∏ j, density rate μ σ (x j)) atTop (𝓝 (normalTrace x μ σ)))
```

#### `UnivariateML.J4EMG.held_mu`

emg · mu · criterion

The RMS normal and compatible exponential heights govern attainment outside zero-residual collapse.

**Atlas criterion.** Except for collapse when all residuals are zero, attainment is equivalent to a finite point reaching the larger of the RMS normal and compatible half-penalized exponential face maxima.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#emg-held-mu)

**Audit gap.** The equivalence excludes attainment at all-zero residuals. It omits the explicit divergent concentration in that branch.

```lean
theorem held_mu {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let S := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 μ p.2 (x j)
    let N := normalTrace x μ (Normal.sd x μ)
    let E := if ∀ j, μ ≤ x j then
      exponentialTrace x (Exponential.rate (fun j ↦ x j - μ)) μ else 0
    ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ i, x i ≠ μ) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
    ((∀ i, x i = μ) → ¬ BddAbove (L '' S))
```

#### `UnivariateML.J4EMG.held_sigma`

emg · sigma · failure

Only the infinite-rate normal height can prevent attainment, and it strictly wins on constants.

**Atlas failure.** Only the infinite-rate normal face can prevent attainment, and constant samples have strict normal nonattainment.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#emg-held-sigma)

**Audit gap.** The statement identifies the only nonattaining height but does not show that every finite fit strictly loses on constant samples.

```lean
theorem held_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let S := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.2 p.1 σ (x j)
    let B := normalTrace x (Normal.mean x) σ
    ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
    Tendsto (fun r ↦ L (Normal.mean x, r)) atTop (𝓝 B) ∧
    (∀ m, (∀ i, x i = m) → (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B)
```

#### `UnivariateML.J4EMG.held_lambda_sigma`

emg · lambda+sigma · failure

Both infinite-location ends have zero likelihood, and the finite location is unique.

**Atlas failure.** No escape.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/emg/README.md#existence.reason)

**Audit gap.** Existence and uniqueness alone do not give vanishing likelihood at the two infinite-location ends.

```lean
theorem held_lambda_sigma {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {rate σ : ℝ} (hr : 0 < rate) (hσ : 0 < σ) :
    (∃! μ, IsMaxOn (locationLogLik x rate σ) univ μ) ∧
    Tendsto (fun μ ↦ ∏ i, density rate μ σ (x i)) atBot (𝓝 0) ∧
    Tendsto (fun μ ↦ ∏ i, density rate μ σ (x i)) atTop (𝓝 0)
```

### J4ExpWeibull

Joined the attained and concentrating sample branches at fixed shape. Standalone effort was one check and 4 seconds.

#### `UnivariateML.J4ExpWeibull.held_shape`

expweibull · shape · criterion

The positive nonconstant branch attains and the constant branch diverges.

**Atlas criterion.** Exactly for nonconstant positive samples.

[Written proof](../../../dev/research/evaluations/2026-11-25-expweibull-math-report.md#held-shape-and-the-scalar-profile)

**Audit gap.** The equivalence concerns existence of exactly one maximizer. It supplies the nonconstant branch but leaves open multiple finite maximizers on constant data, which require the separate concentration result.

```lean
theorem held_shape {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    ((∃ p ∈ Weibull.domain,
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x b q.1 q.2) Weibull.domain p) ↔
      ∃ i j, x i ≠ x j) ∧
    (∀ c, (∀ i, x i = c) →
      Tendsto (fun t ↦ logLik x b (c * exp (-log t / b)) (exp t)) atTop atTop)
```

### J4GEV

Joined the fitted atom threshold and proved a feasible fixed-scale path for the unrestricted upper-contact spike. Standalone effort was 3 checks and 48 seconds.

#### `UnivariateML.J4GEV.all_free`

gev · all free · failure

The fitted majority and critical branches are joined to the fixed sub-minus-one singularity.

**Atlas failure.** On fitted branch, majority minimum ties diverge and nonbalanced half ties give finite collapse; unrestricted shape below −1 allows an endpoint spike.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/gev/README.md#existence.reason)

**Audit gap.** The unrestricted clause proves unboundedness over all shapes. It does not isolate the sub-minus-one upper-endpoint singularity. The fitted majority and half-tie branches are covered.

```lean
theorem all_free {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D : Set (ℝ × (ℝ × ℝ)) := {q | q.1 ∈ Icc (-1 : ℝ) 1 ∧ q.2 ∈ GEV.domain x q.1}
    let L := fun q : ℝ × (ℝ × ℝ) ↦ GEV.logLik x q.1 q.2
    (∀ ξ < -1, ¬ BddAbove (GEV.logLik x ξ '' GEV.domain x ξ) ∧
      ∀ (i : Fin n), (∀ j, x j ≤ x i) →
        (∀ e > 0, (x i + e - 1, -ξ) ∈ GEV.domain x ξ) ∧
        Tendsto (fun e ↦ GEV.logLik x ξ (x i + e - 1, -ξ)) (𝓝[>] 0) atTop) ∧
    (∀ m : ℝ, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let k
```

### J4GPD

Joined the attained threshold branch and tied-threshold divergence. Added the critical scale path and the unrestricted contact result. Standalone effort was one check and 5 seconds.

#### `UnivariateML.J4GPD.held_threshold`

gpd · mu · criterion

Positive excesses attain on the fitted shape domain, and a threshold contact gives a feasible divergent path.

**Atlas criterion.** With strictly positive excesses shape ≥−1 always attains; threshold ties with scale and shape free are unbounded.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/gpd/README.md#existence.reason)

**Audit gap.** The equivalence proves nonattainment at threshold ties but does not state their unbounded likelihood.

```lean
theorem held_threshold {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 ≤ y i) :
    ((∃ s ξ, -1 ≤ ξ ∧ s ∈ scaleDomain y ξ ∧
      ∀ κ ≥ -1, ∀ t ∈ scaleDomain y κ, logLik y t κ ≤ logLik y s ξ) ↔
      ∀ i, 0 < y i) ∧
    ((∃ j, y j = 0) →
      let ξ := 2 * (n : ℝ)
      (∀ t : ℝ, exp (-t) ∈ scaleDomain y ξ) ∧
        Tendsto (fun t : ℝ ↦ logLik y (exp (-t)) ξ) atTop atTop)
```

#### `UnivariateML.J4GPD.held_shape`

gpd · xi · failure

The critical finite height is reached in the scale-zero limit at the minimum and strictly exceeds every finite value.

**Atlas failure.** On the fitted branch constant data collapse unboundedly, positive-shape critical collapse is finite and unattained with divergence beyond it, and below minus one the reference model has an upper-contact singularity.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#gpd-held-xi)

**Audit gap.** The critical clause gives the strict finite bound but omits convergence along the scale-zero path at the minimum.

```lean
theorem held_shape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {i : Fin n}
    (hi : ∀ k, x i ≤ x k) (ξ : ℝ) :
    let y := fun k ↦ x k - x i
    let V := {v | ∃ m s, s ∈ scaleDomain (fun k ↦ x k - m) ξ ∧
      v = logLik (fun k ↦ x k - m) s ξ}
    ((∀ k, x k = x i) → Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) atTop) ∧
    (0 < ξ → collapseExponent y ξ < 0 →
      Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) atTop) ∧
    ((∃ k, x i < x k) → 0 < ξ → collapseExponent y ξ = 0 →
      let H := ∑ k, if y k = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y k)
      IsLUB V H ∧ (∀ v ∈ V, v < H) ∧
        Tendsto (fun s ↦ logLik y s ξ) (𝓝[>] 0) (𝓝 H)) ∧
    (ξ < -1 → ¬ BddAbove V)
```

### J4GenGamma

Joined the signed stationary and normal candidates with face comparisons and zero-residual concentration. Standalone effort was one check and 191 seconds.

#### `UnivariateML.J4GenGamma.held_location`

gengamma · mu · criterion

The nonzero-residual face comparison and zero-residual concentration hold on one chart.

**Atlas criterion.** At held log mode a nonzero residual vector attains iff the fitted normal or some finite signed stationary value reaches every compatible face, while an identically zero vector gives divergence.

[Written proof](../../../dev/research/evaluations/2026-11-27-crit-open-math-report.md#gengamma-held-mu)

**Audit gap.** The criterion excludes attainment at all-zero residuals without stating divergence there.

```lean
theorem held_location {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) (μ : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
    ((∃ p ∈ D, IsMaxOn L D p) ↔
    (∃ i, log (x i) ≠ μ) ∧
    ∃ p ∈ D,
      ((p.2 = 0 ∧ IsMaxOn (fun s ↦ L (s, 0)) (Ioi 0) p.1) ∨
        (p.2 ≠ 0 ∧ deriv (fun s ↦ L (s, p.2)) p.1 = 0 ∧
          deriv (fun q ↦ L (p.1, q)) p.2 = 0)) ∧
      ∀ ε, |ε| = 1 → ∀ a > 0, (∀ i, ε * (log (x i) - μ) ≤ 0) →
        log a + (∑ i : Fin n, (a * (ε * (log (x i) - μ)) - log (x i))) / n ≤ L p) ∧
    ((∀ i, log (x i) = μ) → ∀ Q,
      Tendsto (fun σ ↦ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q)) (𝓝[>] 0) atTop)
```

### J4HalfT

Joined the stationary-height criterion and held-endpoint tie divergence. Standalone effort was 2 checks and 15 seconds.

#### `UnivariateML.J4HalfT.held_endpoint`

ht · mu · criterion

A contact is unbounded; without a contact a finite stationary fit must reach the half-normal height.

**Atlas criterion.** With a compatible held endpoint, a tie there makes the likelihood unbounded, and otherwise a finite fit attains iff the best finite stationary shape reaches the RMS half-normal.

[Written proof](../../../dev/research/evaluations/2026-11-27-lsheld-atlas-math-report.md#ht-held-mu)

**Audit gap.** The equivalence gives nonattainment when an observation contacts the held endpoint but omits unboundedness in that branch.

```lean
theorem held_endpoint {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ)
    (hsupport : ∀ i, μ ≤ x i) :
    let D := (Ioi (0 : ℝ)) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood x μ p.1 p.2
    ((∃ p ∈ D, IsMaxOn L D p) ↔
      (∀ i, x i ≠ μ) ∧ ∃ ν > 0, ∃ s > 0,
        TDist.scaleScore x μ ν s = 0 ∧
        HasDerivAt (fun v ↦ SkewLSHalfT.likelihood x μ v s) 0 ν ∧
        SkewLSHalfT.normalFace x μ ≤ SkewLSHalfT.likelihood x μ ν s) ∧
    ((∃ i, x i = μ) → ¬ BddAbove (L '' D))
```

### J4Hyper

Built a rational ray table and linked the tail sign and equality to the same finite cutoff. Transported through the design swap and checked deterministic cases and the infinite tied example. Standalone effort was 2 checks and 34 seconds.

#### `UnivariateML.J4Hyper.held_draw`

hyper · k · criterion and uniqueness

The finite prefix and the same rational ray table decide attainment and retain all equality rays, with the deterministic and binary cases.

**Atlas criterion.** With draws held, feasible data attain iff a strict finite witness, finite prefix equality or identically equal residue ray reaches the fitted binomial height, including deterministic endpoint cases.

[Written proof](../../../dev/research/evaluations/2026-11-27-crit-open-math-report.md#hyper-held-k)

**Audit gap.** The prefix cutoff and residue polynomials are existential witnesses. The statement does not specify or constrain them by the likelihood comparison on the tail, so it does not by itself give the stated test.

**Atlas uniqueness.** Not unique in general: for x=(0,1) and k=1, every even N with m=N/2 maximizes. The maximizing set for arbitrary compatible data is computable by rational prefix and residue comparisons, with deterministic urns and equal-height rays retained.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#hyper-held-k; dev/research/evaluations/2026-11-27-crit-open-math-report.md#hyper-held-k)

**Audit gap.** The winning-set and even-population formulas are present. The statement leaves the cutoffs and equality polynomials existential, omitting the rational comparisons that identify the prefix and equal-height rays from the data.

```lean
theorem held_draw {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E
```

#### `UnivariateML.J4Hyper.held_mark`

hyper · m · criterion and uniqueness

The design swap transfers the full table, winner test and binary ray.

**Atlas criterion.** With marked count held, the design swap gives the exact prefix, residue and equality test for attainment on every compatible sample.

[Written proof](../../../dev/research/evaluations/2026-11-27-crit-open-math-report.md#hyper-held-m)

**Audit gap.** The swapped prefix cutoff and residue polynomials are existential witnesses without a tail comparison tying them to the observed likelihood.

**Atlas uniqueness.** Not unique in general: for x=(0,1) and m=1, every even N with k=N/2 maximizes. The maximizing set is computable by the swapped rational prefix and residue procedure, including deterministic urns and equal-height rays.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#hyper-held-m; dev/research/evaluations/2026-11-27-crit-open-math-report.md#hyper-held-m)

**Audit gap.** The swapped winning-set and even-population formulas are present. The statement leaves the cutoffs and equality polynomials existential, omitting the rational comparisons that identify them from the data.

```lean
theorem held_mark {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E
```

### J4NHyper

Linked the strict witness and floor cutoff to the exact rational tail comparison. Built one decision for a held stopping count and reused it for all-free slice aggregation. Standalone effort was 3 checks and 61 seconds.

#### `UnivariateML.J4NHyper.held_stop`

nhyper · r · criterion and failure

The strict residue test and the finite prefix decide the height and all co-winners; zero and saturated stopping counts retain their full branches.

**Atlas criterion.** For positive held stopping count and feasible data, the finite population tail test decides attainment including equality. Holding zero requires all zero data and gives attainment.

[Written proof](../../../dev/research/evaluations/2026-11-25-nhyper-math-report.md#an-exact-finite-test-including-equality-and-escape)

**Audit gap.** The positive unsaturated branch gives existential height and cutoff witnesses and an equality at that unknown height. It omits the finite tail sign and prefix tests for deciding attainment from the counts.

**Atlas failure.** Compare the exact finite candidate list with the shifted negative-binomial supremum; if strictly better than finite candidates it wins.

[Written proof](../../../dev/research/evaluations/2026-11-25-nhyper-math-report.md#an-exact-finite-test-including-equality-and-escape)

**Audit gap.** The statement identifies the shifted negative-binomial height on nonattainment. It leaves the candidate cutoff and winning height existential and does not give the exact finite comparison used to decide that the face strictly wins.

```lean
theorem held_stop {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (r : ℕ)
    (hf : ∃ N m, ∀ i, Discrete4NHyper.Compatible N m r (x i)) :
    let D := {v : ℕ × ℕ | ∀ i, Discrete4NHyper.Compatible v.1 v.2 r (x i)}
    let L := fun v : ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2 r
    let p : ℚ := ((h * r : ℕ) : ℚ) / ((∑ i, x i : ℕ) : ℚ)
    let F : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) * p ^ r * (1 - p) ^ (x i - r)
    ((r = 0 ∧ (∀ i, x i = 0) ∧ (∀ v ∈ D, L v = 1 ∧ IsMaxOn L D v) ∧
      IsLUB (L '' D) 1) ∨
    (0 < r ∧ (∀ i, x i = r) ∧ (r, r) ∈ D ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 = v.2) ∧ IsLUB (L '' D) 1) ∨
    (0 < r ∧ (∃ i, r < x i) ∧ ∃ (H : ℚ) (C : ℕ),
      IsLUB (L '' D) (H : ℝ) ∧ (F : ℝ) ≤ (H : ℝ) ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 < C ∧ L v = (H : ℝ)) ∧
      ((∃ v ∈ D, IsMaxOn L D v) ↔ ∃ v ∈ D, v.1 < C ∧ L v = (H : ℝ)) ∧
      ((¬ ∃ v ∈ D, v.1 < C ∧ L v = (H : ℝ)) →
        H = F ∧ ∀ v ∈ D, L v < (F : ℝ)))) ∧
    (∀ y : Fin h → ℕ, (∀ i, x i = r + y i) → (∃ i, 0 < y i) → 0 < r →
      ∃ (H : ℚ) (C : ℕ), SliceDecision x r y H C)
```

#### `UnivariateML.J4NHyper.all_free`

nhyper · all free · uniqueness

Compare the exact rational fixed-stop heights, retaining all finite co-winners and the deterministic stopping-count branches.

**Atlas uniqueness.** Not unique in general: with all parameters free, (1,1) attains at every r=1, m=N>=1. More generally a positive constant c saturates exactly at r=c, m=N>=c, and zero constants at every feasible r=0. For positive nonconstant data the maximizing set is computable by exact rational comparison of fixed-stopping-count slices.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#nhyper-held-all-free; dev/research/evaluations/2026-11-27-crit-open-math-report.md#nhyper-held-all-free)

**Audit gap.** The saturation branches and winner relation are explicit, but the rational slice heights and cutoffs are existential. The statement omits the per-slice test computing those heights and bounding the winner search.

```lean
theorem all_free {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    let D := {v : ℕ × ℕ × ℕ | ∀ j, Discrete4NHyper.Compatible v.1 v.2.1 v.2.2 (x j)}
    let L := fun v : ℕ × ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2.1 v.2.2
    let V := fun r : ℕ ↦ {z : ℝ | ∃ N m, (N, m, r) ∈ D ∧ z = L (N, m, r)}
    ((∃ i j, x i = 0 ∧ 0 < x j) → D = ∅) ∧
    (∀ c : ℕ, (∀ i, x i = c) →
      ((c, c, c) ∈ D ∧ IsMaxOn L D (c, c, c)) ∧
      ∀ v ∈ D, IsMaxOn L D v ↔ v.2.2 = c ∧ (c = 0 ∨ v.2.1 = v.1)) ∧
    (∀ i, (∀ j, x i ≤ x j) → 0 < x i → (∃ j, x i < x j) →
      let S
```

### J4NHyperMarked

Joined the finite win with the eventual cutoff in the positive-count cases. Standalone effort was one check and 4 seconds.

#### `UnivariateML.J4NHyperMarked.held_mark`

nhyper · m · failure

Positive observations give a cutoff at any positive comparison height. On all-zero data both finite and arbitrarily large populations attain one at stopping count zero.

**Atlas failure.** No escape beats a finite candidate; positive-count branches have an eventual cutoff.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/nhyper/README.md#existence.reason)

**Audit gap.** The positive-count cutoff excludes competing large populations on that branch. It omits the compatible all-zero branch, where a finite urn ties all its escaping counterparts.

```lean
theorem held_mark {h m : ℕ} (x : Fin h → ℕ) :
    ((∃ N r, m ≤ N ∧ r ≤ m ∧ ∀ i, Compatible N m r (x i)) →
      ∃ N r, m ≤ N ∧ r ≤ m ∧ (∀ i, Compatible N m r (x i)) ∧
        ∀ M s, m ≤ M → s ≤ m → (∀ i, Compatible M m s (x i)) →
          totalLikelihood x M m s ≤ totalLikelihood x N m r) ∧
    (∀ C > (0 : ℝ), (∃ i, 0 < x i) →
      ∃ B : ℕ, ∀ N ≥ B, ∀ r, (∀ i, Compatible N m r (x i)) →
      totalLikelihood x N m r < C) ∧
    ((∀ i, x i = 0) → ∀ N ≥ m, (∀ i, Compatible N m 0 (x i)) ∧
      totalLikelihood x N m 0 = 1 ∧ ∀ M k r, totalLikelihood x M k r ≤ 1)
```

### J4PGW

Used subsequential compactification and matched boundary profiles at the global height, including finite ties. Standalone effort was 2 checks and 21 seconds.

#### `UnivariateML.J4PGW.all_free`

pgw · all free · failure

An escaping maximizing sequence has a winning Gompertz or threshold subsequence, even when a finite point ties the boundary.

**Atlas failure.** Concentration on constants; otherwise optimized transformed Gompertz or threshold conditional Weibull, with equality preserving finite attainment.

[Written proof](../../../dev/research/evaluations/2026-11-25-pgw-math-report.md#bounds-and-exhaustive-competitive-escapes)

**Audit gap.** The subsequence classification assumes there is no finite maximizer. It omits classification of escaping maximizing sequences in the equality case when a finite winner also exists.

```lean
theorem all_free (hn : 0 < n) (y : Fin n → ℝ) :
    let L := fun p : ℝ × ℝ × ℝ ↦ logProduct y p.1 p.2.1 p.2.2
    let V := L '' physicalDomain
    ((∀ i j, y i = y j) →
      Tendsto (fun b ↦ logProduct y b 1 (y ⟨0, hn⟩)) atTop atTop ∧ ¬ BddAbove V) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ i : Fin n, (∀ j, y i ≤ y j) ∧
      ∃ g ∈ Weibull.domain, ∃ k > 0,
        IsMaxOn (fun q : ℝ × ℝ ↦ gompertzProduct y q.1 q.2) Weibull.domain g ∧
        IsMaxOn (thresholdProduct y (y i)) (Ioi 0) k ∧
        let G := gompertzProduct y g.1 g.2
        let T := thresholdProduct y (y i) k
        BddAbove V ∧
        ((¬ ∃ p ∈ physicalDomain, IsMaxOn L physicalDomain p) ↔
          (∀ p ∈ physicalDomain, L p < max G T) ∧ sSup V = max G T) ∧
        (∀ {b c μ : ℕ → ℝ}, (∀ᶠ t in atTop, 0 < b t) → (∀ᶠ t in atTop, 0 < c t) →
          Tendsto (fun t ↦ logProduct y (b t) (c t) (μ t)) atTop (𝓝 (sSup V)) →
          (¬ ∃ p ∈ chartDomain, 0 < p.2.2 ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
            Tendsto (fun t ↦ (b (φ t), c (φ t) * exp (-b (φ t) * μ (φ t)), (c (φ t))⁻¹))
              atTop (𝓝 p)) →
          (∃ p ∈ Weibull.domain, ∃ φ : ℕ → ℕ, StrictMono φ ∧
            Tendsto (fun t ↦ (b (φ t), c (φ t) * exp (-b (φ t) * μ (φ t)), (c (φ t))⁻¹))
              atTop (𝓝 (p.1, p.2, 0)) ∧ gompertzProduct y p.1 p.2 = sSup V) ∨
          (∃ v > 0, ∃ φ : ℕ → ℕ, StrictMono φ ∧ Tendsto (b ∘ φ) atTop atTop ∧
            Tendsto (μ ∘ φ) atTop (𝓝 (y i)) ∧
            Tendsto (fun t ↦ b (φ t) * c (φ t)) atTop (𝓝 v) ∧
            Tendsto (fun t ↦ logistic (b (φ t) * (y i - μ (φ t)))) atTop (𝓝 1) ∧
            thresholdProduct y (y i) v = sSup V)))
```

### J4Paralogistic

Verified analyticity and score separation for both parameter restrictions, applied the weighted almost-everywhere theorem and joined each exact crossing. Standalone effort was 3 checks and 12 seconds.

#### `UnivariateML.J4Paralogistic.paralogis`

paralogis · all free · uniqueness

Four distinct levels suffice almost everywhere on every fixed-count stratum, while the exact two-level crossing has two winners.

**Atlas uniqueness.** Unique when attained for almost every sample on each count stratum with at least four levels. Not unique in general: (1,exp(K_*/epsilon^2) repeated 9999 times), epsilon=10^-4, has two global winners at the exact crossing in the report.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-shape-math-report.md#paralogis-held-all-free)

**Audit gap.** The two-level theorem supplies two distinct winners on opposite sides of the split. It omits exact two-element cardinality and fixed-count almost-everywhere uniqueness for at least four occupied levels. The exact two-element argmax at the named crossing is proved. The fixed-count almost-everywhere uniqueness for four or more occupied levels is omitted.

```lean
theorem paralogis :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
        (log p.1 + log p.1 - log (x i) + p.1 * log (x i / p.2) -
          (p.1 + 1) * BurrHeld.softplus (p.1 * log (x i / p.2)))
      ∀ p ∈ Weibull.domain, ∀ q ∈ Weibull.domain,
        IsMaxOn L Weibull.domain p → IsMaxOn L Weibull.domain q → p = q) ∧
    (∃! K, K ∈ Ioo (7 / 5 : ℝ) (8 / 5) ∧
      let x : Fin 10000 → ℝ := fun i ↦ if i = 0 then 1 else exp (100000000 * K)
      ∃ p q : ℝ × ℝ, p.1 < 1 / 10000 ∧ 1 / 10000 < q.1 ∧
        {v ∈ Weibull.domain | IsMaxOn (fun b : ℝ × ℝ ↦
          Paralogistic.logLik x b.1 b.2) Weibull.domain v} = {p, q})
```

#### `UnivariateML.J4Paralogistic.invparalogis`

invparalogis · all free · uniqueness

Four distinct levels suffice almost everywhere on every fixed-count stratum, while the exact two-level crossing has two winners.

**Atlas uniqueness.** Unique when attained for almost every sample on each count stratum with at least four levels. Not unique in general: the reciprocal of (1,exp(K_*/epsilon^2) repeated 9999 times) at the exact all-free paralogistic crossing has two winners.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-shape-math-report.md#invparalogis-held-all-free)

**Audit gap.** Reciprocity transports the complete argmax, but the mapped statement does not establish the source two-winner example or fixed-count almost-everywhere uniqueness for four or more occupied levels.

```lean
theorem invparalogis :
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) *
        (log p.1 + log p.1 - log (x i) + p.1 * log (p.2 / x i) -
          (p.1 + 1) * BurrHeld.softplus (p.1 * log (p.2 / x i)))
      ∀ p ∈ Weibull.domain, ∀ q ∈ Weibull.domain,
        IsMaxOn L Weibull.domain p → IsMaxOn L Weibull.domain q → p = q) ∧
    (∃! K, K ∈ Ioo (7 / 5 : ℝ) (8 / 5) ∧
      let x : Fin 10000 → ℝ := fun i ↦ if i = 0 then 1 else exp (-(100000000 * K))
      ∃ p q : ℝ × ℝ, p.1 < 1 / 10000 ∧ 1 / 10000 < q.1 ∧
        {v ∈ Weibull.domain | IsMaxOn (fun b : ℝ × ℝ ↦
          InvParalogistic.logLik x b.1 b.2) Weibull.domain v} = {p, q})
```

### J4SGED

Derived strict convexity above one, constant collapse and localization of maximizing sequences in the width chart. Identified the tight range-uniform height. Standalone effort was 3 checks and 956 seconds.

#### `UnivariateML.J4SGED.held_shape_skew`

sged · nu+xi · uniqueness

The location sets share the profiled width, while a constant sample collapses.

**Atlas uniqueness.** On nonconstant samples the complete set is the strict convex location minimizer above one, weighted median set at one, or all least-loss knots below one, each with the common profiled width. Constants collapse.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-skew2-math-report.md#sged-held-nuxi)

**Audit gap.** The nonconstant maximizing sets are covered, and the constant argmax is empty. The statement omits the asserted collapse on constants.

```lean
theorem held_shape_skew (hn : 0 < n) (x : Fin n → ℝ) {p w : ℝ}
    (hp : 0 < p) (hw : w ∈ Ioo (0 : ℝ) 1) :
    let M := {cs ∈ LocationScale.domain |
      IsMaxOn (fixedSkewLogLik x p w) LocationScale.domain cs}
    (¬ LocationScale.Nonconstant x → M = ∅) ∧
    (LocationScale.Nonconstant x → ∃ s > 0,
      (∀ c, IsMinOn (loss x p w) univ c → s = (p * loss x p w c / n)^p⁻¹) ∧
      (1 < p → ∃ c, IsMinOn (loss x p w) univ c ∧ M = {c} ×ˢ {s}) ∧
      (p = 1 → M = {c |
        ((Finset.univ.filter fun i ↦ x i < c).card : ℝ) ≤ (n : ℝ) * w ∧
        (n : ℝ) * w ≤ ((Finset.univ.filter fun i ↦ x i ≤ c).card : ℝ)} ×ˢ {s}) ∧
      (p < 1 → M = {c | ∃ i, c = x i ∧ ∀ j, loss x p w (x i) ≤ loss x p w (x j)} ×ˢ {s})) ∧
    (∀ c, (∀ i, x i = c) →
      Tendsto (fun u ↦ fixedSkewLogLik x p w (c, 1/u)) atTop atTop)
```

#### `UnivariateML.J4SGED.held_skew_escape`

sged · xi · failure

At fixed skew, the only nonconstant maximizing escape is the tight range uniform, including when a finite winner ties it. Constants have a divergent zero-width path.

**Atlas failure.** With skew held the only maximizing escapes are collapse on constants and the unpenalized range uniform.

[Written proof](../../../dev/research/evaluations/2026-11-27-sged-atlas-math-report.md#sged-held-xi)

**Audit gap.** The statement gives the supremal uniform height on strict finite loss and unboundedness on constants. It omits the path classification of maximizing escapes, including escapes on a tie with a finite winner.

```lean
theorem held_skew_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {w : ℝ}
    (hw : w ∈ Ioo (0 : ℝ) 1) :
    let D := {p ∈ finite | p.2.2.2 = 1 - 2*w}
    (∀ c S t, 0 < S → 0 < t →
      value x (c,S,t,1-2*w) = exp (TwoPiece2SGED.freeShapeLogLik x w (1/t) c S)) ∧
    (∀ c, (∀ i, x i = c) →
      (∀ u > (0 : ℝ), (c,u⁻¹,1,1-2*w) ∈ D) ∧
      Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,1-2*w)) atTop atTop ∧
      ∀ p : ℕ → Chart, (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop atTop →
        Tendsto (fun j ↦ (p j).1) atTop (𝓝 c) ∧
        Tendsto (fun j ↦ (p j).2.1) atTop (𝓝[>] 0)) ∧
    (LocationScale.Nonconstant x →
      ∃ l r : Fin n, (∀ i, x l ≤ x i ∧ x i ≤ x r) ∧
        let R := x r - x l
        let U := (x l+w*R,R,0,1-2*w)
        0 < R ∧ SG4Envelope.Reaches D (value x) U (R⁻¹ ^ n) ∧
        (∃ B, IsLUB (value x '' D) B) ∧
        ∀ B, IsLUB (value x '' D) B → ∀ p : ℕ → Chart, (∀ j, p j ∈ D) →
          Tendsto (value x ∘ p) atTop (𝓝 B) →
          (∀ q ∈ D, ∀ φ : ℕ → ℕ, StrictMono φ → ¬ Tendsto (p ∘ φ) atTop (𝓝 q)) →
          B = R⁻¹ ^ n ∧ Tendsto p atTop (𝓝 U))
```

### J4SN

Joined attainment for varying data and concentration for constants. Standalone effort was 2 checks and 314 seconds.

#### `UnivariateML.J4SN.held_slant`

sn · alpha · criterion

A finite fit exists exactly for nonconstant data, and constant data have no finite upper bound.

**Atlas criterion.** Exactly when the sample is nonconstant.

[Written proof](../../../dev/research/evaluations/2026-11-25-sn-math-report.md#existence-under-all-holds)

**Audit gap.** The statement assumes a nonconstant sample and gives its unique fit. The reverse implication excluding constants is absent.

```lean
theorem held_slant {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (α : ℝ) :
    ((∃ p ∈ LocationScale.domain, IsMaxOn (SkewLSSN.logLik α x) LocationScale.domain p) ↔
      LocationScale.Nonconstant x) ∧
    (¬ LocationScale.Nonconstant x →
      ¬ BddAbove (SkewLSSN.logLik α x '' LocationScale.domain))
```

### J4SNorm

Joined the optimizing endpoint modes, oriented translated half-normal limits and constant collapse. Standalone effort was 2 checks and 37 seconds.

#### `UnivariateML.J4SNorm.all_free`

snorm · all free · failure

Endpoint-only profile minima yield the corresponding half-normal supremum; constants are unbounded.

**Atlas failure.** Endpoint-only optimizing modes yield translated half-normal; constant data yield unbounded collapse.

[Written proof](../../../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md#existence.reason)

**Audit gap.** The statement gives some extreme half-normal supremum on nonattainment but omits its correspondence with the endpoint-only minimizing modes of the profile.

```lean
theorem all_free {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (¬ LocationScale.Nonconstant x → ¬ BddAbove (allFreeValues x)) ∧
    (LocationScale.Nonconstant x →
      (¬ ∃ c : ℝ, (∃ i, x i < c) ∧ (∃ j, c < x j) ∧
        IsMinOn (modeProfile x) univ c) →
      ∃ (i : Fin n) (left : Bool),
        (if left then ∀ j, x j ≤ x i else ∀ j, x i ≤ x j) ∧
        IsMinOn (modeProfile x) univ (x i) ∧
        IsLUB (allFreeValues x) (halfLogLik x (x i) (sqrt (endpointSquares x (x i) / n)))) ∧
    (LocationScale.Nonconstant x → ∀ (c : ℝ) (left : Bool),
      (if left then ∀ j, x j ≤ c else ∀ j, c ≤ x j) →
      let b := sqrt (endpointSquares x c / n)
      Tendsto (fun w ↦ heldSkew x w (c,b)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfLogLik x c b)) ∧
      (IsLUB (allFreeValues x) (halfLogLik x c b) ↔ IsMinOn (modeProfile x) univ c))
```

### J4Student

Proved the common four-coordinate subsequence classification, derived finite critical displacement, df-rate and slant limits, and instantiated all eight hold masks with their sibling global decisions. Standalone effort was 2 checks and 7 seconds.

#### `UnivariateML.J4Student.all_free`

st · all free · failure

Majority-atom divergence and each positive boundary trace on the fitted branch.

**Atlas failure.** On the fitted branch the only positive escaping envelopes are skew-normal, oriented half-Student and half-normal at positive scale and the scale-zero atom layers, with divergence iff a majority atom is reachable.

[Written proof](../../../dev/research/evaluations/2026-11-27-crit-open-math-report.md#st-held-all-free)

**Audit gap.** The fitted face set, divergence test, and compactness above the combined face height support the attainment decision. They do not classify individual escaping sequences and their positive orientation or atom-layer limits.

```lean
theorem all_free {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (let D : Set (ℝ × ℝ × ℝ × ℝ) := {p | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let B := sSup (fittedFaces x)
    ((¬ BddAbove (L '' D)) ↔ ∃ b, n < 2 * TDist.multiplicity x b) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b, 2 * TDist.multiplicity x b ≤ n) ∧ ∃ p ∈ D,
      ((1 < p.2.2.1 ∧ fderiv ℝ (fun q ↦ log (L q)) p = 0) ∨
        (p.2.2.1 = 1 ∧ ∀ b a β, 0 < a → likelihood x b 1 β a ≤ L p)) ∧ B ≤ L p) ∧
    ((∀ b, 2 * TDist.multiplicity x b ≤ n) →
      IsLUB (fittedFaces x) B ∧ (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none none none) p →
      PositiveExit x none none none none p B)
```

#### `UnivariateML.J4Student.held_alpha`

st · alpha · failure

The only positive exits are fixed-slant normal and atom-collapse layers.

**Atlas failure.** With slant held the only potentially positive escaping likelihoods are the fixed-slant skew-normal and moving scale-zero envelopes with the latter governed by the atom exponent and critical displacement layer.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-alpha)

**Audit gap.** The compactness and comparison are for the combined maximum face height. They do not classify the positive normal and atom-collapse limits or give the moving critical displacement trace for escaping sequences. The general decision specializes to the correct holds but compactness above the combined height omits the individual positive escaping limits and the critical displacement trace.

```lean
theorem held_alpha {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β : ℝ) :
    (let D := fixedSlantDomain none none
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b 1
    let F := fixedSlantFaces x β none none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, fixedSlantCandidate x β none none p ∧ B ≤ L p) ∧
    ((∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({q ∈ freeSlantDomain none none none | q.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x none none none (some β) p B)
```

#### `UnivariateML.J4Student.held_alpha_df`

st · alpha+nu · failure

Only scale collapse at an atom can give a positive exit.

**Atlas failure.** At held finite slant and positive df the only escape with positive envelope is scale collapse at a sample atom with nonpositive exponent giving divergence or the optimized critical displacement layer.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-alphanu)

**Audit gap.** The statement gives the divergence and finite-value decisions but does not restrict individual positive escapes to atom collapse or give the optimized critical displacement limit along those paths.

```lean
theorem held_alpha_df {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β : ℝ) {q : ℝ} (hq : 0 < q) :
    (let D := fixedSlantDomain none (some q)
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b q
    let F := fixedSlantFaces x β none (some q)
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, fixedSlantCandidate x β none (some q) p ∧ B ≤ L p) ∧
    ((∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none (some q) none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({u ∈ freeSlantDomain none (some q) none | u.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x none (some q) none (some β) p B)
```

#### `UnivariateML.J4Student.held_alpha_location`

st · alpha+xi · failure

The same-hold normal trace and held-location collapse exhaust positive exits.

**Atlas failure.** With location and slant held only the same-hold skew-normal and held-location collapse ends can have positive likelihood with the collapse exponent determining zero or infinity or the critical layer.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-alphaxi)

**Audit gap.** The statement gives the aggregate face height and divergence test but omits the sequence-wise held-location normal and collapse classifications, including the vanishing positive-exponent layer.

```lean
theorem held_alpha_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (β b : ℝ) :
    (let D := fixedSlantDomain (some b) none
    let L := fun p : ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2 β p.2.1
    let E := fun b ↦ TDist.exponent x b 1
    let F := fixedSlantFaces x β (some b) none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ ∃ y ∈ locations (some b), E y < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ (∀ y ∈ locations (some b), 0 ≤ E y) ∧
      ∃ p ∈ D, fixedSlantCandidate x β (some b) none p ∧ B ≤ L p) ∧
    ((∀ y ∈ locations (some b), 0 ≤ E y) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain (some b) none none ∧ (p j).2.2.2 ∈ locations (some β)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes ({q ∈ freeSlantDomain (some b) none none | q.2.2.2 ∈ locations (some β)}) p →
      PositiveExit x (some b) none none (some β) p B)
```

#### `UnivariateML.J4Student.held_df`

st · nu · failure

The oriented same-df half-Student and atom-collapse branches exhaust positive exits.

**Atlas failure.** At held positive df the only positive escaping likelihoods are the oriented same-df half-t faces with moving contacts and the moving scale-collapse envelopes at atoms with nonpositive exponent.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-nu)

**Audit gap.** The fitted half-t and collapse heights enter the decision through their supremum. The statement omits the escaping-sequence classification with moving half-t contacts and scale-collapse layers. The nuisance-hold specialization gives the same comparison but omits the individual moving half-t contact and atom-collapse limits for escaping sequences.

```lean
theorem held_df {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) {q : ℝ} (hq : 0 < q) :
    (let D := freeSlantDomain none (some q) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E := fun b ↦ TDist.exponent x b q
    let F := freeSlantFaces x none (some q) none
    let B := sSup F
    ((¬ BddAbove (L '' D)) ↔ (none : Option ℝ) = none ∧ ∃ b ∈ locations none, E b < 0) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ ((none : Option ℝ) = none → ∀ b ∈ locations none, 0 ≤ E b) ∧
      ∃ p ∈ D, freeSlantCandidate x none (some q) none p ∧ B ≤ L p) ∧
    (((none : Option ℝ) = none → ∀ b ∈ locations none, 0 ≤ E b) → IsLUB F B ∧
      (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B))) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none (some q) none) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none (some q) none) p →
      PositiveExit x none (some q) none none p B)
```

#### `UnivariateML.J4Student.held_df_location`

st · nu+xi · failure

The critical and divergent decisions accompany the held-contact half-Student exits.

**Atlas failure.** With df and location held negative exponent gives divergent collapse and critical exponent gives an unattained finite collapse value while at positive exponent only a compatible held-contact half-t can give a positive boundary value.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-nuxi)

**Audit gap.** The statement gives the critical and single-sign strict suprema through one face-set expression. It omits the assertion that only compatible held-contact half-t escapes can have positive height at positive exponent.

```lean
theorem held_df_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (b : ℝ) {q : ℝ} (hq : 0 < q) :
    (let D := freeSlantDomain (some b) (some q) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E
```

#### `UnivariateML.J4Student.held_scale`

st · omega · failure

Only the same-scale skew-normal and oriented half-Student and half-normal traces survive.

**Atlas failure.** With scale held all positive escape envelopes are same-scale skew-normal and oriented half-t and half-normal faces with moving-location contact factors.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-omega)

**Audit gap.** The statement bounds escapes above the combined face supremum but does not classify positive escaping sequences or give the moving-location contact factors.

```lean
theorem held_scale {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    (let D := freeSlantDomain none none (some s)
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let F := freeSlantFaces x none none (some s)
    let B := sSup F
    BddAbove (L '' D) ∧
    ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D, freeSlantCandidate x none none (some s) p ∧ B ≤ L p) ∧
    IsLUB F B ∧ (∀ A > B, IsCompact {p ∈ D | A ≤ L p}) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ IsLUB (L '' D) B ∧ ∀ p ∈ D, L p < B)) ∧
    (∀ (p : ℕ → Chart) (B : ℝ), 0 < B →
      (∀ j, p j ∈ freeSlantDomain none none (some s)) →
      Tendsto ((fun q : Chart ↦ likelihood x q.1 q.2.2.1 q.2.2.2 q.2.1) ∘ p) atTop (𝓝 B) →
      Escapes (freeSlantDomain none none (some s)) p →
      PositiveExit x none none (some s) none p B)
```

#### `UnivariateML.J4Student.held_location`

st · xi · failure

All positive exits retain the held location, including its contact and atom layers.

**Atlas failure.** With location held the positive exits are same-location skew-normal and sign-compatible half-t and half-normal with held contact factors and zero scale at the held location when its atom reaches or exceeds critical mass.

[Written proof](../../../dev/research/evaluations/2026-11-27-st-atlas-math-report.md#st-held-xi)

**Audit gap.** The aggregate candidate comparison omits the classification of individual positive exits and the held-contact factors along the oriented half-family paths.

```lean
theorem held_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (b : ℝ) :
    (let D := freeSlantDomain (some b) none none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood x p.1 p.2.2.1 p.2.2.2 p.2.1
    let E
```

### J4Triangular

Proved positivity of winners by widening the free endpoint. Transferred to the fixed-mode slice for endpoint uniqueness and retained every winning knot. Standalone effort was 2 checks and 44 seconds.

#### `UnivariateML.J4Triangular.held_lower`

triang · a · uniqueness

The complete positive argmax retains every winning knot and exactly one endpoint at that knot.

**Atlas uniqueness.** Every attained fit at a held lower endpoint maximizes at a winning observation knot with its unique upper endpoint; retain all exactly equal winning knots.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#triang-held-a)

**Audit gap.** The equivalence gives all winning knots and widths by comparison but omits uniqueness of the conditional upper endpoint at each winning knot.

```lean
theorem held_lower (hn : 0 < n) (x : Fin n → ℝ) {a : ℝ} :
    (∀ p ∈ heldLowerDomain x a, IsMaxOn (jointLikelihood x) (heldLowerDomain x a) p ↔
      0 < jointLikelihood x p ∧ (∃ j, x j = p.2.2) ∧
      ∀ q ∈ heldLowerDomain x a, (∃ j, x j = q.2.2) → jointLikelihood x q ≤ jointLikelihood x p) ∧
    (∀ p ∈ heldLowerDomain x a,
      IsMaxOn (jointLikelihood x) (heldLowerDomain x a) p →
      ∀ q ∈ heldLowerDomain x a,
      IsMaxOn (jointLikelihood x) (heldLowerDomain x a) q → q.2.2 = p.2.2 → q = p)
```

#### `UnivariateML.J4Triangular.held_upper`

triang · b · uniqueness

The complete positive argmax retains every winning knot and exactly one endpoint at that knot.

**Atlas uniqueness.** Every attained fit at a held upper endpoint maximizes at a winning observation knot with its unique lower endpoint; retain all exactly equal winning knots.

[Written proof](../../../dev/research/evaluations/2026-11-27-uniq-atlas-math-report.md#triang-held-b)

**Audit gap.** The equivalence gives all winning knots and widths by comparison but omits uniqueness of the conditional lower endpoint at each winning knot.

```lean
theorem held_upper (hn : 0 < n) (x : Fin n → ℝ) {b : ℝ} :
    (∀ p ∈ heldUpperDomain x b, IsMaxOn (jointLikelihood x) (heldUpperDomain x b) p ↔
      0 < jointLikelihood x p ∧ (∃ j, x j = p.2.2) ∧
      ∀ q ∈ heldUpperDomain x b, (∃ j, x j = q.2.2) → jointLikelihood x q ≤ jointLikelihood x p) ∧
    (∀ p ∈ heldUpperDomain x b,
      IsMaxOn (jointLikelihood x) (heldUpperDomain x b) p →
      ∀ q ∈ heldUpperDomain x b,
      IsMaxOn (jointLikelihood x) (heldUpperDomain x b) q → q.2.2 = p.2.2 → q = p)
```

## Shared Lean predicates

### `J4NHyper.SliceDecision`

```lean
def SliceDecision {h : ℕ} (x : Fin h → ℕ) (r : ℕ) (y : Fin h → ℕ) (H : ℚ) (C : ℕ) : Prop :=
    let D := {v : ℕ × ℕ | ∀ i, Discrete4NHyper.Compatible v.1 v.2 r (x i)}
    let L := fun v : ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2 r
    let p : ℚ := ((h * r : ℕ) : ℚ) / ((∑ i, x i : ℕ) : ℚ)
    let F : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) * p ^ r * (1 - p) ^ (x i - r)
    let a := h * r
    let b := ∑ i, y i
    let d := a + b
    let Z := max (NegHypergeometric.maxBlackDraws y) r + 2
    let E := Finset.Icc (-((d * (Z + 2) : ℕ) : ℤ)) ((d * (Z + 2) : ℕ) : ℤ)
    let F' : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) *
      ((a : ℚ) / d) ^ r * ((b : ℚ) / d) ^ y i
    F' = F ∧
    ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m, (N,m) ∈ D → IsMaxOn (fun u ↦ L (N,u)) {u | (N,u) ∈ D} m →
      ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
    ∀ N ≥ B, ∀ m, (N,m) ∈ D → ∀ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e →
      ((F : ℝ) < L (N,m) ↔ 0 < (P e).leadingCoeff) ∧
      L (N,m) ≠ (F : ℝ) ∧
      (L (N,m) < (F : ℝ) ↔ (P e).leadingCoeff < 0)) ∧
      let strict := (∃ N < B, ∃ m, (N,m) ∈ D ∧ (F : ℝ) < L (N,m)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧ 0 < (P e).leadingCoeff)
      (strict ↔ ∃ v ∈ D, (F : ℝ) < L v) ∧
      (¬ strict → C = B) ∧
      (strict → ∃ w ∈ D, (F : ℝ) < L w ∧
        C = max (Finset.univ.sup x + 1)
          (⌊L w * ((∑ i, x i : ℕ) : ℝ) * ((Finset.univ.sup x : ℕ) : ℝ) / (L w - (F : ℝ))⌋₊ + 1)) ∧
      IsGreatest (insert (F : ℝ) (L '' {v ∈ D | v.1 < C})) (H : ℝ) ∧
      IsLUB (L '' D) (H : ℝ) ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 < C ∧ L v = (H : ℝ)) ∧
      ((¬ ∃ v ∈ D, IsMaxOn L D v) ↔
        ¬ strict ∧ ∀ v ∈ D, v.1 < B → L v < (F : ℝ))
```

### `J4Student.PositiveExit`

```lean
def PositiveExit {n : ℕ} (x : Fin n → ℝ) (μ ν ω slant : Option ℝ)
    (p : ℕ → Chart) (B : ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    let m := fun j ↦ (p (φ j)).1
    let a := fun j ↦ (p (φ j)).2.1
    let v := fun j ↦ (p (φ j)).2.2.1
    let α := fun j ↦ (p (φ j)).2.2.2
    ∃ b ∈ locations μ, Tendsto m atTop (𝓝 b) ∧
      ((∃ s ∈ scales ω, 0 < s ∧ Tendsto a atTop (𝓝 s) ∧
        ((ν = none ∧ Tendsto v atTop atTop ∧ ∃ β ∈ locations slant,
          Tendsto α atTop (𝓝 β) ∧ B = skewNormalHeight x b s β) ∨
         (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧ Tendsto (fun j ↦ ε * α j) atTop atTop ∧
          ∃ t : EReal, (μ = none ∨ t = 0) ∧
            Tendsto (fun j ↦ (contact b (p (φ j)) : EReal)) atTop (𝓝 t) ∧
            ((∃ q ∈ shapes ν, Tendsto v atTop (𝓝 q) ∧
              B = TDist.likelihood x b q s * orientedFactor x b ε
                (fun u ↦ 2 * studentCDF (q+1) u) t) ∨
             (ν = none ∧ Tendsto v atTop atTop ∧
              B = (∏ i, TDist.normalDensity b s (x i)) *
                orientedFactor x b ε (fun u ↦ 2 * SkewLSGaussian.Φ u) t))))) ∨
       (ω = none ∧ Tendsto a atTop (𝓝[>] 0) ∧ (∃ i, x i = b) ∧
        ((ν = none ∧ Tendsto v atTop atTop ∧ ∀ i, x i = b) ∨
         (∃ q ∈ shapes ν, Tendsto v atTop (𝓝 q) ∧ TDist.exponent x b q ≤ 0 ∧
          (TDist.exponent x b (ν.getD 1) < 0 ∨
           (q = ν.getD 1 ∧ TDist.exponent x b q = 0 ∧
            ∃ d ρ : ℝ, (μ = none ∨ d = 0) ∧ ρ ≤ 0 ∧
              Tendsto (fun j ↦ (m j-b)/a j) atTop (𝓝 d) ∧
              Tendsto (fun j ↦ (v j-q)*log (a j)) atTop (𝓝 ρ) ∧
              ((∃ β ∈ locations slant, Tendsto α atTop (𝓝 β) ∧
                B = criticalBase x b q d ρ * atomSlantFactor x b q β d) ∨
               (slant = none ∧ ∃ ε : ℝ, ε^2 = 1 ∧
                Tendsto (fun j ↦ ε * α j) atTop atTop ∧
                ∃ t : EReal, (μ = none ∨ t = 0) ∧
                  Tendsto (fun j ↦ (contact b (p (φ j)) : EReal)) atTop (𝓝 t) ∧
                  B = criticalBase x b q d ρ *
                    orientedFactor x b ε (fun u ↦ 2 * studentCDF (q+1) u) t))))))))
```

## Generic support lemmas

Formalized the integrated ratio comparison, the adjacent-count supporting function, and the finite endpoint/root reduction. Standalone effort was 3 checks and 177 seconds.

A strict supporting inequality for the sum of mass ratios gives strictly smaller log likelihood for a mixture. Each ratio divides the component mass by the positive reference mass at an observation.

```lean
theorem log_ratios_of_mixture {n : ℕ} {μ : Measure ℝ} [IsProbabilityMeasure μ]
    (R : Fin n → ℝ → ℝ) (hR : ∀ i, Integrable (R i) μ)
    (hpos : ∀ i, 0 < ∫ t, R i t ∂μ)
    (hle : ∀ᵐ t ∂μ, (∑ i, R i t) ≤ (n : ℝ))
    (hlt : μ {t | (∑ i, R i t) < (n : ℝ)} ≠ 0) :
    (∑ i, log (∫ t, R i t ∂μ)) < 0
```

On adjacent counts, the Poisson supporting function never exceeds one. The mean is the lower count plus the upper count's share. Comparison is strict away from the mean.

```lean
theorem adjacent_counts (k : ℕ) {w : ℝ} (hw : w ∈ Ioc (0 : ℝ) 1) :
    let μ := (k : ℝ) + w
    ∀ t ≥ (0 : ℝ),
      exp (μ-t) * (t/μ)^k * (1-w + w*(t/μ)) ≤ 1 ∧
      (t ≠ μ → exp (μ-t) * (t/μ)^k * (1-w + w*(t/μ)) < 1)
```

Endpoint and critical-point comparisons suffice for the Poisson support test. The set of positive critical candidates is finite whenever the comparison polynomial is nonzero.

```lean
theorem endpoint_and_roots (P : ℝ[X]) (μ : ℝ) (hP : P ≠ 0) :
    let D := fun t ↦ exp (μ-t) * P.eval t
    ({t : ℝ | 0 < t ∧ (P.derivative - P).eval t = 0}).Finite ∧
    ((∀ t ≥ (0 : ℝ), D t ≤ 1) ↔
      D 0 ≤ 1 ∧ ∀ t > 0, (P.derivative - P).eval t = 0 → D t ≤ 1)
```
