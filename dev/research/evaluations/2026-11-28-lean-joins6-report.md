# Joined Lean statements for atlas audit 4

TASK-539 · 2026-11-28

The 39 new declarations cover 44 of the 45 claim keys and establish the likelihood clause of the Rayleigh failure claim. The inventory includes the four SGED joins.

[Audit 4](2026-11-28-atlas-audit4-report.md) · [SGED review](2026-11-28-atlas-coverage20-report.md) · [Lean map fragment](../existence-atlas/lean-map.d/lean-joins6.csv)

## Discrepancies

- **rayleigh / all free / failure.** The mathematical clause is checked. The fitter-rejection clause remains open in Lean. The existing public declarations and the joined proof only describe the likelihood. Formalizing rejection requires a semantics for the C++ guard and a correspondence proof.
- **unif / min / criterion.** The atlas criterion describes a usable fitted interval. An incompatible held endpoint gives zero likelihood at every feasible interval, so a bare mathematical-existence iff would be false. The theorem states positive-likelihood attainment and gives the incompatible branch explicitly.
- **unif / max / criterion.** The same positive-likelihood distinction applies as for the held lower endpoint.

## Claim inventory

| Family | Held | Question | Result |
| --- | --- | --- | --- |
| norm | mean | failure | `UnivariateML.Normal.j6_heldMean_collapse` |
| norm | all free | criterion | `UnivariateML.Normal.j6_joint_criterion` |
| norm | mean | criterion | `UnivariateML.Normal.j6_heldMean_criterion` |
| rayleigh | all free | failure | `UnivariateML.Rayleigh.j6_zero_failure` (fitter rejection open) |
| yulesimon | all free | criterion | `UnivariateML.YuleSimon.j6_criterion` |
| zeta | all free | criterion | `UnivariateML.Zeta.j6_criterion` |
| unif | all free | criterion | `UnivariateML.Endpoint.Uniform.j6_joint` |
| unif | all free | uniqueness | `UnivariateML.Endpoint.Uniform.j6_joint` |
| unif | min | criterion | `UnivariateML.Endpoint.Uniform.j6_heldLower` |
| unif | max | criterion | `UnivariateML.Endpoint.Uniform.j6_heldUpper` |
| unif | all free | failure | `UnivariateML.Endpoint.Uniform.j6_constant_collapse` |
| pareto | all free | criterion | `UnivariateML.Endpoint.ParetoPower.j6_joint_criterion` |
| power | all free | criterion | `UnivariateML.Endpoint.ParetoPower.j6_joint_criterion` |
| pareto | a | uniqueness | `UnivariateML.Endpoint.ParetoPower.j6_pareto_heldShape` |
| pareto | b | criterion | `UnivariateML.Endpoint.ParetoPower.j6_heldEndpoint_criterion` |
| power | alpha | criterion | `UnivariateML.Endpoint.ParetoPower.j6_heldEndpoint_criterion` |
| logis | all free | criterion | `UnivariateML.LocScaleInstances.j6_logistic_criterion` |
| nbinom | all free | criterion | `UnivariateML.NegBinomial.j6_joint` |
| nbinom | all free | uniqueness | `UnivariateML.NegBinomial.j6_joint` |
| paralogis | shape | failure | `UnivariateML.Paralogistic.j6_heldShape_no_escape` |
| paralogis | scale | failure | `UnivariateML.Paralogistic.j6_heldScale_no_escape` |
| logitnorm | all free | failure | `UnivariateML.LogitNormal.j6_constant_collapse` |
| logitnorm | mu | criterion | `UnivariateML.LogitNormal.j6_heldLocation_criterion` |
| logitnorm | all free | criterion | `UnivariateML.LogitNormal.j6_joint_criterion` |
| naka | all free | criterion | `UnivariateML.Nakagami.j6_joint_criterion` |
| naka | scale | criterion | `UnivariateML.Nakagami.j6_heldScale_criterion` |
| trgamma | shape2 | criterion | `UnivariateML.TransformedGamma.j6_heldPower_criterion` |
| trgamma | shape1 | criterion | `UnivariateML.TransformedGamma.j6_heldShape_criterion` |
| triang | a+b | uniqueness | `UnivariateML.Triangular.j6_heldEndpoints_maximizers` |
| weibull | all free | criterion | `UnivariateML.Weibull.j6_joint_criterion` |
| weibull | scale | criterion | `UnivariateML.Weibull.j6_heldScale_criterion` |
| norm | all free | failure | `UnivariateML.Normal.j6_constant_collapse` |
| pareto3 | min | criterion | `UnivariateML.ParetoIII.j6_joint_criterion` |
| pareto3 | min+scale | criterion | `UnivariateML.ParetoIII.j6_heldScale_criterion` |
| nsbeta | max+min | criterion | `UnivariateML.NonstandardBeta.j6_joint_criterion` |
| lst | df+mu | criterion | `UnivariateML.TDist.j6_heldLocation` |
| lst | df+mu | failure | `UnivariateML.TDist.j6_heldLocation` |
| std | mean+nu | criterion | `UnivariateML.TDist.j6_std_heldLocation` |
| std | mean+nu | failure | `UnivariateML.TDist.j6_std_heldLocation` |
| pareto | b | failure | `UnivariateML.Endpoint.ParetoPower.j6_pareto_heldEndpoint_collapse` |
| logis | all free | failure | `UnivariateML.LocScaleInstances.j6_logistic_collapse` |
| sged | all free | failure | `UnivariateML.SG4TwoLevel.j6_allFree_failure` |
| sged | mean | failure | `UnivariateML.SG4FreeWidth.j6_heldMean_failure` |
| sged | mean+sd | failure | `UnivariateML.SG4HeldMoments.j6_heldMoments_failure` |
| sged | sd | failure | `UnivariateML.SG4HeldSd.j6_heldSd_failure` |

## Statements and proof effort

### `UnivariateML.YuleSimon.j6_criterion`

A finite maximizer exists exactly when some observation exceeds one.

- **yulesimon / all free / criterion.** Exactly when some observation exceeds one. [J6Discrete.lean:17](../../../dev/lean/UnivariateML/Family/J6Discrete.lean#L17)

Joined the unique-maximizer result to the all-one boundary exclusion.

```lean
theorem j6_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℕ} (hx : ∀ i, 0 < x i) :
    (∃ r ∈ Ioi 0, IsMaxOn (logLik x) (Ioi 0) r) ↔ ∃ i, 1 < x i
```

### `UnivariateML.Zeta.j6_criterion`

A finite maximizer of the untruncated likelihood exists exactly when some observation exceeds one.

- **zeta / all free / criterion.** For the untruncated law, exactly when some observation exceeds one. [J6Discrete.lean:34](../../../dev/lean/UnivariateML/Family/J6Discrete.lean#L34)

Proved positivity of the empirical log mean on the positive-count branch and used the all-one boundary exclusion.

```lean
theorem j6_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℕ} (hx : ∀ i, 0 < x i) :
    (∃ s ∈ Ioi 1, IsMaxOn (logLik x) (Ioi 1) s) ↔ ∃ i, 1 < x i
```

### `UnivariateML.Endpoint.Uniform.j6_joint`

Positive range gives exactly the extreme-endpoint fit. Zero range gives an unbounded likelihood.

- **unif / all free / criterion.** Exactly when the sample has positive range.
- **unif / all free / uniqueness.** Unique extreme endpoints.

Identified the optimizer from the generic endpoint fit and excluded all candidates at zero range.

```lean
theorem j6_joint (hn : 0 < n) (x : Fin n → ℝ) :
    ∀ p : ℝ × ℝ, (p ∈ domain none none ∧ IsMaxOn (likelihood x) (domain none none) p) ↔
      sampleMin hn x < sampleMax hn x ∧ p = (sampleMin hn x, sampleMax hn x)
```

### `UnivariateML.Endpoint.Uniform.j6_constant_collapse`

At zero range the likelihood of the interval from the common value to that value plus width diverges.

- **unif / all free / failure.** At zero range width can shrink without bound on the likelihood scale. [J6Endpoint.lean:66](../../../dev/lean/UnivariateML/Family/J6Endpoint.lean#L66)

Constructed compatible intervals of width tending to zero and proved divergence in likelihood units.

```lean
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (hx : ∀ i, x i = c) :
    Tendsto (fun w ↦ likelihood x (c, c + w)) (𝓝[>] 0) atTop
```

### `UnivariateML.Endpoint.Uniform.j6_heldLower`

A positive-likelihood maximum exists exactly at compatibility and positive fitted width. Incompatibility leaves zero likelihood at every mathematical candidate.

- **unif / min / criterion.** Exactly when the resulting interval is compatible and of positive width. [J6Endpoint.lean:82](../../../dev/lean/UnivariateML/Family/J6Endpoint.lean#L82)

Combined the compatible fit, zero-likelihood incompatibility, and zero-width unboundedness.

```lean
theorem j6_heldLower (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) :
    ((∃ p ∈ domain (some a) none,
      IsMaxOn (likelihood x) (domain (some a) none) p ∧ 0 < likelihood x p) ↔
      a ≤ sampleMin hn x ∧ a < sampleMax hn x) ∧
    (sampleMin hn x < a → ∀ p ∈ domain (some a) none, likelihood x p = 0)
```

### `UnivariateML.Endpoint.Uniform.j6_heldUpper`

A positive-likelihood maximum exists exactly at compatibility and positive fitted width. Incompatibility leaves zero likelihood at every mathematical candidate.

- **unif / max / criterion.** Exactly when the resulting interval is compatible and of positive width. [J6Endpoint.lean:112](../../../dev/lean/UnivariateML/Family/J6Endpoint.lean#L112)

Combined the compatible fit, zero-likelihood incompatibility, and zero-width unboundedness.

```lean
theorem j6_heldUpper (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ) :
    ((∃ p ∈ domain none (some b),
      IsMaxOn (likelihood x) (domain none (some b)) p ∧ 0 < likelihood x p) ↔
      sampleMax hn x ≤ b ∧ sampleMin hn x < b) ∧
    (b < sampleMax hn x → ∀ p ∈ domain none (some b), likelihood x p = 0)
```

### `UnivariateML.Endpoint.ParetoPower.j6_joint_criterion`

Positive samples attain exactly when they are nonconstant, in either endpoint orientation.

- **pareto / all free / criterion.** Exactly nonconstant positive samples.
- **power / all free / criterion.** Exactly nonconstant positive samples.

Combined nonconstant attainment and the constant-data unbounded slice in both orientations.

```lean
theorem j6_joint_criterion (family : Family) (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain none none, IsMaxOn (likelihood family x) (domain none none) p) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.Endpoint.ParetoPower.j6_heldEndpoint_criterion`

With a compatible endpoint, some observation is strictly away from it exactly when the likelihood has a finite maximum.

- **pareto / b / criterion.** Exactly when some observation exceeds the compatible held endpoint.
- **power / alpha / criterion.** Exactly when some observation is below the compatible held upper endpoint.

Translated the compatible support condition to a strict oriented inequality and handled equality by divergence.

```lean
theorem j6_heldEndpoint_criterion (family : Family) (hn : 0 < n) {x : Fin n → ℝ}
    {e : ℝ} (he : 0 < e) (hs : (e, 0) ∈ support family x) :
    (∃ p ∈ domain (some e) none, IsMaxOn (likelihood family x) (domain (some e) none) p) ↔
      ∃ i, family.orient e < family.orient (x i)
```

### `UnivariateML.Endpoint.ParetoPower.j6_pareto_heldShape`

The unique endpoint at fixed positive shape is the sample minimum, including for a constant positive sample.

- **pareto / a / uniqueness.** Unique endpoint at minimum. [J6Endpoint.lean:180](../../../dev/lean/UnivariateML/Family/J6Endpoint.lean#L180)

Identified the unique endpoint explicitly from the held-shape fit.

```lean
theorem j6_pareto_heldShape (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {a : ℝ} (ha : 0 < a) (q : ℝ × ℝ) :
    (q ∈ domain none (some a) ∧ IsMaxOn (likelihood .pareto x) (domain none (some a)) q) ↔
      q = (sampleMin hn x, a)
```

### `UnivariateML.Endpoint.ParetoPower.j6_pareto_heldEndpoint_collapse`

At the common endpoint the likelihood diverges along positive shape tending to infinity.

- **pareto / b / failure.** All data at endpoint give divergence in shape. [J6Endpoint.lean:193](../../../dev/lean/UnivariateML/Family/J6Endpoint.lean#L193)

Reduced the gap to zero and proved divergence as the shape increases.

```lean
theorem j6_pareto_heldEndpoint_collapse (hn : 0 < n) {x : Fin n → ℝ} {b : ℝ}
    (hb : 0 < b) (hx : ∀ i, x i = b) :
    Tendsto (fun a ↦ likelihood .pareto x (b, a)) atTop atTop
```

### `UnivariateML.LocScaleInstances.j6_logistic_collapse`

At the common location the logistic log likelihood diverges as the scale shrinks to zero.

- **logis / all free / failure.** Constant data permit unbounded scale collapse. [J6Logistic.lean:23](../../../dev/lean/UnivariateML/Family/J6Logistic.lean#L23)

Derived the direct shrinking-scale limit in location-scale coordinates.

```lean
theorem j6_logistic_collapse (hn : 0 < n) {x : Fin n → ℝ} {m : ℝ}
    (h : ∀ i, x i = m) :
    Tendsto (fun s ↦ logLik logisticLoss x (m, s)) (𝓝[>] 0) atTop
```

### `UnivariateML.LocScaleInstances.j6_logistic_criterion`

A finite maximum exists exactly for nonconstant samples.

- **logis / all free / criterion.** Exactly nonconstant finite samples. [J6Logistic.lean:35](../../../dev/lean/UnivariateML/Family/J6Logistic.lean#L35)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_logistic_criterion (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p ∈ domain, IsMaxOn (logLik logisticLoss x) domain p) ↔ Nonconstant x
```

### `UnivariateML.NegBinomial.j6_joint`

With a positive count, finite attainment is equivalent to strict overdispersion and the maximizer is unique. With all zeros, both point-mass faces attain.

- **nbinom / all free / criterion.** Positive mean: iff variance exceeds mean. All zeros: attained.
- **nbinom / all free / uniqueness.** Unique at positive mean when attained; all-zero maximizers are r=0 or p=1.

Extended the likelihood to the two degenerate faces, proved those faces lose on positive counts, and combined the dispersion and all-zero criteria.

```lean
theorem j6_joint {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioc 0 1
    let L (q : ℝ × ℝ)
```

### `UnivariateML.Normal.j6_heldMean_collapse`

At zero residual the likelihood diverges along positive standard deviations tending to zero.

- **norm / mean / failure.** Zero residual sum gives unbounded scale collapse. [J6Normal.lean:22](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L22)

Derived the one-sided limit from the zero-residual formula and the logarithm limit.

```lean
theorem j6_heldMean_collapse (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (h : residual x μ = 0) :
    Tendsto (logLik x μ) (𝓝[>] 0) atTop
```

### `UnivariateML.Normal.j6_constant_collapse`

On constant data, setting the mean to the common observation gives divergence along positive shrinking scales.

- **norm / all free / failure.** Constant data have unbounded likelihood at vanishing scale. [J6Normal.lean:36](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L36)

Reduced constant observations to zero residual and reused the held-mean limit.

```lean
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (h : ∀ i, x i = μ) :
    Tendsto (logLik x μ) (𝓝[>] 0) atTop
```

### `UnivariateML.Normal.j6_joint_criterion`

A global maximum exists exactly on nonconstant data.

- **norm / all free / criterion.** Exactly nonconstant samples. [J6Normal.lean:43](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L43)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) (x : Fin n → ℝ) :
    (∃ p : ℝ × ℝ, p ∈ domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔ ∃ i j, x i ≠ x j
```

### `UnivariateML.Normal.j6_heldMean_criterion`

A global maximum exists exactly when the residual sum of squares about the held mean is positive.

- **norm / mean / criterion.** Exactly when residual sum of squares is positive. [J6Normal.lean:54](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L54)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldMean_criterion (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    (∃ s, s ∈ Ioi 0 ∧ IsMaxOn (logLik x μ) (Ioi 0) s) ↔
      0 < residual x μ
```

### `UnivariateML.LogitNormal.j6_constant_collapse`

A constant interior sample diverges at the common logit along positive shrinking scales.

- **logitnorm / all free / failure.** Constant interior data give unbounded scale collapse on logits. [J6Normal.lean:81](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L81)

Transferred normal collapse through logits and the constant log Jacobian.

```lean
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (_hc : c ∈ Ioo 0 1) (h : ∀ i, x i = c) :
    Tendsto (logLik x (logit c)) (𝓝[>] 0) atTop
```

### `UnivariateML.LogitNormal.j6_joint_criterion`

Finite attainment is equivalent to nonconstant interior data.

- **logitnorm / all free / criterion.** Exactly nonconstant interior data. [J6Normal.lean:92](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L92)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, x i ∈ Ioo 0 1) :
    (∃ p : ℝ × ℝ, p ∈ Normal.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) Normal.domain p) ↔
    ∃ i j, x i ≠ x j
```

### `UnivariateML.LogitNormal.j6_heldLocation_criterion`

Finite attainment is equivalent to some transformed observation differing from the held location.

- **logitnorm / mu / criterion.** Exactly when some logit differs from the held location. [J6Normal.lean:104](../../../dev/lean/UnivariateML/Family/J6Normal.lean#L104)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldLocation_criterion (hn : 0 < n) (x : Fin n → ℝ)
    (_hx : ∀ i, x i ∈ Ioo 0 1) (μ : ℝ) :
    (∃ s ∈ Ioi 0, IsMaxOn (logLik x μ) (Ioi 0) s) ↔ ∃ i, logits x i ≠ μ
```

### `UnivariateML.Paralogistic.j6_heldShape_no_escape`

With positive shape held, both ends of the positive scale domain have log likelihood tending to minus infinity.

- **paralogis / shape / failure.** No escape. [J6Paralogistic.lean:63](../../../dev/lean/UnivariateML/Family/J6Paralogistic.lean#L63)

Bounded the two scale tails with one softplus penalty and the log-ratio limits.

```lean
theorem j6_heldShape_no_escape (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {a : ℝ} (ha : 0 < a) :
    Tendsto (logLik x a) (𝓝[>] 0) atBot ∧ Tendsto (logLik x a) atTop atBot
```

### `UnivariateML.Paralogistic.j6_heldScale_no_escape`

With positive scale held, both ends of the positive shape domain have log likelihood tending to minus infinity.

- **paralogis / scale / failure.** No escape. [J6Paralogistic.lean:102](../../../dev/lean/UnivariateML/Family/J6Paralogistic.lean#L102)

Reconstructed the two endpoint bounds from public formulas, including the zero log-ratio case.

```lean
theorem j6_heldScale_no_escape (hn : 0 < n) {x : Fin n → ℝ}
    (_hx : ∀ i, 0 < x i) {s : ℝ} (_hs : 0 < s) :
    Tendsto (fun a ↦ logLik x a s) (𝓝[>] 0) atBot ∧
    Tendsto (fun a ↦ logLik x a s) atTop atBot
```

### `UnivariateML.Nakagami.j6_joint_criterion`

A finite maximum exists exactly on nonconstant positive samples.

- **naka / all free / criterion.** Exactly nonconstant positive samples. [J6Positive.lean:46](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L46)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.Nakagami.j6_heldScale_criterion`

A held second moment gives attainment exactly when some squared observation differs from it.

- **naka / scale / criterion.** Exactly when at least one squared observation differs from held scale. [J6Positive.lean:53](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L53)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {Ω : ℝ} (hΩ : 0 < Ω) :
    (∃ m ∈ Ioi 0, IsMaxOn (fun k ↦ logLik x k Ω) (Ioi 0) m) ↔
      ∃ i, squared x i ≠ Ω
```

### `UnivariateML.ParetoIII.j6_joint_criterion`

With the threshold held, a finite maximum exists exactly when the positive excesses are nonconstant.

- **pareto3 / min / criterion.** Exactly nonconstant strictly positive excesses. [J6Positive.lean:72](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L72)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) :
    (∃ p ∈ LogLogistic.domain, IsMaxOn (logLik x μ) LogLogistic.domain p) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.ParetoIII.j6_heldScale_criterion`

Finite attainment holds exactly when some excess differs from the held scale.

- **pareto3 / min+scale / criterion.** Exactly when some strictly positive excess differs from held scale. [J6Positive.lean:80](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L80)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} {μ σ : ℝ}
    (hx : ∀ i, μ < x i) (hσ : 0 < σ) :
    (∃ γ ∈ Ioi 0, IsMaxOn (fun k ↦ logLik x μ (k, σ)) (Ioi 0) γ) ↔
      ∃ i, x i - μ ≠ σ
```

### `UnivariateML.NonstandardBeta.j6_joint_criterion`

In the open held interval, a two-shape maximum exists exactly for nonconstant data.

- **nsbeta / max+min / criterion.** Exactly nonconstant strictly interior data. [J6Positive.lean:93](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L93)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} {a b : ℝ} (hab : a < b)
    (hx : ∀ i, x i ∈ Ioo a b) :
    (∃ p ∈ Beta.domain, IsMaxOn (logLik x a b) Beta.domain p) ↔ ∃ i j, x i ≠ x j
```

### `UnivariateML.Weibull.j6_joint_criterion`

A maximum exists exactly for nonconstant positive data.

- **weibull / all free / criterion.** Exactly nonconstant positive samples. [J6Positive.lean:104](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L104)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_joint_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.Weibull.j6_heldScale_criterion`

A maximum exists with scale held exactly when some observation differs from the held value.

- **weibull / scale / criterion.** Exactly when at least one observation differs from the held scale. [J6Positive.lean:118](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L118)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldScale_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {lam : ℝ} (hl : 0 < lam) :
    (∃ k ∈ Ioi 0, IsMaxOn (fun t ↦ logLik x t lam) (Ioi 0) k) ↔ ∃ i, x i ≠ lam
```

### `UnivariateML.TransformedGamma.j6_heldPower_criterion`

At fixed power, finite attainment holds exactly for nonconstant positive data.

- **trgamma / shape2 / criterion.** Exactly for nonconstant positive samples. [J6Positive.lean:131](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L131)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldPower_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {p : ℝ} (hp : 0 < p) :
    (∃ q ∈ Gamma.domain, IsMaxOn (fun r : ℝ × ℝ ↦ logLik x r.1 p r.2) Gamma.domain q) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.TransformedGamma.j6_heldShape_criterion`

Holding the Gamma shape gives a finite maximum exactly for nonconstant positive data.

- **trgamma / shape1 / criterion.** Exactly for nonconstant positive samples. [J6Positive.lean:146](../../../dev/lean/UnivariateML/Family/J6Positive.lean#L146)

Combined the attainment witness with the public unboundedness branch and excluded all finite maximizers on that branch.

```lean
theorem j6_heldShape_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {k : ℝ} (hk : 0 < k) :
    (∃ q ∈ Gamma.domain, IsMaxOn (fun r : ℝ × ℝ ↦ logLik x k r.1 r.2) Gamma.domain q) ↔
      ∃ i j, x i ≠ x j
```

### `UnivariateML.Rayleigh.j6_zero_failure`

A zero observation makes every feasible scale a zero-likelihood maximizer.

- **rayleigh / all free / failure.** Zero observations give an identically zero likelihood on the mathematical domain and are rejected by the fit. [J6Rayleigh.lean:24](../../../dev/lean/UnivariateML/Family/J6Rayleigh.lean#L24)

Proved both the zero-likelihood identity and the exclusion of a positive fitted likelihood.

```lean
theorem j6_zero_failure {n : ℕ} {x : Fin n → ℝ} (hx : ∃ i, x i = 0) :
    (∀ s ∈ Ioi 0, likelihood x s = 0 ∧ IsMaxOn (likelihood x) (Ioi 0) s) ∧
    ¬ ∃ s ∈ Ioi 0, 0 < likelihood x s
```

### `UnivariateML.SG4FreeWidth.j6_heldMean_failure`

The boundary comparison and cluster classification include a single sequence realizing two tied winning faces.

- **sged / mean / failure.** All-zero residuals allow unbounded scale collapse. Otherwise, under nonattainment, every maximizing cluster point is a winning centered uniform or a winning finite-shape half-GED retaining the mean, with zero half-contact penalty. A maximizing sequence can have cluster points on different tied faces. [J6SGED.lean:39](../../../dev/lean/UnivariateML/Family/J6SGED.lean#L39)

Specialized the interleaving theorem to the held-mean domain and joined it to the winner classification.

```lean
theorem j6_heldMean_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let D := domain (some μ)
    let C := limitDomain (some μ)
    let f := value x
    let F := sSup (SG4Envelope.faceHeights D C (face x))
    (((∀ i, x i = μ) ∧ Tendsto (fun u : ℝ ↦ f (μ,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn f D p) ∨
    ((∃ i, x i ≠ μ) ∧ IsLUB (SG4Envelope.faceHeights D C (face x)) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
          (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ face x b = F))) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        face x a = F → face x b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b))
```

### `UnivariateML.SG4HeldMoments.j6_heldMoments_failure`

The boundary comparison and cluster classification include a single sequence realizing two tied winning faces.

- **sged / mean+sd / failure.** Under nonattainment, every maximizing cluster point is either a winning centered fixed-width uniform with its contact-count penalty or a winning finite-shape half-GED retaining both moments with zero joint contact penalty. Tied faces can give distinct subsequential limits of a single maximizing sequence. [J6SGED.lean:79](../../../dev/lean/UnivariateML/Family/J6SGED.lean#L79)

Joined the two-moment winner classification to interleaving at supremal height.

```lean
theorem j6_heldMoments_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {μ σ : ℝ} (hσ : 0 < σ) :
    let D := domain μ σ
    let C := limitDomain μ σ
    let f := value x
    let E := face x μ σ
    let F := sSup (SG4Envelope.faceHeights D C E)
    (IsLUB (SG4Envelope.faceHeights D C E) F ∧
    ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
    ((¬ ∃ p ∈ D, IsMaxOn f D p) →
      IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
        (∀ j, p j ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F)) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        E a = F → E b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b))
```

### `UnivariateML.SG4HeldSd.j6_heldSd_failure`

The boundary comparison and cluster classification include a single sequence realizing two tied winning faces.

- **sged / sd / failure.** Under nonattainment at held positive sd, every maximizing cluster point is a finite-shape half-GED at its corresponding sample extreme or an exact-width-contact uniform, with joint envelope height equal to the supremum. An optimal contact uniform has endpoint skew and broad-side count equal to the smaller extreme count, with penalty \(e^{-\gamma}\) times that count. On constant samples the two half-Laplace peaks at the common observation win and no finite fit attains. Distinct tied maximizing boundary points can be subsequential limits of one sequence. [J6SGED.lean:288](../../../dev/lean/UnivariateML/Family/J6SGED.lean#L288)

Joined the held-sd winner classification and interleaving, then derived the constant-data half-Laplace bound using Gamma ratios.

```lean
theorem j6_heldSd_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    (∃ i j : Fin n, (∀ k, x k ∈ Icc (x i) (x j)) ∧
      let S := 2*sqrt 3*σ
      let a := count x (x i)
      let b := count x (x j)
      let U := uniformHeight S (x j-x i) a b n
      let D := domain σ
      let C := limitDomain σ
      let E := faceBound x U
      let f := value x
      let F := sSup (SG4Envelope.faceHeights D C E)
      (IsLUB (SG4Envelope.faceHeights D C E) F ∧
      ((∃ p ∈ D, IsMaxOn f D p) ↔ ∃ p ∈ D, F ≤ f p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) →
        IsLUB (f '' D) F ∧ ∀ (p : ℕ → Chart) q, Tendsto p atTop (𝓝 q) →
          (∀ k, p k ∈ D) → Tendsto (f ∘ p) atTop (𝓝 F) →
          q ∈ C \ D ∧ E q = F ∧
            ((0 < q.2.2.1 ∧ ((q.2.2.2 = 1 ∧ q.1 = x i) ∨ (q.2.2.2 = -1 ∧ q.1 = x j))) ∨
              (x j-x i = S ∧
                ((q = (x i,S,0,1) ∧ b ≤ a) ∨ (q = (x j,S,0,-1) ∧ a ≤ b)))))) ∧
        (∀ {u v : Chart}, u ∈ C \ D → v ∈ C \ D →
          (∀ q ∈ ({u, v} : Set Chart), q.2.2.1 ≠ 0 ∨
            (x j-x i = S ∧ ((q = (x i,S,0,1) ∧ b ≤ a) ∨
              (q = (x j,S,0,-1) ∧ a ≤ b)))) →
          E u = F → E v = F → IsLUB (value x '' D) F →
          ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
            Tendsto (value x ∘ p) atTop (𝓝 F) ∧
            Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 u) ∧
            Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 v))) ∧
    (∀ c : ℝ, (∀ i, x i = c) →
      IsLUB (value x '' domain σ) (σ⁻¹ ^ n) ∧
      ¬ (∃ p ∈ domain σ, IsMaxOn (value x) (domain σ) p) ∧
      ∃ p : ℕ → Chart, (∀ j, p j ∈ domain σ) ∧
        Tendsto (value x ∘ p) atTop (𝓝 (σ⁻¹ ^ n)) ∧
        Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 (c,σ,1,1)) ∧
        Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 (c,σ,1,-1)))
```

### `UnivariateML.SG4TwoLevel.j6_allFree_failure`

The boundary comparison and cluster classification include a single sequence realizing two tied winning faces.

- **sged / all free / failure.** On the fitted shape domain nu >= 1, constants have unbounded scale collapse. On nonconstant samples, if the supremum is unattained, each cluster point in the compactified chart is a winning range uniform or a winning finite-shape half-GED in one of the two orientations. Winning faces maximize the joint envelope, and tied faces can give distinct subsequential limits of a single maximizing sequence. For two support points, smaller mass above 1/e gives strict uniform escape and below 1/e gives strict half-Laplace escape from the more frequent endpoint. [J6SGED.lean:345](../../../dev/lean/UnivariateML/Family/J6SGED.lean#L345)

Joined interleaving to boundary exhaustion and the exact two-level mass thresholds.

```lean
theorem j6_allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := SG4FreeWidth.domain none
    let C := SG4FreeWidth.limitDomain none
    let E := SG4FreeWidth.face x
    let F := sSup (SG4Envelope.faceHeights D C E)
    (((∃ c, (∀ i, x i = c) ∧ Tendsto (fun u : ℝ ↦ value x (c,u⁻¹,1,0)) atTop atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn (value x) D p) ∨
    ((∃ i j, x i ≠ x j) ∧
      ((¬ ∃ p ∈ D, IsMaxOn (value x) D p) →
        IsLUB (value x '' D) F ∧
          ∀ (p : ℕ → Chart) b, Tendsto p atTop (𝓝 b) →
            (∀ j, p j ∈ D) → Tendsto (value x ∘ p) atTop (𝓝 F) → b ∈ C \ D ∧ E b = F))) ∧
    ∀ i j : Fin n, x i < x j → (∀ k, x k = x i ∨ x k = x j) →
      let R := x j-x i
      let a := count x (x i)
      let d := count x (x j)
      let m := min a d/(n : ℝ)
      let U := profileHeight n R m 0
      let H := profileHeight n R m 1
      IsLUB (value x '' D) (max U H) ∧ (∀ p ∈ D, value x p < max U H) ∧
        (U < H ↔ m < exp (-1)) ∧ (H < U ↔ exp (-1) < m) ∧
        ∀ (p : ℕ → Chart) b, (∀ k, p k ∈ D) → Tendsto p atTop (𝓝 b) →
          Tendsto (value x ∘ p) atTop (𝓝 (max U H)) →
          ((exp (-1) < m) → b.2.2.1 = 0 ∧ b.2.1 = R ∧
            ∀ k, x k ∈ SG4FreeWidth.support b) ∧
          ((m < exp (-1)) → b.2.2.1 = 1 ∧
            ((b.1 = x i ∧ b.2.2.2 = 1 ∧ d ≤ a) ∨ (b.1 = x j ∧ b.2.2.2 = -1 ∧ a ≤ d)))) ∧
      (∀ {a b : Chart}, a ∈ C \ D → b ∈ C \ D →
        E a = F → E b = F → IsLUB (value x '' D) F →
        ∃ p : ℕ → Chart, (∀ j, p j ∈ D) ∧
          Tendsto (value x ∘ p) atTop (𝓝 F) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j)) atTop (𝓝 a) ∧
          Tendsto (fun j : ℕ ↦ p (2 * j + 1)) atTop (𝓝 b))
```

### `UnivariateML.TDist.j6_heldLocation`

The collapse exponent selects attainment, a finite unattained limit, or divergence.

- **lst / df+mu / criterion.** Exactly when fixed df times off-location count exceeds tied count.
- **lst / df+mu / failure.** Equality gives finite nonattainment; a negative exponent gives divergence.

Joined the positive, zero, and negative exponents and handled all-tied samples explicitly.

```lean
theorem j6_heldLocation (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {ν : ℝ} (hν : 0 < ν) :
    ((∃ a ∈ Ioi 0, IsMaxOn (logLik x μ ν) (Ioi 0) a) ↔ 0 < exponent x μ ν) ∧
    (exponent x μ ν = 0 →
      Tendsto (likelihood x μ ν) (𝓝[>] 0) (𝓝 (exp (collapseLogValue x μ ν))) ∧
      sSup (likelihood x μ ν '' Ioi 0) = exp (collapseLogValue x μ ν) ∧
      ∀ a > 0, likelihood x μ ν a < exp (collapseLogValue x μ ν)) ∧
    (exponent x μ ν < 0 → Tendsto (likelihood x μ ν) (𝓝[>] 0) atTop)
```

### `UnivariateML.TDist.j6_std_heldLocation`

In standard deviation coordinates the collapse exponent gives all three branches, including the all-tied sample.

- **std / mean+nu / criterion.** Exactly when fixed nu times off-location count exceeds tied count.
- **std / mean+nu / failure.** Equality gives finite nonattainment; a negative exponent gives divergence.

Transferred the attainment and negative-exponent path to standard-deviation coordinates and reused the critical limit.

```lean
theorem j6_std_heldLocation (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) {ν : ℝ} (hν : 2 < ν) :
    ((∃ σ ∈ Ioi 0, IsMaxOn (stdLogLik x μ ν) (Ioi 0) σ) ↔ 0 < exponent x μ ν) ∧
    (exponent x μ ν = 0 →
      Tendsto (stdLogLik x μ ν) (𝓝[>] 0) (𝓝 (collapseLogValue x μ ν)) ∧
      sSup (stdLogLik x μ ν '' Ioi 0) = collapseLogValue x μ ν ∧
      ∀ σ > 0, stdLogLik x μ ν σ < collapseLogValue x μ ν) ∧
    (exponent x μ ν < 0 →
      Tendsto (fun σ ↦ exp (stdLogLik x μ ν σ)) (𝓝[>] 0) atTop)
```

### `UnivariateML.Triangular.j6_heldEndpoints_maximizers`

Compatible samples either give a zero-likelihood tie over the whole mode interval, or the observation knots with the greatest likelihood are precisely the maximizing modes.

- **triang / a+b / uniqueness.** The winning observation knots on the positive-likelihood domain. If both endpoints are occupied all feasible modes tie at zero on the mathematical domain. [J6Triangular.lean:18](../../../dev/lean/UnivariateML/Family/J6Triangular.lean#L18)

Joined the knot comparison to the zero-likelihood tie and established positivity on the winning-knot branch.

```lean
theorem j6_heldEndpoints_maximizers {n : ℕ} {a b : ℝ} {x : Fin n → ℝ}
    (hab : a < b) (hn : 0 < n) (hx : ∀ i, x i ∈ Icc a b) :
    let both := (∃ i, x i = a) ∧ (∃ i, x i = b)
    (both → ∀ c ∈ Icc a b, likelihood a b x c = 0 ∧
      IsMaxOn (likelihood a b x) (Icc a b) c) ∧
    (¬ both → ∀ c ∈ Icc a b, IsMaxOn (likelihood a b x) (Icc a b) c ↔
      0 < likelihood a b x c ∧ (∃ i, x i = c) ∧
        ∀ i, likelihood a b x (x i) ≤ likelihood a b x c)
```

## Checks

- Workstation baseline `lake build`. Build completed successfully (8870 jobs).
- Workstation `lake env lean` checked each new module through the one-slot lock with `LEAN_NUM_THREADS=1`.
- Final workstation `lake build` with temporary umbrella imports. Build completed successfully (8892 jobs).
- The temporary imports were removed and the umbrella diff was clean.
- `python3 dev/tools/existence_atlas.py --check` exited successfully. The new map rows have blank coverage for independent review.

Claims with an open direction also need an audited claim row before a full grade can enter the atlas.
