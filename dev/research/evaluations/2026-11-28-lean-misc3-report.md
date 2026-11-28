# TASK-572 · Held-shape GPD, held-threshold Feller–Pareto, and held-moment GED

| Atlas target | Result |
|---|---|
| GPD, `xi`, failure | Closed. One theorem includes the collapse regimes, the reference-model endpoint path and the exact converse for finite attainment. |
| Feller–Pareto, `min`, criterion | The weak stationary-witness criterion and compactness above every strictly higher closed cutoff are checked. Finiteness of the stationary heights is open in Lean. |
| GED, `mean+sd`, uniqueness | Score separation, occupied-level almost-everywhere uniqueness, the all-zero winner and strict off-contact comparison are checked. The named exceptional sample has a checked crossing reduction and a shape-two exclusion. Its interval comparisons remain open in Lean. |

## Scope notes

- The GPD reference branch has an infinite density at upper contact under R7a. The joined theorem concerns the finite interior log likelihood and proves divergence as that contact is approached. The extended-real upper-contact argmax belongs to the separate uniqueness declaration in the atlas. The fixed-threshold result reviewed in coverage 22 is for `mu+xi`. The new converse applies to the `xi` hold, with threshold and scale both free. [Written proof](2026-11-27-lsheld-atlas-math-report.md#gpd-held-xi) · [Coverage review](2026-11-28-atlas-coverage22-report.md)
- The Feller–Pareto written proof treats strictly positive excesses. Its use of o-minimality concerns the full finite parameter domain. A compact superlevel argument applies only with a strict height buffer above the greatest escaping height. A proof at each such cutoff would still leave possible accumulation at the face height and the equality case to account for. [Written proof](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min)
- GED uses the fitted domain `p ≥ 1` and positive held standard deviation. The generic statement places Lebesgue measure on the occupied levels through `AE11Occupied.counts`, so zero-count coordinates contribute no observations or variables. Strict containment is compared to the finite log height of the centered uniform. Strict exclusion gives log likelihood tending to minus infinity. The previous result supplies the comparison at exact contact. The witness radius is the exact binary fraction specified in the written proof. [Written proof](2026-11-27-uniq-skew2-math-report.md#ged-held-meansd) · [Witness construction](2026-11-25-ged-math-report.md#separated-and-tied-maximizers)

## GPD

### `UnivariateML.MC3GPD.held_shape_failure`

For any nonempty sample and any selected minimum and maximum indices, the theorem gives feasible constant-sample and negative-exponent collapse paths. At exponent zero it identifies the joint least upper bound, proves its strict nonattainment, and gives the limit at the sample minimum. Below shape minus one, the scale approaches the critical positive scale through the interior at every fixed threshold strictly below the minimum. The upper endpoint tends to the sample maximum and the log likelihood diverges. The final equivalence exhausts finite nonattainment. The extrema assumptions identify existing sample indices and impose no restriction on ties or sample values. [Lean module](../../lean/UnivariateML/Family/MC3GPD.lean)

```lean
theorem held_shape_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {i j : Fin n}
    (hi : ∀ k, x i ≤ x k) (hj : ∀ k, x k ≤ x j) (ξ : ℝ) :
    let y := fun k ↦ x k - x i
    let D := {z : ℝ × ℝ | z.2 ∈ scaleDomain (fun k ↦ x k - z.1) ξ}
    let L := fun z : ℝ × ℝ ↦ logLik (fun k ↦ x k - z.1) z.2 ξ
    let A := collapseExponent y ξ
    let H := ∑ k, if y k = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y k)
    ((∀ k, x k = x i) → (∀ s > 0, (x i, s) ∈ D) ∧
      Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) atTop) ∧
    (0 < ξ → A < 0 → (∀ s > 0, (x i, s) ∈ D) ∧
      Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) atTop) ∧
    (x i < x j → 0 < ξ → A = 0 → IsLUB (L '' D) H ∧
      (∀ z ∈ D, L z < H) ∧ Tendsto (fun s ↦ L (x i, s)) (𝓝[>] 0) (𝓝 H)) ∧
    (ξ < -1 → ∀ m < x i,
      let s := fun t : ℝ ↦ -ξ * (x j - m) + exp (-t)
      (∀ t, (m, s t) ∈ D) ∧ Tendsto s atTop (𝓝 (-ξ * (x j - m))) ∧
      Tendsto (fun t ↦ m - s t / ξ) atTop (𝓝 (x j)) ∧
      Tendsto (fun t ↦ L (m, s t)) atTop atTop) ∧
    ((¬ ∃ z ∈ D, IsMaxOn L D z) ↔
      ξ < -1 ∨ x i = x j ∨ (0 < ξ ∧ A ≤ 0))
```

## Feller–Pareto

### `UnivariateML.MC3FellerPareto.min_stationary_heights`

Constant positive excesses have unbounded mean log likelihood. For nonconstant excesses the greatest escaping height exists and finite attainment is equivalent to a stationary value reaching that height. At every strictly higher closed cutoff, the set of stationary heights is compact. The proof checks analyticity of the joint objective in all four finite coordinates, continuity of its Fréchet derivative, relative closedness of the stationary set on the compact cutoff, and the physical likelihood’s sample Jacobian shift. [Lean module](../../lean/UnivariateML/Family/MC3FellerPareto.lean)

```lean
theorem min_stationary_heights {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let y := logExcess x threshold
    let F := physicalObjective x threshold
    let J := jacobian x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) → ∃ B, GB4Criterion.GreatestFaceHeight y (B + J) ∧
      ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
        ∃ z ∈ Domain, fderiv ℝ F z = 0 ∧ B ≤ F z) ∧
      ∀ c > B, IsCompact (F '' {z ∈ Domain | fderiv ℝ F z = 0 ∧ c ≤ F z}))
```

**Open · finiteness.** The attempted compact argument reduces the strict-cutoff question to local isolation of critical values of a multivariable real-analytic function. A local gradient inequality or a finite analytic stratification with piecewise differentiable paths on the critical set would give that step. The Mathlib tools inspected provide the analytic derivative and the one-dimensional isolated-zeros argument used in `GG4FiniteZeros`. The mode and concentration optima leave the two free coordinates `(a,r)`. Separate conditional uniqueness of power and scale leaves the two beta shapes. Neither profiling order establishes a scalar analytic score covering every joint stationary point, and at a degenerate joint stationary point no checked implicit chart reduces the two remaining scores to one. Even a local finiteness theorem on compact cutoffs would need a boundary argument for a sequence of distinct heights decreasing to the greatest face height. The written global o-minimal argument supplies that stronger finiteness result mathematically. Its definability and component machinery are outside the checked declarations here.

## GED

### `UnivariateML.MC3GED.held_mean_sd`

Equality of the two spatial scores at unequal positive radii identifies the finite shape. With at least two occupied levels the existing almost-everywhere theorem applies directly to the compressed counts. All-zero residuals have the single winner at shape one by strict monotonicity of the log Gamma ratio in reciprocal shape. For data strictly within the uniform support, a quadratic lower bound on the peak gain beats the exponentially decaying residual penalties. When an observation lies strictly outside the limiting interval, the terminal log likelihood tends to minus infinity. [Lean module](../../lean/UnivariateML/Family/MC3GED.lean)

```lean
theorem held_mean_sd {n k : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (w : Fin k → ℕ)
    (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let L := fun p ↦ Ged.logLik p x (m, s)
    let r := sqrt 3 * s
    let v := AE11Occupied.counts w
    let D := Ici (1 : ℝ)
    let score := fun p z ↦ -(p * (|z-m| / (s / Ged.sdFactor p)) ^ p) / (z-m)
    (∀ p q : ℝ, p ∈ D → q ∈ D → ∀ u z, u ≠ m → z ≠ m → |u-m| ≠ |z-m| →
      score p u = score q u → score p z = score q z → p = q) ∧
    (2 ≤ Fintype.card (AE11Occupied.Occupied w) →
      ∀ᵐ y : Fin (Fintype.card (AE11Occupied.Occupied w)) → ℝ ∂volume,
        ∀ p q : ℝ, p ∈ D → q ∈ D →
          IsMaxOn (fun a ↦ Ged.logLik a (AE5Lomax.expanded v y) (m,s)) D p →
          IsMaxOn (fun a ↦ Ged.logLik a (AE5Lomax.expanded v y) (m,s)) D q → p = q) ∧
    ((∀ i, x i = m) → {p ∈ D | IsMaxOn L D p} = {1}) ∧
    ((∀ i, |x i-m| < r) → ∃ p ∈ D, -(n : ℝ) * log (2*r) < L p) ∧
    ((∃ i, r < |x i-m|) → Tendsto L atTop atBot)
```

### `UnivariateML.MC3GED.separated_cell_bound`

For the exact sample with eight zeros and symmetric counts 23 and 12 at the two nonzero radii, the log-likelihood upper bound on a shape cell uses the peak at its lower shape, the penalties at its upper shape, and the least possible inner radius. The penalty monotonicity uses the ordering of convex log Gamma secant slopes and the fact that both radii lie within the uniform half-width. [Lean module](../../lean/UnivariateML/Family/MC3GED.lean)

```lean
theorem separated_cell_bound {a₀ a u p v : ℝ} (ha₀ : 0 ≤ a₀) (ha : a₀ ≤ a)
    (ha' : a ≤ sqrt 3) (hu : 0 < u) (hup : u ≤ p) (hpv : p ≤ v) :
    let L := fun a p ↦ Ged.logLik p (separatedSample a) (0,1)
    let C := fun p ↦ Ged.logLik p (fun _ : Fin 78 ↦ 0) (0,1)
    L a p ≤ L a₀ v + C u - C v
```

### `UnivariateML.MC3GED.separated_gaussian_below_uniform`

The entire radius band has a checked strict exclusion at shape two. Gamma recurrence gives the exact Gaussian penalty and peak. A four-term rational logarithm enclosure from `W1Bounds` supplies the upper peak bound. [Lean module](../../lean/UnivariateML/Family/MC3GED.lean)

```lean
theorem separated_gaussian_below_uniform {a : ℝ}
    (ha : a ∈ Icc (329 / 1000 : ℝ) (331 / 1000)) :
    Ged.logLik 2 (separatedSample a) (0,1) < -(78 : ℝ) * log (2 * sqrt 3)
```

### `UnivariateML.MC3GED.separated_crossing_of_comparisons`

The interval maxima are attained and continuous in the inner radius. Analytic derivative bounds imply that the difference of the high-shape and low-shape envelopes is strictly increasing. Given the three stated comparisons, the intermediate value theorem yields exactly one radius with global maximizers in both open shape intervals. The theorem uses the exact 78-observation sample at held mean zero and standard deviation one. [Lean module](../../lean/UnivariateML/Family/MC3GED.lean)

```lean
theorem separated_crossing_of_comparisons :
    let L := fun a p ↦ Ged.logLik p (separatedSample a) (0,1)
    (∀ q ∈ Icc (8 : ℝ) 100, L (329 / 1000) q < L (329 / 1000) (111/100)) →
    (∀ p ∈ Icc (1 : ℝ) 2, L (331 / 1000) p < L (331 / 1000) (127/5)) →
    (∀ a ∈ Icc (329 / 1000 : ℝ) (331 / 1000), ∀ p ∈ Ici (1 : ℝ),
      p ∉ Ioo (1 : ℝ) 2 ∪ Ioo (8 : ℝ) 100 → L a p < L a (127/5)) →
    ∃! a, a ∈ Ioo (329 / 1000 : ℝ) (331 / 1000) ∧ ∃ p ∈ Ioo (1 : ℝ) 2,
      ∃ q ∈ Ioo (8 : ℝ) 100,
        IsMaxOn (L a) (Ici 1) p ∧ IsMaxOn (L a) (Ici 1) q
```

### `UnivariateML.MC3GammaBounds.logGamma_interval`

A convexity enclosure for the logarithmic Gamma sequence and exact Gamma recurrence enclose Gamma at shifted rational arguments through finite logarithm sums. Increasing the truncation index reduces the explicit enclosure width. The logarithms can use the rational bounds in `W1Bounds`. [Lean module](../../lean/UnivariateML/Generic/MC3GammaBounds.lean)

```lean
theorem logGamma_interval {x : ℝ} (hx : 0 < x) (hx₁ : x ≤ 1) {N : ℕ}
    (hN : 0 < N) (j : ℕ) :
    let L := BohrMollerup.logGammaSeq x N + ∑ k ∈ Finset.range j, log (x + k)
    let E := x * log ((N : ℝ) + 1) - x * log (N : ℝ)
    log (Gamma (x + j)) ∈ Icc L (L + E)
```

**Open · interval comparisons.** The remaining hypotheses are the strict lower-radius comparison of the shape-1.11 value against all of `[8,100]`, the strict upper-radius comparison of the shape-25.4 value against all of `[1,2]`, and the strict exclusion of shape one, `[2,8]`, and `[100,∞)` against shape 25.4 throughout the radius band. The checked cell theorem transfers endpoint enclosures to intervals, and the checked derivative separation discharges uniqueness of a crossing once the comparisons hold. The Gaussian check closes the shape-two comparison to the uniform height only. For the full certificate the numerical endpoint enclosure tables still need a Lean proof, including the bound of the peak at 100 against the shape-25.4 witness for the tail. The written checker uses a recurrence shift to at least 16 and a signed Stirling remainder. The available convexity enclosure has width bounded by `x/N` before the logarithm enclosure errors. It gives a different exact route, with potentially large truncation indices, and no evaluated cell cover here. The existing interval checker supplies the written evidence for those signs. [Interval checker](2026-11-25-ged-math-data/cover.py)

## Verification and effort

- The individual modules were checked on the workstation with the requested single-slot Lean command. The final `lake build`, with temporary imports of all four new modules, exited zero with **9,154 jobs**. The prerequisite checkout build completed with 9,146 jobs. The final build replayed existing repository warnings.
- The root import file was restored, and `git diff --exit-code dev/lean/UnivariateML.lean` passed. The first build wrapper had used the read-only zsh variable `status` after Lake exited. The final run used a working exit trap and returned Lake’s successful exit code.
- `python3 dev/tools/existence_atlas.py --check` exited zero on the workstation. The six public family declarations are listed with empty coverage in the [atlas map fragment](../existence-atlas/lean-map.d/lean-misc3.csv). The generic Gamma lemma has no map row.
- Approximate active effort was 12 minutes for GPD, 4 minutes for Feller–Pareto, and 13 minutes for GED and its enclosure lemma. The shared slot queue and prerequisite repository build added about 65 minutes before the first individual check.
