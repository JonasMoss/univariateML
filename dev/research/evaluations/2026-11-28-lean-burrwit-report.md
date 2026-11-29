# Replicated Burr non-uniqueness and its transports

TASK-573 · `codex/lean-burrwit`

Lean proves the replicated all-free Burr witness at the least crossing, including the strict comparisons with both faces and all six transports. It also proves the full held-power Burr claim, including the two named ties and exactly two winners in the four-level example. Six atlas rows are proved at their stated scope. Both Feller–Pareto rows have a checked tie, conditional power-and-scale uniqueness and almost-everywhere uniqueness. Their stationary-component finiteness clauses are open.

## Atlas results and proof effort

| Atlas row | Joined theorem | Work checked | Open clause |
|---|---|---|---|
| Burr, all free | `BW1Joined.burr_all_free` | Weighted eight-entry likelihood, compact attainment and continuity of both band heights, least crossing, nine left-endpoint dual cells, right-endpoint feasible point, two tail exclusions, separator, both faces and the physical scale chart. | |
| Burr, shape2 | `BW1HeldExact.burr_held_shape2` | Four-level Lomax log-rate chart, both exact endpoint orders, 117 compact rectangles, both tails, monotonic band-height difference, one stationary rate per winning band at the tie, and the existing unit-power and count-stratum results. | |
| Inverse Burr, all free | `BW1Joined.invburr_all_free` | Reciprocal data and scale change with the weighted, data-only log Jacobian. The exact source crossing and its shape separation pass through the winner equivalence. | |
| Pareto IV, min | `BW1Joined.pareto4_held_min` | Translation by the held threshold. At minimum zero its strict-support likelihood uses the same lower-unit chart and the same exact crossing sample. | |
| Feller–Pareto, min+shape1 | `BW1Joined.fpareto_held_min_shape1` | Translation, the reciprocal unit-upper witness at threshold zero, the parameter-order change in the count-stratum result, and conditional power-and-scale uniqueness for every positive free lower shape. | Finiteness of stationary components for arbitrary positive held upper shape. |
| Feller–Pareto, min+shape3 | `BW1Joined.fpareto_held_min_shape3` | Translation, the unit-lower witness at threshold zero, and conditional power-and-scale uniqueness for every positive free upper shape. | Finiteness of stationary components for arbitrary positive held lower shape. |
| GB2, shape1 | `BW1Joined.gb2_held_shape1` | Swap the beta shapes, reciprocate data and scale, and add the data-only log Jacobian. The chart records the free beta shape first in the witness and in the almost-everywhere result. | |
| GB2, shape3 | `BW1Joined.gb2_held_shape3` | The unit lower shape gives the elementary Burr normalization. The physical chart carries the exact two separated winners and retains the existing almost-everywhere result. | |

The count statements quantify over the observed coordinates with positive multiplicities. This is the atlas convention of dropping zero-count coordinates before measuring the observed levels. The number-of-levels antecedents give the stated two- and four-level scopes, including samples with repeated entries. The held-power theorem also handles the empty observed-coordinate vector in its proof. For translated families the support in the winner predicate is strict positivity of all observed excesses. The Feller–Pareto conditional theorem addresses nonconstant samples on this support. [Atlas](../existence-atlas/atlas.csv) · [ae14 handoff](2026-11-28-lean-ae14-report.md)

## Replicated witness

The exact logs have eight entries with counts `1, N, N, N, N, N, N, N` and `N = 2^90`. The outlier is first. The bulk order is `0, 0.23826u, 7u/15, 8u/15, 8u/15, 1, 1`. The mean likelihood uses these counts in a finite sum. The two regional heights are attained and continuous on the full deformation interval. Their shape bands are `[1/(7N), 1/8]` and `[1/8, 2^24]`. The theorem identifies the least equality in `(0,1)`, proves that both winners are global, and places their shapes in `(1/(7N), 2^-20)` and `(1/8, 2^24)`. [Written Burr construction](2026-11-25-burr2-math-report.md#two-finite-global-maximizers-above-both-faces) · [Checked witness](../../lean/UnivariateML/Family/BW1Faces.lean)

The lower witness uses shape `2^-40`, power `1/(2^-40 D)` for bulk mean log `D`, and intercept 26. It gives the written uniform margin of `10^-8` below the bulk Pareto value. The fixed intercept changes the feasible witness used in the proof. The sample and the definition of the least crossing follow the written construction. In the upper comparisons, a neutral dual weight for the outlier preserves the normalized mean constraint. That gives a full-sample dual comparison directly. The bulk left-endpoint cover has nine dyadic intervals from `1/8` to 64. Exact logarithm bounds give endpoint upper bounds of `1/10`, and the chord allowance gives `11/60` over each interval. The opposite endpoint uses the written feasible trial `(1, 4.932, -2.624)`. [Weighted likelihood and comparison lemmas](../../lean/UnivariateML/Family/BW1Burr.lean) · [Nine dual cells](../../lean/UnivariateML/Family/BW1LeftCover.lean)

The upper-tail and Weibull comparisons use one normalized seven-entry rational dual vector. Its decay ratio is minimized at the right endpoint. The full Weibull face is at least `2 × 10^-6` below the bulk Pareto height. The simple Pareto bound places the full Pareto face at least `1/4` below that same bulk reference. The weighted small-shape argument excludes all positive shapes at or below `1/(7N)`. The separator and large-shape comparisons are uniform in the deformation. These bounds discharge all premises of `crossing_of_comparisons`. [Face and tail comparisons](../../lean/UnivariateML/Family/BW1Faces.lean)

## Four-level held-power witness

The held-power sample is `exp(vᵢ/c)` with log powered observations `v = (0, 5.1, r, 8)`. The two endpoint orders on `[5.99, 6.02]` are certified by entropy supporting lines for the losing bands and finite feasible points in the winning bands. A strict derivative comparison between any pair of fixed rates in opposite bands gives strict increase of the band-height difference. The same lower trial beats the optimized Weibull value by more than one quarter per observation throughout the deformation interval. [Written held-power construction](2026-11-25-burr-math-report.md#held-power-has-an-exact-global-tie) · [Endpoint orders](../../lean/UnivariateML/Family/BW1HeldEndpoints.lean) · [Uniform bounds](../../lean/UnivariateML/Family/BW1HeldCells.lean)

The checked compact cover uses two deformation slabs and 117 rectangles over the three closed log-rate intervals outside the band interiors. Each rectangle has one affine entropy lower bound for the softplus mean and an affine lower bound for a feasible trial. Four strict corner comparisons imply the interior comparison by concavity of the logarithm. The proof joins adjacent cells in Lean and excludes the two exterior tails analytically. The source checker examined 15,318 cells, including subdivisions. The final Lean proof uses the exact rational decimal endpoints of the written bands. [Rectangle soundness](../../lean/UnivariateML/Family/BW1HeldRect.lean) · [117 checked rectangles](../../lean/UnivariateML/Family/BW1HeldCover.lean)

The ratio score is strictly decreasing on each reported band, as certified with one interval box per band. Every global profile winner has zero score. Every physical winner projects to a global log-rate winner and has the uniquely fitted conditional shape at that rate. Together these results prove the equality of the entire physical maximizing set with the displayed two-element set. The existing three-level Lomax tie at unit power and the count-stratum conclusions are joined with this exact witness. [Band score bounds](../../lean/UnivariateML/Family/BW1HeldCurvature.lean) · [Exact maximizing set and joined claim](../../lean/UnivariateML/Family/BW1HeldExact.lean)

## Transports and open entries

The physical scale in the Burr chart is `exp(-b/c)`. The weighted total likelihood is the weighted log-data likelihood times the sample size, with its data-only log Jacobian subtracted. Reciprocal transport inverts scale and adds the weighted sum of `2 log xᵢ`. Translation by the held minimum preserves the total weighted likelihood and transports the strict-support domain. These identities give the witnesses in the unit-shape GB2 charts, inverse Burr and the two positive-excess families. The numerical witnesses and the transported statements match the written witness scopes. [Written transport statements](2026-11-27-uniq-shape-math-report.md#burr-held-all-free) · [Transport identities](../../lean/UnivariateML/Family/BW1Transfers.lean) · [Joined statements](../../lean/UnivariateML/Family/BW1Joined.lean)

**Open for Feller–Pareto min+shape1 and min+shape3.** On each nonconstant positive-excess sample, the stationary set of the three free physical parameters, with the held minimum and beta shape fixed, must have finitely many connected components over the entire strict-support parameter domain. The written argument uses definability of the positive Gamma function, definability of the reduced score, and finiteness of connected components of definable sets. The existing Lean conditional fit gives the unique nuisance point at each free shape. I traced the remaining argument through the Feller–Pareto and GB2 modules and the local Mathlib sources. The o-minimal Gamma definability and finite-component results used by the written proof were unavailable there. A Lean proof of the global stationary cover still requires a bound on the number of components across the full parameter domain. Every witness inequality is settled. [Written stationary-component proof](2026-11-27-lsheld-atlas-math-report.md#fpareto-held-min)

## Verification

- Final workstation `lake build` succeeded with temporary imports of all new modules, **9,176 jobs**. The cold baseline build succeeded with 9,146 jobs. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- Direct `lake env lean` checks of the final held-power reduction, the band score checks and the exact maximizing set passed. The integrated build checked the remaining source modules. The final full rectangle replay took 225 seconds in the integrated check that rebuilt the cover.
- `#print axioms` on both joined Burr results, the replicated crossing and the six joined transports reported only `propext`, `Classical.choice` and `Quot.sound`.
- `python3 dev/tools/existence_atlas.py --check` passed. The job adds 50 public family theorem rows with empty `coverage`. [Lean map](../existence-atlas/lean-map.d/lean-burrwit.csv)
- Rational cover inputs and replay logs are in `build/scratch/`. The exact proof terms and all bounds required for the Lean build are in the new modules.

## Predicates used in the joined statements

`UniqueOnCounts` means that any two attained winners coincide almost everywhere for every observed count vector on the stated four-level regime. `ReplicatedTie` retains the least crossing, the comparison with both source faces, and the two disjoint first-shape ranges. `ConditionalUnique` is the Feller–Pareto power-and-scale optimizer at two fixed shapes. `HeldPowerUniqueness` states the held-power almost-everywhere and two-level conclusions on the observed count vectors.

```lean
def UniqueOnCounts (m : ℝ) (param : Params → AE3GB2.Parameters) : Prop :=
  ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ (Finset.univ.image x).card →
      ∀ p q, UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x p →
        UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w) x q → p = q
```

```lean
def ReplicatedTie (param : Params → AE3GB2.Parameters) (transform : ℝ → ℝ) : Prop :=
  ∃ u ∈ Ioo (0 : ℝ) 1, IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
    faceHeight u < leftHeight u ∧
    ∃ p q : Params, p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param counts)
        (fun i ↦ transform (sample u i)) p ∧
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param counts)
        (fun i ↦ transform (sample u i)) q
```

```lean
def ConditionalUnique (m l u : ℝ) : Prop :=
  ∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, m < x i) → (∃ i j, x i ≠ x j) →
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun p : ℝ × ℝ ↦ ShapeFacesFellerPareto.logLikelihood x m p.1 p.2 (l,u)
    ∃! p, p ∈ D ∧ IsMaxOn L D p
```

```lean
def HeldPowerUniqueness (c : ℝ) : Prop :=
  ∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
    let S := Lomax.domain
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ) ↦
      Transfer.Burr.logLik (AE5Lomax.expanded w x) c p.1 p.2
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (∃ p ∈ S, IsMaxOn (L x) S p) → ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
    (∀ x, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      (∃ a b : ℝ, ∀ i, x i = a ∨ x i = b) →
      (∃ p ∈ S, IsMaxOn (L x) S p) → ∃! p, p ∈ S ∧ IsMaxOn (L x) S p)
```

## Public family theorems

### `UnivariateML.BW1Bulk.lower_shape_upper`

The whole lower band is bounded by the bulk Pareto height plus the rational allowance for the outlier.

Target regime `burr / all free`.

```lean
theorem lower_shape_upper {u k c b : ℝ} (hu : 0 ≤ u)
    (hk₀ : 0 < k) (hk₁ : k ≤ 1/8) (hc : 0 < c) :
    BW1Burr.objective u (k,c,b) ≤
      BurrFree.paretoValue (bulk u) + 1/100000000
```

### `UnivariateML.BW1Bulk.separator_upper`

One explicit dual vector gives a uniform strict separator bound for the full weighted sample.

Target regime `burr / all free`.

```lean
theorem separator_upper {u k c b : ℝ} (hu : 0 ≤ u)
    (hk : k ∈ Icc ((2 : ℝ)^20)⁻¹ (1/8)) (hc : 0 < c) :
    BW1Burr.objective u (k,c,b) <
      BurrFree.paretoValue (bulk u) - (1/1000000)
```

### `UnivariateML.BW1Burr.objective_sum`

Summing a log-scale kernel with exact replication counts is equivalent to multiplying its weighted mean by the sample size.

Target regime `burr / all free`.

```lean
theorem objective_sum (u k c b : ℝ) :
    (7 * (replication : ℝ) + 1) * objective u (k,c,b) =
      ∑ i, (counts i : ℝ) * (log k + log c + (c*logs u i+b) -
        (1+k)*sp (c*logs u i+b))
```

### `UnivariateML.BW1Burr.small_shape_loses`

Every first shape at or below the report's lower cutoff loses to the optimized Pareto height. This is a weighted comparison on eight entries.

Target regime `burr / all free`.

```lean
theorem small_shape_loses {u k c b : ℝ} (hu : 0 ≤ u) (hk : 0 < k) (hc : 0 < c)
    (hcut : k ≤ (7 * (replication : ℝ))⁻¹) :
    objective u (k, c, b) < paretoHeight u
```

### `UnivariateML.BW1Burr.bulk_dual_uniform`

On the first-shape interval up to 64, the dual bound for the full sample exceeds the corresponding bulk dual bound by at most (10^{-8}).

Target regime `burr / all free`.

```lean
theorem bulk_dual_uniform {u k c b : ℝ} (hk : 0 < k) (hK : k ≤ 64) (hc : 0 < c)
    (w : Fin 7 → ℝ) (hw : ∀ i, w i ∈ Icc (0 : ℝ) 1)
    (hm : BurrHeld.avg w = 1/(1+k))
    {A : ℝ} (hA : A = BurrHeld.avg (fun i ↦ ((1+k)*w i-1)*bulk u i)) (hA₀ : 0 < A) :
    objective u (k,c,b) ≤ log (k/A) - 1 -
      (1+k)*BurrHeld.avg (fun i ↦ binEntropy (w i)) + 1/100000000
```

### `UnivariateML.BW1Burr.bulk_exponential_dual`

Positive normalized exponential dual weights give a common upper bound for the Weibull face and the large-shape tail. The outlier extends the weights with value one, preserving their exact mean.

Target regime `burr / all free`.

```lean
theorem bulk_exponential_dual {u : ℝ} (v : Fin 7 → ℝ)
    (hv : ∀ i, 0 < v i) (hV : ∀ i, v i ≤ 7) (hm : BurrHeld.avg v = 1)
    {A : ℝ} (hA : A = BurrHeld.avg (fun i ↦ (v i - 1) * bulk u i)) (hA₀ : 0 < A) :
    let U := -log A - 2 + BurrHeld.avg (fun i ↦ v i * log (v i)) + 2/10000000000
    (∀ c > 0, ∀ b, weibullObjective u c b ≤ U) ∧
    (∀ k ≥ 64, ∀ c > 0, ∀ b, objective u (k,c,b) ≤ U + 7/(1+k))
```

### `UnivariateML.BW1Burr.dyadic_chord`

Interpolation between first shapes (l) and (2l) increases their common endpoint upper bound by at most (1/12).

Target regime `burr / all free`.

```lean
theorem dyadic_chord {u l k c b U : ℝ} (hl : 0 < l) (hk : k ∈ Icc l (2*l))
    (h₁ : objective u (l,c,b) ≤ U) (h₂ : objective u (2*l,c,b) ≤ U)
    (hlog : log (3/2 : ℝ) ≤ 5/12) :
    objective u (k,c,b) ≤ U + 1/12
```

### `UnivariateML.BW1Burr.lower_witness`

The lower band has a uniformly competitive feasible point. Using intercept 26 gives the same stated margin as the source witness, with elementary rational enclosures for the losses.

Target regime `burr / all free`.

```lean
theorem lower_witness {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    ∃ p ∈ band cutoff ((2 : ℝ)^20)⁻¹,
      BurrFree.paretoValue (bulk u) - 1/100000000 < objective u p
```

### `UnivariateML.BW1Burr.pareto_face_below_bulk`

The added outlier lowers the optimized Pareto face by at least one quarter below the bulk Pareto height.

Target regime `burr / all free`.

```lean
theorem pareto_face_below_bulk {u : ℝ} (hu : u ∈ Icc (0 : ℝ) 1) :
    paretoHeight u ≤ BurrFree.paretoValue (bulk u) - 1/4
```

### `UnivariateML.BW1Burr.right_witness_of_cells`

At the reported right-endpoint parameters, upper bounds on the six distinct softplus evaluations suffice for the strict bulk comparison.

Target regime `burr / all free`.

```lean
theorem right_witness_of_cells
    (hc : 1595742/1000000 ≤ log (4932/1000 : ℝ))
    (hd : -(618415/1000000) ≤ log (565739/1050000 : ℝ))
    (h₀ : sp (-7556/1000) ≤ 525/1000000)
    (h₁ : sp (-2624/1000) ≤ 70007/1000000)
    (h₂ : sp (-144890168/100000000) ≤ 210935/1000000)
    (h₃ : sp (-3224/10000) ≤ 544887/1000000)
    (h₄ : sp (64/10000) ≤ 696355/1000000)
    (h₅ : sp (2308/1000) ≤ 2402822/1000000) :
    BurrFree.paretoValue (bulk 1) + 3/1000 <
      objective 1 (1,4932/1000,-2624/1000)
```

### `UnivariateML.BW1Burr.band_profile`

Every fixed positive compact band has attained continuous regional heights throughout the exact Burr sample deformation.

Target regime `burr / all free`.

```lean
theorem band_profile {a d : ℝ} (ha : 0 < a) (had : a ≤ d) :
    (ContinuousOn (fun u ↦ sSup (objective u '' band a d)) (Icc 0 1)) ∧
    (∀ u ∈ Icc (0 : ℝ) 1, ∃ p ∈ band a d, objective u p = sSup (objective u '' band a d) ∧
      IsMaxOn (objective u) (band a d) p)
```

### `UnivariateML.BW1Burr.crossing_of_comparisons`

Deviations: the numerical premises here are the remaining certificate obligations. The small-shape tail is discharged independently using the exact replication count. With these premises the output is the least crossing on the full reported first-shape bands.

Target regime `burr / all free`.

```lean
theorem crossing_of_comparisons
    (hzero : rightHeight 0 < leftHeight 0)
    (hone : leftHeight 1 < rightHeight 1)
    (hfaces : ∀ u ∈ Icc (0 : ℝ) 1, faceHeight u < leftHeight u)
    (hsep : ∀ u ∈ Icc (0 : ℝ) 1, ∀ p ∈ BurrFree.domain,
      p.1 ∈ Icc ((2 : ℝ)^20)⁻¹ separator → objective u p < leftHeight u)
    (htail : ∀ u ∈ Icc (0 : ℝ) 1, ∀ p ∈ BurrFree.domain,
      cap ≤ p.1 → objective u p < leftHeight u) :
    ∃ u ∈ Ioo (0 : ℝ) 1,
      IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
      ∃ p ∈ BurrFree.domain, ∃ q ∈ BurrFree.domain,
        p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
        IsMaxOn (objective u) BurrFree.domain p ∧
        IsMaxOn (objective u) BurrFree.domain q ∧ faceHeight u < objective u p
```

### `UnivariateML.BW1Faces.replicated_crossing`

On the reported replicated deformation there is a least crossing of the actual regional heights. At that sample both separated finite winners strictly exceed the optimized Pareto and Weibull faces.

Target regime `burr / all free`.

```lean
theorem replicated_crossing :
    ∃ u ∈ Ioo (0 : ℝ) 1,
      IsLeast {v ∈ Icc (0 : ℝ) 1 | leftHeight v = rightHeight v} u ∧
      ∃ p ∈ BurrFree.domain, ∃ q ∈ BurrFree.domain,
        p.1 ∈ Ioo cutoff ((2 : ℝ)^20)⁻¹ ∧ q.1 ∈ Ioo separator cap ∧
        IsMaxOn (objective u) BurrFree.domain p ∧
        IsMaxOn (objective u) BurrFree.domain q ∧ faceHeight u < objective u p
```

### `UnivariateML.BW1HeldCells.uniform_witness`

Throughout the reported crossing interval the same finite log rate beats the optimized Weibull by more than one quarter per observation.

Target regime `burr / shape2`.

```lean
theorem uniform_witness :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100)
```

### `UnivariateML.BW1HeldCells.height_difference_strict`

The upper-minus-lower band height is strictly increasing on the whole deformation interval. Its zero is unique if it exists.

Target regime `burr / shape2`.

```lean
theorem height_difference_strict :
    StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100))
```

### `UnivariateML.BW1HeldCover.compact_loses`

Every point in the compact complement of the two reported bands strictly loses to one of the two fixed feasible trial rates.

Target regime `burr / shape2`.

```lean
theorem compact_loses {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100))
    (ht : t ∈ Icc (-16 : ℝ) 16) (hout : t ∉ leftBand ∪ rightBand) :
    ∃ w ∈ leftBand ∪ rightBand, profile r t < profile r w
```

### `UnivariateML.BW1HeldCurvature.left_root_unique`

Throughout the deformation, the lower log-rate band contains at most one stationary point of the profiled held-power likelihood.

Target regime `burr / shape2`.

```lean
theorem left_root_unique {r : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) :
    ∀ t ∈ leftBand, ∀ u ∈ leftBand, score r t = 0 → score r u = 0 → t = u
```

### `UnivariateML.BW1HeldCurvature.right_root_unique`

Throughout the deformation, the upper log-rate band contains at most one stationary point of the profiled held-power likelihood.

Target regime `burr / shape2`.

```lean
theorem right_root_unique {r : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) :
    ∀ t ∈ rightBand, ∀ u ∈ rightBand, score r t = 0 → score r u = 0 → t = u
```

### `UnivariateML.BW1HeldEndpoints.left_order`

At the left endpoint, a feasible rate in the lower band beats the whole opposite band. The upper bound uses one affine softplus support and a chord of the logarithm.

Target regime `burr / shape2`.

```lean
theorem left_order : bandHeight rightBand (599/100) < bandHeight leftBand (599/100)
```

### `UnivariateML.BW1HeldEndpoints.right_order`

At the right endpoint, a feasible rate in the upper band beats the whole opposite band. The upper bound uses one affine softplus support and a chord of the logarithm.

Target regime `burr / shape2`.

```lean
theorem right_order : bandHeight leftBand (301/50) < bandHeight rightBand (301/50)
```

### `UnivariateML.BW1HeldExact.four_level_exact`

The exact powered four-level sample at the unique crossing has precisely two physical Burr maximizers and exceeds its Weibull face.

Target regime `burr / shape2`.

```lean
theorem four_level_exact {c : ℝ} (hc : 0 < c) :
    ∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        let x := sample c r
        let p := fit c r t
        let q := fit c r v
        let L := fun z : ℝ × ℝ ↦ Transfer.Burr.logLik x c z.1 z.2
        p ≠ q ∧ {z ∈ Lomax.domain | IsMaxOn L Lomax.domain z} = {p,q} ∧
        Transfer.Burr.bestWeibull x c < L p
```

### `UnivariateML.BW1HeldExact.burr_held_shape2`

Held-power Burr is unique almost everywhere on its nonconstant count strata and everywhere on attained two-level samples. The 21-point unit-power and the four-level exact samples both have precisely two winners.

Target regime `burr / shape2`.

```lean
theorem burr_held_shape2 {c : ℝ} (hc : 0 < c) :
    HeldPowerUniqueness c ∧
    (∃ a ∈ Ioo ((2 : ℝ)^512)⁻¹ ((2 : ℝ)^32)⁻¹,
      let x : Fin 21 → ℝ := fun i ↦ if i.val = 0 then a else if i.val ≤ 10 then 1 else 100
      let L := fun p : ℝ × ℝ ↦ Transfer.Burr.logLik x 1 p.1 p.2
      ∃ p q : ℝ × ℝ, p ≠ q ∧ {v ∈ Lomax.domain | IsMaxOn L Lomax.domain v} = {p,q}) ∧
    (∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        let x := sample c r
        let p := fit c r t
        let q := fit c r v
        let L := fun z : ℝ × ℝ ↦ Transfer.Burr.logLik x c z.1 z.2
        p ≠ q ∧ {z ∈ Lomax.domain | IsMaxOn L Lomax.domain z} = {p,q} ∧
        Transfer.Burr.bestWeibull x c < L p)
```

### `UnivariateML.BW1HeldPower.profile_score`

The log-rate derivative is the exact cell score divided by the positive softplus mean.

Target regime `burr / shape2`.

```lean
theorem profile_score (r t : ℝ) : HasDerivAt (profile r) (score r t / G r t) t
```

### `UnivariateML.BW1HeldPower.powered_sample`

Raising the four physical observations to the held power recovers the prescribed powered sample.

Target regime `burr / shape2`.

```lean
theorem powered_sample {c : ℝ} (hc : 0 < c) (r : ℝ) :
    Transfer.Burr.powered (sample c r) c = poweredData r
```

### `UnivariateML.BW1HeldPower.fit_rate`

The scale of the fitted chart point gives exactly its stated log rate.

Target regime `burr / shape2`.

```lean
theorem fit_rate {c : ℝ} (hc : 0 < c) (t : ℝ) :
    Transfer.Burr.rate c (exp (-t/c)) = exp t
```

### `UnivariateML.BW1HeldPower.lomax_gap`

The profile gap is the optimized Lomax gap per observation.

Target regime `burr / shape2`.

```lean
theorem lomax_gap (r t : ℝ) :
    Lomax.logLik (poweredData r) (Lomax.shape (poweredData r) (exp t)) (exp t) -
      Lomax.bestExp (poweredData r) = 4 * profile r t
```

### `UnivariateML.BW1HeldPower.lift_profile`

A maximum of the stated log-rate profile gives a physical Burr maximum at every positive held power, with exactly the same face gap after multiplying by the sample size.

Target regime `burr / shape2`.

```lean
theorem lift_profile {c r t : ℝ} (hc : 0 < c)
    (hm : IsMaxOn (profile r) univ t) :
    let x := sample c r
    let p := fit c r t
    p ∈ Lomax.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ Transfer.Burr.logLik x c q.1 q.2) Lomax.domain p ∧
      Transfer.Burr.logLik x c p.1 p.2 - Transfer.Burr.bestWeibull x c =
        4 * profile r t
```

### `UnivariateML.BW1HeldPower.right_tail`

The right log-rate tail is strictly below the uniform witness threshold used in the written certificate.

Target regime `burr / shape2`.

```lean
theorem right_tail {r t : ℝ} (hr : r ∈ Icc (599/100 : ℝ) (602/100)) (ht : 16 ≤ t) :
    profile r t < 1/4
```

### `UnivariateML.BW1HeldPower.left_tail`

The left log-rate tail is below one thousandth. The bound uses a rational minorant for the softplus and the exact lower bound on `exp 1`.

Target regime `burr / shape2`.

```lean
theorem left_tail {r t : ℝ} (hr : r ≤ 8) (ht : t ≤ -16) :
    profile r t < 1/1000
```

### `UnivariateML.BW1HeldPower.G_pos`

The softplus mean is positive at every log rate and deformation value.

Target regime `burr / shape2`.

```lean
theorem G_pos (r t : ℝ) : 0 < G r t
```

### `UnivariateML.BW1HeldPower.profile_continuous`

The held-power profile is jointly continuous in deformation and log rate.

Target regime `burr / shape2`.

```lean
theorem profile_continuous : Continuous (Function.uncurry profile)
```

### `UnivariateML.BW1HeldPower.uniform_witness_of_cells`

The uniform held-power witness follows from four softplus upper bounds and elementary lower bounds on the exponential moment.

Target regime `burr / shape2`.

```lean
theorem uniform_witness_of_cells
    (h₀ : BurrHeld.softplus (-453/100) ≤ 11/1000)
    (h₁ : BurrHeld.softplus (57/100) ≤ 1019/1000)
    (h₂ : BurrHeld.softplus (149/100) ≤ 1694/1000)
    (h₃ : BurrHeld.softplus (347/100) ≤ 3501/1000)
    (hG : log (6225/4000 : ℝ) ≤ 443/1000)
    (h₄ : 164 ≤ exp (51/10))
    (h₅ : 398 ≤ exp (599/100))
    (h₆ : 2980 ≤ exp 8)
    (hA : 6785/1000 ≤ log (885 : ℝ)) :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100)
```

### `UnivariateML.BW1HeldPower.lower_band_mean_of_cells`

Uniform bound on the softplus mean over the entire lower log-rate band from its coordinatewise worst cases.

Target regime `burr / shape2`.

```lean
theorem lower_band_mean_of_cells
    (h₀ : BurrHeld.softplus (-450/100) ≤ 12/1000)
    (h₁ : BurrHeld.softplus (60/100) ≤ 104/100)
    (h₂ : BurrHeld.softplus (152/100) ≤ 172/100)
    (h₃ : BurrHeld.softplus (350/100) ≤ 354/100) :
    ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ leftBand, G r t ≤ 8/5
```

### `UnivariateML.BW1HeldPower.height_difference_increases`

Comparing fixed log rates in opposite bands proves strict increase of their regional height difference. The two premises are uniform scalar bounds over the lower band.

Target regime `burr / shape2`.

```lean
theorem height_difference_increases
    (hG : ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ leftBand, G r t ≤ 8/5)
    (he : 4 < exp (143/100 : ℝ)) :
    StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100))
```

### `UnivariateML.BW1HeldPower.profile_crossing_of_comparisons`

Opposite endpoint orders, strict height-difference monotonicity, and compact exclusion give the unique crossing and its two global log-rate winners.

Target regime `burr / shape2`.

```lean
theorem profile_crossing_of_comparisons
    (hleft : bandHeight rightBand (599/100) < bandHeight leftBand (599/100))
    (hright : bandHeight leftBand (602/100) < bandHeight rightBand (602/100))
    (hmono : StrictMonoOn (fun r ↦ bandHeight rightBand r - bandHeight leftBand r)
      (Icc (599/100 : ℝ) (602/100)))
    (hw : ∀ r ∈ Icc (599/100 : ℝ) (602/100), 1/4 < profile r (-453/100))
    (hexclude : ∀ r ∈ Icc (599/100 : ℝ) (602/100), ∀ t ∈ Icc (-16 : ℝ) 16,
      t ∉ leftBand ∪ rightBand → score r t ≠ 0 ∨ ∃ v, profile r t < profile r v) :
    ∃! r : ℝ, r ∈ Ioo (599/100 : ℝ) (602/100) ∧
      bandHeight leftBand r = bandHeight rightBand r ∧
      ∃ t ∈ leftBand, ∃ v ∈ rightBand,
        IsMaxOn (profile r) univ t ∧ IsMaxOn (profile r) univ v ∧ 1/4 < profile r t
```

### `UnivariateML.BW1HeldRect.affine_support`

The four entropy supports give one affine lower bound for the softplus mean over the whole rectangle.

Target regime `burr / shape2`.

```lean
theorem affine_support {a s rc tc v : ℝ} (p : Fin 4 → ℝ)
    (hp : ∀ i, p i ∈ Icc (0 : ℝ) 1) (hs : Lomax.avg p = s) (hv : p 2 / 4 = v)
    (ha : a ≤ Lomax.avg (fun i ↦ p i*(tc+logData rc i) + binEntropy (p i))) :
    ∀ r t, a+s*(t-tc)+v*(r-rc) ≤ G r t
```

### `UnivariateML.BW1HeldRect.trial_line`

An affine lower bound for the trial profile comes from the softplus chord in the deformation parameter and a supporting line to the negative logarithm.

Target regime `burr / shape2`.

```lean
theorem trial_line {r₀ r₁ t g₀ g₁ g T₀ T₁ : ℝ} (hr : r₀ < r₁) (hg : 0 < g)
    (h₀ : G r₀ t ≤ g₀) (h₁ : G r₁ t ≤ g₁)
    (hT₀ : T₀ ≤ t-log g+1-(1+1/g)*g₀) (hT₁ : T₁ ≤ t-log g+1-(1+1/g)*g₁) :
    ∀ r ∈ Icc r₀ r₁, mix ((r-r₀)/(r₁-r₀)) T₀ T₁ ≤ t-log (G r t)-G r t
```

### `UnivariateML.BW1HeldRect.rectangle_loses`

Strict corner comparisons certify the entire closed rectangle.

Target regime `burr / shape2`.

```lean
theorem rectangle_loses {r₀ r₁ t₀ t₁ rc tc a s v W T₀ T₁ : ℝ}
    (hr : r₀ < r₁) (ht : t₀ < t₁)
    (hG : ∀ r t, a+s*(t-tc)+v*(r-rc) ≤ G r t)
    (hW : ∀ r ∈ Icc r₀ r₁, mix ((r-r₀)/(r₁-r₀)) T₀ T₁ ≤ W-log (G r W)-G r W)
    (h₀₀ : let x := a+s*(t₀-tc)+v*(r₀-rc); 0 < x ∧ t₀-log x-x < T₀)
    (h₀₁ : let x := a+s*(t₁-tc)+v*(r₀-rc); 0 < x ∧ t₁-log x-x < T₀)
    (h₁₀ : let x := a+s*(t₀-tc)+v*(r₁-rc); 0 < x ∧ t₀-log x-x < T₁)
    (h₁₁ : let x := a+s*(t₁-tc)+v*(r₁-rc); 0 < x ∧ t₁-log x-x < T₁) :
    ∀ r ∈ Icc r₀ r₁, ∀ t ∈ Icc t₀ t₁, profile r t < profile r W
```

### `UnivariateML.BW1Joined.burr_all_free`

Burr XII is unique when attained almost everywhere on four-level count strata, and the exact replicated sample has separated global winners.

Target regime `burr / all free`.

```lean
theorem burr_all_free : UniqueOnCounts 0 lowerUnit ∧ ReplicatedTie lowerUnit id
```

### `UnivariateML.BW1Joined.invburr_all_free`

Inverse Burr is unique when attained almost everywhere on four-level count strata and has global ties on the reciprocal replicated sample.

Target regime `invburr / all free`.

```lean
theorem invburr_all_free : UniqueOnCounts 0 upperUnit ∧ ReplicatedTie upperUnit Inv.inv
```

### `UnivariateML.BW1Joined.pareto4_held_min`

With its minimum held, Pareto IV is unique when attained almost everywhere on four-level positive-excess strata. The tie uses minimum zero.

Target regime `pareto4 / min`.

```lean
theorem pareto4_held_min (m : ℝ) : UniqueOnCounts m lowerUnit ∧ ReplicatedTie lowerUnit id
```

### `UnivariateML.BW1Joined.gb2_held_shape1`

GB2 with held upper shape has almost-everywhere uniqueness and a reciprocal tie at unit upper shape.

Target regime `gb2 / shape1`.

```lean
theorem gb2_held_shape1 (u : ℝ) :
    UniqueOnCounts 0 (fun p ↦ (u,p.2.1,p.1,p.2.2)) ∧ ReplicatedTie upperUnit Inv.inv
```

### `UnivariateML.BW1Joined.gb2_held_shape3`

GB2 with held lower shape has almost-everywhere uniqueness and a replicated tie at unit lower shape.

Target regime `gb2 / shape3`.

```lean
theorem gb2_held_shape3 (l : ℝ) :
    UniqueOnCounts 0 (fun p ↦ (p.1,p.2.1,l,p.2.2)) ∧ ReplicatedTie lowerUnit id
```

### `UnivariateML.BW1Joined.fpareto_held_min_shape1`

Deviations: the stationary-component finiteness assertion is open. The conditional power and scale fit, a.e. uniqueness and the exact replicated tie at minimum zero and unit upper shape are included.

Target regime `fpareto / min+shape1`.

```lean
theorem fpareto_held_min_shape1 (m u : ℝ) (hu : 0 < u) :
    (∀ l > 0, ConditionalUnique m l u) ∧
    UniqueOnCounts m (fun p ↦ (u,p.2.1,p.1,p.2.2)) ∧ ReplicatedTie upperUnit Inv.inv
```

### `UnivariateML.BW1Joined.fpareto_held_min_shape3`

Deviations: the stationary-component finiteness assertion is open. The conditional power and scale fit, a.e. uniqueness and the exact replicated tie at minimum zero and unit lower shape are included.

Target regime `fpareto / min+shape3`.

```lean
theorem fpareto_held_min_shape3 (m l : ℝ) (hl : 0 < l) :
    (∀ u > 0, ConditionalUnique m l u) ∧
    UniqueOnCounts m (fun p ↦ (p.1,p.2.1,l,p.2.2)) ∧ ReplicatedTie lowerUnit id
```

### `UnivariateML.BW1LeftCover.left_compact_upper`

The nine rational dual cells cover the whole interval from (1/8) to 64 at the left endpoint, for all powers and intercepts.

Target regime `burr / all free`.

```lean
theorem left_compact_upper {k c b : ℝ} (hk : k ∈ Icc (1/8 : ℝ) 64) (hc : 0 < c) :
    objective 0 (k,c,b) ≤ 11/60
```

### `UnivariateML.BW1Transfers.shifted_likelihood`

Translation by the held minimum preserves the entire weighted likelihood.

Target regime `fpareto / min+shape1`.

```lean
theorem shifted_likelihood {P : Type*} (m : ℝ) (param : P → AE3GB2.Parameters)
    (w : Fin n → ℕ) (v : P) (x : Fin n → ℝ) :
    AE3GB2.likelihood m param w v (fun i ↦ x i + m) =
      AE3GB2.likelihood 0 param w v x
```

### `UnivariateML.BW1Transfers.reciprocal_likelihood`

Reciprocal observations in the unit-upper chart have the unit-lower weighted likelihood plus the reciprocal Jacobian. The identity permits zero counts and repeated observations.

Target regime `gb2 / shape1`.

```lean
theorem reciprocal_likelihood (w : Fin n → ℕ) (v : ℝ × ℝ × ℝ)
    (x : Fin n → ℝ) :
    AE3GB2.likelihood 0 upperUnit w (reciprocalScale v) (fun i ↦ (x i)⁻¹) =
      AE3GB2.likelihood 0 lowerUnit w v x + ∑ i, (w i : ℝ) * (2 * log (x i))
```

### `UnivariateML.BW1Transfers.shifted_winner`

Translating by the held minimum sends every strict-support winner to a winner, with arbitrary natural counts.

Target regime `fpareto / min+shape3`.

```lean
theorem shifted_winner {P : Type*} (m : ℝ) (param : P → AE3GB2.Parameters)
    (w : Fin n → ℕ) (x : Fin n → ℝ) (p : P) :
    UniqueAE.Winner (AE3GB2.domain m param) (AE3GB2.likelihood m param w)
        (fun i ↦ x i + m) p ↔
      UniqueAE.Winner (AE3GB2.domain 0 param) (AE3GB2.likelihood 0 param w) x p
```

### `UnivariateML.BW1Transfers.reciprocal_winner`

A winner in the unit-lower chart is equivalent to a winner in the reciprocal unit-upper chart. This transports both winners of a tie, including their distinct first coordinates.

Target regime `gb2 / shape1`.

```lean
theorem reciprocal_winner (w : Fin n → ℕ) (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) :
    UniqueAE.Winner (AE3GB2.domain 0 upperUnit) (AE3GB2.likelihood 0 upperUnit w)
        (fun i ↦ (x i)⁻¹) (reciprocalScale p) ↔
      UniqueAE.Winner (AE3GB2.domain 0 lowerUnit) (AE3GB2.likelihood 0 lowerUnit w) x p
```


## Public generic theorems

### `UnivariateML.BW1Bounds.log_reduced`

A finite rational log enclosure with power-of-two range reduction. The caller supplies the signed exponent and a mantissa in `[1,2]`.

```lean
theorem log_reduced {x y : ℝ} {e : ℤ} (hy : y ∈ Icc (1 : ℝ) 2)
    (he : x = (2 : ℝ)^e * y) :
    log x = (e : ℝ) * log 2 + log y
```

### `UnivariateML.BW1Bounds.log_enclosure`

The bounds at the two endpoints are rational arithmetic after substitution. The sign-sensitive term accounts for the uncertainty in `log 2`.

```lean
theorem log_enclosure {x y l h : ℝ} {e : ℤ} (hy : y ∈ Icc (1 : ℝ) 2)
    (he : x = (2 : ℝ)^e * y)
    (hl : l ≤ (e : ℝ) * (69314718055/100000000000) -
      |(e : ℝ)| / 20000000000 + logSum y)
    (hh : (e : ℝ) * (69314718055/100000000000) +
      |(e : ℝ)| / 20000000000 + logSum y + logError y ≤ h) :
    log x ∈ Icc l h
```

### `UnivariateML.BW1Bounds.exp_upper`

Fixed-order Taylor enclosure for a rational exponent of magnitude at most eight. Both comparisons in the premises are rational arithmetic.

```lean
theorem exp_upper {x h : ℝ} (hx : |x/8| ≤ 1)
    (hh : ((∑ i ∈ range 12, (x/8)^i / i.factorial) +
      |x/8|^12 * (13 / ((12 : ℕ).factorial * (12 : ℝ))))^8 ≤ h) :
    exp x ≤ h
```

### `UnivariateML.BW1Bounds.exp_lower`

Lower counterpart of the fixed-order Taylor bound.

```lean
theorem exp_lower {x l : ℝ} (hx : |x/8| ≤ 1)
    (hl : l ≤ (max 0 ((∑ i ∈ range 12, (x/8)^i / i.factorial) -
      |x/8|^12 * (13 / ((12 : ℕ).factorial * (12 : ℝ)))))^8) :
    l ≤ exp x
```

### `UnivariateML.BW1Bounds.softplus_entropy`

The entropy supporting line of the softplus, including both extreme slopes.

```lean
theorem softplus_entropy {a : ℝ} (ha : a ∈ Icc (0 : ℝ) 1) (z : ℝ) :
    a * z + binEntropy a ≤ log (1 + exp z)
```

### `UnivariateML.BW1Crossing.least_crossing`

Opposite endpoint orders give a least equality in the interior of the deformation interval.

```lean
theorem least_crossing {L R : ℝ → ℝ} {a b : ℝ} (hab : a ≤ b)
    (hL : ContinuousOn L (Icc a b)) (hR : ContinuousOn R (Icc a b))
    (ha : R a < L a) (hb : L b < R b) :
    ∃ t ∈ Ioo a b, L t = R t ∧
      ∀ v ∈ Icc a b, L v = R v → t ≤ v
```

### `UnivariateML.BW1Crossing.global_winners`

If the regional heights are attained, their least crossing gives two equal global winners when all other parameters lose to the left height. A strict common bound excludes both the separator and competitors such as limiting models.

```lean
theorem global_winners {P : Type*} {S A B : Set P}
    {f : ℝ → P → ℝ} {L R F : ℝ → ℝ} {a b : ℝ} (hab : a ≤ b)
    (hL : ContinuousOn L (Icc a b)) (hR : ContinuousOn R (Icc a b))
    (ha : R a < L a) (hb : L b < R b)
    (hl : ∀ t ∈ Icc a b, ∃ p ∈ A, f t p = L t ∧ IsMaxOn (f t) A p)
    (hr : ∀ t ∈ Icc a b, ∃ q ∈ B, f t q = R t ∧ IsMaxOn (f t) B q)
    (hsep : ∀ t ∈ Icc a b, ∀ p ∈ A ∩ B, f t p < L t)
    (hext : ∀ t ∈ Icc a b, ∀ p ∈ S \ (A ∪ B), f t p < L t)
    (hface : ∀ t ∈ Icc a b, F t < L t) :
    ∃ t ∈ Ioo a b, L t = R t ∧
      (∀ v ∈ Icc a b, L v = R v → t ≤ v) ∧
      ∃ p ∈ A \ B, ∃ q ∈ B \ A,
        IsMaxOn (f t) S p ∧ IsMaxOn (f t) S q ∧
        F t < f t p ∧ f t p = f t q
```

