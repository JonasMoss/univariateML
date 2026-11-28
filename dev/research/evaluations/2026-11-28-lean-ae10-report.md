# Almost-everywhere uniqueness for moving support and included branches

TASK-515 · 2026-11-28 · baseline `54623211`

Lean proves the fixed-count almost-everywhere uniqueness statements across the entire fitted GEV branch for all three holds, together with their pointwise attainment criteria. It also proves the five-level shifted Gompertz singleton result with the exponential included and a fixed count at zero. For Tukey lambda it proves joint inversion through shape zero, three-level uniqueness on the strictly supported fixed-shape-and-scale charts, and the exact uniform decisions stated below. Each of the nine atlas targets has a checked result or an open obligation below. [Atlas map](../existence-atlas/lean-map.d/lean-ae10.csv)

## GEV

The strict-support log density is jointly analytic, including at Gumbel. The proof removes the singularity in `log (1 + u) / u` using a Taylor expansion at zero. For score identification, a finite endpoint lying inside the other member's support contradicts equality of the scores near that endpoint. With a common endpoint and orientation, differentiation in the distance from the endpoint, evaluated at distances one and two, identifies the power exponent and its scale factor. Two Gumbel scores identify scale by their right limit and location by evaluation at zero.

The mixed comparison uses a smaller level bound than the generic pair-incidence argument in the written proof. At three ordered noncontact levels a strict GEV spatial score cannot equal the constant reverse-exponential score. The negative-shape equality would require a strictly convex power to agree with an affine function at three points. The positive-shape and Gumbel equations already rule out equality at two points. Lean applies the common envelope derivative theorem to the strict and reverse charts, then uses three noncontact levels, so four ordered levels suffice for this comparison alone. The held-location argument includes a separate slack chart and the contact chart whose scale changes with the indexed maximum. The strict/strict comparisons still use pair incidence at the atlas thresholds of seven and five. [GEV declarations](../../lean/UnivariateML/Family/AE10GEV.lean) · [Written uniqueness proof](2026-11-27-uniq-shape-math-report.md#gev-held-all-free)

| Hold | Checked result and effort | Open obligation |
| --- | --- | --- |
| All free | Identified all three parameters from the strict score germ, compared the free-scale reverse contact with the strict height, and used reverse-only uniqueness for the remaining branch. Transported to the expanded likelihood and joined the minimum-count criterion, including the balanced half-minimum attainment case and majority nonattainment. | The exact four-level crossing needs the losing strip near shape minus one, certified signs on the rest of the exterior, strict curvature in the positive-shape window, and opposite heights at the rational data endpoints. The generic null result applies at seven levels and cannot supply any of those four-level certificates. |
| `mu` | Differentiated both the slack reverse chart and the moving-scale contact chart, retaining the scale motion at the active maximum. Joined the full five-level comparison to the exact held-location criterion, including equal positive residuals on the critical half-contact case. | The last strict-better transition at held location `3*t_L/4` needs uniform containment of the likelihood superlevels along the moving hold, a uniform losing strip next to minus one, and certified comparisons at the data endpoints. Pointwise compactness and the slack/contact score comparison do not give those uniform bounds. |
| `sigma` | Restricted the reverse contact scale to the held value and proved the five-level comparison. Joined attainment for every nonempty sample and proved the exact constant-data fit `(-1, m - s, s)` by the sharp one-cell bound. | The first strict-better transition for `(0,r_S,r_S,r_S)` still needs the uniform losing strip and the low-end exact winner at `r=4` in the sample-path argument, as well as the endpoint height comparison and limit passage. The constant-data bound does not decide that two-level low endpoint. |

The three exact crossing specifications were checked against the source constructions. The all-free source uses an interval certificate with a unique positive-shape winner in its window. The two held proofs use a compactness transition and require only a separated co-winner. Those exact examples remain open in Lean. [Crossing constructions](2026-11-25-gev-math-report.md#exactly-two-all-free-global-maxima) · [Held crossings](2026-11-25-gev-math-report.md#global-ties-with-public-scale-or-location-held)

## Shifted Gompertz

The two-coordinate analytic chart squares the auxiliary shape. This includes the exponential member at zero without a separate envelope. The score's right limit identifies the rate, and its limit at the observation zero then identifies the shape. Analytic incidence gives uniqueness on each chart of five or more positive variable levels. The fixed count at zero enters the weighted likelihood as a parameter-only term. Lean identifies the weighted sum with the physical likelihood of the expanded sample, and the existing nonconstant attainment criterion gives a singleton on the almost-everywhere set. The constant case includes all-zero samples and has unbounded log likelihood. [Shifted Gompertz declarations](../../lean/UnivariateML/Family/AE10ShiftedGompertz.lean)

The exact stationary comparison retains every positive-shape stationary point and includes the optimized exponential only when its one-sided shape score makes it eligible. The proof uses the existing conditional shape optimum to establish eligibility, and exact nonconstant attainment to show that comparison over these candidates suffices. The comparison covers zero observations. **Open.** To turn it into the source's finite list, prove analytic continuation of the positive-shape conditional optimum across the rate where it reaches zero, and confine the candidate rates to a finite interval with a collar at that seam. The existing compact superlevel argument provides attainment and by itself gives no bound on the number of stationary candidates. [Stationary-list source](2026-11-25-sgomp-math-report.md#attained-exponential-member-and-excluded-ends)

The joined theorem includes an exact nine-ones/one-outlier tie using the existing Lean crossing in `(81/10,128)`. **Scope difference.** The written atlas witness has a unique height crossing in `[8.60,8.62]` and exactly two global winners. The available exact Lean witness gives two separated winners and the wider interval. Tightening the bracket and counting all winners still require the source's window sign, curvature and exterior-height bounds. [Written crossing](2026-11-25-sgomp-math-report.md#exact-separated-maxima-and-the-crossing)

## Tukey lambda

The analytic inverse uses the map `(lambda,p) ↦ (lambda,Q(lambda,p))`, whose triangular derivative is invertible at every interior probability. Its inverse is joint in shape and standardized observation, including the logistic seam. The interior log density agrees exactly with the physical reciprocal quantile derivative in the graph likelihood, and Lean computes the physical observation score. At fixed shape and scale, two distinct candidate locations with overlapping support can be compared at their midpoint. The probabilities there are reflected and the scores are opposite and nonzero away from the two uniform shapes. This proves identification on the common strict support and gives the three-level bound by analytic incidence. [Tukey lambda declarations](../../lean/UnivariateML/Family/AE10TukeyLambda.lean) · [Written regimes](2026-11-27-uniq-locscale-math-report.md#tlambda-held-all-free)

| Hold | Checked result and effort | Open obligation |
| --- | --- | --- |
| All free | Proved the full interior chart and the exact location and scale of a winning fitted uniform on a nonconstant sample. The uniform comparison reduces to the likelihood increase on replacing a loose support by the tight support. | Identify distinct nonuniform triples on the common strict interval and compare the tight uniform with those triples off a null set. The critical half-atom trace needs a common envelope with its moving atom and a score comparison on the other levels. The balanced two-level strict uniform win and the full all-free majority/critical attainment join remain open. |
| `lambda` | Derived the observation score at every fixed shape and verified its identity with the physical graph objective. For the fixed-scale subcase the midpoint comparison identifies locations. | Extend score identification to pairs with different scales and prove the contact-height comparison at positive density endpoints. The fixed-shape concavity and anchored-support proofs throughout `[0,8/3]`, the negative critical-collapse comparison with free location, and the exact reflected shape-five witness are open. |
| `lambda+sigma` | Proved almost-everywhere uniqueness at three levels for any two strictly supported nonuniform winners. Below shape one, a support contact has zero density, so the result transfers to the full positive physical graph by taking logs and expanding counts. Joined the exact pointwise support attainment criterion and the whole compatible intervals at shapes one and two. | For shape above one and different from two, an endpoint observation has positive density, so the strict-support theorem does not control all winners. For a mixed pair the contact location must move with its indexed extreme. For two contacts the two extreme equations must be included in the projection. The exact examples at `3/2` and `-1` still need the endpoint-height/curvature and global comparison arguments, respectively. |
| `mu` | Kept the tight uniform at the maximum absolute residual, including the definition of its moving scale. The analytic interior formula gives the physical score on each strict nonuniform branch. | The maximized uniform and nonuniform heights still need the common-envelope derivative comparison after selecting the active radius. The exact `(t_*,1)` crossing also needs a compact uniform nonuniform comparison on the data interval and the two strict inequalities that define the crossing. |
| `sigma` | Proved the exact shape-one maximizing interval whenever feasible, including constants and equality at the span limit. When the uniform is infeasible, the existing graph attainment theorem and the zero endpoint weights place every winner in the strict nonuniform chart. | Identify different nonuniform shapes at fixed scale on the common interval and apply the five-level incidence argument. The exact wide-span reflected pair at distance `10^20` needs the shape-floor exclusion bound and the strict curvature and height bounds for the two location regions. |

The inverse regularity statement is local to interior probabilities. Consequently it can be transported through strict charts and does not settle the positive-density endpoints by taking a limit of that theorem. The fixed-scale proof shows that no such endpoint can enter the positive nonuniform optimizer set on the fitted shape interval. [Pointwise support and crossing proofs](2026-11-27-tlambda-atlas-math-report.md) · [Critical and wide-span bounds](2026-11-25-tl-math-report.md)

## Level coordinates and verification

For GEV a fixed-count chart uses ordered occupied levels and arbitrary positive multiplicities. Ties in the physical observations are represented by repeated copies of one level. Shifted Gompertz additionally allows a fixed zero count of any size, including zero. A label of multiplicity zero is omitted from the occupied-level chart, so it does not contribute a dimension or count toward a level threshold. The pointwise criteria are stated on the physical samples or their quantile graph and include coincident observations. The generic statements use the Lebesgue measure of the free level coordinates.

- All three direct `lake env lean` checks passed on the workstation under the one-slot lock. The new files contain no proof placeholders.
- With the temporary imports present, `lake build` passed with **8710 jobs** on the workstation. The build emitted style linter warnings. The temporary imports were removed and `git diff --exit-code -- dev/lean/UnivariateML.lean` passed.
- `python3 dev/tools/existence_atlas.py --check` passed with 22 map rows. The coverage cells are blank for independent review. No board edits, commits, package installs, other worktree changes, or C++/R/JS builds were made.

## Checked public statements

### `gev`

**`UnivariateML.AE10GEV.logCell_analytic`** targets `all free`. Strict-support log density is jointly analytic through the Gumbel seam. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L97)

<details>
<summary>Lean statement</summary>

```lean
theorem logCell_analytic {ξ x m s : ℝ} (hs : 0 < s)
    (hx : 0 < GEV.supportArg ξ x (m,s)) :
    AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦ EVGEV.logCell z.1 z.2.2.2 (z.2.1,z.2.2.1))
      (ξ,m,s,x)
```

</details>

**`UnivariateML.AE10GEV.reverse_score_separation`** targets `all free`. A strict GEV score and a reverse-exponential score agree at no more than two distinct levels. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L163)

<details>
<summary>Lean statement</summary>

```lean
theorem reverse_score_separation {ξ x y z s : ℝ} {p : ℝ × ℝ}
    (hξ : -1 < ξ) (hs : 0 < s) (hp : 0 < p.2) (hxy : x < y) (hyz : y < z)
    (hx : 0 < GEV.supportArg ξ x p) (hy : 0 < GEV.supportArg ξ y p)
    (hz : 0 < GEV.supportArg ξ z p) :
    ¬ (spatialScore ξ x p = 1/s ∧ spatialScore ξ y p = 1/s ∧
      spatialScore ξ z p = 1/s)
```

</details>

**`UnivariateML.AE10GEV.all_free_no_mixed_height_tie`** targets `all free`. The strict and included reverse branches have unequal winning heights almost everywhere at four ordered levels. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L509)

<details>
<summary>Lean statement</summary>

```lean
theorem all_free_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x) p →
        weightedLog w p x ≠ weightedLog w q x
```

</details>

**`UnivariateML.AE10GEV.held_scale_no_mixed_height_tie`** targets `sigma`. With scale held, the strict and moving reverse contact charts cannot tie in height off a null set at four ordered levels. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L526)

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j)
    (s : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → p.2.2 = s → q.2.2 = s →
        -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ {r | r.2.2 = s}) p →
        weightedLog w p x ≠ weightedLog w q x
```

</details>

**`UnivariateML.AE10GEV.held_location_no_mixed_height_tie`** targets `mu`. With location held, strict winners separate from both slack and contact reverse competitors off a null set at four ordered levels. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L570)

<details>
<summary>Lean statement</summary>

```lean
theorem held_location_no_mixed_height_tie {n : ℕ} (w : Fin n → ℕ) (hw : ∀ j, 0 < w j)
    (m : ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 4 ≤ n → (∀ i j, i < j → x i < x j) →
      ∀ p q : EVGEV.Parameters,
        p ∈ EVGEV.domain x → q ∈ EVGEV.domain x → p.2.1 = m → q.2.1 = m →
        -1 < p.1 → q.1 = -1 →
        IsMaxOn (fun r ↦ weightedLog w r x) (EVGEV.domain x ∩ {r | r.2.1 = m}) p →
        weightedLog w p x ≠ weightedLog w q x
```

</details>

**`UnivariateML.AE10GEV.strict_score_identifies`** targets `all free`. The spatial score on the common strict support identifies all three physical parameters. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L920)

<details>
<summary>Lean statement</summary>

```lean
theorem strict_score_identifies {p q : EVGEV.Parameters}
    (hp : -1 < p.1) (hq : -1 < q.1) (hsp : 0 < p.2.2) (hsq : 0 < q.2.2)
    (hoverlap : ∃ x, 0 < GEV.supportArg p.1 x p.2 ∧ 0 < GEV.supportArg q.1 x q.2)
    (h : ∀ x, 0 < GEV.supportArg p.1 x p.2 → 0 < GEV.supportArg q.1 x q.2 →
      spatialScore p.1 x p.2 = spatialScore q.1 x q.2) : p = q
```

</details>

**`UnivariateML.AE10GEV.all_free`** targets `all free`. Seven ordered levels give almost-everywhere uniqueness across the fitted branch, with the pointwise minimum-count attainment test. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L1243)

<details>
<summary>Lean statement</summary>

```lean
theorem all_free {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ EVGEV.domain y, IsMaxOn L (EVGEV.domain y) p) →
        ∃! p, p ∈ EVGEV.domain y ∧ IsMaxOn L (EVGEV.domain y) p) ∧
    (∀ (x : Fin n → ℝ) (m : ℝ),
      let y := AE5Lomax.expanded w x
      (∀ i, m ≤ y i) → (∃ i, y i = m) →
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      (∃ q ∈ EVGEV.domain y, IsMaxOn (fun r ↦ GEV.logLik y r.1 r.2) (EVGEV.domain y) q) ↔
        2*k < Fintype.card (Σ i, Fin (w i)) ∨
          (Fintype.card (Σ i, Fin (w i)) = 2*k ∧ ∃ d > 0, ∀ i, m < y i → y i-m=d))
```

</details>

**`UnivariateML.AE10GEV.held_location`** targets `mu`. Five ordered levels give almost-everywhere uniqueness across the fitted branch, with the pointwise held-location attainment test. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L1291)

<details>
<summary>Lean statement</summary>

```lean
theorem held_location {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.1 = m}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ S, IsMaxOn L S p) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      let S : Set (ℝ × ℝ) := {p | p.1 ∈ Icc (-1 : ℝ) 1 ∧ (m,p.2) ∈ GEV.domain y p.1}
      let L := fun p : ℝ × ℝ ↦ GEV.logLik y p.1 (m,p.2)
      (∃ p ∈ S, IsMaxOn L S p) ↔
        (∃ i, y i < m) ∨ 2*k < Fintype.card (Σ i, Fin (w i)) ∨
          ((∀ i, m ≤ y i) ∧ Fintype.card (Σ i, Fin (w i)) = 2*k ∧
            ∃ d > 0, ∀ i, m < y i → y i-m=d))
```

</details>

**`UnivariateML.AE10GEV.held_scale`** targets `sigma`. Five ordered levels give almost-everywhere uniqueness. Every nonempty sample attains and constants have a unique reverse fit. [Lean](../../lean/UnivariateML/Family/AE10GEV.lean#L1434)

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} (hs : 0 < s) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      ∃ p ∈ S, IsMaxOn (fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2) S p) ∧
    (∀ m : ℝ,
      let y : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ := fun _ ↦ m
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∀ p, p ∈ S ∧ IsMaxOn L S p ↔ p = (-1,m-s,s))
```

</details>

### `sgomp`

**`UnivariateML.AE10ShiftedGompertz.all_free`** targets `all free`. Five positive variable levels and a fixed zero count give almost-everywhere uniqueness. Nonconstants attain and an exact separated tie exists. [Lean](../../lean/UnivariateML/Family/AE10ShiftedGompertz.lean#L153)

<details>
<summary>Lean statement</summary>

```lean
theorem all_free (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (k : ℕ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      (Function.Injective x) →
      ∃! p, p ∈ jointDomain ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ logLik (sample w x k) q.1 q.2) jointDomain p) ∧
    (∀ x : Fin n → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ jointDomain, IsMaxOn (fun q : ℝ × ℝ ↦ logLik (sample w x k) q.1 q.2)
        jointDomain p) ↔ ∃ i j, sample w x k i ≠ sample w x k j)) ∧
    (∃ m ∈ Ioo (81 / 10 : ℝ) 128,
      let y : Fin 10 → ℝ := fun i ↦ if i = 0 then m else 1
      let L := fun p : ℝ × ℝ ↦ logLik y p.1 p.2
      let p₀ := (exponentialRate y, 0)
      p₀ ∈ jointDomain ∧ IsMaxOn L jointDomain p₀ ∧
        ∃ b > (117 / 200 : ℝ), ∃ a > (0 : ℝ),
          (b,a) ∈ jointDomain ∧ IsMaxOn L jointDomain (b,a))
```

</details>

**`UnivariateML.AE10ShiftedGompertz.stationary_comparison`** targets `all free`. On nonconstants, comparing every interior stationary height and the eligible exponential recovers the entire maximizing set. [Lean](../../lean/UnivariateML/Family/AE10ShiftedGompertz.lean#L251)

<details>
<summary>Lean statement</summary>

```lean
theorem stationary_comparison (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    (hne : ∃ i j, x i ≠ x j) (p : ℝ × ℝ) :
    let L := fun q : ℝ × ℝ ↦ logLik x q.1 q.2
    let C : Set (ℝ × ℝ) :=
      {q | q = (exponentialRate x,0) ∧ (n : ℝ) ≤ 2 * survivalSum x (exponentialRate x)} ∪
      {q | 0 < q.1 ∧ 0 < q.2 ∧ fderiv ℝ L q = 0}
    (p ∈ jointDomain ∧ IsMaxOn L jointDomain p) ↔ p ∈ C ∧ IsMaxOn L C p
```

</details>

**`UnivariateML.AE10ShiftedGompertz.constant_unbounded`** targets `all free`. The joint log likelihood is unbounded on every nonempty nonnegative constant sample. [Lean](../../lean/UnivariateML/Family/AE10ShiftedGompertz.lean#L306)

<details>
<summary>Lean statement</summary>

```lean
theorem constant_unbounded (hn : 0 < n) {v : ℝ} (hv : 0 ≤ v) :
    ¬ BddAbove ((fun q : ℝ × ℝ ↦ logLik (fun _ : Fin n ↦ v) q.1 q.2) '' jointDomain)
```

</details>

### `tlambda`

**`UnivariateML.AE10TukeyLambda.exists_analytic_joint_inverse`** targets `all free`. Shape and observation have a jointly analytic local inverse quantile at every interior probability. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L52)

<details>
<summary>Lean statement</summary>

```lean
theorem exists_analytic_joint_inverse (l p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ G : ℝ × ℝ → ℝ, AnalyticAt ℝ G (l, quantileExtended l p) ∧
      G (l, quantileExtended l p) = p ∧
      ∀ᶠ z in 𝓝 (l, quantileExtended l p),
        G z ∈ Ioo (0 : ℝ) 1 ∧ quantileExtended z.1 (G z) = z.2
```

</details>

**`UnivariateML.AE10TukeyLambda.interior_logDensity_analytic`** targets `all free`. The interior log density is jointly analytic in all parameters and the observation. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L179)

<details>
<summary>Lean statement</summary>

```lean
theorem interior_logDensity_analytic {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    AnalyticAt ℝ (fun z : ℝ × ℝ × ℝ × ℝ ↦
      let u := interiorCDF (z.1,(z.2.2.2-z.2.1)/z.2.2.1);
      -log z.2.2.1 - log (u^(z.1-1) + (1-u)^(z.1-1))) (l,m,s,x)
```

</details>

**`UnivariateML.AE10TukeyLambda.interior_score`** targets `lambda`. The observation derivative has an exact interior quantile formula at every held shape. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L236)

<details>
<summary>Lean statement</summary>

```lean
theorem interior_score {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    HasDerivAt (interiorLogDensity l m s)
      (-((l-1)*(p^(l-2)-(1-p)^(l-2)))/(s*(p^(l-1)+(1-p)^(l-1))^2)) x
```

</details>

**`UnivariateML.AE10TukeyLambda.held_shape_scale_strict`** targets `lambda+sigma`. At any held nonuniform shape and scale, three variable levels separate strictly supported winners almost everywhere. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L373)

<details>
<summary>Lean statement</summary>

```lean
theorem held_shape_scale_strict {n : ℕ} (hn : 3 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) {l s : ℝ} (h₁ : l ≠ 1) (h₂ : l ≠ 2) (hs : 0 < s) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let D : Set ℝ := {m | ∀ i, ∃ p ∈ Ioo 0 1, quantileExtended l p = (x i-m)/s}
      let L := fun m : ℝ ↦ ∑ i, (w i : ℝ)*interiorLogDensity l m s (x i)
      ∀ a ∈ D, ∀ b ∈ D, IsMaxOn L D a → IsMaxOn L D b → a = b
```

</details>

**`UnivariateML.AE10TukeyLambda.interior_logDensity_eq`** targets `lambda`. The analytic log density equals the physical log density on the interior quantile graph. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L450)

<details>
<summary>Lean statement</summary>

```lean
theorem interior_logDensity_eq {l m s x p : ℝ} (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : quantileExtended l p = (x-m)/s) :
    interiorLogDensity l m s x = log (weight l p/s)
```

</details>

**`UnivariateML.AE10TukeyLambda.held_scale_uniform`** targets `sigma`. At a feasible uniform and fixed scale, the entire maximizing set is the shape-one compatible interval. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L507)

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale_uniform {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (hfeasible : ∃ m : ℝ, ∀ i, |x i-m| ≤ s) (l m : ℝ) :
    (∃ p : Fin n → ℝ, (l,m,p) ∈ fittedGraph x s ∧
      IsMaxOn (fittedLikelihood s) (fittedGraph x s) (l,m,p)) ↔
      l = 1 ∧ ∀ i, |x i-m| ≤ s
```

</details>

**`UnivariateML.AE10TukeyLambda.held_scale_nonuniform`** targets `sigma`. At an infeasible uniform and fixed scale, a positive fit exists and every winner has strictly interior quantiles. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L569)

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale_nonuniform {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {s : ℝ} (hs : 0 < s)
    (hwide : ¬ ∃ m : ℝ, ∀ i, |x i-m| ≤ s) :
    (∃ q ∈ fittedGraph x s, 0 < fittedLikelihood s q ∧
      IsMaxOn (fittedLikelihood s) (fittedGraph x s) q) ∧
    (∀ q ∈ fittedGraph x s, IsMaxOn (fittedLikelihood s) (fittedGraph x s) q →
      q.1 < 1 ∧ ∀ i, q.2.2 i ∈ Ioo 0 1)
```

</details>

**`UnivariateML.AE10TukeyLambda.all_free_uniform_tight`** targets `all free`. A winning fitted uniform on a nonconstant sample must be the tight sample-range fit. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L617)

<details>
<summary>Lean statement</summary>

```lean
theorem all_free_uniform_tight {n : ℕ} {x : Fin n → ℝ} (i j : Fin n)
    (hi : ∀ k, x i ≤ x k) (hj : ∀ k, x k ≤ x j) (hij : x i < x j)
    {m s : ℝ} (hs : 0 < s) {p : Fin n → ℝ}
    (hp : (m,p) ∈ graph x 1 s)
    (hmax : ∀ (l t a : ℝ) (q : Fin n → ℝ), l ∈ Icc (-1 : ℝ) 1 → 0 < t →
      (a,q) ∈ graph x l t → graphLikelihood l t (a,q) ≤ graphLikelihood 1 s (m,p)) :
    m = (x i+x j)/2 ∧ s = (x j-x i)/2
```

</details>

**`UnivariateML.AE10TukeyLambda.held_location_uniform_tight`** targets `mu`. A winning uniform with location held has scale equal to the maximum positive absolute residual. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L644)

<details>
<summary>Lean statement</summary>

```lean
theorem held_location_uniform_tight {n : ℕ} {x : Fin n → ℝ} {m s : ℝ}
    (i : Fin n) (hi : ∀ k, |x k-m| ≤ |x i-m|) (hr : 0 < |x i-m|)
    (hs : 0 < s) {p : Fin n → ℝ} (hp : (m,p) ∈ graph x 1 s)
    (hmax : ∀ (l t : ℝ) (q : Fin n → ℝ), l ≤ 1 → 0 < t →
      (m,q) ∈ graph x l t → graphLikelihood l t (m,q) ≤ graphLikelihood 1 s (m,p)) :
    s = |x i-m|
```

</details>

**`UnivariateML.AE10TukeyLambda.held_shape_scale`** targets `lambda+sigma`. At held shape and scale, subuniform fits are almost everywhere singletons at three levels, with pointwise attainment and both uniform intervals. [Lean](../../lean/UnivariateML/Family/AE10TukeyLambda.lean#L715)

<details>
<summary>Lean statement</summary>

```lean
theorem held_shape_scale {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {l s : ℝ} (hs : 0 < s) :
    (l < 1 → 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let y := AE5Lomax.expanded w x
      let D := graph y l s
      let L := graphLikelihood l s
      (∃ p ∈ D, 0 < L p ∧ IsMaxOn L D p) → ∃! p, p ∈ D ∧ 0 < L p ∧ IsMaxOn L D p) ∧
    (∀ x : Fin n → ℝ, ∀ i j : Fin n, (∀ k, x i ≤ x k) → (∀ k, x k ≤ x j) →
      ((∃ q ∈ graph x l s, 0 < graphLikelihood l s q ∧
        IsMaxOn (graphLikelihood l s) (graph x l s) q) ↔
        if l ≤ 0 then True else if l < 1 then x j-x i < 2*(s/l) else x j-x i ≤ 2*(s/l))) ∧
    ((l = 1 ∨ l = 2) → ∀ (x : Fin n → ℝ) (m : ℝ),
      (∃ p : Fin n → ℝ, (m,p) ∈ heldScaleGraph x l s ∧
        IsMaxOn (graphLikelihood l s) (heldScaleGraph x l s) (m,p)) ↔
        ∀ i, m ∈ Icc (x i-s/l) (x i+s/l))
```

</details>

