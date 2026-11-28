# Fixed-count analytic-incidence uniqueness

TASK-507 · 2026-11-28 · baseline `e17582bb`

The eighteen mapped statements join weighted finite-winner uniqueness to physical likelihoods. Seventeen include a pointwise exact attainment criterion or an exact nonattainment equivalence. For generalized beta above unit upper shape the superunit height criterion remains open. The most substantial new pointwise comparisons are the two-level Fréchet shape-one rule, the held-scale skew-normal escape test, and the finite stationary inventories for held-scale PGW and fatigue. The held-shape PGW and held-scale skew-normal theorems also establish off-null separation from their excluded face heights.

Each multiplicity belongs to a fixed chart. A chart of observed levels has strictly positive integer multiplicities. Removing unobserved labels gives the chart of smaller dimension when a free multiplicity is zero. EMG accepts arbitrary fixed counts at prescribed observations, including zero counts, and takes Lebesgue measure only in the free coordinates. The statements have explicit nonempty-sample assumptions or an index witnessing an extreme. Pointwise tests cover repeated observations without using a generic uniqueness conclusion on the lower-dimensional diagonal.

## Source discrepancies and scope

- The earlier uniqueness summary describes the held-scale Fréchet example using the shorthand `(0,1,r_S)`. The atlas and its detailed source specify three zeros, four copies of `1/20`, and one `r_S`, with scale one. That is the example tracked below. [Summary](2026-11-27-uniq-shape-math-report.md#frechet-held-sigma) · [Detailed comparison](2026-11-25-frechet-math-report.md#fréchet-single-holds)
- The held-shape PGW inventory predates `PGWHeldShape.held_shape_criterion`, which provides the finite analytic list including its collar and strict tail. The fatigue held-beta inventory also predates `PGWFatigue.held_beta_criterion`, which provides the two minimum-multiplicity cases and the critical trace. The new proofs use both results.
- A nonconstant analytic profile can have infinitely many stationary roots accumulating at an excluded end. Where a written stationary-list argument cites only analyticity and an objective limit, a signed derivative collar or confinement of every candidate to a compact subinterval is a separate requirement. The open EMG entries distinguish that requirement from the already checked attainment equivalences.
- The moving-minimum Feller–Pareto and Pareto IV contact is feasible only at unit lower-end exponent. The unit chart includes both the strict thresholds and the zero gap, and its pointwise comparison eliminates all positive gaps. The branch above unit exponent uses the strict analytic chart.
- The cross-chart envelope lemma applies to equal-height winners in two open charts. For PGW the powered-data score germ separates the two charts, and for skew normal the derivative of the moving face includes the contact coordinate. The proof uses two other coordinates where the contact stays fixed under the directional variation.

## Verification

- Direct `lake env lean` checks for the ten AE6 modules passed on the workstation, through the shared one-slot lock. An axiom audit of all eighteen family theorems found only `propext`, `Classical.choice` and `Quot.sound`.
- The atlas checker passed with eighteen map rows and blank review grades.
- The workstation `lake build` with the temporary imports passed with **8684 jobs**. The build emitted existing linter warnings and one line-length warning in the new fatigue file. The temporary imports were removed and the root import file matched Git.
- No Mathlib rebuild, package install, board edit, commit, or C++/R/JS run.

## Theorems by target

### emg, all free

**Lean.** `UnivariateML.AE6EMG.all_free`. [Declaration](../../lean/UnivariateML/Family/AE6EMG.lean#L319)

**Atlas claim.** Unique for almost every attaining sample with at least 7 distinct observation levels. Not unique in general: the exact moment-adjusted X_n sample at the A_* crossing cited in the proof has exactly two finite global co-winners. [Written evidence](2026-11-27-uniq-locscale-math-report.md#emg-held-all-free)

**Reading.** A compactified shape with zero score and height reaching both faces characterizes attainment. Constant samples are unbounded, and the seven-level finite maximizing set is almost everywhere a singleton when it exists.

**Scope.** Open. Establish the exact moment-adjusted crossing and its two winning shapes, and separate finite winners from the optimized moving exponential and normal faces off a null set.

**Work.** Transported both directions between physical location, scale and rate and the bounded dimensionless shape chart. Inspected the mapped window-crossing theorem. Its hypotheses still require the moment-matched sample construction, strict exterior bounds and within-window uniqueness.

<details>
<summary>Lean statement</summary>

```lean
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (v : Fin k → ℕ) (y : Fin k → ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S := Ioo (0 : ℝ) 1 ×ˢ LocationScale.domain
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSEMG.shapeLogLik z ((1 - p.1) / p.1) p.2
      ∀ i, (∀ j, z i ≤ z j) →
        let F := FinishEMG.compactProfile z i
        let B := max (F 0) (F 1)
        ((∃ p ∈ S, IsMaxOn L S p) ↔ LocationScale.Nonconstant z ∧
          ∃ t ∈ Ioo 0 1, HasDerivAt F 0 t ∧ B ≤ F t) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (L '' S)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
            ∀ t ∈ Ioo 0 1, HasDerivAt F 0 t → F t < B) ∧
          ((¬ ∃ p ∈ S, IsMaxOn L S p) → IsLUB (L '' S) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S := Ioo (0 : ℝ) 1 ×ˢ LocationScale.domain
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSEMG.shapeLogLik z ((1 - p.1) / p.1) p.2
      ∀ i, (∀ j, z i ≤ z j) →
        let F := FinishEMG.compactProfile z i
        (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ LocationScale.Nonconstant z ∧
          ∃ t ∈ Ioo 0 1, HasDerivAt F 0 t ∧ max (F 0) (F 1) ≤ F t)
```

</details>

### emg, lambda

**Lean.** `UnivariateML.AE6EMG.held_lambda`. [Declaration](../../lean/UnivariateML/Family/AE6EMG.lean#L136)

**Atlas claim.** Unique for almost every attaining sample with at least 5 distinct observation levels. At a held rate a finite set of stationary scales contains all attained maxima, with a unique conditional location at each scale. [Written evidence](2026-11-27-uniq-locscale-math-report.md#emg-held-lambda)

**Reading.** The moving exponential value gives the exact finite-fit and escape tests, and the conditional location is unique at every positive scale. Attainment implies a singleton almost everywhere at five free levels.

**Scope.** Open. Confine and count the stationary scales after location profiling, including the small-scale collar. Prove the mixed finite/exponential derivative comparison with the observation at the moving minimum.

**Work.** Matched the product likelihood to the log likelihood with pinned observations. Applied the moving-face theorem with the sample minimum and the conditional-location theorem. The mapped attainment result bounds a maximizing superlevel after a face comparison, but supplies no analytic stationary-scale list.

<details>
<summary>Lean statement</summary>

```lean
theorem held_lambda (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {r : ℝ} (hr : 0 < r) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        let B := ∏ j, r * exp (-r * (z j - z i))
        ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
        (∀ s > 0, ∃! m, IsMaxOn (fun m ↦ L (m,s)) univ m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        ((∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, (∏ j, r * exp (-r * (z j - z i))) ≤ L p))
```

</details>

### emg, lambda+mu

**Lean.** `UnivariateML.AE6EMG.held_lambda_mu`. [Declaration](../../lean/UnivariateML/Family/AE6EMG.lean#L227)

**Atlas claim.** Unique for almost every attaining sample with at least 3 distinct free levels, retains nonpositive class. A unique scale maximizes when all residuals are nonpositive and some is negative; on other samples the stationary scale set is finite. [Written evidence](2026-11-27-uniq-locscale-math-report.md#emg-held-lambdamu)

**Reading.** The endpoint-penalized exponential trace gives exact attainment and nonattainment. A negative residual or all strictly positive residuals give attainment. All-zero residuals have only an escape. Three free levels give an almost-everywhere singleton on attainment.

**Scope.** Open. Prove the pointwise singleton on nonpositive residuals with at least one negative residual, the full finite stationary list, and off-null exponential separation across charts with fixed contact counts.

**Work.** Joined the product profile and pinned-count incidence, then transported the negative, positive and zero residual branches. Checked the written log-scale marginal argument. It requires a Prékopa marginal log-concavity theorem for the transformed EMG integral. The existing fixed-location density lemmas do not establish that curvature.

<details>
<summary>Lean statement</summary>

```lean
theorem held_lambda_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {r : ℝ} (hr : 0 < r) (m : ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set ℝ := Ioi 0
      let L := fun s : ℝ ↦ ∏ j, density r m s (z j)
      let B := SkewLSEMG.exponentialTrace z r m
      ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
      ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
      ((∃ j, z j < m) → ∃ p ∈ S, IsMaxOn L S p) ∧
      ((∀ j, m < z j) → ∃ p ∈ S, IsMaxOn L S p) ∧
      ((∀ j, z j = m) → ∀ p ∈ S, L p < (r/2) ^ Fintype.card (Σ i, Fin (Fin.append v w i)))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set ℝ := Ioi 0
      let L := fun s : ℝ ↦ ∏ j, density r m s (z j)
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔
        ∃ p ∈ S, SkewLSEMG.exponentialTrace z r m ≤ L p)
```

</details>

### emg, mu

**Lean.** `UnivariateML.AE6EMG.held_mu`. [Declaration](../../lean/UnivariateML/Family/AE6EMG.lean#L186)

**Atlas claim.** Unique for almost every attaining sample with at least 5 distinct free levels, retains constant-positive class. Constant strictly positive residuals give a unique rate and scale; on other bounded samples there are finitely many stationary shapes, with a unique conditional scale. [Written evidence](2026-11-27-uniq-locscale-math-report.md#emg-held-mu)

**Reading.** The RMS-centered normal and endpoint-penalized exponential heights give the exact finite-fit and escape decisions. All-zero residuals collapse, all nonpositive residuals give no fit, and the attaining fit is almost everywhere unique at five free levels.

**Scope.** Open. Formalize the positive-constant singleton and the finite stationary dimensionless-shape inventory with unique conditional scale. Separate both face heights off a null set.

**Work.** Matched the two coordinate orders and the exact face values, including fixed masses at the held center. Traced the positive-constant source proof to the eliminated inverse Mills score, the Hessian determinant condition and the strict sign at the square-root-of-three boundary. Those inequalities and the resulting crossing argument are not yet formalized.

<details>
<summary>Lean statement</summary>

```lean
theorem held_mu (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
      ((∀ j, z j = m) → ¬ BddAbove (L '' S)) ∧
      ((∃ j, z j ≠ m) →
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
          (∀ p ∈ S, L p < max N E) ∧ IsLUB (L '' S) (max N E))) ∧
      ((∀ j, z j ≤ m) → ¬ ∃ p ∈ S, IsMaxOn L S p)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p)
```

</details>

### emg, sigma

**Lean.** `UnivariateML.AE6EMG.held_sigma`. [Declaration](../../lean/UnivariateML/Family/AE6EMG.lean#L102)

**Atlas claim.** Unique for almost every attaining sample with at least 5 distinct observation levels. All attained fits lie at finitely many stationary rates with a unique conditional location per rate. [Written evidence](2026-11-27-uniq-locscale-math-report.md#emg-held-sigma)

**Reading.** The fixed-scale normal at the sample mean gives the exact criterion. Location is unique for each positive rate. At five free levels an attained maximum is almost everywhere a singleton.

**Scope.** Open. Confine and count the stationary rates and prove strict comparison with the fitted normal outside a null set.

**Work.** Matched the weighted log likelihood to the product in the mean-face theorem and transported conditional location uniqueness. Checked the stationary reduction. It needs control of the profile derivative at infinite rate, beyond a limit for the objective itself.

<details>
<summary>Lean statement</summary>

```lean
theorem held_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) {s : ℝ} (hs : 0 < s) :
    (∀ x : Fin n → ℝ,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ i, density p.2 p.1 s (z i)
      let B := SkewLSEMG.normalTrace z (Normal.mean z) s
      ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
      ((¬∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
      (∀ r > 0, ∃! m, IsMaxOn (fun m ↦ L (m,r)) univ m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ i, density p.2 p.1 s (z i)
      let B := SkewLSEMG.normalTrace z (Normal.mean z) s
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p)
```

</details>

### expweibull, all free

**Lean.** `UnivariateML.AE6ExpWeibull.all_free`. [Declaration](../../lean/UnivariateML/Family/AE6ExpWeibull.lean#L172)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least seven levels. Not unique in general: (1 repeated 510976 times,2 repeated 513024 times,2^v_*) at the exact first profile crossing in the report has separated finite global winners. [Written evidence](2026-11-27-uniq-shape-math-report.md#expweibull-held-all-free)

**Reading.** On positive samples the inverse-Weibull and cutoff power values give the exact nonconstant criterion, including finite equality. Constant samples are unbounded. At seven free levels the finite fit is almost everywhere unique when attained.

**Scope.** Open. Prove the exact replicated first crossing and off-null separation from both escape heights.

**Work.** Proved the scalar kernel identity on the physical shape, scale and exponent chart. Compared the finite image with the existing two-face classification. Checked the written separation routes. The power face needs the derivative of the cutoff along the moving maximum and the inverse-Weibull comparison needs a mixed-chart incidence result.

<details>
<summary>Lean statement</summary>

```lean
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 7 ≤ n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let D : Set (ℝ × ℝ × ℝ) := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let ell := fun p : ℝ × ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y p.1 p.2.1 p.2.2
      ∀ M, (∀ i, log (y i) ≤ M) → (∃ i, log (y i) = M) →
        ((∀ i j, x i = x j) → ¬ BddAbove (ell '' D) ∧
          ¬ ∃ p ∈ D, IsMaxOn ell D p) ∧
        ((∃ i j, x i ≠ x j) → ∃ p ∈ Weibull.domain,
          IsMaxOn (fun q : ℝ × ℝ ↦ Weibull.Inverse.logLik y q.1 q.2) Weibull.domain p ∧
          let F := max (Weibull.Inverse.logLik y p.1 p.2) (EVExpWeibull.physicalPowerValue y M)
          BddAbove (ell '' D) ∧
          ((∃! q, q ∈ D ∧ IsMaxOn ell D q) ↔ ∃ q ∈ D, F ≤ ell q) ∧
          ((∀ q ∈ D, ell q < F) ↔ IsLUB (ell '' D) F ∧ ¬ ∃ q ∈ D, IsMaxOn ell D q))
```

</details>

### expweibull, scale

**Lean.** `UnivariateML.AE6ExpWeibull.held_scale`. [Declaration](../../lean/UnivariateML/Family/AE6ExpWeibull.lean#L79)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. On the nonconstant attained branch the winners are among finitely many compactly confined shape roots with their unique profiled exponents. [Written evidence](2026-11-27-uniq-shape-math-report.md#expweibull-held-scale)

**Reading.** A fit exists exactly for nonconstant positive data with an observation above scale. The theorem includes the pointwise collapse and power branches and the compact finite list of competitive shape roots with unique exponents. At five free levels it gives a singleton almost everywhere.

**Scope.** The stated held-scale result is covered, including all nonempty constant and nonconstant samples in the support and the exact strict power comparison.

**Work.** Transported fixed-count incidence to the physical pair and reused the pointwise classification and analytic stationary list. Checked the total log-likelihood normalization term by term.

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) {a : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, 0 < n → (∀ i, 0 < x i) →
      ((∃ p ∈ Weibull.domain,
        IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik (expanded w x) q.1 a q.2)
          Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, a < x i)) ∧
    (∀ x : Fin n → ℝ, 0 < n → (∀ i, 0 < x i) →
      (∀ v ≥ a, (∀ i, x i = v) →
        Tendsto (fun b ↦ ShapeFacesExpWeibull.logLik (expanded w x) b a
          (exp (exp (b * log (v / a))))) atTop atTop) ∧
      ((∀ i, x i ≤ a) → (∃ i, x i < a) →
        let y := expanded w x
        let P := Shape2ExpWeibull.heldPowerTrace y a
          ((Fintype.card (Σ i, Fin (w i)) : ℝ) / ∑ j, -log (y j / a))
        let ell := fun p : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y p.1 a p.2
        IsLUB (ell '' Weibull.domain) P ∧ ∀ p ∈ Weibull.domain, ell p < P) ∧
      ((∃ i j, x i ≠ x j) → (∃ i, a < x i) →
        let y := expanded w x
        let d := fun i ↦ log (y i / a)
        let W := {b ∈ Ioi (0 : ℝ) | Shape2ExpWeibull.heldScaleProfile d 1 ≤
          Shape2ExpWeibull.heldScaleProfile d b}
        let S := {b ∈ W | deriv (Shape2ExpWeibull.heldScaleProfile d) b = 0}
        IsCompact W ∧ S.Finite ∧ S.Nonempty ∧
          ∀ p ∈ Weibull.domain,
            IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik y q.1 a q.2) Weibull.domain p ↔
            p.1 ∈ S ∧ p.2 = (Fintype.card (Σ i, Fin (w i)) : ℝ) /
              Shape2ExpWeibull.heldScaleRate d p.1 ∧
            IsMaxOn (Shape2ExpWeibull.heldScaleProfile d) S p.1)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      ((∃! p : ℝ × ℝ, p ∈ Weibull.domain ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ ShapeFacesExpWeibull.logLik (expanded w x) q.1 a q.2)
          Weibull.domain p) ↔ (∃ i j, x i ≠ x j) ∧ ∃ i, a < x i))
```

</details>

### fatigue, alpha

**Lean.** `UnivariateML.AE6Fatigue.held_alpha`. [Declaration](../../lean/UnivariateML/Family/AE6Fatigue.lean#L109)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. On nonconstants the stationary set has finitely many semialgebraically connected components of constant likelihood. [Written evidence](2026-11-27-uniq-shape-math-report.md#fatigue-held-alpha)

**Reading.** A finite fit exists exactly on nonconstants. The constant branch diverges and all nonconstant parameter escapes lose. The finite fit is almost everywhere unique at five free levels.

**Scope.** Open. The finite inventory of connected components of the rational stationary set and constancy of likelihood on each such component are not in the Lean result.

**Work.** Converted the weighted log likelihood to the mean physical log likelihood in the moving minimum-gap chart, including the normalization constant. Inspected the rational stationarity equations. Compact superlevels and analytic incidence alone give no finite semialgebraic component decomposition.

<details>
<summary>Lean statement</summary>

```lean
theorem held_alpha (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {a : ℝ} (ha : 0 < a) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) →
        Tendsto (fun d ↦ Fatigue.logLik (PGWFatigue.shifted g d) a d) (𝓝[>] 0) atTop) ∧
      ((∃ i, m < x i) →
        Tendsto (fun p : Fatigue.domain ↦ ell p.val) (cocompact Fatigue.domain) atBot)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) a p.2
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔ ∃ i, m < x i)
```

</details>

### fatigue, beta

**Lean.** `UnivariateML.AE6Fatigue.held_beta`. [Declaration](../../lean/UnivariateML/Family/AE6Fatigue.lean#L368)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. The finite stationary list has one conditional shape per root. Algebraic inputs admit exact comparison including the critical face. The sample (0,1,1) at beta=1 has a unique fit. [Written evidence](2026-11-27-uniq-shape-math-report.md#fatigue-held-beta)

**Reading.** The exact attainment test uses the minimum multiplicity and critical trace. The nonconstant profile has a finite polynomial stationary set and one conditional shape per candidate threshold. The theorem keeps exact ties, includes the critical sample at beta one, and proves generic uniqueness at five free levels.

**Scope.** Open. No algebraic-number decision procedure is formalized, and the moving critical trace has not been separated off a null set. The real polynomial reduction and exact comparisons are proved.

**Work.** Represented the profile by a quotient of polynomials on positive thresholds, proved the derivative numerator is nonzero using the vanishing tail and positivity, and linked every winning root to its unique conditional shape. Retained the critical mass trace and the exact two-level singleton.

<details>
<summary>Lean statement</summary>

```lean
theorem held_beta (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {b : ℝ} (hb : 0 < b) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      let N := Fintype.card (Σ i, Fin (w i))
      let k := PGWFatigue.multiplicity g
      ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ↔
        (∃ i j, x i ≠ x j) ∧
          (3 * k < N ∨ (3 * k = N ∧
            ∃ d > 0, PGWFatigue.rationalProfile g b d = PGWFatigue.edgeFactor g b 0))) ∧
      ((∀ i, x i = m) →
        Tendsto (fun a ↦ Fatigue.logLik (PGWFatigue.shifted g b) a b) (𝓝[>] 0) atTop) ∧
      (N < 3 * k → Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) atTop) ∧
      (N = 3 * k → 0 < PGWFatigue.edgeFactor g b 0 ∧
        Tendsto (PGWFatigue.rationalProfile g b) (𝓝[>] 0) (𝓝 (PGWFatigue.edgeFactor g b 0))) ∧
      ((∃ i j, x i ≠ x j) →
        let F := PGWFatigue.rationalProfile g b
        let S := {d ∈ Ioi (0 : ℝ) | deriv F d = 0}
        (∃ P : Polynomial ℝ, P ≠ 0 ∧ ∀ d > 0, deriv F d = 0 ↔ P.eval d = 0) ∧ S.Finite ∧
        ((∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) →
          S.Nonempty ∧ ∀ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p ↔
            p.1 ∈ S ∧ p.2 = Fatigue.shape (PGWFatigue.shifted g p.1) b ∧
              IsMaxOn F S p.1))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Fatigue.logLik (PGWFatigue.shifted g p.1) p.2 b
      (∃! p, p ∈ Fatigue.domain ∧ IsMaxOn ell Fatigue.domain p) ↔
        ∃ p ∈ Fatigue.domain, IsMaxOn ell Fatigue.domain p) ∧
    (b = 1 →
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun z : ℝ × ℝ ↦ AE2Fatigue.likelihood (fun p : ℝ × ℝ ↦ ⟨p.1, b, -p.2⟩)
        (fun i : Fin 2 ↦ if i = 0 then 1 else 2) z (fun i ↦ if i = 0 then 0 else 1)
      ∃! z, z ∈ S ∧ IsMaxOn L S z)
```

</details>

### fpareto, scale+shape2+shape3

**Lean.** `UnivariateML.AE6ParetoContact.fpareto`. [Declaration](../../lean/UnivariateML/Family/AE6ParetoContact.lean#L140)

**Atlas claim.** Unique for almost every sample with at least five levels on the attained interior branch, and unique at the unit lower-end exponent on nonconstant samples. [Written evidence](2026-11-27-uniq-shape-math-report.md#fpareto-held-scaleshape2shape3)

**Reading.** The fit exists for nonconstant data at lower-end exponent at least one. Unit exponent gives an exact pointwise singleton at contact, and above one five levels give an almost-everywhere singleton.

**Scope.** The unit contact comparison is pointwise. At fixed unit exponent no positive threshold gap can tie the contact at the same upper shape. Above unit exponent only the strict chart enters the finite maximizing problem.

**Work.** Transported the weighted beta kernel to the physical gap chart, included the contact in the same maximizing problem at unit exponent, and proved all unit-branch winners have zero gap.

<details>
<summary>Lean statement</summary>

```lean
theorem fpareto (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {c l s : ℝ} (hc : 0 < c) (hl : 0 < l) (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c * l = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 ≤ c * l ∧ ∃ i, m < x i) ∧
      (c * l = 1 → (∃ i, m < x i) → (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
        ∀ p ∈ D, IsMaxOn L D p → p.2 = 0)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c * l = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint2FellerPareto.interiorLogLik g l v.1 c s v.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ 1 ≤ c * l ∧ ∃ i, m < x i)
```

</details>

### frechet, all free

**Lean.** `UnivariateML.AE6Frechet.all_free`. [Declaration](../../lean/UnivariateML/Family/AE6Frechet.lean#L493)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least seven levels. On two levels with a minimum minority, a winning finite shape-one fit is unique. Not unique in general: (0,1,r_F) at the exact crossing in the report has separated finite winners. [Written evidence](2026-11-27-uniq-shape-math-report.md#frechet-held-all-free)

**Reading.** The public shape-at-least-one branch uses the minimum-multiplicity and Gumbel criterion. For a two-level minimum minority all interior shapes lose, and the shape-one maximizer is the only finite winner if it reaches the Gumbel value. At seven levels the finite fit is almost everywhere unique when it exists.

**Scope.** Open. The exact three-level crossing at r_F and off-null separation from optimized Gumbel are not formalized. The two-level shape-one branch is settled, including equality.

**Work.** Proved the two-level profiled height formula, including the continuous reciprocal-shape-zero extension. The positive second derivative follows from the strict sinh inequality. Compared the endpoint Gumbel witness and the unique shape-one fit, then joined the three minimum-mass branches and weighted incidence.

<details>
<summary>Lean statement</summary>

```lean
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let N := Fintype.card (Σ i, Fin (w i))
      let k := Frechet.minimumCount g
      let D : Set AE3Frechet.Parameters := Ici 1 ×ˢ Frechet.domain
      let ell := fun p : AE3Frechet.Parameters ↦ Frechet.logLik g p.1 p.2.1 p.2.2
      (¬ BddAbove {v | ∃ a > 0, ∃ p ∈ Frechet.domain, Frechet.logLik g a p.1 p.2 = v}) ∧
      ((∃ p ∈ D, IsMaxOn ell D p) ↔
        2 * k < N ∧ ∃ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g 0 ≤ EVFrechet.profile g b) ∧
      (N < 2 * k → ¬ BddAbove (EVFrechet.fittedValues g)) ∧
      (N = 2 * k →
        let A := (N : ℝ) * (log 2 - 1) - 2 * ∑ i, log (g i)
        IsLUB (EVFrechet.fittedValues g) A ∧ (∀ v ∈ EVFrechet.fittedValues g, v < A) ∧
        Tendsto (Frechet.profile g 1) (𝓝[>] 0) (𝓝 A) ∧ EVFrechet.profile g 0 < A) ∧
      (2 * k < N →
        ((∀ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g b < EVFrechet.profile g 0) ↔
          IsLUB (EVFrechet.fittedValues g) (EVFrechet.profile g 0) ∧
            ¬ ∃ p ∈ D, IsMaxOn ell D p) ∧
        (∃! p : ℝ × ℝ, p ∈ Frechet.domain ∧
          IsMaxOn (fun q ↦ Frechet.logLik g 1 q.1 q.2) Frechet.domain p) ∧
        (∀ d > 0, (∀ i, x i = m ∨ x i = m+d) →
          ∃ q ∈ Frechet.domain,
            (∀ p ∈ Frechet.domain,
              IsMaxOn (fun v ↦ Frechet.logLik g 1 v.1 v.2) Frechet.domain p ↔ p = q) ∧
            ((∃ p ∈ D, IsMaxOn ell D p) ↔ EVFrechet.profile g 0 ≤ ell (1,q)) ∧
            ∀ p ∈ D, IsMaxOn ell D p ↔ EVFrechet.profile g 0 ≤ ell (1,q) ∧ p = (1,q)))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D : Set AE3Frechet.Parameters := Ici 1 ×ˢ Frechet.domain
      let ell := fun p : AE3Frechet.Parameters ↦ Frechet.logLik g p.1 p.2.1 p.2.2
      (∃! p, p ∈ D ∧ IsMaxOn ell D p) ↔
        2 * Frechet.minimumCount g < Fintype.card (Σ i, Fin (w i)) ∧
          ∃ b ∈ Ioc (0 : ℝ) 1, EVFrechet.profile g 0 ≤ EVFrechet.profile g b)
```

</details>

### frechet, sigma

**Lean.** `UnivariateML.AE6Frechet.held_sigma`. [Declaration](../../lean/UnivariateML/Family/AE6Frechet.lean#L82)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. At scale one, the sample with three zeros, four copies of 1/20, and one r_S has distinct global maximizing shapes on opposite sides of 6/5. Here r_S is the least crossing of the two certified interval maxima in [39,40]. [Written evidence](2026-11-27-uniq-shape-math-report.md#frechet-held-sigma) · [Written evidence](2026-11-25-frechet-math-report.md#fréchet-single-holds)

**Reading.** Nonconstant samples attain at fixed positive scale. The conditional threshold is unique at every fitted shape, including shape one. Constant data diverge and five levels give an almost-everywhere singleton on attainment.

**Scope.** Open. The exact held-scale r_S crossing, including all comparisons outside the two winning bands, is not formalized.

**Work.** Matched the physical moving-threshold chart with minimum gaps and reused compact superlevels and the conditional-threshold theorem. Located the exact rational weights and the interval certificate that would have to be verified in Lean.

<details>
<summary>Lean statement</summary>

```lean
theorem held_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {s : ℝ} (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Frechet.logLik g p.1 p.2 s
      let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
      ((∃ p ∈ D, IsMaxOn ell D p) ↔ ∃ i, m < x i) ∧
      ((∀ i, x i = m) → Tendsto (fun k ↦ ell (k, s)) atTop atTop) ∧
      ((∃ i, m < x i) → ∀ v, IsCompact (D ∩ ell ⁻¹' Ici v)) ∧
      ∀ k ≥ 1, ∃! d, d ∈ Ioi 0 ∧ IsMaxOn (fun e ↦ ell (k, e)) (Ioi 0) d) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let ell := fun p : ℝ × ℝ ↦ Frechet.logLik g p.1 p.2 s
      let D : Set (ℝ × ℝ) := Ici 1 ×ˢ Ioi 0
      (∃! p, p ∈ D ∧ IsMaxOn ell D p) ↔ ∃ i, m < x i)
```

</details>

### genbeta, shape2

**Lean.** `UnivariateML.AE6GenBeta.held_shape2`. [Declaration](../../lean/UnivariateML/Family/AE6GenBeta.lean#L83)

**Atlas claim.** For held shape2 above one, unique when attained for almost every sample on each count stratum with at least seven levels. At shape2=1 a nonconstant sample has the full ridge scale=max(x), shape1*shape3=1/mean(log(max(x)/x)). Not unique in general: at shape2=1, (1/2,1) has scale 1 and ridge rate 2/log 2. [Written evidence](2026-11-27-uniq-shape-math-report.md#genbeta-held-shape2)

**Reading.** Subunit upper shape spikes, constant samples collapse, and the unit upper shape has the complete closed-endpoint ridge including the specified two-level example. Above one the nuisance fit is unique at each fixed lower shape, and any attained fit is almost everywhere unique at seven levels.

**Scope.** Open. For superunit upper shape and nonconstant data, establish the shifted-gamma and moving-power height criterion and off-null separation from those faces.

**Work.** Proved the physical chart identity and transported the exact ridge, subunit divergence and constant collapse. Located the conditional nuisance theorem with both beta shapes fixed. The missing outer comparison requires compact confinement of the combined rate and endpoint distance, the two uniform beta-normalizer limits and a criterion that handles equal finite and face heights.

<details>
<summary>Lean statement</summary>

```lean
theorem held_shape2 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {q : ℝ}
    (_hq : 0 < q) :
    (∀ x : Fin n → ℝ, (∀ i, 0 < x i) → ∀ M, (∀ i, x i ≤ M) → (∃ i, x i = M) →
      let z := expanded w x
      let L := fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z v.1 v.2.1 q v.2.2
      (q < 1 → ¬ BddAbove (L '' (Ioi M ×ˢ Beta.domain))) ∧
      ((∀ i, x i = M) → ¬ BddAbove (L '' (Ioi M ×ˢ Beta.domain))) ∧
      (q = 1 → (∃ i, x i < M) → ∀ p ∈ Ici M ×ˢ Beta.domain,
        IsMaxOn L (Ici M ×ˢ Beta.domain) p ↔ p.1 = M ∧
          p.2.1 * p.2.2 = (Fintype.card (Σ i, Fin (w i)) : ℝ) /
            Endpoint2GeneralizedBeta.logDistanceSum z M) ∧
      (1 < q → (∃ i, x i < M) → ∀ p > 0,
        let D := Ioi (0 : ℝ) ×ˢ Ioi M
        let K := fun u : ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z u.2 p q u.1
        ∃! u, u ∈ D ∧ IsMaxOn K D u)) ∧
    (1 < q → 7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∀ i, 0 < x i) → ∀ M, (∀ i, x i ≤ M) → (∃ i, x i = M) →
      let z := expanded w x
      let D := Ioi M ×ˢ Beta.domain
      let L := fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik z v.1 v.2.1 q v.2.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ ∃ p ∈ D, IsMaxOn L D p) ∧
    (∀ p ∈ Ici (1 : ℝ) ×ˢ Beta.domain,
      let x : Fin 2 → ℝ := ![1/2, 1]
      IsMaxOn (fun v : ℝ × ℝ × ℝ ↦ Endpoint2GeneralizedBeta.logLik x v.1 v.2.1 1 v.2.2)
        (Ici 1 ×ˢ Beta.domain) p ↔ p.1 = 1 ∧ p.2.1 * p.2.2 = 2 / log 2)
```

</details>

### pareto4, scale+shape2

**Lean.** `UnivariateML.AE6ParetoContact.pareto4`. [Declaration](../../lean/UnivariateML/Family/AE6ParetoContact.lean#L206)

**Atlas claim.** Unique for almost every sample with at least five levels on the attained interior branch, and unique at the unit lower-end exponent on nonconstant samples. [Written evidence](2026-11-27-uniq-shape-math-report.md#pareto4-held-scaleshape2)

**Reading.** At unit power the included minimum contact is the unique pointwise fit on nonconstants. At higher power the finite fit is almost everywhere unique on each five-level chart. The criterion includes the constant and subunit exclusions.

**Scope.** The strict-threshold comparison at unit power is pointwise, using the same likelihood with the contact included.

**Work.** Restricted the Feller–Pareto result to unit lower beta shape and verified the Gamma recurrence giving equality with the Pareto IV threshold objective on the entire fitted domain.

<details>
<summary>Lean statement</summary>

```lean
theorem pareto4 (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {c s : ℝ} (hc : 0 < c) (hs : 0 < s) :
    (∀ (x : Fin n → ℝ) (m : ℝ), (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint3ParetoIV.thresholdLogLik g v.1 c s v.2
      ((∃ p ∈ D, IsMaxOn L D p) ↔ 1 ≤ c ∧ ∃ i, m < x i) ∧
      (c = 1 → (∃ i, m < x i) → (∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
        ∀ p ∈ D, IsMaxOn L D p → p.2 = 0)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ m, (∀ i, m ≤ x i) → (∃ i, x i = m) →
      let g := expanded w (fun i ↦ x i - m)
      let D := Ioi (0 : ℝ) ×ˢ (if c = 1 then Ici (0 : ℝ) else Ioi 0)
      let L := fun v : ℝ × ℝ ↦ Endpoint3ParetoIV.thresholdLogLik g v.1 c s v.2
      (∃! p, p ∈ D ∧ IsMaxOn L D p) ↔ 1 ≤ c ∧ ∃ i, m < x i)
```

</details>

### pgw, scale

**Lean.** `UnivariateML.AE6PGW.held_scale`. [Declaration](../../lean/UnivariateML/Family/AE6PGW.lean#L661)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. The nonconstant attained branch has a finite compact list of candidate shapes with unique profiled exponents. [Written evidence](2026-11-27-uniq-shape-math-report.md#pgw-held-scale)

**Reading.** The exact attainment criterion is nonconstant positive data with some observation below held scale. A compact competitive superlevel contains a finite stationary list and each shape has one conditional exponent. The exact threshold and collapse branches and the five-level singleton are included.

**Scope.** The stated claim is covered. The stationary list is the list above the profile-at-one witness, which contains every maximizer.

**Work.** Reused the joint log-product envelope to bound small and large shapes at held scale. Proved analyticity of the exponent profile by a nonsingular scalar nuisance score, used isolated analytic zeros on a compact set, and proved the two directions of the stationary comparison.

<details>
<summary>Lean statement</summary>

```lean
theorem held_scale (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {a : ℝ} (ha : 0 < a) :
    (∀ x : Fin n → ℝ, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y p.1 a p.2
      ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, x i < a) ∧
      (∀ v ≤ a, (∀ i, x i = v) →
        ∃ c : ℝ → ℝ, (∀ b, 0 < c b) ∧ Tendsto (fun b ↦ ell (b, c b)) atTop atTop) ∧
      ((∀ i, a ≤ x i) → (∃ i, a < x i) →
        ∃ k > 0, IsLUB (ell '' Weibull.domain) (AllFreePGW.thresholdLogLik y a k) ∧
          ∀ p ∈ Weibull.domain, ell p < AllFreePGW.thresholdLogLik y a k) ∧
      (∀ b > 0, ∃! c, c ∈ Ioi 0 ∧
        IsMaxOn (ShapeFacesPGW.logLik y b a) (Ioi 0) c) ∧
      ((∃ i j, x i ≠ x j) → (∃ i, x i < a) →
        ∃ (c F : ℝ → ℝ) (W S : Set ℝ),
          AnalyticOnNhd ℝ c (Ioi 0) ∧ AnalyticOnNhd ℝ F (Ioi 0) ∧
          (∀ b > 0, 0 < c b ∧ IsMaxOn (ShapeFacesPGW.logLik y b a) (Ioi 0) (c b) ∧
            F b = ell (b, c b)) ∧
          W = {b ∈ Ioi 0 | F 1 ≤ F b} ∧ S = {b ∈ W | deriv F b = 0} ∧
          IsCompact W ∧ S.Finite ∧ S.Nonempty ∧
          ∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p ↔
            p.1 ∈ S ∧ p.2 = c p.1 ∧ IsMaxOn F S p.1)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik (expanded w x) p.1 a p.2
      (∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        (∃ i j, x i ≠ x j) ∧ ∃ i, x i < a)
```

</details>

### pgw, shape

**Lean.** `UnivariateML.AE6PGW.held_shape`. [Declaration](../../lean/UnivariateML/Family/AE6PGW.lean#L324)

**Atlas claim.** Unique when attained for almost every sample on each count stratum with at least five levels. The finite stationary list and transformed Gompertz height give a comparison retaining any finite roots at an equal face height. [Written evidence](2026-11-27-uniq-shape-math-report.md#pgw-held-shape)

**Reading.** A finite compact stationary list gives the comparison against the transformed Gompertz envelope, retaining equality. At five free levels an attained fit is almost everywhere unique and strictly above the fitted face.

**Scope.** The stationary list excludes the analytic collar and the losing tail. Off-null face separation does not discard exact pointwise equality in the criterion.

**Work.** Joined the existing inverse-exponent analytic profile and physical Gompertz statements. Proved mixed score identification by cancelling the powered-data Jacobian and comparing the residual score limits at powered data zero. Applied mixed incidence and the derivative envelope to the physical fixed-count objectives.

<details>
<summary>Lean statement</summary>

```lean
theorem held_shape (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) {b : ℝ} (hb : 0 < b) :
    (∀ x : Fin n → ℝ, ∀ hx : ∀ i, 0 < x i,
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      let hN := AE6Counts.expanded_card_pos hw hn
      let hy : ∀ i, 0 < y i := fun _i ↦ hx _
      ∃ (F : ℝ → ℝ) (ε H : ℝ) (R : Set ℝ),
        AnalyticOnNhd ℝ F (Ici 0) ∧ EqOn F (PGWHeldShape.profile hN hy hb) (Ici 0) ∧
        0 < ε ∧ ε ≤ H ∧ (∀ h ∈ Ioo 0 ε, deriv F h ≠ 0) ∧
        (StrictMonoOn F (Ioo 0 ε) ∨ StrictAntiOn F (Ioo 0 ε)) ∧
        (∀ h > H, F h < F 0) ∧
        R = Icc ε H ∩ {h | deriv F h = 0} ∧ R.Finite ∧
        ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
          (∃ i j, x i ≠ x j) ∧ ∃ h ∈ R, F 0 ≤ F h) ∧
        ∃ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r ∧
          ((∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ↔
            (∃ i j, x i ≠ x j) ∧ ∃ a > 0, ∃ c > 0,
              deriv (fun s ↦ ell (s, c)) a = 0 ∧ deriv (fun s ↦ ell (a, s)) c = 0 ∧
              G r ≤ ell (a, c))) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let y := expanded w x
      let ell := fun p : ℝ × ℝ ↦ ShapeFacesPGW.logLik y b p.1 p.2
      let G := AllFreePGW.gompertzLogLik y b
      ((∃! p, p ∈ Weibull.domain ∧ IsMaxOn ell Weibull.domain p) ↔
        ∃ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p) ∧
      (∀ p ∈ Weibull.domain, IsMaxOn ell Weibull.domain p →
        ∀ r ∈ Ioi 0, IsMaxOn G (Ioi 0) r → G r < ell p))
```

</details>

### sn, all free

**Lean.** `UnivariateML.AE6SN.all_free`. [Declaration](../../lean/UnivariateML/Family/AE6SN.lean#L80)

**Atlas claim.** Unique for almost every attaining sample with at least 7 distinct observation levels. Not unique in general: (-1,0,0,0,0,0,1) has distinct reflected finite global maximizers. [Written evidence](2026-11-27-uniq-locscale-math-report.md#sn-held-all-free)

**Reading.** The larger moving half-normal height is the exact benchmark. Nonconstant samples with a finite witness reaching it attain. Constants are unbounded, and at seven free levels the attaining fit is almost everywhere a singleton.

**Scope.** Open. Establish the exact seven-observation reflected pair, the complete stationary slant list, and off-null comparison with the two free-scale half-normal faces.

**Work.** Transported the weighted log likelihood to the inverse-scale objective using the exact normalizing constant. Checked the reflected-winner theorem and the exact rational witness proof. Reflection needs a formal witness beating the optimized normal and both face values, which the existing theorem takes as input through the nonzero-slant winner.

<details>
<summary>Lean statement</summary>

```lean
theorem all_free (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ x : Fin n → ℝ,
      let z := expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let B := max (FinishSN.face z (z i)) (FinishSN.face z (z j))
        ((∃ p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧ ∃ p, B ≤ L p) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (range L)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p, IsMaxOn L univ p) ↔ ∀ p, L p < B) ∧
          ((¬ ∃ p, IsMaxOn L univ p) → IsLUB (range L) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        ((∃! p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧
          ∃ p, max (FinishSN.face z (z i)) (FinishSN.face z (z j)) ≤ L p))
```

</details>

### sn, omega

**Lean.** `UnivariateML.AE6SN.held_omega`. [Declaration](../../lean/UnivariateML/Family/AE6SN.lean#L504)

**Atlas claim.** Unique for almost every attaining sample with at least 5 distinct observation levels. Not unique in general: x=(-437,0,0,0,0,0,437) with omega=250 has distinct reflected finite global maximizers. [Written evidence](2026-11-27-uniq-locscale-math-report.md#sn-held-omega)

**Reading.** At held scale the moving half-normal values at the two extremes give the exact criterion. Every attained fit is almost everywhere unique and strictly above both face heights on a five-level stratum.

**Scope.** Open. The full stationary slant list and the exact reflected witness with scale 250 are not formalized.

**Work.** Proved both uniform slant-tail inequalities by a log-CDF tangent and a quadratic envelope. Confined all competitive locations and slants to a compact rectangle, proved face reachability, and proved off-null face separation with two noncontact scores and strict inverse Mills monotonicity.

<details>
<summary>Lean statement</summary>

```lean
theorem held_omega (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) {s : ℝ} (hs : 0 < s) :
    (∀ x : Fin n → ℝ,
      let z := expanded w x
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope z (z i) s))
          (log (SkewLSSN.halfNormalEnvelope z (z j) s))
        ((∃ p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
        ((¬ ∃ p, IsMaxOn L univ p) ↔ (∀ p, L p < F) ∧ IsLUB (range L) F)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := expanded w x
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 z (p.1, s)
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope z (z i) s))
          (log (SkewLSSN.halfNormalEnvelope z (z j) s))
        ((∃! p, IsMaxOn L univ p) ↔ ∃ p, F ≤ L p) ∧
        (Function.Injective x → ∀ p, IsMaxOn L univ p → F < L p))
```

</details>

## Generic tools

`AE6Counts` transports fixed-count sums and winners through replication, coordinate equivalences and strictly monotone objective changes. `AE6Compete` applies the compact-envelope derivative theorem on a disjoint union of candidate charts. The second theorem specializes it to positive multiplicities and analytic scalar kernels, so paired winners at equal height must have equal scores at every free level. [Count identities](../../lean/UnivariateML/Generic/AE6Counts.lean) · [Cross-chart comparisons](../../lean/UnivariateML/Generic/AE6Compete.lean)

<details>
<summary>AE6Compete.ae_cross_derivative</summary>

```lean
theorem ae_cross_derivative {μ : Measure E} [μ.IsAddHaarMeasure]
    {S : Set (P × E)} {T : Set (Q × E)}
    {L : P → E → ℝ} {K : Q → E → ℝ}
    {D : P → E → E →L[ℝ] ℝ} {G : Q → E → E →L[ℝ] ℝ}
    (hS : IsOpen S) (hT : IsOpen T)
    (hL : ContinuousOn (fun z : P × E ↦ L z.1 z.2) S)
    (hK : ContinuousOn (fun z : Q × E ↦ K z.1 z.2) T)
    (hD : ContinuousOn (fun z : P × E ↦ D z.1 z.2) S)
    (hG : ContinuousOn (fun z : Q × E ↦ G z.1 z.2) T)
    (hd : ∀ p x, (p, x) ∈ S → HasFDerivAt (L p) (D p x) x)
    (hg : ∀ q x, (q, x) ∈ T → HasFDerivAt (K q) (G q x) x) :
    ∀ᵐ x ∂μ, ∀ p q, UniqueAE.Winner S L x p → UniqueAE.Winner T K x q →
      L p x = K q x → D p x = G q x
```

</details>

<details>
<summary>AE6Compete.ae_weighted_cross_scores</summary>

```lean
theorem ae_weighted_cross_scores
    {U : Set (A × ℝ)} (hU : IsOpen U) {f : A × ℝ → ℝ} (hf : AnalyticOnNhd ℝ f U)
    {V : Set (C × ℝ)} (hV : IsOpen V) {g : C × ℝ → ℝ} (hg : AnalyticOnNhd ℝ g V)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (domain U) (likelihood f (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (domain V) (likelihood g (fun _ ↦ 0) w) x q →
      likelihood f (fun _ ↦ 0) w p x = likelihood g (fun _ ↦ 0) w q x →
      ∀ i, score f p (x i) = score g q (x i)
```

</details>

<details>
<summary>AE6Counts.sum_expanded</summary>

```lean
theorem sum_expanded (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE5Lomax.expanded w x j) = ∑ i, (w i : ℝ) * f (x i)
```

</details>

<details>
<summary>AE6Counts.exists_expanded_iff</summary>

```lean
theorem exists_expanded_iff {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (x : Fin n → ℝ)
    (P : ℝ → Prop) : (∃ j, P (AE5Lomax.expanded w x j)) ↔ ∃ i, P (x i)
```

</details>

<details>
<summary>AE6Counts.expanded_card_pos</summary>

```lean
theorem expanded_card_pos {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    0 < Fintype.card (Σ i, Fin (w i))
```

</details>

<details>
<summary>AE6Counts.nonconstant_expanded_iff</summary>

```lean
theorem nonconstant_expanded_iff {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) :
    (∃ i j, AE5Lomax.expanded w x i ≠ AE5Lomax.expanded w x j) ↔ ∃ i j, x i ≠ x j
```

</details>

<details>
<summary>AE6Counts.winner_equiv</summary>

```lean
theorem winner_equiv {P Q X : Type*} {S : Set (P × X)} {L : P → X → ℝ}
    {D : Set Q} {K : Q → ℝ} {x : X} (e : P ≃ Q) (f : ℝ → ℝ)
    (hf : StrictMono f) (hs : ∀ q, (e.symm q, x) ∈ S ↔ q ∈ D)
    (hL : ∀ q ∈ D, L (e.symm q) x = f (K q)) (q : Q) :
    UniqueAE.Winner S L x (e.symm q) ↔ q ∈ D ∧ IsMaxOn K D q
```

</details>

<details>
<summary>AE6Counts.existsUnique_iff_exists</summary>

```lean
theorem existsUnique_iff_exists {P : Type*} {R : P → Prop}
    (h : ∀ p q, R p → R q → p = q) : (∃! p, R p) ↔ ∃ p, R p
```

</details>
