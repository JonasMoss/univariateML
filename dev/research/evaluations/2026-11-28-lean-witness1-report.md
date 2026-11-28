# TASK-523 — Exact likelihood crossing witnesses

The folded-normal all-free claim now has a joined Lean statement in public location and standard deviation. The checked Fréchet, GEV and shifted Gompertz inequalities below discharge individual obligations in their named crossing proofs. Those crossings remain open in Lean. The atlas fragment maps six family declarations and leaves their coverage cells empty for review.

## Source discrepancies and scope

- **Held-scale Fréchet sample.** The 2026-11-27 shape-uniqueness summary writes `(0,1,r_S)`. The current atlas, the cited proof and the interval checker use **three zeros, four copies of 1/20 and one outlier**, with scale one. The Lean tail comparison uses the atlas sample. The atlas requires distinct shapes across the split. The available source cover does not count all winners in each band. [Summary](2026-11-27-uniq-shape-math-report.md#frechet-held-sigma) · [Detailed proof](2026-11-25-frechet-math-report.md#fréchet-single-holds)
- **Student family.** The five open atlas clauses concern two **different** fitted degrees of freedom at a global tie. The joint comparison includes `lst` held location at every positive df, and the scalar comparison varies df with both public mean and sd held. The likelihood's Gamma normalizer changes with df. An elementary kernel at a held df would certify a different witness. The existing held-df reflected examples in AE7 already cover their own claims. [Exact paths](2026-11-27-tfree-atlas-math-report.md#exact-crossing-proofs) · [AE7 review](2026-11-28-atlas-coverage13-report.md)
- **Cardinality and exact data.** The GEV held transitions, exponentiated Weibull and replicated Burr sources require separated co-winners and permit further winners. GEV all free and shifted Gompertz require exactly two. Several samples are real points specified by a least tie or a transition inside a rational bracket. Rational endpoints or a decimal approximation to the crossing do not specify a rational tie sample. The folded-normal claim requires a unique outlier parameter and at least two physical fits at it. [GEV proof](2026-11-25-gev-math-report.md) · [Shifted Gompertz proof](2026-11-25-sgomp-math-report.md) · [Folded normal proof](2026-11-25-foldnorm-math-report.md)

## Witness inventory and remaining obligations

The inventory was checked against AE6 through AE10, the corresponding atlas reviews and the current uniqueness rows. The source links give the precise data paths and comparisons. Effort is recorded by the proof reductions or formal checks made for each entry.

| Target and exact witness | Result and effort |
| --- | --- |
| **Fréchet, all free.** `(0,1,r_F)`, least tie in `[13/5,27/10]` of the reciprocal-shape intervals split at `13/20`. [Source](2026-11-25-frechet-math-report.md#fréchet) | **Open.** Traced the two compact profile heights and the shape-zero boundary used by the interval checker. Instantiation needs the joint Gumbel extension, signed nuisance-root brackets, both endpoint reversals, the uniform separator loss and the strictly inward score at zero. The seven-level finite/face separation is a separate open atlas clause. |
| **Fréchet, sigma.** Three zeros, four copies of `1/20`, and `r_S`, the least tie in `[39,40]` across the shape split `6/5`, at scale one. [Source](2026-11-25-frechet-math-report.md#fréchet-single-holds) | **Open.** Proved that every shape at least ten loses uniformly to the feasible unit-gap shape-one trial. Read the checker’s 357-cell, 631-cell and 3-cell covers. Still needed are uniform location-root brackets and certified height or derivative comparisons for the two endpoint covers and the separator. The first-crossing lemma then gives the least real tie once the profiles are restricted to compact physical windows and continuity is proved. |
| **Exponentiated Weibull, all free.** `(1^[510976],2^[513024],2^v_*)`, first crossing in `[2,20]` with log-data shape split at one. [Source](2026-11-25-expweibull-math-report.md#two-finite-local-maxima-and-an-exact-real-global-tie) | **Open.** Traced the finite/inverse profile join, the power cutoff, the 72-cell inward-score test and the 4,051-cell endpoint cover. The crossing needs those enclosures, the opposite endpoint comparison and joint continuity at the inverse-Weibull seam. Both excluded faces must lie below the common height. |
| **GEV, all free.** `(0,t_*,1,2-t_*)`, least zero in `[0.29494,0.29497]`. [Source](2026-11-25-gev-math-report.md#exactly-two-all-free-global-maxima) | **Open.** Checked the division of the exact proof into the Gumbel pivot and reflected-Weibull profiles. Need uniform nuisance-root inclusion, the all-free reverse-contact strip, exterior score exclusion, strict positive-window curvature and the two endpoint height bounds. The existing mixed comparison is almost everywhere and does not decide this sample. |
| **GEV, mu.** `(0,t_L,1,2-t_L)`, hold `mu=3t_L/4`, last strict-improvement transition on `[1/10000,1]`. [Source](2026-11-25-gev-math-report.md) | **Open.** Reduced the transition to a uniform superlevel on the moving held-location slice plus exclusion of reverse contact. The held-scale strip below uses a different comparison and does not transfer. The held-location endpoint checks, uniform strip and compact limit at the last strict improvement still need proofs. |
| **GEV, sigma.** `(0,r_S,r_S,r_S)`, scale one, first strict-improvement transition on `[4,100]`. [Source](2026-11-25-gev-math-report.md) | **Open.** Proved the upper endpoint comparison and the uniform strictly supported losing strip. The strip uses the tangent inequality for `exp` to avoid a derivative bound at contact. The lower endpoint needs the exact two-level all-free winner or a direct held-scale comparison at four. Also needed are common compact containment and passage to a global maximizer on the complementary branch at the first strict improvement. |
| **Shifted Gompertz, all free.** Nine ones and `M_*`, unique crossing in `[8.60,8.62]`. [Source](2026-11-25-sgomp-math-report.md#exact-separated-maxima-and-the-crossing) | **Open.** Lean verifies the lower sign by a rational trial with rate `39/40` and shape `7/5`. The older wide-bracket Lean result still supplies at least two winners in `(8.1,128)`. The narrow claim needs the upper endpoint profile bound, the certified rate signs and curvatures through the five listed intervals, and the decreasing profiled height difference to count crossings. |
| **Burr, all free.** Exponentials of `2^90` copies of each of `(0,0.23826q,7q/15,8q/15,8q/15,1,1)` and one log observation `-1`; least tie in `[0,1]`. [Source](2026-11-25-burr2-math-report.md#two-finite-global-maximizers-above-both-faces) | **Open.** Traced the band split at `1/8` and the placement of the lower winner below `2^-20`. The low-band witness, opposing endpoint comparisons, separator loss and both profile tail exclusions need formal inequalities that preserve the outlier weight `1/(7·2^90+1)`. |
| **Inverse Burr and Pareto IV, all free and min respectively; GB2 and Feller–Pareto at the indicated unit beta shape.** Reciprocal or original replicated Burr witness with threshold zero where applicable. [Source](2026-11-27-uniq-shape-math-report.md#invburr-held-all-free) · [Transfer review](2026-11-28-atlas-coverage14-report.md) | **Open.** Traced the density transfers and the reciprocal data-only Jacobian. All these examples depend on the unproved replicated Burr parent. The threshold-contact and stationary-component clauses in the review are distinct from that transfer. |
| **Burr, shape2.** Powered log levels `(0,5.1,r_*,8)`, crossing in `(5.99,6.02)`; also the separate unit-power Lomax example. [Source](2026-11-25-burr-math-report.md#held-power) | **Open for the powered crossing.** The unit-power Lomax tie and its reciprocal and threshold-zero variants are already represented in AE9. The powered example needs low- and high-rate confinement, the two endpoint height comparisons and strict monotonicity of their difference. |
| **Student, joint path.** `lst` all free and mu, `std` all free and mean. The six affine radii at both signs and counts `(300000,4000000,4000000,4800000,3100000,1)` are as tabulated in the source. Least tie on `[0,1]`, split at df 30. [Source](2026-11-27-tfree-atlas-math-report.md#joint-real-crossing) | **Open.** Rechecked the shared centered nuisance-score reduction. The unique scale root must be enclosed uniformly on each cell. The shape-dependent normalizer, endpoint signs, df-30 gap and both df tails need Lean inequalities. In particular the lower-tail proof is required at held `lst` location even below df one. |
| **Student, scalar path.** `std` mean+sd, mean zero and sd one; the source gives a different table of affine radii with the same counts. Least tie on `[0,1/8]`. [Source](2026-11-27-tfree-atlas-math-report.md#scalar-real-crossing) | **Open.** Traced the analytic simplification that removes the scale root. The varying Gamma ratio, endpoint reversals, uniform separator and both df tails still require exact comparisons. |
| **EMG, all free.** `X_n(ε;A_*(n,ε),-231/23,126/23)` from the exact moment equations and dyadic collars. [Source](2026-11-25-emg-math-report.md#two-finite-global-co-winners) | **Open.** Matched the two peak windows of the degree-six limiting polynomial to the existing window theorem. The moment-adjustment construction, differentiated likelihood expansion and uniform outside-window loss are the unformalized bridge to the finite two-root result. |
| **Skew normal, all free and omega.** `(-1,0,0,0,0,0,1)` all free and `(-437,0,0,0,0,0,437)` at scale 250. [Source](2026-11-25-sn-math-report.md#exact-finite-global-tie) · [Held scale](2026-11-27-uniq-locscale-math-report.md#sn-held-omega) | **Open.** Matched the reflection argument to the rational comparison at inverse scale `437/250`, slant `1/2` and scaled location `-357/1000`. Need the directed CDF bounds and normal/face domination in Lean so that an attained winner has nonzero slant. |
| **Normal–uniform convolution, all free and mu.** One each at `±1024` and `2^20-1` each at `±t_N`; first zero on `[0,10]`, with center zero when held. [Source](2026-11-25-bhatt-math-report.md#exact-crossings) | **Open.** Traced the optimized normal baseline and the width collar excluding the normal seam. The sparse-spike singleton at zero, Gaussian bounds at ten, uniform collar and optimized width-profile continuity need formal proofs. |
| **Normal–uniform convolution, sigma and mu+sigma.** `(-d_*,0^[19998],d_*)` with scale one, center zero when held, unique tie in `[332,333]`. [Source](2026-11-25-bhatt-math-report.md#held-sigma-with-exactly-two-widths-proved) | **Open.** Located the required curvature bounds on the small and large widths, the intermediate exclusions and the monotonic relative-height comparison. The Gaussian hazard derivative bound and the two Gaussian-mass endpoint comparisons are missing in Lean. |
| **Beta prime, all free.** Exponentials of `10^6(-1,(-s_*)^[10],s_*^[10],1)` at the first equality in `[0.81,0.83]`. [Source](2026-11-25-betapr-math-report.md) | **Open.** Identified the compact competitive rectangle and the hinge upper correction that must separate its heights from the common Gamma face. Reflection alone gives no exact four-way equality or two-winner count. The unit-shape reciprocal Lomax witnesses are separate results already in AE9. |
| **Transformed gamma and inverse, all free.** The twelve-level finite/power path, and the replicated variant with an extra base-two log observation 100, exponentiated or reciprocated. [Finite/power source](2026-11-25-trgamma-math-report.md#exact-finitepower-equality-over-the-reals) · [Replicated source](2026-11-27-uniq-atlas-math-report.md#invtrgamma-held-all-free) | **Open.** Followed the compact low/high-power split and the weighted cumulant inequality for the extra observation. Need a uniform Gamma-profile comparison, limits as replication grows, and strict bounds at the original and new cuts, including comparison with the lognormal face. |
| **Generalized gamma, all free and sigma.** `(1/4,(1/2)^[10000],2^[10000],4)` and `(1/4,4)` at scale one. [Source](2026-11-27-uniq-shape-math-report.md#gengamma-held-all-free) | **Open.** Located the reflection and normal-seam comparison. Need proof that a finite signed trial beats the normal in each named sample, that a finite point attains the resulting height, and for held scale that multiplicity persists on the stated two-observation region. |
| **Folded normal, all free.** Ninety-nine ones and the unique outlier `c_* > 5` giving a half-normal and positive-location winner. [Source](2026-11-25-foldnorm-math-report.md) | **Checked.** Transported the exact crossover and every branch of the existing AE9 result from variance to standard deviation. The two-sided transport preserves uniqueness of the outlier and keeps the exact singleton, threshold and positive-location expression on the zeros-plus-one-level branch. |

Coverage 16 also records Tukey lambda witness obligations beyond the named family queue. The reflected shape-five pair, both stated held-shape/scale pairs, the held-location uniform/nonuniform crossing and the wide-span held-scale reflected pair remain open here. Their proofs need the appropriate closed-support contact comparisons, including comparison against feasible shapes and locations outside the proposed maximizing sets. [Tukey lambda review](2026-11-28-atlas-coverage16-report.md) · [Written witnesses](2026-11-27-uniq-locscale-math-report.md#tlambda-held-all-free)

## Verification

The workstation build with all six W1 modules temporarily imported completed successfully with **8,794 Lake jobs**. The import lines were removed and the root diff was checked. The atlas checker exited zero with all W1 rows present. The W1 proofs contain no proof placeholders or native decision procedures.

## Checked Lean declarations

### `UnivariateML.W1Bounds.exp_mem_Icc`

Taylor enclosures at the endpoints transfer to the full interval by monotonicity. [Lean source](../../lean/UnivariateML/Generic/W1Bounds.lean#L13)

```lean
theorem exp_mem_Icc {a b x : ℝ} (hx : x ∈ Set.Icc a b)
    (ha : |a| ≤ 1) (hb : |b| ≤ 1) {n : ℕ} (hn : 0 < n) :
    Real.exp x ∈ Set.Icc
      ((∑ i ∈ range n, a ^ i / i.factorial) - |a| ^ n * (n.succ / (n.factorial * n)))
      ((∑ i ∈ range n, b ^ i / i.factorial) + |b| ^ n * (n.succ / (n.factorial * n)))
```

### `UnivariateML.W1Bounds.exp_mem_Icc_scaled`

Divide the argument by a positive integer to use the Taylor domain, then raise the nonnegative interval to that integer power. [Lean source](../../lean/UnivariateML/Generic/W1Bounds.lean#L26)

```lean
theorem exp_mem_Icc_scaled {a b x : ℝ} {m n : ℕ} (hx : x ∈ Set.Icc a b)
    (hm : 0 < m) (ha : |a / m| ≤ 1) (hb : |b / m| ≤ 1) (hn : 0 < n) :
    let lo := a / m
    let hi := b / m
    let err := fun u : ℝ ↦ |u| ^ n * (n.succ / (n.factorial * n))
    Real.exp x ∈ Set.Icc
      (max 0 ((∑ i ∈ range n, lo ^ i / i.factorial) - err lo) ^ m)
      (((∑ i ∈ range n, hi ^ i / i.factorial) + err hi) ^ m)
```

### `UnivariateML.W1Bounds.log_mem_Icc`

For an argument at least one, the rational transform and the logarithm series provide directed lower and upper bounds. [Lean source](../../lean/UnivariateML/Generic/W1Bounds.lean#L49)

```lean
theorem log_mem_Icc {x : ℝ} (hx : 1 ≤ x) (n : ℕ) :
    let t := (x - 1) / (x + 1)
    Real.log x ∈ Set.Icc
      (2 * ∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1))
      (2 * ((∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1)) +
        t ^ (2 * n + 1) / (1 - t ^ 2)))
```

### `UnivariateML.W1Crossing.first_crossing`

Joint continuity is needed only on the compact windows over the bracket. Endpoint reversals produce a least tie, and strict loss at the overlap and exterior identifies the entire global maximizing set. [Lean source](../../lean/UnivariateML/Generic/W1Crossing.lean#L37)

```lean
theorem first_crossing {X : Type*} [TopologicalSpace X] (F : ℝ → X → ℝ)
    {a b : ℝ} (hab : a < b) {L R D : Set X}
    (hL : IsCompact L) (hR : IsCompact R) (nL : L.Nonempty) (nR : R.Nonempty)
    (hLD : L ⊆ D) (hRD : R ⊆ D)
    (hCL : ContinuousOn (fun p : ℝ × X ↦ F p.1 p.2) (Icc a b ×ˢ L))
    (hCR : ContinuousOn (fun p : ℝ × X ↦ F p.1 p.2) (Icc a b ×ˢ R))
    (ha : sSup (F a '' R) < sSup (F a '' L))
    (hb : sSup (F b '' L) < sSup (F b '' R))
    (hloss : ∀ t ∈ Icc a b, ∀ x ∈ (D \ (L ∪ R)) ∪ (L ∩ R),
      F t x < max (sSup (F t '' L)) (sSup (F t '' R))) :
    ∃ t ∈ Ioo a b,
      IsLeast {s ∈ Icc a b | sSup (F s '' L) = sSup (F s '' R)} t ∧
      (∃ u ∈ L \ R, ∃ v ∈ R \ L, IsMaxOn (F t) D u ∧ IsMaxOn (F t) D v) ∧
      {x ∈ D | IsMaxOn (F t) D x} =
        {x ∈ L | IsMaxOn (F t) L x} ∪ {x ∈ R | IsMaxOn (F t) R x}
```

### `UnivariateML.W1Crossing.first_strict_improvement`

For a continuous difference with strict endpoint signs, the first point approached by strictly positive values is an interior zero. This is the transition specification needed when earlier tangential equalities are possible. [Lean source](../../lean/UnivariateML/Generic/W1Crossing.lean#L102)

```lean
theorem first_strict_improvement {g : ℝ → ℝ} {a b : ℝ} (hab : a < b)
    (hg : ContinuousOn g (Icc a b)) (ha : g a < 0) (hb : 0 < g b) :
    ∃ t ∈ Ioo a b, IsLeast (closure {s ∈ Icc a b | 0 < g s}) t ∧ g t = 0
```

### `UnivariateML.W1Frechet.held_sigma_tail`

Every shape at least ten on the specified held-scale path loses to shape one at public location minus one. The source uses a more closely optimized reference. The simpler trial suffices for this tail inequality. [Lean source](../../lean/UnivariateML/Family/W1Frechet.lean#L86)

```lean
theorem held_sigma_tail {r k d : ℝ} (hr : r ∈ Set.Icc 39 40) (hk : 10 ≤ k)
    (hd : 0 < d) :
    Frechet.logLik (sample r) k d 1 < Frechet.logLik (sample r) 1 1 1
```

### `UnivariateML.W1GEV.held_sigma_upper_endpoint`

At outlier 100, the feasible public fit with location zero, scale one and shape one beats every reverse exponential at scale one. [Lean source](../../lean/UnivariateML/Family/W1GEV.lean#L30)

```lean
theorem held_sigma_upper_endpoint :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else 100
    (0, 1) ∈ GEV.domain x 1 ∧
    ∀ μ, (μ, 1) ∈ GEV.domain x (-1) →
      GEV.logLik x (-1) (μ, 1) < GEV.logLik x 1 (0, 1)
```

### `UnivariateML.W1GEV.held_sigma_contact_collar`

At any upper-endpoint gap between zero and the explicit collar radius, negative-interior-shape fits lose to the reverse member on the whole held-scale path. [Lean source](../../lean/UnivariateML/Family/W1GEV.lean#L114)

```lean
theorem held_sigma_contact_collar {r a δ : ℝ} (hr : r ∈ Icc 4 100) (ha : 1 < a)
    (hδ : 0 < δ) (hsmall : δ ≤ exp (-1000)) :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else r
    GEV.logLik x (-1 / a) (r + δ - a, 1) < GEV.logLik x (-1) (r - 1, 1)
```

### `UnivariateML.W1GEV.held_sigma_losing_strip`

An explicit strip just above shape minus one loses uniformly at every strictly supported location. The near-contact result handles the small gaps. At larger gaps the likelihood penalty of moving the reverse endpoint dominates the possible interior-shape improvement. [Lean source](../../lean/UnivariateML/Family/W1GEV.lean#L135)

```lean
theorem held_sigma_losing_strip {r a δ : ℝ} (hr : r ∈ Icc 4 100) (ha : 1 < a)
    (hstrip : a ≤ 1 + exp (-1000) / 100) (hδ : 0 < δ) :
    let x : Fin 4 → ℝ := fun i ↦ if i = 0 then 0 else r
    GEV.logLik x (-1 / a) (r + δ - a, 1) < GEV.logLik x (-1) (r - 1, 1)
```

### `UnivariateML.W1ShiftedGompertz.lower_endpoint`

The exact sample at 8.60 favors the positive-shape side. A rational trial suffices to defeat every exponential rate, so the proof avoids solving the positive-shape nuisance score at this endpoint. [Lean source](../../lean/UnivariateML/Family/W1ShiftedGompertz.lean#L51)

```lean
theorem lower_endpoint :
    let x : Fin 10 → ℝ := fun i ↦ if i = 0 then 43 / 5 else 1
    ∀ b > 0, logLik x b 0 < logLik x (39 / 40) (7 / 5)
```

### `UnivariateML.W1FoldedNormal.all_free`

For the all-free atlas row, this joins exact attainment and constant divergence, almost-everywhere uniqueness with any fixed zero count and two distinct positive levels, the pointwise one-positive-level rule with zeros, and the uniquely specified half-normal crossover. Both coordinates of a witness are public parameters. The variance appears only inside the log likelihood and in the formulas converted by square roots. [Lean source](../../lean/UnivariateML/Family/W1FoldedNormal.lean#L61)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (k : ℕ) :
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun {N : ℕ} (x : Fin N → ℝ) (p : ℝ × ℝ) ↦ FoldedNormal.logLik x p.1 (p.2 ^ 2)
    (∀ {N : ℕ}, 0 < N → ∀ x : Fin N → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, x i ≠ x j) ∧
      ((∀ i j, x i = x j) → ¬ BddAbove ((L x) '' S))) ∧
    (let W := Fin.append (fun _ : Fin 1 ↦ k) w
     let z := fun x ↦ AE5Lomax.expanded W (Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x)
     ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i < x j) →
       ∃! p, p ∈ S ∧ IsMaxOn (L (z x)) S p) ∧
    (∀ {N : ℕ}, 0 < N → ∀ (x : Fin N → ℝ) (v : ℝ), 0 < v →
      (∀ i, x i = 0 ∨ x i = v) → (∃ i, x i = 0) → (∃ i, x i = v) →
      let f := FoldedNormal.avg (fun i ↦ x i / v)
      (∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
      (IsMaxOn (L x) S (0, sqrt (v ^ 2 * f)) ↔ f ≤ 1 / 3) ∧
      (1 / 3 < f → ∃ u ∈ Ioo (0 : ℝ) 1, (1 - u / artanh u) / u ^ 2 = f ∧
        {p ∈ S | IsMaxOn (L x) S p} = {(v * (f * u), sqrt (v ^ 2 * (f - (f * u) ^ 2)))})) ∧
    (∃! c, c ∈ Ioi (5 : ℝ) ∧
      let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
      (0, sqrt (FoldedNormal.m₂ x)) ∈ S ∧
        IsMaxOn (L x) S (0, sqrt (FoldedNormal.m₂ x)) ∧
        ∃ μ > 0, ∃ σ > 0, IsMaxOn (L x) S (μ, σ))
```

