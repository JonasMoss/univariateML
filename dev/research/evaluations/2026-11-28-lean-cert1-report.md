# TASK-575 exact certificates

The three atlas targets have joined Lean theorems. The Student theorem adds the prescribed twenty-observation counterexample to the general attainment criterion and strict-mass sufficient condition. The transformed-gamma theorems combine almost-everywhere uniqueness with the exact replicated-outlier exceptions. The forward theorem also proves attainment at the first finite/power equality, and the inverse theorem includes the finite stationary-list face comparison.

## Skew Student attainment

The sample is the translated integer sample divided by 152. The verified finite witness has join $77/200$, shape $41/20$, and widths $111713/10^6$ and $143348/10^6$. Lean proves its mean log likelihood exceeds $0.11909450$. The rational replay enclosed the height in $[11909451571157,11909452000037]/10^{14}$. The Lean theorem uses the lower comparison needed for the attainment proof. [Written Student criterion and examples](2026-11-27-checkable-math-report.md#sstd-held-all-free)

- **Two-piece normal.** A grid of 64 rational join cells certifies the face bound.
- **Two-piece shape two.** The replay visited 697 intervals and accepted 364 leaves. Lean checks the dual weights, their support and exact total mass, the comparison on each accepted cell, and the coverage of the whole join interval. The least margin against the common threshold in the fixed-point replay is $19268271/10^{14}$, about $1.9268\times10^{-7}$.
- **Oriented half profiles.** The Lean proof uses the three intervals $[2,4]$, $[4,8]$, and $[8,\infty]$ in each orientation, including the normal corner. This is a different cover from the 49-interval replay cited in the earlier report. The 697 intervals in this run count visits, while the prior report records 697 accepted cells for its cover.
- **Atomic collapse and pilot stencil.** The checked multiplicities imply strict subcritical mass. All six shapes and all 31 pilot joins are checked with arbitrary positive left and right widths using the dual width bound. A single rational shape-two face value at join $48/125$ exceeds the common pilot upper bound. The least margin from a pilot upper to that common bound is $258871271/(5\times10^{13})$ in the fixed-point replay.

The scripts `build/scratch/ct1_student.py` and `build/scratch/ct1_replay_fixed.py` generate and recheck the rational proposals. Floating-point optimization proposes weights and widths. Feasibility and every accepted comparison use exact rational or integer arithmetic. The Lean checks use 14 Taylor terms with powers-of-two range reduction and outward bounds, with the logarithm argument reduced to a $10^{12}$ fixed-point grid for the large cell tables. The gamma peak ratios use recurrence bounds. The certified data and its checks are in the Lean modules. The Python output is reproducibility evidence for the margins and the witness interval.

The initial monolithic certificate check was stopped after memory exceeded 6 GB. Splitting the rational checks into individual kernel decisions and using fixed-point logarithm evaluation resolved that issue. The successful first builds of the shape-two and remaining data modules took 254 and 159 seconds, respectively. Work on this target took about 75 minutes of active effort.

## Transformed-gamma first finite/power equality

The path has twelve observations and at most four distinct occupied levels, including repeated maxima at the junction. The cited report and atlas call it a “twelve-level” path. Its displayed data and the Lean cardinality bound give twelve observations. [Written path](2026-11-25-trgamma-math-report.md#exact-finitepower-equality-over-the-reals)

The path profile is jointly continuous up to the lognormal seam. The two faces are ordered strictly on $[0,2]$, the balanced start is strictly below the power face at every finite triple, and the shape-one witness at $h=2$ with physical power $\log(5/2)/\log 2$ strictly beats the power face. The formal proof uses this exact endpoint inequality in place of extracting an unspecified witness from the signed inward expansion. It verifies the negative third centered moment on the second leg as a separate statement. Uniform exclusion near zero and for large powers then puts every possible contact in one compact power interval. The least contact gives attainment at equality and strict loss for every finite triple earlier on the path. The reciprocal statement gives the finite/Pareto version.

The certified first contact is an exact real given by the least-crossing property. Binary64 representability and the number of finite winners at the contact remain open in the source. Work on the finite/face target took about 35 minutes of active effort.

## Canonical finite/finite crossing and inverse transfer

The rational selector from the written construction gives $(h_0,p_0)=(2,1)$ in base-two log units. A shape-one value certified with rational exponential bounds gives the strict inequality at that pair. A Jensen comparison with a balanced two-point cumulant excludes the first leg. Every admissible positive numerator-denominator tuple with sum at most five therefore equals $(2,1,1,1)$. [Written selection rules](2026-11-27-uniq-atlas-math-report.md#invtrgamma-held-all-free)

Lean selects the least integer separator $A>p_0$ satisfying the bulk tail test. It obtains an integer $D>A$ from uniform approach to the bulk power height and proves that the three strict tests persist for a positive integer replicate count. It then selects the least $(D,m)$ ordered by $D+m$, then by $D$. The weighted profile includes zero virtual outlier weight and uses a compact argument to preserve the tests at positive outlier weight. For integer $m$ this is the actual expanded sample with $m$ copies of each of the twelve entries and one appended log observation at 100.

The winning path parameter is the first equality of the low-power compact maximum and the supremum on the entire high-power ray. A uniform upper bound reduces that ray to a compact maximum. The two positive winning powers lie on opposite sides of $A$ and strictly beat both excluded faces. Reciprocation carries both winners, their distinct powers, and the exact selectors to the inverse sample. The number of other winners and binary64 representability remain open.

The joined theorems include ordinary samples of size at most two through nonattainment and all larger sizes through the almost-everywhere result. They restrict fixed counts to their positive-count subtype before applying Lebesgue measure, with three distinct observed values required by the stratum claim. The inverse stationary-list statement includes constants through unbounded likelihood and uses a non-strict face comparison to retain finite winners at equality. Work on the replicated crossing, reciprocity, and the two joined statements took about 50 minutes of active effort.

## Verification

The final workstation build ran from `dev/lean` via `/tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build` and succeeded with **9,192 jobs**. The log has linter warnings. The temporary imports were removed afterward and the umbrella file has an empty Git diff. The independent `#print axioms` check for the three joined theorems and the rational selector reported only `propext`, `Classical.choice`, and `Quot.sound`. No new Lean source contains a proof placeholder or native decision axiom.

The atlas check `python3 dev/tools/existence_atlas.py --check` passed through `run4`. The [Lean map](../existence-atlas/lean-map.d/lean-cert1.csv) contains all 24 public family theorems. Coverage entries are empty for independent grading.

## Public Lean statements

The signatures below are copied from the checked files. Each module link targets the corresponding declaration.

### `UnivariateML.CT1StudentWitness.sample_witness_lower`

The prescribed rational Student witness exceeds the certified likelihood threshold. [Lean source](../../lean/UnivariateML/Family/CT1StudentWitness.lean#L140)

```lean
theorem sample_witness_lower :
    AF3StudentCriterion.sampleWitness ∈ domain ∧
      exp (20 * (0.11909450 : ℝ)) <
        objective sample AF3StudentCriterion.sampleWitness
```

### `UnivariateML.CT1StudentWitness.normal_cover`

A rational join grid bounds the normal face on the twenty-observation sample. [Lean source](../../lean/UnivariateML/Family/CT1StudentWitness.lean#L299)

```lean
theorem normal_cover :
    ∀ c ∈ Set.Icc (0 : ℝ) 1, ∃ l r, c ∈ Set.Icc l r ∧
      ((∃ i, sample i < l) ∨ (∃ i, r < sample i)) ∧
      AF3StudentCriterion.normalCellUpper sample l r ≤ exp (20 * (0.11909450 : ℝ))
```

### `UnivariateML.CT1StudentWitness.exact_sample_attains`

The all-free Student fit attains on the exact twenty-observation sample. [Lean source](../../lean/UnivariateML/Family/CT1StudentWitness.lean#L686)

```lean
theorem exact_sample_attains :
    (∃ p ∈ domain, IsMaxOn (objective sample) domain p)
```

### `UnivariateML.CT1StudentWitness.pilot_misses`

An excluded shape-two value beats every pilot stencil point with arbitrary positive widths. [Lean source](../../lean/UnivariateML/Family/CT1StudentWitness.lean#L1013)

```lean
theorem pilot_misses : PilotMisses
```

### `UnivariateML.CT1StudentWitness.allFree_criterion_with_example`

The envelope criterion and strict-mass screen hold for every nonempty sample and the exact twenty-observation example attains despite missing the pilot stencil. [Lean source](../../lean/UnivariateML/Family/CT1StudentWitness.lean#L1043)

```lean
theorem allFree_criterion_with_example {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) :
    (((∃ p ∈ domain, IsMaxOn (objective x) domain p) ↔
      BddAbove (objective x '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objective x) p = 0 ∧ ∀ B, boundaryValue x hn B → B ≤ objective x p) ∧
    (∀ (lo hi : ℝ), (∀ i, x i ∈ Set.Icc lo hi) →
      (∀ y, 0 < TDist.exponent x y 2) →
      ∀ p ∈ domain, ∀ N D H : ℝ, max N (max D H) < objective x p →
      (∀ c ∈ Set.Icc lo hi, ∃ l r, c ∈ Set.Icc l r ∧
        ((∃ i, x i < l) ∨ (∃ i, r < x i)) ∧ normalCellUpper x l r ≤ N) →
      (∀ c ∈ Set.Icc lo hi, ∃ l r, c ∈ Set.Icc l r ∧ ∃ v : Fin n → ℝ,
        (∀ i, v i ∈ Set.Icc 0 1) ∧
        (∀ i, (if x i < l then l-x i else max (x i-r) 0) = 0 → v i = 0) ∧
        (∑ i, v i) = (n : ℝ)/3 ∧ dualCellUpper x l r v ≤ D) →
      (∀ (q : Option ℝ), (∀ q₀, q = some q₀ → 2 ≤ q₀) → ∀ left : Bool,
        ∃ a b L U, inHalfCell q a b ∧ halfCellCertified (halfDistances x hn left) a b L U H) →
      ∃ z ∈ domain, IsMaxOn (objective x) domain z)) ∧
      (∃ p ∈ domain, IsMaxOn (objective sample) domain p) ∧ PilotMisses
```

### `UnivariateML.CT1StudentCertificates.pilot_pass`

The rational dual feasibility and upper comparison pass at every pilot stencil point. [Lean source](../../lean/UnivariateML/Family/CT1StudentCertificates.lean#L2687)

```lean
theorem pilot_pass (i : Fin 6) (j : Fin 31) :
    DualPass (pilotShape i) (pilotJoin j) (pilotJoin j) (pilotPeak i) 0.118976
      (pilotWeights i j)
```

### `UnivariateML.CT1GammaUniqueness.trgamma_uniqueness`

Ordinary and occupied-stratum almost-everywhere uniqueness, the canonical replicated-outlier crossing, and attained first finite/power equality. [Lean source](../../lean/UnivariateML/Family/CT1GammaUniqueness.lean#L19)

```lean
theorem trgamma_uniqueness :
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        TransformedGamma.logLik x k' t' a' ≤ TransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ),
      let I := {i : Fin n // 0 < w i}
      let e := Fintype.equivFin I
      let count : Fin (Fintype.card I) → ℕ := fun j ↦ w (e.symm j).1
      ∀ᵐ x : Fin (Fintype.card I) → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ TransformedGamma.logLik
          (AE5Lomax.expanded count x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∃ a : ℕ, CT1ReplicatedOutlier.TailSeparator a ∧ (∀ a', CT1ReplicatedOutlier.TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      CT1ReplicatedOutlier.ReplicateTests a d m G ∧
      (∀ d' m', CT1ReplicatedOutlier.ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (CT1ReplicatedOutlier.sample t m) k p a +
            Gamma.avgLog (CT1ReplicatedOutlier.sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = CT1ReplicatedOutlier.replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k p a ≤
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k p a ≤
          TransformedGamma.logLik (CT1ReplicatedOutlier.sample h m) k₂ p₂ a₂) ∧
        CT1ReplicatedOutlier.replicatedNormal h m < F (h,p₁) ∧ CT1ReplicatedOutlier.replicatedPower h m < F (h,p₁)) ∧
    (∃ h ∈ Ioc (0 : ℝ) 2,
      CT1GammaPath.normalHeight h < CT1GammaPath.powerHeight h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h) k p a = CT1GammaPath.powerHeight h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h) k p a ≤ CT1GammaPath.powerHeight h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (CT1GammaPath.sample h') k p a < CT1GammaPath.powerHeight h')
```

### `UnivariateML.CT1GammaUniqueness.invtrgamma_uniqueness`

Ordinary and occupied-stratum almost-everywhere uniqueness, the canonical reciprocal crossing, and the finite stationary-list face comparison. [Lean source](../../lean/UnivariateML/Family/CT1GammaUniqueness.lean#L77)

```lean
theorem invtrgamma_uniqueness :
    (∀ {n : ℕ}, 3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
      let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
      let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik x p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → n ≤ 2 → (∀ i, 0 < x i) →
      ¬ ∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
        InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ),
      let I := {i : Fin n // 0 < w i}
      let e := Fintype.equivFin I
      let count : Fin (Fintype.card I) → ℕ := fun j ↦ w (e.symm j).1
      ∀ᵐ x : Fin (Fintype.card I) → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let D : Set AE3TrGamma.Parameters := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}
        let L := fun p : AE3TrGamma.Parameters ↦ InverseTransformedGamma.logLik
          (AE5Lomax.expanded count x) p.1 p.2.1 p.2.2
        (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (∃ a : ℕ, CT1ReplicatedOutlier.TailSeparator a ∧ (∀ a', CT1ReplicatedOutlier.TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      CT1ReplicatedOutlier.ReplicateTests a d m G ∧
      (∀ d' m', CT1ReplicatedOutlier.ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (CT1ReplicatedOutlier.sample t m) k p a +
            Gamma.avgLog (CT1ReplicatedOutlier.sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = CT1ReplicatedOutlier.replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      let y := InverseTransformedGamma.reciprocal (CT1ReplicatedOutlier.sample h m)
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₂ p₂ a₂) ∧
        CT1ReplicatedOutlier.replicatedNormal h m < F (h,p₁) ∧ CT1ReplicatedOutlier.replicatedPower h m < F (h,p₁)) ∧
    (∀ {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i),
      ∃ j : Fin n, (∀ i, x j ≤ x i) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ GG4InverseTransformedGamma.Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
                InverseTransformedGamma.logLik x k t a) ∧
              max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a))
```

### `UnivariateML.CT1ReplicatedOutlier.replicated_face_heights`

The weighted normal and power values equal the centered empirical face heights. [Lean source](../../lean/UnivariateML/Family/CT1ReplicatedOutlier.lean#L356)

```lean
theorem replicated_face_heights (h : ℝ) (m : ℕ) :
    let y := sample h m
    let V := Gamma.avg (fun i ↦ (log (y i)-Gamma.avgLog y)^2)
    replicatedNormal h m = -log (2*π)/2-log V/2-1/2 ∧
    replicatedPower h m = -1-log (100*log 2-Gamma.avgLog y)
```

### `UnivariateML.CT1ReplicatedOutlier.replicated_crossing`

The canonical integer selector and first branch-height equality yield separated finite winners above both faces on the exact replicated-outlier sample. [Lean source](../../lean/UnivariateML/Family/CT1ReplicatedOutlier.lean#L411)

```lean
theorem replicated_crossing :
    ∃ a : ℕ, TailSeparator a ∧ (∀ a', TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      ReplicateTests a d m G ∧
      (∀ d' m', ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (sample t m) k p a +
            Gamma.avgLog (sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (sample h m) k p a ≤
          TransformedGamma.logLik (sample h m) k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          TransformedGamma.logLik (sample h m) k p a ≤
          TransformedGamma.logLik (sample h m) k₂ p₂ a₂) ∧
        replicatedNormal h m < F (h,p₁) ∧ replicatedPower h m < F (h,p₁)
```

### `UnivariateML.CT1ReplicatedOutlier.reciprocal_replicated_crossing`

The canonical replicated-outlier selectors and first branch crossing give separated finite inverse transformed gamma global winners. [Lean source](../../lean/UnivariateML/Family/CT1ReplicatedOutlier.lean#L744)

```lean
theorem reciprocal_replicated_crossing :
    ∃ a : ℕ, TailSeparator a ∧ (∀ a', TailSeparator a' → a ≤ a') ∧
    ∃ d m : ℕ, ∃ G : ℕ → ℝ × ℝ → ℝ,
      ReplicateTests a d m G ∧
      (∀ d' m', ReplicateTests a d' m' G →
        d+m < d'+m' ∨ (d+m = d'+m' ∧ d ≤ d')) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, ∀ p > 0,
        IsGreatest {v | ∃ k > 0, ∃ a > 0,
          v = TransformedGamma.logLik (sample t m) k p a +
            Gamma.avgLog (sample t m)} (G m (t,p))) ∧
      (∀ m > 0, ∀ t ∈ Icc (0:ℝ) 2, G m (t,0) = replicatedNormal t m) ∧
      ∃ h ∈ Ioo (0:ℝ) 2,
      let A : ℝ := (a:ℝ)/log 2
      let F := G m
      let y := InverseTransformedGamma.reciprocal (sample h m)
      (0 < m) ∧
        IsLeast {t ∈ Icc 0 2 | sSup ((fun p ↦ F (t,p)) '' Icc 0 A) =
          sSup ((fun p ↦ F (t,p)) '' Ici A)} h ∧
      ∃ p₁ ∈ Ioo (0:ℝ) A, ∃ p₂ > A, ∃ k₁ > 0, ∃ k₂ > 0, ∃ a₁ > 0, ∃ a₂ > 0,
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₁ p₁ a₁) ∧
        (∀ k > 0, ∀ p > 0, ∀ a > 0,
          InverseTransformedGamma.logLik y k p a ≤
          InverseTransformedGamma.logLik y k₂ p₂ a₂) ∧
        replicatedNormal h m < F (h,p₁) ∧ replicatedPower h m < F (h,p₁)
```

### `UnivariateML.CT1ReplicatedOutlier.replicated_profile_upper`

The exact replicated-outlier centered profile has a uniform upper bound by the bulk profile at a rescaled gamma shape. [Lean source](../../lean/UnivariateML/Family/CT1ReplicatedOutlier.lean#L63)

```lean
theorem replicated_profile_upper (h : ℝ) {m : ℕ} (hm : 0 < m)
    {p k : ℝ} (hk : 0 < k) :
    let x := CT1GammaPath.sample h
    let y := sample h m
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    GBTTrGamma.scaleProfile y k p+Gamma.avgLog y ≤
      GBTTrGamma.scaleProfile x (w*k) p+Gamma.avgLog x-log w
```

### `UnivariateML.CT1ReplicatedOutlier.reciprocal_replicated_upper`

The uniform bulk-profile comparison transfers to the inverse likelihood on the exact reciprocal replicated-outlier sample. [Lean source](../../lean/UnivariateML/Family/CT1ReplicatedOutlier.lean#L97)

```lean
theorem reciprocal_replicated_upper (h : ℝ) {m : ℕ} (hm : 0 < m)
    {p k a : ℝ} (hp : 0 < p) (hk : 0 < k) (ha : 0 < a) :
    let x := CT1GammaPath.sample h
    let y := InverseTransformedGamma.reciprocal (sample h m)
    let w : ℝ := 12*(m : ℝ)/(12*(m : ℝ)+1)
    InverseTransformedGamma.logLik y k p a+Gamma.avgLog y ≤
      GBTTrGamma.scaleProfile x (w*k) p+Gamma.avgLog x-log w
```

### `UnivariateML.CT1GammaPath.path_card_le_four`

The twelve-observation path has at most four occupied levels, including ties at the junction. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L38)

```lean
theorem path_card_le_four (h : ℝ) : (Finset.univ.image (sample h)).card ≤ 4
```

### `UnivariateML.CT1GammaPath.first_rational_bulk_pair`

The first admissible rational path and power pair is (2,1) in base-two log units. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L578)

```lean
theorem first_rational_bulk_pair :
    (0 < 1 / log (2:ℝ) ∧
      0 < TransformedGamma.scale (sample 2) 1 (1 / log 2) ∧
      powerHeight 2 < TransformedGamma.logLik (sample 2) 1 (1 / log 2)
        (TransformedGamma.scale (sample 2) 1 (1 / log 2))) ∧
    (∀ h ∈ Icc (0:ℝ) 2, normalHeight h < powerHeight h) ∧
    ∀ (u v r s : ℕ), 0 < u → 0 < v → 0 < r → 0 < s →
      u+v+r+s ≤ 5 →
      ∀ k > 0, ∀ a > 0,
      powerHeight ((u:ℝ)/v) <
        TransformedGamma.logLik (sample ((u:ℝ)/v)) k (((r:ℝ)/s)/log 2) a →
      u = 2 ∧ v = 1 ∧ r = 1 ∧ s = 1
```

### `UnivariateML.CT1GammaPath.bulk_path_properties`

The bulk sample is continuous, the cutoff gap is bounded away from zero, and the balanced start is strictly below power. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L764)

```lean
theorem bulk_path_properties :
    (∀ i, Continuous (fun h ↦ sample h i)) ∧
    (∀ h ∈ Icc (0:ℝ) 2, 2*log 2 ≤ log (sample h 1)-Gamma.avgLog (sample h)) ∧
    (∀ h ∈ Icc (0:ℝ) 2, normalHeight h < powerHeight h) ∧
    (∀ k > 0, ∀ p > 0, ∀ a > 0, TransformedGamma.logLik (sample 0) k p a < powerHeight 0)
```

### `UnivariateML.CT1GammaPath.uniform_bulk_approach`

The finite bulk profiles approach the power height uniformly on the required segment. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L774)

```lean
theorem uniform_bulk_approach (L : ℝ × ℝ → ℝ)
    (hL : ∀ h ∈ Icc (0:ℝ) 2, ∀ p > 0, ∀ k > 0, ∀ a > 0,
      TransformedGamma.logLik (sample h) k p a ≤ L (h,p))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ B > 0, ∀ h ∈ Icc (0:ℝ) 2, ∀ p ≥ B, powerHeight h-ε < L (h,p)
```

### `UnivariateML.CT1GammaPath.continuous_power_on_segment`

The power height is continuous on the bulk crossing segment. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L853)

```lean
theorem continuous_power_on_segment : ContinuousOn powerHeight (Icc 0 2)
```

### `UnivariateML.CT1GammaPath.path_support`

The twelve-observation positive path is nonconstant and its second entry is a maximum. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L68)

```lean
theorem path_support (h : ℝ) (hh : h ∈ Icc (0 : ℝ) 3) :
    (∀ i, 0 < sample h i) ∧ (sample h 0 < sample h 1) ∧
    ∀ i, sample h i ≤ sample h 1
```

### `UnivariateML.CT1GammaPath.path_profile`

The nuisance-optimized profile is jointly continuous along the exact path and extends to the lognormal at zero power. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L138)

```lean
theorem path_profile :
    ∃ L : ℝ × ℝ → ℝ, ContinuousOn L (Icc 0 3 ×ˢ Ici 0) ∧
      (∀ h ∈ Icc (0 : ℝ) 3, L (h,0)=normalHeight h) ∧
      ∀ h ∈ Icc (0 : ℝ) 3, ∀ p > 0,
        (∃ k > 0, ∃ a > 0, TransformedGamma.logLik (sample h) k p a = L (h,p)) ∧
        ∀ k > 0, ∀ a > 0, TransformedGamma.logLik (sample h) k p a ≤ L (h,p)
```

### `UnivariateML.CT1GammaPath.path_moments`

The power height exceeds the normal height through h = 2, and the second leg has negative third centered moment. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L262)

```lean
theorem path_moments :
    (∀ h ∈ Icc (0 : ℝ) 2,
      (2-Gamma.avg (levels h))^2 * exp 1 <
        2*π * Gamma.avg (fun i ↦ (levels h i - Gamma.avg (levels h))^2)) ∧
    (∀ h ∈ Ioc (1 : ℝ) 3,
      Gamma.avg (fun i ↦ (levels h i - Gamma.avg (levels h))^3) < 0)
```

### `UnivariateML.CT1GammaPath.endpoint_above_power`

A fixed finite witness at h = 2 strictly exceeds the power face. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L305)

```lean
theorem endpoint_above_power :
    let x := sample 2
    let p := log (5/2)/log 2
    let P := log (log (x 1)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1
    0 < p ∧ 0 < TransformedGamma.scale x 1 p ∧
      P < TransformedGamma.logLik x 1 p (TransformedGamma.scale x 1 p)
```

### `UnivariateML.CT1GammaPath.first_finite_power_equality`

The first finite/power tie on the exact twelve-observation path attains with a finite global maximizer. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L644)

```lean
theorem first_finite_power_equality :
    ∃ h ∈ Ioc (0 : ℝ) 2,
      normalHeight h < powerHeight h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0,
        TransformedGamma.logLik (sample h) k p a = powerHeight h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (sample h) k p a ≤ powerHeight h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        TransformedGamma.logLik (sample h') k p a < powerHeight h'
```

### `UnivariateML.CT1GammaPath.reciprocal_first_finite_pareto_equality`

Reciprocation gives a finite global maximizer at the first finite/Pareto equality on the twelve-observation path. [Lean source](../../lean/UnivariateML/Family/CT1GammaPath.lean#L708)

```lean
theorem reciprocal_first_finite_pareto_equality :
    let Y := fun h ↦ InverseTransformedGamma.reciprocal (sample h)
    let P := fun h ↦ log (Gamma.avgLog (Y h)-log (Y h 1))⁻¹-Gamma.avgLog (Y h)-1
    let N := fun h ↦ -log (2*π)/2 -
      log (Gamma.avg (fun i ↦ (log (Y h i)-Gamma.avgLog (Y h))^2))/2-1/2-Gamma.avgLog (Y h)
    ∃ h ∈ Ioc (0 : ℝ) 2,
      N h < P h ∧
      (∃ k > 0, ∃ p > 0, ∃ a > 0, InverseTransformedGamma.logLik (Y h) k p a = P h) ∧
      (∀ k > 0, ∀ p > 0, ∀ a > 0, InverseTransformedGamma.logLik (Y h) k p a ≤ P h) ∧
      ∀ h' ∈ Ico (0 : ℝ) h, ∀ k > 0, ∀ p > 0, ∀ a > 0,
        InverseTransformedGamma.logLik (Y h') k p a < P h'
```
