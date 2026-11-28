# Almost-everywhere uniqueness for slash and skew-t

TASK-519 · 2026-11-28 · baseline `02cc8e79`

Lean checks the weighted finite-uniqueness conclusion and an exact attainment join for all eleven regimes. Each a.e. assertion uses the Lebesgue measure of the occupied observation levels at fixed counts. The proofs separate every represented face height, including moving contacts and infinite-slant critical traces, from an attained finite fit off a null set wherever the atlas comparison applies. For the masks holding both df and location, the stronger pointwise critical and half-face comparisons suffice. [Atlas mapping](../existence-atlas/lean-map.d/lean-ae11.csv)

## Scope and source discrepancies

- The atlas's skew-t rows `alpha` and `xi` also ask for the exact paired Student crossing and the singleton at the symmetric \(2^{128}\) sample. The checked statements give the zero-slant nuisance singleton and the paired maximizing-set transfer, respectively. The source's six-radius path uses interval certificates on shape windows and both tails. Lean still needs those bounds and the separate exact centered-sample shape comparison. [Paired crossing source](2026-11-27-tfree-atlas-math-report.md#joint-real-crossing) · [Centered and paired claims](2026-11-27-uniq-locscale-math-report.md#st-held-xi)
- For `alpha+xi`, the existing public crossing theorem supplies two separated global winners at df one. Its supporting proof uses a private strict domination theorem for every df above one. The new public join gives the two winners. The universal df-one clause remains open in that statement. [Crossing theorem and its private comparison](../../lean/UnivariateML/Family/Student2SkewWitness.lean#L1063)
- Slash's equality-inclusive criterion applies at every sample where a finite point reaches the critical height. The new witnesses certify local competition above collapse and the exact paired loss. The separate max-defined finite/collapse equality sample in the written proof still lacks a Lean construction. [Equality construction](2026-11-25-slash-math-report.md#exact-examples-of-all-three-outcomes)
- The `alpha+nu+xi` join covers critical loss, the positive-exponent criterion and the separation witness. The full finite root inventory in the cited derivation still needs endpoint signs for the analytic scale score at positive exponent. Analyticity and limits of the likelihood alone do not give those signs. [Scale-score derivation](2026-11-27-uniq-locscale-math-report.md#st-held-alphanuxi)
- The latest all-free and held-location skew-t attainment criteria are available in Lean. The earlier AE5 inventory left those criterion references blank. The joins use `fitted_all_free_decision` and `held_location_decision`. The older held-slant/df/location comparison admits a critical-equality alternative. The strict scale-loss proof shows that alternative cannot attain. [Inventory](2026-11-28-lean-ae5-data/claims.csv) · [Attainment declarations](../../lean/UnivariateML/Family/Student2Skew.lean)
- The strict statements compare the heights represented in the Lean face sets. For each moving critical atom the proof also gives a strict upper bound uniform in the displacement and slant. A strict comparison to an aggregate `sSup` of an entire face set would additionally require an attained representative or a closure argument for that supremum. The exact pointwise existence criteria retain their weak inequalities, including equality.

## Shared work

In slash, the log density is the logarithm of a positive analytic factor times the divided difference of \(1-e^{-t}\). Extending that quotient through zero gives joint analyticity in location, scale and the observation. The moving half-mass trace has logarithmic derivative \(-2/(y-b)\) off the atom. Equality of heights forces equality of the noncontact scores almost everywhere. The three incidence coordinates are the two finite coefficients and the atom, while a five-level sample leaves four noncontact equations.

In skew-t, write the standardized Student CDF at moving shape as one half plus a rescaled integral on \([0,1]\). The fitted Student mass lemma supplies the normalization at the CDF's shape \(\nu+1>1\). The integral proof takes a logarithm around a positive reference in the sup-norm algebra of continuous integrands, applies the analytic exponential and integrates by a continuous linear functional. The remaining Gamma normalizer, square root and logarithm arguments are analytic locally. Taking the spatial derivative gives joint score analyticity, including at zero residual. [Compact integral](../../lean/UnivariateML/Generic/AE11CompactIntegral.lean)

Weighted sums are exactly the logs of the physical products. A held location may carry any fixed count, including zero. Each moving-df chart uses \(\nu=1+r^2\), and the class comparison identifies the physical coefficients, so both chart preimages at an interior shape represent the same fit. Constant data remain in the pointwise attainment statements. The occupied-level equivalence removes zero-count coordinates in an uncompressed representation and preserves every replicated observation up to permutation. Empty physical samples are outside the nonempty attainment criteria. [Count compression](../../lean/UnivariateML/Generic/AE11Occupied.lean)

The finite/normal comparison uses incidence with the sum of the two parameter dimensions. For an oriented half face, the supported sample extreme gives a dominating location at the same scale and shape. Differentiating at that moving sample coordinate gives the ordinary half-model score at every other level. A coincident half-Student germ forces zero slant and the same Student kernel, at which the oriented height strictly exceeds the finite height. The skew-normal tail comparison excludes coincident half-normal germs. [Cross-chart comparison](../../lean/UnivariateML/Generic/AE11Cross.lean) · [Moving anchor](../../lean/UnivariateML/Generic/AE11MovingKernel.lean)

At a moving critical atom, the log trace consists of the weighted log distances plus a constant on each count and sign chart. The proof takes a reference sample with unit noncontact distances and bounds the supremum of those constants. Incidence compares the resulting moving height with the finite envelope. The divergent-slant critical trace is a limit of the finite displacement and slant traces. At fixed location the corresponding log-distance calculation uses the always-pinned observations in the offset. [Moving power trace](../../lean/UnivariateML/Generic/AE11MovingPower.lean)

## Effort by target

| Family and hold | Threshold | Proof work |
| --- | ---: | --- |
| slash all free | 5 levels | Removed the zero-residual singularity, transferred the product likelihood, compared each moving critical atom, and joined the paired and off-point comparisons. |
| slash sigma | 3 levels | Applied the one-dimensional chart, used radial monotonicity to put maxima in the sample hull, used isolation of the analytic score zeros to obtain the full stationary list, and joined the open reflected construction. |
| st all free | 9 levels | Applied the four-coordinate fitted chart. Compared the normal, both oriented positive-scale faces and both finite- and infinite-slant critical layers. Joined the reflected example and the unrestricted-df divergence. |
| st alpha | 7 levels | Applied the three-coordinate fixed-slant chart, compared its normal and moving critical faces, and proved the fixed-df nuisance singleton at zero slant and strict masses. |
| st alpha+nu | 5 levels | Applied the two-coordinate chart at every positive held df, compared the moving critical trace and transported the full Cauchy arc for arbitrary balanced two-level samples. |
| st alpha+nu+xi | 3 free noncontacts | Applied one scale coordinate with the pinned contribution. Removed the critical case from attainment by the strict scale loss and joined the exact separated crossing. |
| st alpha+xi | 5 free noncontacts | Applied two coordinates with the pinned contribution. Compared the same-hold normal and vertical critical trace and joined the two exact df-one winners. |
| st nu | 7 levels | Applied the three-coordinate chart at any positive held df. Compared both half-Student orientations, finite and infinite slant at critical collapse, and joined the reflected sample at df one. |
| st nu+xi | 5 free noncontacts | Applied two coordinates with pinned observations and proved every listed face has height zero at an attained fit. Joined the pointwise paired singleton. |
| st omega | 7 levels | Applied three coordinates at fixed positive scale. Compared the normal and all oriented positive-scale faces, established constant-sample nonattainment and joined the reflected sample at the specified scale. |
| st xi | 7 free noncontacts | Applied three coordinates with the pinned contribution. Reduced attained data to mixed signs, compared the remaining normal and vertical critical faces, and identified the maximizing set on paired data with the Student shape–scale set. |

## Verification

- Direct `lake env lean` checks passed for the new modules on the workstation through the shared one-slot lock.
- The temporary-import `lake build` completed successfully with **8776 jobs** on the workstation. The build reused the Mathlib cache. The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- `python3 dev/tools/existence_atlas.py --check` passed with all eleven requested regime keys. The new map leaves `coverage` empty.
- The axiom audit of all eleven family declarations and the shared lemmas reported `Classical.choice`, `Quot.sound`, `propext`.

## Public family statements

### slash all free

On each fixed-count chart with at least 5 occupied levels, an attaining fit is almost everywhere unique. Exact joint attainment, conditional scale, paired loss and off-point examples. Strict critical-collapse comparison on distinct-level charts. [UnivariateML.AE11Slash.all_free](../../lean/UnivariateML/Family/AE11Slash.lean#L534)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let N := Fintype.card (Σ i, Fin (w i))
    let D := (univ : Set ℝ) ×ˢ Ioi (0 : ℝ)
    let X := AE5Lomax.expanded w
    let L := fun x p ↦ likelihood (X x) p.1 p.2
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    let k := fun x b ↦ ties (fun i ↦ X x i - b)
    (0 < n → ∀ x, (∃ p, M x p) ↔
      (∀ b, 2 * k x b ≤ N) ∧
      ∃ p ∈ D, ∀ b, N = 2 * k x b → collapseValue (X x) b ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, Function.Injective x →
      ∀ p, M x p → (∀ q, M x q → q = p) ∧
        ∀ b, N = 2 * k x b → collapseValue (X x) b < L x p) ∧
    (∃ p q : ℝ × ℝ, p.1 < 0 ∧ 0 < q.1 ∧ 0 < p.2 ∧ 0 < q.2 ∧
      IsLocalMax (fun z : ℝ × ℝ ↦ likelihood Student2Slash.offPointSample z.1 z.2) p ∧
      IsLocalMax (fun z : ℝ × ℝ ↦ likelihood Student2Slash.offPointSample z.1 z.2) q) ∧
    (let x := Student2Slash.offPointSample
     collapseValue x 0 < likelihood x (-1/625) (1/5) ∧
       collapseValue x 0 < likelihood x (9/2) (7/2) ∧
       ∀ s > 0, likelihood x 0 s < collapseValue x 0) ∧
    (0 < n → ∀ x b, 2 * k x b < N →
      ∃! s, 0 < s ∧ IsMaxOn (likelihood (X x) b) (Ioi 0) s) ∧
    (0 < n → ∀ x : Fin n → ℝ, ∀ {r : ℕ}, 0 < r → ∀ (d : Fin r → ℝ),
      (∀ i, 0 < d i) → ∀ (e : Fin r × Fin 4 ≃ Fin N) (b : ℝ),
      (∀ i, X x (e (i, 0)) = b ∧ X x (e (i, 1)) = b ∧
        X x (e (i, 2)) = b - d i ∧ X x (e (i, 3)) = b + d i) →
      ¬ ∃ p, M x p)
```

### slash sigma

On each fixed-count chart with at least 3 occupied levels, an attaining fit is almost everywhere unique. Unconditional attainment on nonempty samples, the complete stationary-location set in the sample hull and the open reflected examples. [UnivariateML.AE11Slash.held_scale](../../lean/UnivariateML/Family/AE11Slash.lean#L268)

```lean
theorem held_scale {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (s : ℝ) (hs : 0 < s) :
    (0 < n → ∀ x : Fin n → ℝ,
      let X := AE5Lomax.expanded w x
      let L := fun m ↦ likelihood X m s
      let R := {m ∈ Icc (sInf (range X)) (sSup (range X)) |
        deriv (fun t ↦ log (L t)) m = 0}
      (∃ m, IsMaxOn L univ m) ∧ R.Finite ∧
        ∀ m, IsMaxOn L univ m ↔ m ∈ R ∧ ∀ r ∈ R, L r ≤ L m) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! m,
      IsMaxOn (fun r ↦ likelihood (AE5Lomax.expanded w x) r s) univ m) ∧
    (∀ b h : ℝ, 4*s < h → ∃ m : ℝ, m ≠ b ∧
      IsMaxOn (fun u ↦ likelihood ![b-h,b+h] u s) univ m ∧
      IsMaxOn (fun u ↦ likelihood ![b-h,b+h] u s) univ (2*b-m)) ∧
    (∃ m : ℝ, m ≠ -m ∧
      IsMaxOn (fun u ↦ likelihood ![-100,100] u 1) univ m ∧
      IsMaxOn (fun u ↦ likelihood ![-100,100] u 1) univ (-m))
```

### st all free

On each fixed-count chart with at least 9 occupied levels, an attaining fit is almost everywhere unique. Exact fitted-domain criterion, unrestricted positive-df divergence, strict comparison to every listed face height and the exact reflected sample. [UnivariateML.AE11Skew.all_free](../../lean/UnivariateML/Family/AE11Skew.lean#L2356)

```lean
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := {p : Coefficients | 0 < p.2.1 ∧ 1 ≤ p.2.2.1}
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (∀ b, 2 * TDist.multiplicity (X x) b ≤ N) ∧ ∃ p ∈ D,
        ((1 < p.2.2.1 ∧ fderiv ℝ (fun q ↦ log (fitValue (X x) q)) p = 0) ∨
          (p.2.2.1 = 1 ∧ ∀ b a β, 0 < a → likelihood (X x) b 1 β a ≤ fitValue (X x) p)) ∧ sSup (fittedFaces (X x)) ≤ fitValue (X x) p) ∧
    (9 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ fittedFaces (X x), z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none none none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s q α : ℝ, (m,s,q,α) ∈ D ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,q,α) ∧ IsMaxOn L D (-m,s,q,-α)) ∧
    (0 < N → ∀ x, ¬ BddAbove
      ((fun p : ℝ × ℝ × ℝ × ℝ ↦ likelihood (X x) p.1 p.2.1 p.2.2.1 p.2.2.2) ''
        {p | 0 < p.2.1 ∧ 0 < p.2.2.2}))
```

### st alpha

On each fixed-count chart with at least 7 occupied levels, an attaining fit is almost everywhere unique. Exact criterion, strict comparison to the same-slant normal and moving collapse, and the zero-slant conditional nuisance singleton. [UnivariateML.AE11Skew.held_alpha](../../lean/UnivariateML/Family/AE11Skew.lean#L2604)

```lean
theorem held_alpha {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α : ℝ) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := fixedSlantDomain none none
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b 1) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α none none p ∧
        sSup (fixedSlantFaces (X x) α none none) ≤ L x p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → Function.Injective x →
        ∀ z ∈ fixedSlantFaces (X x) α none none, z < L x p) ∧
    (0 < N → ∀ x ν, 1 ≤ ν → (∀ b, 2 * TDist.multiplicity (X x) b < N) →
      ∃! p : ℝ × ℝ, 0 < p.2 ∧
        IsMaxOn (fun r : ℝ × ℝ ↦ likelihood (X x) r.1 ν 0 r.2) (univ ×ˢ Ioi 0) p)
```

### st alpha+nu

On each fixed-count chart with at least 5 occupied levels, an attaining fit is almost everywhere unique. Exact criterion and collapse comparison. The balanced zero-slant Cauchy argmax is given at any two distinct levels and at the exact unit pair. [UnivariateML.AE11Skew.held_alpha_nu](../../lean/UnivariateML/Family/AE11Skew.lean#L2660)

```lean
theorem held_alpha_nu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α q : ℝ) (hq : 0 < q) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := fixedSlantDomain none (some q)
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b q) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α none (some q) p ∧
        sSup (fixedSlantFaces (X x) α none (some q)) ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → Function.Injective x →
        ∀ z ∈ fixedSlantFaces (X x) α none (some q), z < L x p) ∧
    (∀ p : ℝ × ℝ,
        (p ∈ Cauchy.domain ∧
      IsMaxOn (fun q : ℝ × ℝ ↦ likelihood ![-1,1] q.1 1 0 q.2) Cauchy.domain p) ↔
      0 < p.2 ∧ p.1^2+p.2^2 = 1) ∧
    (0 < N → ∀ x a b, a < b → 2 * TDist.multiplicity (X x) a = N →
      (∀ i, X x i = a ∨ X x i = b) → ∀ p : ℝ × ℝ,
      (p ∈ Cauchy.domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ likelihood (X x) q.1 1 0 q.2)
        Cauchy.domain p) ↔
        a < p.1 ∧ p.1 < b ∧ 0 < p.2 ∧ p.2^2 = (p.1-a)*(b-p.1))
```

### st alpha+nu+xi

On each fixed-count chart with at least 3 free noncontact levels, an attaining fit is almost everywhere unique. Positive-exponent criterion, strict loss from the critical trace at every positive scale and the exact separated global-scale crossing. [UnivariateML.AE11Skew.held_alpha_nu_xi](../../lean/UnivariateML/Family/AE11Skew.lean#L2247)

```lean
theorem held_alpha_nu_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m α q : ℝ) (hq : 0 < q) (k : ℕ) :
    let X := fun x ↦ physical w x k m
    let M := fun x a ↦ 0 < a ∧ IsMaxOn (likelihood (X x) m q α) (Ioi 0) a
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      (∃ a, M x a) ↔ 0 < TDist.exponent (X x) m q) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∃ a, M x a) → ∃! a, M x a) ∧
    (let A : ℝ := 2^20
    let R : ℝ := 2^50000
    ∃ D ∈ Ioo (1024*A) ((2:ℝ)^150*A), ∃ u v : ℝ,
      0 < u ∧ u < 8*A ∧ 8*A < v ∧
      IsMaxOn (StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 1 A) (Ioi 0) u ∧
      IsMaxOn (StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 1 A) (Ioi 0) v) ∧
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      TDist.exponent (X x) m q = 0 →
      ∀ a > 0, likelihood (X x) m q α a < collapseTrace (X x) m q α)
```

### st alpha+xi

On each fixed-count chart with at least 5 free noncontact levels, an attaining fit is almost everywhere unique. Exact criterion, strict same-hold normal and fixed-location collapse comparison, and two global winners on the included df-one branch. [UnivariateML.AE11Skew.held_alpha_xi](../../lean/UnivariateML/Family/AE11Skew.lean#L2721)

```lean
theorem held_alpha_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (α m : ℝ) (k : ℕ) :
    let N := Fintype.card (Σ i, Fin (w i)) + k
    let X := fun x ↦ physical w x k m
    let D := fixedSlantDomain (some m) none
    let L := fun x (p : ℝ × ℝ × ℝ) ↦ likelihood (X x) p.1 p.2.2 α p.2.1
    let M := fun x p ↦ p ∈ D ∧ IsMaxOn (L x) D p
    (0 < N → ∀ x, (∃ p, M x p) ↔
      (0 ≤ TDist.exponent (X x) m 1) ∧ ∃ p ∈ D, fixedSlantCandidate (X x) α (some m) none p ∧
        sSup (fixedSlantFaces (X x) α (some m) none) ≤ L x p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, M x p) → ∃! p, M x p) ∧
      ∀ p, M x p → (∀ i, x i ≠ m) →
        ∀ z ∈ fixedSlantFaces (X x) α (some m) none, z < L x p) ∧
    (let A : ℝ := 2^20
    let R : ℝ := 2^50000
    ∃ D ∈ Ioo (1024*A) ((2:ℝ)^150*A), ∃ u v : ℝ,
      0 < u ∧ u < 8*A ∧ 8*A < v ∧
      IsMaxOn (fun p : ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 p.2 A p.1)
        (Ioi 0 ×ˢ Ici 1) (u,1) ∧
      IsMaxOn (fun p : ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.largeSlantSample D R) 0 p.2 A p.1)
        (Ioi 0 ×ˢ Ici 1) (v,1))
```

### st nu

On each fixed-count chart with at least 7 occupied levels, an attaining fit is almost everywhere unique. Exact criterion, strict half-Student and both critical-collapse comparisons and the exact reflected df-one sample. [UnivariateML.AE11Skew.held_nu](../../lean/UnivariateML/Family/AE11Skew.lean#L2401)

```lean
theorem held_nu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (q : ℝ) (hq : 0 < q) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := freeSlantDomain none (some q) none
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (∀ b, 0 ≤ TDist.exponent (X x) b q) ∧ ∃ p ∈ D,
        freeSlantCandidate (X x) none (some q) none p ∧ sSup (freeSlantFaces (X x) none (some q) none) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ freeSlantFaces (X x) none (some q) none, z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none (some 1) none
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s α : ℝ, 0 < s ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,1,α) ∧ IsMaxOn L D (-m,s,1,-α))
```

### st nu+xi

On each fixed-count chart with at least 5 free noncontact levels, an attaining fit is almost everywhere unique. Exact exponent and mixed-sign criterion, strict comparison with every listed face on attaining data, and the paired zero-slant singleton. [UnivariateML.AE11Skew.held_nu_xi](../../lean/UnivariateML/Family/AE11Skew.lean#L2327)

```lean
theorem held_nu_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m q : ℝ) (hq : 0 < q) (k : ℕ) :
    let X := fun x ↦ physical w x k m
    let D := freeSlantDomain (some m) (some q) none
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x,
      (∃ p, Maximizer (X x) D p) ↔ 0 < TDist.exponent (X x) m q ∧
        (∃ i, m < X x i) ∧ (∃ i, X x i < m)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
    (∀ {N : ℕ} (x : Fin N → ℝ) (_hn : 0 < N) (μ : ℝ)
    (σ : Equiv.Perm (Fin N)) (_hpair : ∀ i, x (σ i) - μ = -(x i-μ))
    {ν : ℝ} (_hν : 0 < ν) (_he : 0 < TDist.exponent x μ ν),
    ∃ s > 0, ∀ p : ℝ × ℝ,
      (p ∈ univ ×ˢ Ioi 0 ∧
        IsMaxOn (fun q : ℝ × ℝ ↦ likelihood x μ ν q.1 q.2) (univ ×ˢ Ioi 0) p) ↔
      p = (0,s)) ∧
    (0 < Fintype.card (Σ i, Fin (w i)) + k → ∀ x p,
      Maximizer (X x) D p →
      ∀ z ∈ freeSlantFaces (X x) (some m) (some q) none, z < fitValue (X x) p)
```

### st omega

On each fixed-count chart with at least 7 occupied levels, an attaining fit is almost everywhere unique. Exact criterion, strict comparison to all listed positive-scale faces, constant-data nonattainment and the exact reflected sample. [UnivariateML.AE11Skew.held_omega](../../lean/UnivariateML/Family/AE11Skew.lean#L2452)

```lean
theorem held_omega {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (s : ℝ) (hs : 0 < s) :
    let N := Fintype.card (Σ i, Fin (w i)) + 0
    let X := fun x ↦ physical w x 0 0
    let D := freeSlantDomain none none (some s)
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      ∃ p ∈ D, freeSlantCandidate (X x) none none (some s) p ∧ sSup (freeSlantFaces (X x) none none (some s)) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → Function.Injective x →
        ∀ z ∈ freeSlantFaces (X x) none none (some s), z < fitValue (X x) p) ∧
    (let D := Student2Skew.freeSlantDomain none none (some (sqrt 5/2))
    let L := fun p : ℝ × ℝ × ℝ × ℝ ↦ StudentSkew.likelihood (Student2SkewWitness.reflectedSample ((2:ℝ)^128))
      p.1 p.2.2.1 p.2.2.2 p.2.1
    ∃ m s q α : ℝ, (m,s,q,α) ∈ D ∧ (m ≠ 0 ∨ α ≠ 0) ∧
      IsMaxOn L D (m,s,q,α) ∧ IsMaxOn L D (-m,s,q,-α)) ∧
    (0 < N → ∀ x b, (∀ i, X x i = b) → ¬ ∃ p, Maximizer (X x) D p)
```

### st xi

On each fixed-count chart with at least 7 free noncontact levels, an attaining fit is almost everywhere unique. Exact criterion, strict comparison with every listed face and the paired argmax reduction to the Student scale-shape fit. [UnivariateML.AE11Skew.held_xi](../../lean/UnivariateML/Family/AE11Skew.lean#L2517)

```lean
theorem held_xi {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (m : ℝ) (k : ℕ) :
    let N := Fintype.card (Σ i, Fin (w i)) + k
    let X := fun x ↦ physical w x k m
    let D := freeSlantDomain (some m) none none
    (0 < N → ∀ x, (∃ p, Maximizer (X x) D p) ↔
      (0 ≤ TDist.exponent (X x) m 1) ∧ ∃ p ∈ D,
        freeSlantCandidate (X x) (some m) none none p ∧ sSup (freeSlantFaces (X x) (some m) none none) ≤ fitValue (X x) p) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃ p, Maximizer (X x) D p) → ∃! p, Maximizer (X x) D p) ∧
      ∀ p, Maximizer (X x) D p → (∀ i, x i ≠ m) →
        ∀ z ∈ freeSlantFaces (X x) (some m) none none, z < fitValue (X x) p) ∧
    (0 < N → ∀ x p, Maximizer (X x) D p →
      ((∃ i, m < X x i) ∧ (∃ i, X x i < m)) ∧
      ∀ ε c : ℝ, ε^2 = 1 → orientedWeight (X x) m ε c = 0) ∧
    (0 < N → ∀ x (e : Equiv.Perm (Fin N)), (∀ i, X x (e i)-m = -(X x i-m)) →
      ∀ a q α, 0 < a → 1 ≤ q →
      (Maximizer (X x) D (m,a,q,α) ↔
        α = 0 ∧ IsMaxOn (fun r : ℝ × ℝ ↦ TDist.likelihood (X x) m r.2 r.1)
          (Ioi 0 ×ˢ Ici 1) (a,q)))
```

## Shared statements

The Student CDF's rescaled kernel integral is jointly analytic. [UnivariateML.AE11CompactIntegral.analytic_compact_kernel](../../lean/UnivariateML/Generic/AE11CompactIntegral.lean)

```lean
theorem analytic_compact_kernel (a b : ℝ) (hb : 0 ≤ b) :
    AnalyticAt ℝ (fun z : ℝ × ℝ ↦ ∫ t in (0:ℝ)..1,
      Real.exp (z.1 * Real.log (1 + z.2 * t^2))) (a,b)
```

Two attaining charts with separated spatial germs have unequal heights off a null set. [UnivariateML.AE11Cross.ae_height_ne](../../lean/UnivariateML/Generic/AE11Cross.lean)

```lean
theorem ae_height_ne {d e n : ℕ} (hn : d + e < n)
    {U : Set ((Fin d → ℝ) × ℝ)} {V : Set ((Fin e → ℝ) × ℝ)}
    (hU : IsOpen U) (hV : IsOpen V)
    {f : (Fin d → ℝ) × ℝ → ℝ} {g : (Fin e → ℝ) × ℝ → ℝ}
    {c : (Fin d → ℝ) → ℝ} {a : (Fin e → ℝ) → ℝ}
    (hf : AnalyticOnNhd ℝ f U) (hg : AnalyticOnNhd ℝ g V)
    (hc : ContinuousOn (fun z : (Fin d → ℝ) × ℝ ↦ c z.1) U)
    (ha : ContinuousOn (fun z : (Fin e → ℝ) × ℝ ↦ a z.1) V)
    (hsep : ∀ p q t, (p,t) ∈ U → (q,t) ∈ V →
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = AE5Weighted.score g q y)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain U) (AE3WeightedChart.likelihood f c w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain V) (AE3WeightedChart.likelihood g a w) x q →
      AE3WeightedChart.likelihood f c w p x ≠ AE3WeightedChart.likelihood g a w q x
```

A moving atom's power trace separates from the finite envelope when the noncontact scores rule out pole agreement. [UnivariateML.AE11MovingPower.ae_height_ne](../../lean/UnivariateML/Generic/AE11MovingPower.lean)

```lean
theorem ae_height_ne {d n : ℕ} (hn : d + 1 < n) (w : Fin (n+1) → ℕ)
    (hw : ∀ i, 0 < w i) (j : Fin (n+1)) (k c : ℝ)
    {A : Set (Fin d → ℝ)} (hA : IsOpen A) {f : (Fin d → ℝ) × ℝ → ℝ}
    (hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set ℝ)))
    (hsep : ∀ p ∈ A, ∀ b t : ℝ, t ≠ b →
      ¬ ∀ᶠ y in 𝓝 t, AE5Weighted.score f p y = -k/(y-b)) :
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, x ∈ separated j → ∀ p,
      UniqueAE.Winner (AE3WeightedChart.domain (A ×ˢ (univ : Set ℝ)))
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x p →
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w p x ≠ height w j k c x
```

At a tie with a moving anchor, score germs agree at some noncontact level off a null set. [UnivariateML.AE11MovingKernel.ae_tie_has_germ](../../lean/UnivariateML/Generic/AE11MovingKernel.lean)

```lean
theorem ae_tie_has_germ {d e n : ℕ} (hn : d + (e+1) < n)
    (w : Fin (n+1) → ℕ) (hw : ∀ i, 0 < w i) (j : Fin (n+1))
    {A : Set (Fin d → ℝ)} {B : Set (Fin e → ℝ)} (hA : IsOpen A) (hB : IsOpen B)
    {f : (Fin d → ℝ) × ℝ → ℝ} {g : (Fin e → ℝ) × (ℝ × ℝ) → ℝ}
    (hf : AnalyticOnNhd ℝ f (A ×ˢ (univ : Set ℝ)))
    (hg : AnalyticOnNhd ℝ g (B ×ˢ (univ : Set (ℝ × ℝ)))) :
    let L := fun p (x : Fin (n+1) → ℝ) ↦ ∑ i, (w i : ℝ) * f (p,x i)
    let G := fun r (x : Fin (n+1) → ℝ) ↦ ∑ i, (w i : ℝ) * g (r,(x j,x i))
    ∀ᵐ x : Fin (n+1) → ℝ ∂volume, ∀ p r,
      UniqueAE.Winner (A ×ˢ univ) L x p → UniqueAE.Winner (B ×ˢ univ) G x r →
      L p x = G r x →
      ∃ i, i ≠ j ∧ ∀ᶠ y in 𝓝 (x i), AE5Weighted.score f p y = score g r (x j) y
```

Deleting zero counts preserves every replicated observation through an index equivalence. [UnivariateML.AE11Occupied.expanded_compression](../../lean/UnivariateML/Generic/AE11Occupied.lean)

```lean
theorem expanded_compression {n : ℕ} (w : Fin n → ℕ) :
    ∃ e : Fin (Fintype.card (Σ i, Fin (counts w i))) ≃ Fin (Fintype.card (Σ i, Fin (w i))),
      ∀ (x : Fin n → ℝ) i,
        AE5Lomax.expanded (counts w) (levels w x) i = AE5Lomax.expanded w x (e i)
```
