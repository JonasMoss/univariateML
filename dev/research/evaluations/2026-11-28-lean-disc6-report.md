# Lean binomial, triangular, and hypergeometric claims

TASK-542 · 2026-11-28

Eleven of the fifteen target claims have scope-matched statements for independent review. Four all-free claims have checked fragments and explicit open obligations. The atlas map records thirteen public family theorems and leaves the coverage fields blank.

## Targets and effort

| Family | Held | Question | Result | Proof work |
|---|---|---|---|---|
| Binomial | prob | Criterion | Checked | Used the minimum feasible size at interior probability and the exact compatibility predicates at both endpoints. |
| Binomial | prob | Failure | Checked | Proved that every compatible sample has a finite winner, including the flat zero-probability ray. |
| Binomial | prob | Uniqueness | Checked | Transferred the first crossing and equality step from log likelihood to product likelihood. Both endpoint sets are explicit. |
| Binomial | all free | Uniqueness | Open | Joined the dispersion and constant branches, proved the exact adjacent equality comparison, and excluded ties at positive integer means below the lower size. |
| Triangular | all free | Uniqueness | Open | Joined the complete knot graph with both directions of the two-level count comparison and the exact balanced example. Investigated the composed-gradient approach to nullity. |
| Triangular | a | Uniqueness | Checked | Transported the fixed-mode width maximizer to endpoint coordinates and used the global knot criterion to recover the entire positive maximizing set. |
| Triangular | b | Uniqueness | Checked | Transported the fixed-mode width maximizer to endpoint coordinates and proved the upper-endpoint collapse and exact knot comparison. |
| Hypergeometric | all free | Criterion | Open | Assembled the underdispersion slice cutoff and proved positive-mean Poisson equality impossible, including a proof of exponential irrationality. |
| Hypergeometric | all free | Uniqueness | Open | Assembled the constant sets, even-population binary witnesses and finite family of small-design slice heights. Proved the equidispersion quadratic coefficient bound. |
| Hypergeometric | N | Uniqueness | Checked | Made candidate finiteness and the exact rational comparison explicit in the slice theorem with the two labeled examples. |
| Hypergeometric | k | Criterion | Checked | Joined the finite-prefix and residue attainment iff with the sign table for actual affine tail candidates. |
| Hypergeometric | k | Uniqueness | Checked | Joined the constant branches, strict-witness finite cutoff, face-equal rays, and the binary witness. |
| Hypergeometric | k+m | Uniqueness | Checked | Mapped the joined population comparison theorem with infeasibility, zero margins, the cap, and the pair {3,4}. |
| Hypergeometric | m | Criterion | Checked | Transported the affine tail sign table by design swap and joined it with the marked-count attainment test. |
| Hypergeometric | m | Uniqueness | Checked | Joined the swapped constant and binary sets and the finite-prefix and residue maximizing sets. |

## Open obligations and source scope

- **Binomial, all-free uniqueness.** The neighbor tests and adjacency still assume the strict middle comparison for the actual profile. The dispersion derivative at the Poisson endpoint gives an initial sign. It does not control the derivative across the feasible interval. I examined the score as a difference of integrals against the empirical count grid and the continuous uniform interval at the mean. The tail difference jumps at integer grid points, so ordinary single crossing of those tails is unavailable. The published result gives at most one finite derivative root. Its formal proof remains open. The integer-mean exclusion cancels the common sample-size powers and shows that \(N+1\) would divide \(N+1-\mu\). For a noninteger reduced mean \(a/b\), the remaining arithmetic is to normalize the valuation equations, restrict the prime support of \(b\) and \(bN-a\), and force the successor-power divisibility of \(b(N+1)-a\) when \(N\) is a prime power. [DeRiggi](https://www.tandfonline.com/doi/abs/10.1080/01621459.1983.10477949) · [Written arithmetic](2026-11-27-uniq-discrete-math-report.md#binom-held-all-free)
- **Triangular, all-free uniqueness.** The exact winner set and two-level comparison are checked. Nullity on a fixed stratum of three or more distinct levels remains open. The existing cross-derivative lemma offers a route once each fitted knot is represented in a smooth chart on the open stratum of ordered levels. The chart must differentiate the mode as an observation coordinate and include the derivative of the peak at an extreme knot whose empty-side endpoint moves with it. These chart and gradient identities are missing, as is their use to exclude equal gradients at a winning tie. [Written gradient proof](2026-11-27-uniq-shape-math-report.md#triangular-knot-proof) · [Cross-derivative lemma](../../lean/UnivariateML/Generic/AE7Envelope.lean)
- **Hypergeometric, all-free criterion and uniqueness.** The underdispersed comparison used here excludes every urn whose two margins are at least the cutoff, so only the small-design slices enter its height comparison. At and above Poisson dispersion the fitted Poisson value cannot tie a finite urn, and the equidispersed quadratic coefficient is bounded at the fitted rate. The missing step is an expansion of the actual likelihood with a uniform remainder for the jointly growing designs, including the zero-cell sum over a growing number of terms. That bound and the control away from the fitted rate must yield a strict tail cutoff, which must then be joined to the fixed-design deficits and the finite population grid. [Written dispersion split](2026-11-27-crit-open-math-report.md#hyper-held-all-free) · [Expansion and cutoff](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)
- **Binomial, held-probability failure wording.** At probability zero and all-zero data, the whole size ray consists of attained maximizers and contains diverging sequences. “No escape on compatible data” is read as absence of an unattained optimum. [Dossier](../../../univariateML-cpp/include/cppunivariate/distributions/binom/README.md#existence.reason)

I did not formalize an algorithm. The finite grid, slice, and residue statements characterize the candidate sets and exact height comparisons mathematically. The held-design results use the existing bounded affine offset band, which can be wider than the two sharp offsets in the written proof.

## Verification

- Workstation Lean checks used one slot with `nice -n 10` and `LEAN_NUM_THREADS=1`. The baseline `lake build` passed with 8,884 jobs. The final `lake build` with all five temporary imports passed with 8,896 jobs.
- The temporary imports were removed and `git diff --exit-code dev/lean/UnivariateML.lean` passed.
- `python3 dev/tools/existence_atlas.py --check` passed. The map line numbers and statements refer to the checked files.

## Checked theorem statements

### `D6Binomial.held_probability`

Targets held-probability criterion, failure and uniqueness. The likelihood attains its maximum on compatible sizes whenever that set is nonempty. The first interior crossing retains a neighboring size exactly at a zero increment. At probability zero every size wins all-zero data and at probability one the common count fixes the size. [Lean source](../../lean/UnivariateML/Family/D6Binomial.lean#L32)

```lean
theorem held_probability {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    {p : ℝ} (hp : p ∈ Icc 0 1) :
    let D := {m : ℕ | compatible x m p}
    let W := {m ∈ D | IsMaxOn (fun j ↦ sampleLikelihood x j p) D m}
    (W.Nonempty ↔ D.Nonempty) ∧
    (p ∈ Ioo 0 1 →
      ∃ r ∈ D, W = {m | m = r ∨ m = r + 1 ∧ sizeIncrement x p r = 0}) ∧
    (p = 0 → W = {_m : ℕ | ∀ i, x i = 0}) ∧
    (p = 1 → W = {m | ∀ i, x i = m})
```

### `D6Binomial.all_free_profile`

Targets all-free binomial uniqueness. The all-zero axes and positive constant singleton are explicit. Positive-mean winners are the fitted-probability graph over the size profile. The integer products compare its next two heights. The neighbor characterization retains the strict middle comparison as a premise. [Lean source](../../lean/UnivariateML/Family/D6Binomial.lean#L300)

```lean
theorem all_free_profile {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let L := fun p : ℕ × ℝ ↦ sampleLikelihood x p.1 p.2
    let W := {p ∈ parameterDomain | IsMaxOn L parameterDomain p}
    let S : ℕ := ∑ i, x i
    ((∀ i, x i = 0) → W = {p ∈ parameterDomain | p.1 = 0 ∨ p.2 = 0}) ∧
    (∀ c : ℕ, 0 < c → (∀ i, x i = c) → W = {(c, 1)}) ∧
    (0 < mean x →
      (W.Nonempty ↔ variance x < mean x) ∧
      W = (fun N : ℕ ↦ (N, mean x / N)) ''
        {N ∈ feasible x | IsMaxOn (profile x) (feasible x) N} ∧
      (∀ N ∈ feasible x,
        let F := n * N - S
        let G := F + n
        let A := N ^ (n * N) * G ^ G
        let B := (N + 1) ^ (n * N) * n ^ n * F ^ F * ∏ i, (N + 1 - x i)
        (profile x (N + 1) ≤ profile x N ↔ A ≤ B) ∧
        (profile x (N + 1) = profile x N ↔ A = B)) ∧
      (∀ N ∈ feasible x, ∀ c : ℕ, 0 < c → c < N → mean x = c →
        profile x (N + 1) ≠ profile x N) ∧
      ((∀ a b c : ℕ, a ∈ feasible x → a < b → b < c →
          min (profile x a) (profile x c) < profile x b) →
        W = (fun N : ℕ ↦ (N, mean x / N)) ''
          {N ∈ feasible x | profile x (N + 1) ≤ profile x N ∧
            ∀ M ∈ feasible x, M + 1 = N → profile x M ≤ profile x N} ∧
        ∀ a b : ℕ, (a, mean x / a) ∈ W → (b, mean x / b) ∈ W →
          a < b → b = a + 1))
```

### `D6Triangular.held_lower`

Targets held-lower-endpoint uniqueness. The positive candidates maximize their respective knot slices. Each candidate mode determines the upper endpoint uniquely, and every candidate at the highest height wins. [Lean source](../../lean/UnivariateML/Family/D6Triangular.lean#L63)

```lean
theorem held_lower {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) :
    let D := heldLowerDomain x a
    let L := jointLikelihood x
    let W := {p ∈ D | 0 < L p ∧ IsMaxOn L D p}
    let S := {p ∈ D | (∃ i, x i = p.2.2) ∧ 0 < L p ∧
      IsMaxOn L {q ∈ D | q.2.2 = p.2.2} p}
    (W.Nonempty ↔ (∀ j, a ≤ x j) ∧ ∃ j, x j ≠ a) ∧
    (∀ p ∈ S, ∀ q ∈ S, p.2.2 = q.2.2 → p = q) ∧
    W = {p ∈ S | IsMaxOn L S p}
```

### `D6Triangular.held_upper`

Targets held-upper-endpoint uniqueness. The positive candidates maximize their respective knot slices. Each candidate mode determines the lower endpoint uniquely, and every candidate at the highest height wins. [Lean source](../../lean/UnivariateML/Family/D6Triangular.lean#L127)

```lean
theorem held_upper {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ) :
    let D := heldUpperDomain x b
    let L := jointLikelihood x
    let W := {p ∈ D | 0 < L p ∧ IsMaxOn L D p}
    let S := {p ∈ D | (∃ i, x i = p.2.2) ∧ 0 < L p ∧
      IsMaxOn L {q ∈ D | q.2.2 = p.2.2} p}
    (W.Nonempty ↔ (∀ j, x j ≤ b) ∧ ∃ j, x j ≠ b) ∧
    (∀ p ∈ S, ∀ q ∈ S, p.2.2 = q.2.2 → p = q) ∧
    W = {p ∈ S | IsMaxOn L S p}
```

### `D6Triangular.all_free_knots`

Targets all-free triangular uniqueness. Constants have an empty winner set. Otherwise the comparison includes every observed knot and its unique endpoint fit. The two directions compare both fitted heights exactly by counts, with the explicit pair at likelihood 16/27. [Lean source](../../lean/UnivariateML/Family/D6Triangular.lean#L225)

```lean
theorem all_free_knots {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := jointDomain x
    let L := jointLikelihood x
    let W := {p ∈ D | IsMaxOn L D p}
    ((∀ i j, x i = x j) → W = ∅) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ w : Fin n → ℝ × ℝ,
        (∀ i, w i ∈ widthDomain x (x i) ∧
          IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) (w i) ∧
          ∀ v ∈ widthDomain x (x i),
            IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) v → v = w i) ∧
        W = {p | ∃ i, p = (x i - (w i).1, x i + (w i).2, x i) ∧
          ∀ j, widthLikelihood x (x j) (w j) ≤ widthLikelihood x (x i) (w i)} ∧
        ∀ a b : ℝ, a < b → (∀ i, x i = a ∨ x i = b) →
          (∃ i, x i = a) → (∃ i, x i = b) →
          ∀ i j, x i = a → x j = b →
            let A := (Finset.univ.filter fun k ↦ x k = a).card
            let B := (Finset.univ.filter fun k ↦ x k = b).card
            let U := widthLikelihood x (x i) (w i)
            let V := widthLikelihood x (x j) (w j)
            (U ≤ V ↔ A ≤ B) ∧ (V ≤ U ↔ B ≤ A)) ∧
    (let p : ℝ × (ℝ × ℝ) := (0,3/2,0)
     let q : ℝ × (ℝ × ℝ) := (-1/2,1,1)
     p ≠ q ∧ p ∈ jointDomain twoObservations ∧ q ∈ jointDomain twoObservations ∧
       jointLikelihood twoObservations p = 16/27 ∧ jointLikelihood twoObservations q = 16/27 ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) p ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) q)
```

### `D6Hypergeometric.held_population`

Targets fixed-population uniqueness. The crossing candidates form a finite set, including flat slices at zero draws. Their rational likelihoods select every co-winner. The examples state the entire labeled sets at populations three and five. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L42)

```lean
theorem held_population (N : ℕ) (x : Fin h → ℕ) (hh : 0 < h) :
    let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
    let L := fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x
    let S := {q ∈ D | IsMaxOn (fun k ↦ likelihood k N q.2 x)
      (compositionDomain N q.2 x) q.1}
    let W := fun (B : ℕ) {m : ℕ} (y : Fin m → ℕ) ↦
      let E := {q : ℕ × ℕ | q.2 ≤ B ∧ q.1 ∈ compositionDomain B q.2 y}
      {p ∈ E | IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 B q.2 y) E p}
    let Q := fun q : ℕ × ℕ ↦ ∏ i, (q.1.choose (x i) : ℚ) *
      (N-q.1).choose (q.2-x i) / N.choose q.2
    S.Finite ∧
    {p ∈ D | IsMaxOn L D p} = {p ∈ S | IsMaxOn Q S p} ∧
    (∀ p ∈ D, p ∈ S ↔ p.2 = 0 ∨
      ((p.1 + 1 ∈ compositionDomain N p.2 x → compositionRatio p.1 N p.2 x ≤ 1) ∧
        (∀ i ∈ compositionDomain N p.2 x, i + 1 = p.1 →
          1 ≤ compositionRatio i N p.2 x))) ∧
    W 3 (![0, 1] : Fin 2 → ℕ) = {(1, 1), (1, 2), (2, 1)} ∧
    W 5 (![0, 1, 1, 1, 1] : Fin 5 → ℕ) = {(1, 4), (4, 1)}
```

### `D6Hypergeometric.held_counts`

Targets population uniqueness with both margins held. The winner set covers infeasibility, zero margins, the increasing all-zero branch, and positive-count adjacent comparisons. It includes the population cap and the exact adjacent tie witness. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L84)

```lean
theorem held_counts {K n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := populationDomain K n x
    let L := fun N ↦ likelihood K N n x
    let W := {j ∈ D | IsMaxOn L D j}
    (W.Nonempty ↔ (∀ i, x i ≤ K ∧ x i ≤ n) ∧
      (K = 0 ∨ n = 0 ∨ ∃ i, 0 < x i)) ∧
    ((K = 0 ∨ n = 0) → W = D ∧
      ∀ B, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = D ∩ Iic B) ∧
    (0 < K → 0 < n → (∀ i, x i = 0) →
      W = ∅ ∧ ∀ B ∈ D, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = {B}) ∧
    (0 < K → 0 < n → (∀ i, x i ≤ K ∧ x i ≤ n) → (∃ i, 0 < x i) →
      (∃ k ∈ D, W = {j | j = k ∨ j = k + 1 ∧ populationRatio K k n x = 1}) ∧
      ∀ j, j ∈ W ↔ j ∈ D ∧ populationRatio K j n x ≤ 1 ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x)) ∧
    (0 < K → 0 < n → ∀ B j, j ∈ D ∩ Iic B →
      (IsMaxOn L (D ∩ Iic B) j ↔
        (j < B → populationRatio K j n x ≤ 1) ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x))) ∧
    (let y : Fin 1 → ℕ := ![1]
     let E := populationDomain 2 2 y
     {j ∈ E | IsMaxOn (fun N ↦ likelihood 2 N 2 y) E j} = {3, 4})
```

### `D6Hypergeometric.held_draw`

Targets fixed-draw criterion and uniqueness. The criterion is a prefix or eligible residue iff. The winner characterization retains deterministic and binary branches, a finite box after a strict witness, and equal-height prefix points and rays otherwise. The final clause gives the exact sign of the tail-polynomial comparison. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L108)

```lean
theorem held_draw {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ((((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, IsMaxOn L D v) ↔
          (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            (0 < (P e).leadingCoeff ∨ P e = 0))))) ∧
    ((∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible v.1 v.2 1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        (∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
          IsMaxOn (fun j ↦ L (j,N)) (compositionDomain N k x) m →
          ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
        ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E →
          (d : ℤ) * m = (a : ℤ) * N + e → (m,N) ∈ D →
          (((F : ℝ) < L (m,N) ↔ 0 < (P e).leadingCoeff) ∧
           (L (m,N) = (F : ℝ) ↔ P e = 0) ∧
           (L (m,N) < (F : ℝ) ↔ (P e).leadingCoeff < 0)))
```

### `D6Hypergeometric.held_mark`

Targets fixed-mark criterion and uniqueness. The design swap transports the entire attainment test, winner set and affine tail sign comparison, including the deterministic and binary branches. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L164)

```lean
theorem held_mark {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible k v.2 v.1 (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood k v.2 v.1 x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ((((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, IsMaxOn L D v) ↔
          (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            (0 < (P e).leadingCoeff ∨ P e = 0))))) ∧
    ((∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible 1 v.2 v.1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood 1 v.2 v.1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        (∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
          IsMaxOn (fun j ↦ L (j,N)) (compositionDomain N k x) m →
          ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
        ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E →
          (d : ℤ) * m = (a : ℤ) * N + e → (m,N) ∈ D →
          (((F : ℝ) < L (m,N) ↔ 0 < (P e).leadingCoeff) ∧
           (L (m,N) = (F : ℝ) ↔ P e = 0) ∧
           (L (m,N) < (F : ℝ) ↔ (P e).leadingCoeff < 0)))
```

### `D6Hypergeometric.all_free_saturated`

Targets the constant and nonuniqueness branches of all-free hypergeometric criterion and uniqueness. The constant winner set is saturated and both orientations of the even-population binary rays are explicit. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L247)

```lean
theorem all_free_saturated {h : ℕ} (hh : 0 < h) (c : ℕ) :
    let x : Fin h → ℕ := fun _ ↦ c
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    W.Nonempty ∧
    W = {p ∈ D | (c = 0 ∧ (p.1 = 0 ∨ p.2.2 = 0)) ∨
      (p.1 = p.2.1 ∧ p.2.2 = c) ∨ (p.2.2 = p.2.1 ∧ p.1 = c)} ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let E := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (y i)}
     let K := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 y
     (∀ p ∈ E, IsMaxOn K E p ↔
       (p.2.2 = 1 ∧ 2 * p.1 = p.2.1) ∨ (p.1 = 1 ∧ 2 * p.2.2 = p.2.1)) ∧
     ∀ d > 0, (d, 2 * d, 1) ∈ E ∧ IsMaxOn K E (d, 2 * d, 1) ∧
       (1, 2 * d, d) ∈ E ∧ IsMaxOn K E (1, 2 * d, d))
```

### `D6Hypergeometric.all_free_underdispersion`

Targets all-free hypergeometric criterion and uniqueness below Poisson dispersion. The global supremum is the larger of the reachable optimized binomial face and the top small-design slice height. Every finite point at that height is retained, including equality with the face. [Lean source](../../lean/UnivariateML/Family/D6Hypergeometric.lean#L287)

```lean
theorem all_free_underdispersion {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hv : BinomialSize.variance x < BinomialSize.mean x) :
    let μ := BinomialSize.mean x
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    ∃ d ∈ BinomialSize.feasible x, ∃ S : ℕ,
      let F := ∏ i, Discrete4Hyper.binomialFace d (x i) (μ / d)
      let A := {p ∈ D | min p.1 p.2.2 < S}
      let Aₛ := fun j : ℕ ↦ {p ∈ D | p.1 = j ∨ p.2.2 = j}
      let H := {y : ℝ | ∃ j < S, (Aₛ j).Nonempty ∧ y = sSup (L '' Aₛ j)}
      IsMaxOn (BinomialSize.profile x) (BinomialSize.feasible x) d ∧
      (∏ i, μ ^ x i / (x i).factorial * Real.exp (-μ)) < F ∧ H.Finite ∧
      sSup (L '' D) = max F (sSup H) ∧
      W = {p ∈ A | L p = max F (sSup H)}
```

### `D6HyperPoisson.no_finite_poisson_tie`

Targets all-free hypergeometric criterion and uniqueness at the Poisson comparison. The finite likelihood is rational. The positive Poisson prefactor is rational and its exponential factor is irrational by the generic lemma below. [Lean source](../../lean/UnivariateML/Family/D6HyperPoisson.lean#L29)

```lean
theorem no_finite_poisson_tie {n K N k : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hS : 0 < ∑ i, x i) (hx : ∀ i, Compatible K N k (x i)) :
    let μ := BinomialSize.mean x
    likelihood K N k x ≠ ∏ i, μ ^ x i / (x i).factorial * Real.exp (-μ)
```

### `D6HyperPoisson.equidispersion_quadratic_bound`

Targets the growing-corner part of the two all-free hypergeometric claims. The second factorial moment equals the square of the mean and a nonnegative weighted square bounds the third factorial moment. The resulting inequality concerns the displayed quadratic coefficient at the fitted rate. [Lean source](../../lean/UnivariateML/Family/D6HyperPoisson.lean#L66)

```lean
theorem equidispersion_quadratic_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (he : BinomialSize.variance x = BinomialSize.mean x)
    {u v : ℝ} (hu : 0 ≤ u) (hv : 0 ≤ v) :
    let μ := BinomialSize.mean x
    let f₂ := (∑ i, (x i : ℝ) * ((x i : ℝ) - 1)) / n
    let f₃ := (∑ i, (x i : ℝ) * ((x i : ℝ) - 1) * ((x i : ℝ) - 2)) / n
    μ^2*u*v/2 - μ^3 * ((u^2+v^2)/3+u*v/2) -
      (u^2+v^2)*(f₃/6+f₂/4) - μ*u*v*(f₂/2+μ) + μ^3*(u+v)^2/2 ≤
      -(μ^2*(u+v)^2)/12
```

### `D6Exp.irrational_exp_neg_nat`

The generic lemma integrates an integer polynomial with a high-order root at each endpoint. The endpoint evaluations after repeated differentiation are divisible by a factorial. If the exponential were rational, a positive integral tending to zero would give a positive integer below one after scaling. [Lean source](../../lean/UnivariateML/Generic/D6Exp.lean#L50)

```lean
theorem irrational_exp_neg_nat {S : ℕ} (hS : 0 < S) :
    Irrational (exp (-(S : ℝ)))
```
