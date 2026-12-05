module

public import PaperLib.Probability.StochasticProcess.KolmogorovContinuity.Basic
public import TauCeti.Topology.Instances.Real.DyadicGrid

import Mathlib.MeasureTheory.Integral.Lebesgue.Markov
import TauCeti.Topology.MetricSpace.Holder

/-!
# Dyadic Grids, Deterministic Chaining, and Borel–Cantelli Increment Bounds

This module defines the dyadic grid skeleton (`dyadicGridPt`, `dyadicGridLevelSet`,
`dyadicGridSet`) on compact real intervals `Set.Icc a b`, establishes its countability and density,
proves deterministic dyadic chaining bounds upgrading adjacent dyadic increment control to
`MemHolderOn` on `dyadicGridSet a b`, and derives Borel–Cantelli dyadic tail summability and
almost-sure eventual dyadic increment bounds for `IsAEKolmogorovProcess`.

## Main declarations

* `dyadicGridPt`, `dyadicGridPt_def`, `dyadicGridPt_zero_right`, `dyadicGridPt_two_pow`,
  `dyadicGridPt_succ_two_mul`, `dyadicGridPt_add_mul_pow`, `dyadicGridPt_sub_dyadicGridPt`,
  `dyadicGridPt_mem_Icc`: level-`n` dyadic grid coordinates on `[a, b]` and their algebraic API.
* `dyadicGridLevelSet`, `dyadicGridLevelSet_def`, `mem_dyadicGridLevelSet_iff`,
  `dyadicGridLevelSet_mono`, `dyadicGridSet`, `dyadicGridSet_def`, `mem_dyadicGridSet_iff`,
  `countable_dyadicGridSet`, `dense_dyadicGridSet`: nested dyadic levels and countable dense
  dyadic skeleton inside `Set.Icc a b`.
* `dist_le_of_dyadicPoint_bound_short`, `memHolderOn_dyadicGridSet_of_adjacent_bound`:
  deterministic short-range and global Hölder chaining along `TauCeti.dyadicPoint`.
* `ProbabilityTheory.IsAEKolmogorovProcess.tsum_measure_dyadicPoint_ge_lt_top`,
  `ProbabilityTheory.IsAEKolmogorovProcess.ae_eventually_dyadicPoint_lt`: probabilistic dyadic
  tail summability and Borel–Cantelli almost-sure eventual dyadic increment control.
-/

@[expose] public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Real Topology

/-! ### Dyadic grid increments and deterministic chaining -/

section DyadicChaining

/-- The `k`-th level-`n` dyadic grid coordinate `a + k * 2⁻¹ ^ n * (b - a)` on `ℝ`. -/
noncomputable def dyadicGridPt (a b : ℝ) (n k : ℕ) : ℝ := a + (k : ℝ) * (2⁻¹ : ℝ) ^ n * (b - a)

/-- Unfolded formula for `dyadicGridPt`. -/
theorem dyadicGridPt_def (a b : ℝ) (n k : ℕ) :
    dyadicGridPt a b n k = a + (k : ℝ) * (2⁻¹ : ℝ) ^ n * (b - a) := rfl

/-- At index `k = 0`, `dyadicGridPt a b n 0` equals the left endpoint `a`. -/
@[simp] theorem dyadicGridPt_zero_right (a b : ℝ) (n : ℕ) : dyadicGridPt a b n 0 = a := by
  simp [dyadicGridPt_def]

/-- At index `k = 2 ^ n`, `dyadicGridPt a b n (2 ^ n)` equals the right endpoint `b`. -/
@[simp] theorem dyadicGridPt_two_pow (a b : ℝ) (n : ℕ) : dyadicGridPt a b n (2 ^ n) = b := by
  rw [dyadicGridPt_def, Nat.cast_pow, Nat.cast_ofNat, ← mul_pow,
    mul_inv_cancel₀ two_ne_zero, one_pow, one_mul, add_sub_cancel]

/-- Doubling the index and incrementing the dyadic level preserves `dyadicGridPt`. -/
theorem dyadicGridPt_succ_two_mul (a b : ℝ) (n k : ℕ) :
    dyadicGridPt a b (n + 1) (2 * k) = dyadicGridPt a b n k := by
  simp only [dyadicGridPt_def, pow_succ', Nat.cast_mul, Nat.cast_ofNat]; ring

/-- Scaling the index by `2 ^ d` at level `m + d` preserves `dyadicGridPt`. -/
theorem dyadicGridPt_add_mul_pow (a b : ℝ) (m d k : ℕ) :
    dyadicGridPt a b (m + d) (k * 2 ^ d) = dyadicGridPt a b m k := by
  induction d with
  | zero => simp
  | succ d ih =>
    rw [← add_assoc, show k * 2 ^ (d + 1) = 2 * (k * 2 ^ d) by ring, dyadicGridPt_succ_two_mul, ih]

/-- Difference between two level-`n` dyadic coordinates. -/
theorem dyadicGridPt_sub_dyadicGridPt (a b : ℝ) (n j k : ℕ) :
    dyadicGridPt a b n j - dyadicGridPt a b n k =
      ((j : ℝ) - (k : ℝ)) * (2⁻¹ : ℝ) ^ n * (b - a) := by simp only [dyadicGridPt_def]; ring

/-- Every level-`n` dyadic coordinate with `k ≤ 2 ^ n` lies in `Set.Icc a b` when `a ≤ b`. -/
theorem dyadicGridPt_mem_Icc {a b : ℝ} (hab : a ≤ b) (n : ℕ) {k : ℕ} (hk : k ≤ 2 ^ n) :
    dyadicGridPt a b n k ∈ Icc a b := by
  have hba : 0 ≤ b - a := sub_nonneg.mpr hab
  have hle1 : (k : ℝ) * (2⁻¹ : ℝ) ^ n ≤ 1 := by
    calc (k : ℝ) * (2⁻¹ : ℝ) ^ n ≤ (2 : ℝ) ^ n * (2⁻¹ : ℝ) ^ n := by
          gcongr; exact_mod_cast hk
      _ = 1 := by rw [← mul_pow, mul_inv_cancel₀ two_ne_zero, one_pow]
  rw [dyadicGridPt_def]
  exact ⟨le_add_of_nonneg_right (by positivity), by nlinarith [mul_le_of_le_one_left hba hle1]⟩

private noncomputable def dyadicIccPt {a b : ℝ} (hab : a ≤ b) (n k : ℕ) (hk : k ≤ 2 ^ n) :
    Icc a b :=
  ⟨dyadicGridPt a b n k, dyadicGridPt_mem_Icc hab n hk⟩

private lemma coe_dyadicIccPt {a b : ℝ} (hab : a ≤ b) (n k : ℕ) (hk : k ≤ 2 ^ n) :
    (dyadicIccPt hab n k hk : ℝ) = dyadicGridPt a b n k := rfl

private lemma dyadicIccPt_eq_dyadicPoint {a b : ℝ} (hab : a ≤ b) (n k : ℕ) (hk : k ≤ 2 ^ n) :
    dyadicIccPt hab n k hk = TauCeti.dyadicPoint hab n ⟨k, Nat.lt_succ_of_le hk⟩ :=
  Subtype.ext (by rw [coe_dyadicIccPt, TauCeti.coe_dyadicPoint, dyadicGridPt_def, inv_pow]; ring)

/-- The level-`n` dyadic grid subset `D_n([a, b])` inside `Set.Icc a b`. -/
def dyadicGridLevelSet (a b : ℝ) (n : ℕ) : Set (Icc a b) :=
  {t : Icc a b | ∃ k ≤ 2 ^ n, (t : ℝ) = dyadicGridPt a b n k}

/-- Unfolded definition of `dyadicGridLevelSet`. -/
theorem dyadicGridLevelSet_def (a b : ℝ) (n : ℕ) :
    dyadicGridLevelSet a b n = {t : Icc a b | ∃ k ≤ 2 ^ n, (t : ℝ) = dyadicGridPt a b n k} := rfl

/-- Membership characterization of `dyadicGridLevelSet`. -/
@[simp, grind =] theorem mem_dyadicGridLevelSet_iff {a b : ℝ} {n : ℕ} {t : Icc a b} :
    t ∈ dyadicGridLevelSet a b n ↔ ∃ k ≤ 2 ^ n, (t : ℝ) = dyadicGridPt a b n k := Iff.rfl

/-- The full dyadic skeleton `D([a, b]) = ⋃ n, D_n([a, b])` inside `Set.Icc a b`. -/
def dyadicGridSet (a b : ℝ) : Set (Icc a b) := ⋃ n : ℕ, dyadicGridLevelSet a b n

/-- Unfolded definition of `dyadicGridSet`. -/
theorem dyadicGridSet_def (a b : ℝ) : dyadicGridSet a b = ⋃ n : ℕ, dyadicGridLevelSet a b n := rfl

/-- Membership characterization of `dyadicGridSet`. -/
@[simp, grind =] theorem mem_dyadicGridSet_iff {a b : ℝ} {t : Icc a b} :
    t ∈ dyadicGridSet a b ↔ ∃ n : ℕ, ∃ k ≤ 2 ^ n, (t : ℝ) = dyadicGridPt a b n k := by
  simp [dyadicGridSet_def]

/-- Nesting of dyadic grid levels: `D_m([a, b]) ⊆ D_n([a, b])` whenever `m ≤ n`. -/
theorem dyadicGridLevelSet_mono {a b : ℝ} {m n : ℕ} (hmn : m ≤ n) :
    dyadicGridLevelSet a b m ⊆ dyadicGridLevelSet a b n := by
  rintro t ⟨k, hk, ht⟩; refine ⟨k * 2 ^ (n - m), ?_, ?_⟩
  · calc k * 2 ^ (n - m) ≤ 2 ^ m * 2 ^ (n - m) := Nat.mul_le_mul_right _ hk
      _ = 2 ^ n := by rw [← pow_add, Nat.add_sub_cancel' hmn]
  · rw [ht, ← dyadicGridPt_add_mul_pow a b m (n - m) k, Nat.add_sub_cancel' hmn]

private lemma dyadicGridSet_eq_iUnion_range {a b : ℝ} (hab : a ≤ b) :
    dyadicGridSet a b = ⋃ n, range (TauCeti.dyadicPoint hab n) := by
  have hpt (n : ℕ) (k : Fin (2 ^ n + 1)) :
      (TauCeti.dyadicPoint hab n k : ℝ) = dyadicGridPt a b n k.1 := by
    rw [TauCeti.coe_dyadicPoint, dyadicGridPt_def, inv_pow]; ring
  ext t; simp only [mem_dyadicGridSet_iff, mem_iUnion, mem_range]
  exact ⟨fun ⟨n, k, hk, ht⟩ ↦ ⟨n, ⟨k, Nat.lt_succ_of_le hk⟩,
    Subtype.ext ((hpt n ⟨k, Nat.lt_succ_of_le hk⟩).trans ht.symm)⟩,
    fun ⟨n, k, ht⟩ ↦ ⟨n, k.1, Nat.le_of_lt_succ k.2, ht ▸ hpt n k⟩⟩

/-- The dyadic skeleton `dyadicGridSet a b` is countable. -/
theorem countable_dyadicGridSet {a b : ℝ} (hab : a ≤ b) : (dyadicGridSet a b).Countable := by
  rw [dyadicGridSet_eq_iUnion_range hab]; exact countable_iUnion fun _ ↦ countable_range _

/-- The dyadic skeleton `dyadicGridSet a b` is dense in `Set.Icc a b` for `a ≤ b`. -/
theorem dense_dyadicGridSet {a b : ℝ} (hab : a ≤ b) : Dense (dyadicGridSet a b) := by
  rw [dyadicGridSet_eq_iUnion_range hab]; exact TauCeti.dense_iUnion_range_dyadicPoint hab

private lemma exists_nat_two_inv_pow_bounds {δ : ℝ} {n₀ : ℕ}
    (hδ : 0 < δ) (hhi : δ ≤ (2⁻¹ : ℝ) ^ n₀) :
    ∃ m : ℕ, n₀ ≤ m ∧ (2⁻¹ : ℝ) ^ (m + 1) < δ ∧ δ ≤ (2⁻¹ : ℝ) ^ m := by
  classical
  have hlt : ∃ n : ℕ, (2⁻¹ : ℝ) ^ n < δ := exists_pow_lt_of_lt_one hδ (by norm_num)
  let N := Nat.find hlt; have hN_lt : (2⁻¹ : ℝ) ^ N < δ := Nat.find_spec hlt
  have hN_pos : 0 < N := by
    by_contra h0; rw [show N = 0 by omega, pow_zero] at hN_lt
    linarith [pow_le_one₀ (by norm_num : (0 : ℝ) ≤ 2⁻¹) (by norm_num) (n := n₀)]
  refine ⟨N - 1, ?_, Nat.sub_add_cancel hN_pos ▸ hN_lt,
    le_of_not_gt (Nat.find_min hlt (Nat.sub_lt hN_pos zero_lt_one))⟩
  by_contra hlt_n0
  linarith [pow_le_pow_of_le_one (by norm_num : (0 : ℝ) ≤ 2⁻¹) (by norm_num) (by omega : N ≤ n₀)]

private lemma sum_Ioc_dyadic_rpow_le {C₀ : ℝ} {γ : ℝ≥0} (hC₀ : 0 ≤ C₀) (hγ : 0 < γ) (m d : ℕ) :
    C₀ * (2⁻¹ : ℝ) ^ ((m : ℝ) * (γ : ℝ)) +
      ∑ i ∈ Finset.Ioc m (m + d), C₀ * (2⁻¹ : ℝ) ^ ((i : ℝ) * (γ : ℝ)) ≤
      C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))) * (2⁻¹ : ℝ) ^ ((m : ℝ) * (γ : ℝ)) := by
  set q : ℝ := (2 : ℝ) ^ (-(γ : ℝ)); have hq0 : 0 ≤ q := by positivity
  have hq1 : q < 1 := Real.rpow_lt_one_of_one_lt_of_neg one_lt_two (neg_lt_zero.mpr (by exact hγ))
  have hterm (k : ℕ) :
      (2⁻¹ : ℝ) ^ (((m + k : ℕ) : ℝ) * (γ : ℝ)) = (2⁻¹ : ℝ) ^ ((m : ℝ) * (γ : ℝ)) * q ^ k := by
    have hq_eq : q ^ k = (2⁻¹ : ℝ) ^ ((k : ℝ) * (γ : ℝ)) := by
      rw [← Real.rpow_natCast q k, ← Real.rpow_mul zero_le_two,
        show (2⁻¹ : ℝ) = (2 : ℝ) ^ (-1 : ℝ) by norm_num, ← Real.rpow_mul zero_le_two]; congr 1; ring
    rw [hq_eq, ← Real.rpow_add (by norm_num : (0 : ℝ) < 2⁻¹)]; congr 1; push_cast; ring
  have hsum_eq : C₀ * (2⁻¹ : ℝ) ^ ((m : ℝ) * (γ : ℝ)) +
      ∑ i ∈ Finset.Ioc m (m + d), C₀ * (2⁻¹ : ℝ) ^ ((i : ℝ) * (γ : ℝ)) =
      C₀ * (2⁻¹ : ℝ) ^ ((m : ℝ) * (γ : ℝ)) * ∑ k ∈ Finset.range (d + 1), q ^ k := by
    induction d with
    | zero => simp
    | succ d ih =>
      rw [show m + (d + 1) = (m + d) + 1 by omega, Finset.sum_Ioc_succ_top (by omega), ← add_assoc,
        ih, show (m + d) + 1 = m + (d + 1) by omega, hterm (d + 1),
        Finset.sum_range_succ (f := fun k ↦ q ^ k) (d + 1)]; ring
  rw [hsum_eq]
  have hgeom := sum_le_hasSum (Finset.range (d + 1)) (fun _ _ ↦ pow_nonneg hq0 _)
    (hasSum_geometric_of_lt_one hq0 hq1)
  exact (mul_le_mul_of_nonneg_left hgeom (by positivity)).trans_eq (by ring)

private lemma dist_dyadicIccPt_chaining {E : Type*} [PseudoMetricSpace E]
    {a b C₀ : ℝ} {γ : ℝ≥0} {n₀ : ℕ} (hab : a ≤ b) (hC₀ : 0 ≤ C₀) {f : Icc a b → E}
    (hadj : ∀ n, n₀ ≤ n → ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (f (dyadicIccPt hab n (k + 1) (Nat.succ_le_of_lt hk)))
        (f (dyadicIccPt hab n k (Nat.le_of_lt hk))) ≤ C₀ * (2⁻¹ : ℝ) ^ ((n : ℝ) * (γ : ℝ))) :
    ∀ (d m : ℕ), n₀ ≤ m → ∀ (j k : ℕ) (hj : j ≤ 2 ^ (m + d)) (hk : k ≤ 2 ^ m),
      j < (k + 1) * 2 ^ d → k * 2 ^ d < j + 2 ^ d →
      dist (f (dyadicIccPt hab (m + d) j hj)) (f (dyadicIccPt hab m k hk)) ≤
        ∑ i ∈ Finset.Ioc m (m + d), C₀ * (2⁻¹ : ℝ) ^ ((i : ℝ) * (γ : ℝ)) := by
  intro d; induction d with
  | zero =>
    intro m _ j k hj hk hhi hlo
    rw [show dyadicIccPt hab (m + 0) j hj = dyadicIccPt hab m k hk from
      Subtype.ext (by simp [show j = k by omega]), dist_self]; simp
  | succ d ih =>
    intro m hm j k hj hk hhi hlo
    have hhi' : j < (k * 2 ^ d + 2 ^ d) * 2 := by
      rw [add_one_mul, pow_succ, ← mul_assoc] at hhi; linarith
    have hlo' : (k * 2 ^ d) * 2 < j + (2 ^ d) * 2 := by simpa [pow_succ, mul_assoc] using hlo
    have hm_pow : 2 ^ (m + (d + 1)) = 2 ^ (m + d) * 2 := by rw [← add_assoc, pow_succ]
    have hk_pow : k * 2 ^ d ≤ 2 ^ (m + d) := pow_add 2 m d ▸ Nat.mul_le_mul_right (2 ^ d) hk
    set q := if (k * 2 ^ d) * 2 ≤ j then j / 2 else (j + 1) / 2
    have hq_le : q ≤ 2 ^ (m + d) := by dsimp only [q]; split_ifs <;> omega
    have hq_hi : q < (k + 1) * 2 ^ d := by rw [add_one_mul]; dsimp only [q]; split_ifs <;> omega
    have hq_lo : k * 2 ^ d < q + 2 ^ d := by dsimp only [q]; split_ifs <;> omega
    have ih_q := ih m hm q k hq_le hk hq_hi hq_lo
    have hstep_2q : dist (f (dyadicIccPt hab (m + (d + 1)) j hj))
        (f (dyadicIccPt hab (m + d) q hq_le)) ≤
        C₀ * (2⁻¹ : ℝ) ^ (((m + d + 1 : ℕ) : ℝ) * (γ : ℝ)) := by
      have heq_base : dyadicGridPt a b (m + d) q = dyadicGridPt a b (m + d + 1) (2 * q) := by
        rw [← dyadicGridPt_succ_two_mul]
      rcases (show j = 2 * q ∨ j = 2 * q + 1 ∨ j + 1 = 2 * q by
        dsimp only [q]; split_ifs <;> omega) with hj_eq | hj_odd | hj_prev
      · rw [show dyadicIccPt hab (m + (d + 1)) j hj = dyadicIccPt hab (m + d) q hq_le from
          Subtype.ext (by rw [coe_dyadicIccPt, coe_dyadicIccPt, hj_eq, ← add_assoc, heq_base]),
          dist_self]; positivity
      · have hlt : 2 * q < 2 ^ (m + d + 1) := by rw [add_assoc]; omega
        have he1 : dyadicIccPt hab (m + (d + 1)) j hj =
            dyadicIccPt hab (m + d + 1) (2 * q + 1) (Nat.succ_le_of_lt hlt) :=
          Subtype.ext (by rw [coe_dyadicIccPt, coe_dyadicIccPt, hj_odd, add_assoc])
        have he2 : dyadicIccPt hab (m + d) q hq_le =
            dyadicIccPt hab (m + d + 1) (2 * q) (Nat.le_of_lt hlt) := Subtype.ext heq_base
        rw [he1, he2]; exact hadj (m + d + 1) (by omega) (2 * q) hlt
      · have hlt : j < 2 ^ (m + d + 1) := by rw [add_assoc]; omega
        have he1 : dyadicIccPt hab (m + d) q hq_le =
            dyadicIccPt hab (m + d + 1) (j + 1) (Nat.succ_le_of_lt hlt) :=
          Subtype.ext (by rw [coe_dyadicIccPt, coe_dyadicIccPt, heq_base, hj_prev])
        have he2 : dyadicIccPt hab (m + (d + 1)) j hj =
            dyadicIccPt hab (m + d + 1) j (Nat.le_of_lt hlt) :=
          Subtype.ext (by rw [coe_dyadicIccPt, coe_dyadicIccPt, add_assoc])
        rw [dist_comm, he1, he2]; exact hadj (m + d + 1) (by omega) j hlt
    have hsum_step : ∑ i ∈ Finset.Ioc m (m + (d + 1)), C₀ * (2⁻¹ : ℝ) ^ ((i : ℝ) * (γ : ℝ)) =
        ∑ i ∈ Finset.Ioc m (m + d), C₀ * (2⁻¹ : ℝ) ^ ((i : ℝ) * (γ : ℝ)) +
          C₀ * (2⁻¹ : ℝ) ^ (((m + d + 1 : ℕ) : ℝ) * (γ : ℝ)) := by
      rw [← add_assoc m d 1, Finset.sum_Ioc_succ_top (by omega)]
    rw [hsum_step]
    linarith [dist_triangle (f (dyadicIccPt hab (m + (d + 1)) j hj))
      (f (dyadicIccPt hab (m + d) q hq_le)) (f (dyadicIccPt hab m k hk))]

/-- **Deterministic dyadic chaining (short-range explicit bound)**: if `f : Set.Icc a b → E`
(`a < b`) satisfies the adjacent dyadic increment bound `≤ C₀ * 2⁻¹ ^ (n * γ)` along
`TauCeti.dyadicPoint` for all `n ≥ n₀`, then for all `s, t ∈ dyadicGridSet a b` with
`dist s t ≤ 2⁻¹ ^ n₀ * (b - a)`,
`dist (f s) (f t) ≤ 2 * 2 ^ γ / (1 - 2 ^ (-γ)) * C₀ * (b - a) ^ (-γ) * dist s t ^ γ`. -/
theorem dist_le_of_dyadicPoint_bound_short {E : Type*} [PseudoMetricSpace E]
    {a b C₀ : ℝ} {γ : ℝ≥0} {n₀ : ℕ} (hab : a < b) (hC₀ : 0 ≤ C₀) (hγ : 0 < γ) {f : Icc a b → E}
    (hadj : ∀ n, n₀ ≤ n → ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (f (TauCeti.dyadicPoint hab.le n ⟨k + 1, Nat.succ_lt_succ hk⟩))
        (f (TauCeti.dyadicPoint hab.le n ⟨k, Nat.lt_succ_of_lt hk⟩)) ≤
        C₀ * (2⁻¹ : ℝ) ^ ((n : ℝ) * (γ : ℝ)))
    {s t : Icc a b} (hs : s ∈ dyadicGridSet a b) (ht : t ∈ dyadicGridSet a b)
    (hst : dist s t ≤ (2⁻¹ : ℝ) ^ n₀ * (b - a)) :
    dist (f s) (f t) ≤
      2 * (2 : ℝ) ^ (γ : ℝ) / (1 - (2 : ℝ) ^ (-(γ : ℝ))) * C₀ * (b - a) ^ (-(γ : ℝ)) *
        dist s t ^ (γ : ℝ) := by
  have hadj : ∀ n, n₀ ≤ n → ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (f (dyadicIccPt hab.le n (k + 1) (Nat.succ_le_of_lt hk)))
        (f (dyadicIccPt hab.le n k (Nat.le_of_lt hk))) ≤
        C₀ * (2⁻¹ : ℝ) ^ ((n : ℝ) * (γ : ℝ)) := fun n hn k hk ↦ by
    simpa only [dyadicIccPt_eq_dyadicPoint] using hadj n hn k hk
  have hγ_pos : (0 : ℝ) < γ := hγ; have hL : 0 < b - a := sub_pos.mpr hab
  have h1q : 0 < 1 - (2 : ℝ) ^ (-(γ : ℝ)) :=
    sub_pos.mpr (Real.rpow_lt_one_of_one_lt_of_neg one_lt_two (neg_lt_zero.mpr hγ_pos))
  rcases eq_or_ne s t with rfl | hne
  · simp only [dist_self, Real.zero_rpow hγ_pos.ne', mul_zero, le_refl]
  wlog hlt : (s : ℝ) < (t : ℝ) generalizing s t
  · rw [dist_comm (f s) (f t), dist_comm s t]
    exact this ht hs (by rwa [dist_comm]) hne.symm
      (lt_of_le_of_ne (not_lt.mp hlt) fun h ↦ hne (Subtype.ext h.symm))
  have hdist_eq : dist s t = (t : ℝ) - (s : ℝ) := by
    rw [Subtype.dist_eq, Real.dist_eq, abs_sub_comm, abs_of_pos (sub_pos.mpr hlt)]
  set δ := ((t : ℝ) - (s : ℝ)) / (b - a)
  obtain ⟨m, hm_ge, hm_lo, hm_hi⟩ := exists_nat_two_inv_pow_bounds
    (div_pos (sub_pos.mpr hlt) hL) ((div_le_iff₀ hL).mpr (hdist_eq ▸ hst))
  obtain ⟨ns, ks_raw, hks_raw, hxs_raw⟩ := mem_dyadicGridSet_iff.mp hs
  obtain ⟨nt, kt_raw, hkt_raw, hxt_raw⟩ := mem_dyadicGridSet_iff.mp ht
  let d := max ns nt; let r := m + 1 + d
  obtain ⟨js, hjs, hxs⟩ := mem_dyadicGridLevelSet_iff.mp
    (dyadicGridLevelSet_mono (a := a) (b := b) (by omega : ns ≤ r) ⟨ks_raw, hks_raw, hxs_raw⟩)
  obtain ⟨jt, hjt, hxt⟩ := mem_dyadicGridLevelSet_iff.mp
    (dyadicGridLevelSet_mono (a := a) (b := b) (by omega : nt ≤ r) ⟨kt_raw, hkt_raw, hxt_raw⟩)
  have hs_pt : s = dyadicIccPt hab.le r js hjs := Subtype.ext hxs
  have ht_pt : t = dyadicIccPt hab.le r jt hjt := Subtype.ext hxt
  have hdiff_δ : δ = ((jt : ℝ) - (js : ℝ)) * (2⁻¹ : ℝ) ^ r := by
    dsimp only [δ]; rw [hxt, hxs, dyadicGridPt_sub_dyadicGridPt, mul_div_cancel_right₀ _ hL.ne']
  have hlo_δ : (2⁻¹ : ℝ) ^ (m + 1) < δ := hm_lo
  have hhi_δ : δ ≤ (2⁻¹ : ℝ) ^ m := hm_hi
  have hnat_gt : js + 2 ^ d < jt := by
    have h1 : (2⁻¹ : ℝ) ^ (m + 1) * 1 <
        (2⁻¹ : ℝ) ^ (m + 1) * (((jt : ℝ) - (js : ℝ)) * ((2 : ℝ) ^ d)⁻¹) := by
      rw [hdiff_δ, show (2⁻¹ : ℝ) ^ r = (2⁻¹ : ℝ) ^ (m + 1) * ((2 : ℝ) ^ d)⁻¹ by
        rw [pow_add (2⁻¹ : ℝ) (m + 1) d, inv_pow, inv_pow]] at hlo_δ
      linarith
    have h2 := (lt_mul_inv_iff₀ (by positivity : (0 : ℝ) < (2 : ℝ) ^ d)).mp
      (lt_of_mul_lt_mul_left h1 (by positivity))
    exact_mod_cast (by linarith : (js : ℝ) + (2 : ℝ) ^ d < (jt : ℝ))
  have hnat_le : jt ≤ js + 2 * 2 ^ d := by
    have hr : (2⁻¹ : ℝ) ^ r = (2⁻¹ : ℝ) ^ m * (2 * (2 : ℝ) ^ d)⁻¹ := by
      change (2⁻¹ : ℝ) ^ (m + 1 + d) = _
      rw [pow_add, pow_succ, inv_pow, inv_pow, mul_inv]; ring
    have h1 : (2⁻¹ : ℝ) ^ m * (((jt : ℝ) - (js : ℝ)) * (2 * (2 : ℝ) ^ d)⁻¹) ≤
        (2⁻¹ : ℝ) ^ m * 1 := by rw [hdiff_δ, hr] at hhi_δ; linarith
    have h2 := (mul_inv_le_iff₀ (by positivity : (0 : ℝ) < 2 * (2 : ℝ) ^ d)).mp
      (le_of_mul_le_mul_left h1 (by positivity))
    exact_mod_cast (by linarith : (jt : ℝ) ≤ (js : ℝ) + 2 * (2 : ℝ) ^ d)
  let ks := js / 2 ^ d; let kt := jt / 2 ^ d; have hd_pos : 0 < 2 ^ d := by positivity
  have hjs_lo : ks * 2 ^ d ≤ js := Nat.div_mul_le_self js (2 ^ d)
  have hjs_hi : js < (ks + 1) * 2 ^ d := by rw [add_one_mul]; exact Nat.lt_div_mul_add hd_pos
  have hjt_lo : kt * 2 ^ d ≤ jt := Nat.div_mul_le_self jt (2 ^ d)
  have hjt_hi : jt < (kt + 1) * 2 ^ d := by rw [add_one_mul]; exact Nat.lt_div_mul_add hd_pos
  have hks_lt_kt : ks + 1 ≤ kt := by
    by_contra hcon; have := Nat.mul_le_mul_right (2 ^ d) (by omega : kt ≤ ks)
    rw [add_one_mul] at hjt_hi; omega
  have hkt_le_ks2 : kt ≤ (ks + 1) + 1 := by
    by_contra hcon; have := Nat.mul_le_mul_right (2 ^ d) (by omega : ks + 3 ≤ kt)
    have : (ks + 1) * 2 ^ d + 2 * 2 ^ d = (ks + 3) * 2 ^ d := by ring
    omega
  have hkt_le_pow : kt ≤ 2 ^ (m + 1) :=
    Nat.le_of_mul_le_mul_right (pow_add 2 (m + 1) d ▸ hjt_lo.trans hjt) hd_pos
  have hks1_le_pow : ks + 1 ≤ 2 ^ (m + 1) := hks_lt_kt.trans hkt_le_pow
  have hsum_bound := sum_Ioc_dyadic_rpow_le hC₀ hγ (m + 1) d
  have hleft : dist (f s) (f (dyadicIccPt hab.le (m + 1) (ks + 1) hks1_le_pow)) ≤
      C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))) * (2⁻¹ : ℝ) ^ (((m + 1 : ℕ) : ℝ) * (γ : ℝ)) := by
    refine le_trans ?_ hsum_bound; rw [hs_pt]
    by_cases hjs_lo_eq : js = ks * 2 ^ d
    · rw [show dyadicIccPt hab.le r js hjs =
          dyadicIccPt hab.le (m + 1) ks (Nat.le_of_succ_le hks1_le_pow) from
        Subtype.ext (by rw [coe_dyadicIccPt, coe_dyadicIccPt, hjs_lo_eq, dyadicGridPt_add_mul_pow]),
        dist_comm]
      exact (hadj (m + 1) (by omega) ks (Nat.lt_of_succ_le hks1_le_pow)).trans
        (le_add_of_nonneg_right (Finset.sum_nonneg fun _ _ ↦ by positivity))
    · exact (dist_dyadicIccPt_chaining hab.le hC₀ hadj d (m + 1) (by omega) js (ks + 1)
        hjs hks1_le_pow (by rw [add_one_mul]; omega)
        (by rw [add_one_mul]; have := lt_of_le_of_ne hjs_lo (Ne.symm hjs_lo_eq); omega)).trans
        (le_add_of_nonneg_left (by positivity))
  have hright := (add_le_add_right (ht_pt ▸ dist_dyadicIccPt_chaining hab.le hC₀ hadj d (m + 1)
    (by omega) jt kt hjt hkt_le_pow hjt_hi (by omega)) _).trans hsum_bound
  have hmid : dist (f (dyadicIccPt hab.le (m + 1) (ks + 1) hks1_le_pow))
      (f (dyadicIccPt hab.le (m + 1) kt hkt_le_pow)) ≤
      C₀ * (2⁻¹ : ℝ) ^ (((m + 1 : ℕ) : ℝ) * (γ : ℝ)) := by
    rcases hks_lt_kt.eq_or_lt with heq_k | hlt_k
    · rw [show dyadicIccPt hab.le (m + 1) (ks + 1) hks1_le_pow =
          dyadicIccPt hab.le (m + 1) kt hkt_le_pow from
        Subtype.ext (by simp [heq_k]), dist_self]; positivity
    · have hkt_eq : kt = ks + 1 + 1 := by omega
      rw [show dyadicIccPt hab.le (m + 1) kt hkt_le_pow =
          dyadicIccPt hab.le (m + 1) (ks + 1 + 1) (hkt_eq ▸ hkt_le_pow) from
        Subtype.ext (by simp [hkt_eq]), dist_comm]
      exact hadj (m + 1) (by omega) (ks + 1) (by omega)
  have htot : dist (f s) (f t) ≤
      2 * (C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))) * (2⁻¹ : ℝ) ^ (((m + 1 : ℕ) : ℝ) * (γ : ℝ))) := by
    have htri1 := dist_triangle (f s) (f (dyadicIccPt hab.le (m + 1) (ks + 1) hks1_le_pow)) (f t)
    have htri2 := dist_triangle (f (dyadicIccPt hab.le (m + 1) (ks + 1) hks1_le_pow))
      (f (dyadicIccPt hab.le (m + 1) kt hkt_le_pow)) (f t)
    rw [dist_comm (f (dyadicIccPt hab.le (m + 1) kt hkt_le_pow)) (f t)] at htri2; linarith
  have hm_pow_le : (2⁻¹ : ℝ) ^ (((m + 1 : ℕ) : ℝ) * (γ : ℝ)) ≤
      (2 : ℝ) ^ (γ : ℝ) * (b - a) ^ (-(γ : ℝ)) * dist s t ^ (γ : ℝ) := by
    have hle_δ : (2⁻¹ : ℝ) ^ (((m + 1 : ℕ) : ℝ) * (γ : ℝ)) ≤ δ ^ (γ : ℝ) := by
      rw [Real.rpow_mul (by norm_num), Real.rpow_natCast]
      exact Real.rpow_le_rpow (by positivity) hm_lo.le hγ_pos.le
    have hδ_eq : δ ^ (γ : ℝ) = (b - a) ^ (-(γ : ℝ)) * dist s t ^ (γ : ℝ) := by
      rw [show δ = (b - a)⁻¹ * dist s t by rw [hdist_eq]; ring,
        Real.mul_rpow (by positivity) dist_nonneg, Real.inv_rpow hL.le, Real.rpow_neg hL.le]
    exact (hle_δ.trans_eq (hδ_eq.trans (one_mul _).symm)).trans
      ((mul_le_mul_of_nonneg_right (Real.one_le_rpow one_le_two hγ_pos.le)
        (by positivity)).trans_eq (by ring))
  exact htot.trans <| (mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_left hm_pow_le (by positivity)) zero_le_two).trans_eq (by ring)

/-- **Deterministic dyadic chaining (global Hölder bound on `dyadicGridSet a b`)**: if
`f : Set.Icc a b → E` (`a < b`) satisfies the adjacent `TauCeti.dyadicPoint` increment bound for
all `n ≥ n₀`, then `f` is `γ`-Hölder continuous across `dyadicGridSet a b`. -/
theorem memHolderOn_dyadicGridSet_of_adjacent_bound {E : Type*} [PseudoMetricSpace E]
    {a b C₀ : ℝ} {γ : ℝ≥0} (n₀ : ℕ) (hab : a < b) (hC₀ : 0 ≤ C₀) (hγ : 0 < γ) {f : Icc a b → E}
    (hadj : ∀ n, n₀ ≤ n → ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (f (TauCeti.dyadicPoint hab.le n ⟨k + 1, Nat.succ_lt_succ hk⟩))
        (f (TauCeti.dyadicPoint hab.le n ⟨k, Nat.lt_succ_of_lt hk⟩)) ≤
        C₀ * (2⁻¹ : ℝ) ^ ((n : ℝ) * (γ : ℝ))) :
    MemHolderOn γ f (dyadicGridSet a b) := by
  have hγ_pos : (0 : ℝ) < γ := hγ; have hL : 0 < b - a := sub_pos.mpr hab
  have h1q : 0 < 1 - (2 : ℝ) ^ (-(γ : ℝ)) :=
    sub_pos.mpr (Real.rpow_lt_one_of_one_lt_of_neg one_lt_two (neg_lt_zero.mpr hγ_pos))
  have hadj' : ∀ n, n₀ ≤ n → ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (f (dyadicIccPt hab.le n (k + 1) (Nat.succ_le_of_lt hk)))
        (f (dyadicIccPt hab.le n k (Nat.le_of_lt hk))) ≤
        C₀ * (2⁻¹ : ℝ) ^ ((n : ℝ) * (γ : ℝ)) := fun n hn k hk ↦ by
    simpa only [dyadicIccPt_eq_dyadicPoint] using hadj n hn k hk
  set Kshort : ℝ :=
    2 * (2 : ℝ) ^ (γ : ℝ) / (1 - (2 : ℝ) ^ (-(γ : ℝ))) * C₀ * (b - a) ^ (-(γ : ℝ))
  let a₀ : Icc a b := dyadicIccPt hab.le n₀ 0 (Nat.zero_le _)
  let g₀ : ℕ → ℝ := fun k ↦
    dist (f (dyadicIccPt hab.le n₀ (min k (2 ^ n₀)) (min_le_right ..))) (f a₀)
  set M_coarse : ℝ := ∑ k ∈ Finset.range (2 ^ n₀ + 1), g₀ k
  have hdist_a₀ (s : Icc a b) (hs : s ∈ dyadicGridSet a b) :
      dist (f s) (f a₀) ≤ M_coarse + C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))) := by
    obtain ⟨ns, ks, hks, hxs⟩ := mem_dyadicGridSet_iff.mp hs
    let d := max ns n₀ - n₀
    obtain ⟨j, hj, hxj⟩ := mem_dyadicGridLevelSet_iff.mp
      (dyadicGridLevelSet_mono (a := a) (b := b) (by omega : ns ≤ n₀ + d) ⟨ks, hks, hxs⟩)
    let k₀ := j / 2 ^ d; have hd_pos : 0 < 2 ^ d := by positivity
    have hk₀_le : k₀ ≤ 2 ^ n₀ :=
      Nat.le_of_mul_le_mul_right (pow_add 2 n₀ d ▸ (Nat.div_mul_le_self j (2 ^ d)).trans hj) hd_pos
    have hs_eq : s = dyadicIccPt hab.le (n₀ + d) j hj := Subtype.ext hxj
    have hlo_k₀ : k₀ * 2 ^ d ≤ j := Nat.div_mul_le_self j (2 ^ d)
    have hfine : dist (f s) (f (dyadicIccPt hab.le n₀ k₀ hk₀_le)) ≤
        C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))) :=
      ((hs_eq ▸ dist_dyadicIccPt_chaining hab.le hC₀ hadj' d n₀ le_rfl j k₀ hj hk₀_le
        (add_one_mul k₀ (2 ^ d) ▸ Nat.lt_div_mul_add hd_pos) (by omega)).trans
        (le_add_of_nonneg_left (by positivity))).trans
        ((sum_Ioc_dyadic_rpow_le hC₀ hγ n₀ d).trans
          ((mul_le_mul_of_nonneg_left (Real.rpow_le_one (by norm_num) (by norm_num) (by positivity))
            (by positivity)).trans_eq (mul_one _)))
    have hcoarse_k₀ : dist (f (dyadicIccPt hab.le n₀ k₀ hk₀_le)) (f a₀) ≤ M_coarse := by
      rw [show dist (f (dyadicIccPt hab.le n₀ k₀ hk₀_le)) (f a₀) = g₀ k₀ by
        congr 2; exact Subtype.ext (by simp [min_eq_left hk₀_le])]
      exact Finset.single_le_sum (f := g₀) (fun _ _ ↦ dist_nonneg) (Finset.mem_range.mpr (by omega))
    linarith [dist_triangle (f s) (f (dyadicIccPt hab.le n₀ k₀ hk₀_le)) (f a₀)]
  set D : ℝ≥0 := (2 * (M_coarse + C₀ / (1 - (2 : ℝ) ^ (-(γ : ℝ))))).toNNReal
  set δ : ℝ≥0 := ((2⁻¹ : ℝ) ^ n₀ * (b - a)).toNNReal
  refine ⟨Kshort.toNNReal + D * δ ^ (-(γ : ℝ)),
    HolderOnWith.of_dist_lt_of_dist_le (Real.toNNReal_pos.mpr (by positivity))
      (fun s hs t ht hst ↦ ?_) fun s hs t ht ↦ ?_⟩
  · rw [Real.coe_toNNReal _ (by positivity)]; rw [Real.coe_toNNReal _ (by positivity)] at hst
    exact dist_le_of_dyadicPoint_bound_short hab hC₀ hγ hadj hs ht hst.le
  · have hM : 0 ≤ M_coarse := Finset.sum_nonneg fun _ _ ↦ dist_nonneg
    rw [Real.coe_toNNReal _ (by positivity)]
    linarith [dist_triangle_right (f s) (f t) (f a₀), hdist_a₀ s hs, hdist_a₀ t ht]

end DyadicChaining

/-! ### Probabilistic dyadic tail summability and Borel–Cantelli bounds -/

namespace ProbabilityTheory

section DyadicProbabilistic

/-- **Probabilistic dyadic tail summability**: for `IsAEKolmogorovProcess X P p q M` on
`Set.Icc a b` (`a < b`) with `1 < q` and `γ < (q - 1) / p`, the probabilities of violating the
level-`n` dyadic increment threshold `2⁻¹ ^ (n * γ)` along `TauCeti.dyadicPoint` are summable over
`n : ℕ`. -/
theorem IsAEKolmogorovProcess.tsum_measure_dyadicPoint_ge_lt_top
    {Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [PseudoMetricSpace E]
    {a b p q : ℝ} {M : ℝ≥0} {X : Icc a b → Ω → E}
    (hab : a < b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q)
    {γ : ℝ} (hγ : γ < (q - 1) / p) :
    (∑' n : ℕ, P {ω | ∃ (k : ℕ) (hk : k < 2 ^ n),
      (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
        dist (X (TauCeti.dyadicPoint hab.le n ⟨k + 1, Nat.succ_lt_succ hk⟩) ω)
          (X (TauCeti.dyadicPoint hab.le n ⟨k, Nat.lt_succ_of_lt hk⟩) ω)}) < ∞ := by
  have heq_set (n : ℕ) : {ω | ∃ (k : ℕ) (hk : k < 2 ^ n),
      (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
        dist (X (TauCeti.dyadicPoint hab.le n ⟨k + 1, Nat.succ_lt_succ hk⟩) ω)
          (X (TauCeti.dyadicPoint hab.le n ⟨k, Nat.lt_succ_of_lt hk⟩) ω)} =
      {ω | ∃ (k : ℕ) (hk : k < 2 ^ n),
        (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
          dist (X (dyadicIccPt hab.le n (k + 1) (Nat.succ_le_of_lt hk)) ω)
            (X (dyadicIccPt hab.le n k (Nat.le_of_lt hk)) ω)} := by
    ext ω; refine exists_congr fun k ↦ exists_congr fun hk ↦ ?_
    rw [dyadicIccPt_eq_dyadicPoint, dyadicIccPt_eq_dyadicPoint]
  simp_rw [heq_set]
  have hp : 0 < p := hX.p_pos; have hL : 0 < b - a := sub_pos.mpr hab
  have hexp_pos : 0 < q - 1 - p * γ := by linarith [(lt_div_iff₀ hp).mp hγ]
  set r : ℝ≥0∞ := ENNReal.ofReal ((2⁻¹ : ℝ) ^ (q - 1 - p * γ))
  have hr_lt_one : r < 1 := by
    rw [← ENNReal.ofReal_one]
    exact (ENNReal.ofReal_lt_ofReal_iff zero_lt_one).mpr
      (Real.rpow_lt_one (by norm_num) (by norm_num) hexp_pos)
  set A : ℝ≥0∞ := (M : ℝ≥0∞) * ENNReal.ofReal (b - a) ^ q
  have hA_ne_top : A ≠ ∞ := ENNReal.mul_ne_top ENNReal.coe_ne_top
    (ENNReal.rpow_ne_top_of_nonneg (by linarith) ENNReal.ofReal_ne_top)
  have hlevel (n : ℕ) :
      P {ω | ∃ (k : ℕ) (hk : k < 2 ^ n),
        (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
          dist (X (dyadicIccPt hab.le n (k + 1) (Nat.succ_le_of_lt hk)) ω)
            (X (dyadicIccPt hab.le n k (Nat.le_of_lt hk)) ω)} ≤ A * r ^ n := by
    let E_nk : Fin (2 ^ n) → Set Ω := fun k ↦
      {ω | (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
        dist (X (dyadicIccPt hab.le n (k.1 + 1) (Nat.succ_le_of_lt k.2)) ω)
          (X (dyadicIccPt hab.le n k.1 (Nat.le_of_lt k.2)) ω)}
    have hterm (k : Fin (2 ^ n)) :
        P (E_nk k) ≤ A * ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * (q - p * γ))) := by
      set s₁ := dyadicIccPt hab.le n (k.1 + 1) (Nat.succ_le_of_lt k.2)
      set s₀ := dyadicIccPt hab.le n k.1 (Nat.le_of_lt k.2)
      have hε_pos : 0 < (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) := by positivity
      set ε : ℝ≥0∞ := ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * γ))
      have hεp_ne_zero : ε ^ p ≠ 0 :=
        (ENNReal.rpow_pos (ENNReal.ofReal_pos.mpr hε_pos) ENNReal.ofReal_ne_top).ne'
      have hεp_ne_top : ε ^ p ≠ ∞ := ENNReal.rpow_ne_top_of_nonneg hp.le ENNReal.ofReal_ne_top
      have hset_edist : E_nk k ⊆ {ω | ε ^ p ≤ edist (X s₁ ω) (X s₀ ω) ^ p} := fun ω hω ↦
        ENNReal.rpow_le_rpow (edist_dist (X s₁ ω) (X s₀ ω) ▸ ENNReal.ofReal_le_ofReal hω) hp.le
      have hed_st : edist s₁ s₀ = ENNReal.ofReal ((2⁻¹ : ℝ) ^ n * (b - a)) := by
        rw [edist_dist, Subtype.dist_eq, coe_dyadicIccPt, coe_dyadicIccPt, Real.dist_eq,
          dyadicGridPt_sub_dyadicGridPt]
        push_cast; rw [add_sub_cancel_left, one_mul, abs_of_pos (by positivity)]
      have hεp_eq : (ε ^ p)⁻¹ = ENNReal.ofReal ((2⁻¹ : ℝ) ^ (-(n : ℝ) * p * γ)) := by
        rw [ENNReal.ofReal_rpow_of_pos hε_pos, ← ENNReal.ofReal_inv_of_pos (by positivity),
          ← Real.rpow_mul (by norm_num), ← Real.rpow_neg (by norm_num),
          show -((n : ℝ) * γ * p) = -(n : ℝ) * p * γ by ring]
      have h2nq : ENNReal.ofReal ((2⁻¹ : ℝ) ^ n) ^ q =
          ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * q)) := by
        rw [ENNReal.ofReal_rpow_of_pos (by positivity),
          ← Real.rpow_natCast (2⁻¹ : ℝ) n, ← Real.rpow_mul (by norm_num)]
      have hmul_pow : ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * q)) *
          ENNReal.ofReal ((2⁻¹ : ℝ) ^ (-(n : ℝ) * p * γ)) =
          ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * (q - p * γ))) := by
        rw [← ENNReal.ofReal_mul (by positivity), ← Real.rpow_add (by norm_num),
          show (n : ℝ) * q + -(n : ℝ) * p * γ = (n : ℝ) * (q - p * γ) by ring]
      refine ((measure_mono hset_edist).trans
        (meas_ge_le_lintegral_div (hX.aemeasurable_edist.pow_const p) hεp_ne_zero hεp_ne_top)).trans
        ((ENNReal.div_le_div_right (hX.kolmogorovCondition s₁ s₀) (ε ^ p)).trans_eq ?_)
      rw [hed_st, ENNReal.ofReal_mul (by positivity),
        ENNReal.mul_rpow_of_nonneg _ _ (by linarith), div_eq_mul_inv, hεp_eq, h2nq,
        show (M : ℝ≥0∞) * (ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * q)) *
            ENNReal.ofReal (b - a) ^ q) * ENNReal.ofReal ((2⁻¹ : ℝ) ^ (-(n : ℝ) * p * γ)) =
          A * (ENNReal.ofReal ((2⁻¹ : ℝ) ^ ((n : ℝ) * q)) *
            ENNReal.ofReal ((2⁻¹ : ℝ) ^ (-(n : ℝ) * p * γ))) by
          simp only [A, mul_assoc, mul_left_comm (ENNReal.ofReal (b - a) ^ q)], hmul_pow]
    have hsub : {ω | ∃ (k : ℕ) (hk : k < 2 ^ n),
        (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) ≤
          dist (X (dyadicIccPt hab.le n (k + 1) (Nat.succ_le_of_lt hk)) ω)
            (X (dyadicIccPt hab.le n k (Nat.le_of_lt hk)) ω)} ⊆ ⋃ k : Fin (2 ^ n), E_nk k :=
      fun _ ⟨k, hk, hω⟩ ↦ mem_iUnion.mpr ⟨⟨k, hk⟩, hω⟩
    refine ((measure_mono hsub).trans (measure_iUnion_fintype_le P E_nk)).trans
      ((Finset.sum_le_sum fun k _ ↦ hterm k).trans_eq ?_)
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    have h2n : ((2 ^ n : ℕ) : ℝ≥0∞) = ENNReal.ofReal ((2 : ℝ) ^ n) := by
      rw [ENNReal.ofReal_pow zero_le_two, ENNReal.ofReal_ofNat, Nat.cast_pow, Nat.cast_ofNat]
    have hrn : r ^ n = ENNReal.ofReal ((2 : ℝ) ^ n * (2⁻¹ : ℝ) ^ ((n : ℝ) * (q - p * γ))) := by
      rw [← ENNReal.ofReal_pow (by positivity),
        ← Real.rpow_natCast ((2⁻¹ : ℝ) ^ (q - 1 - p * γ)) n, ← Real.rpow_mul (by norm_num)]
      congr 1
      rw [show (2 : ℝ) ^ n = (2⁻¹ : ℝ) ^ (-(n : ℝ)) by
        rw [Real.rpow_neg (by norm_num), Real.rpow_natCast, inv_pow, inv_inv],
        ← Real.rpow_add (by norm_num)]
      congr 1; ring
    rw [h2n, hrn, ENNReal.ofReal_mul (by positivity)]; ring
  exact (ENNReal.tsum_mul_left ▸ tsum_le_tsum hlevel).trans_lt
    (ENNReal.mul_lt_top hA_ne_top.lt_top (tsum_geometric_lt_top.mpr hr_lt_one))

/-- **Almost-sure dyadic increment bound**: by the first Borel–Cantelli lemma, under
`IsAEKolmogorovProcess X P p q M` on `Set.Icc a b` (`a < b`) with `1 < q` and `γ < (q - 1) / p`,
almost every sample path eventually satisfies all level-`n` adjacent dyadic bounds
`< 2⁻¹ ^ (n * γ)` along `TauCeti.dyadicPoint`. -/
theorem IsAEKolmogorovProcess.ae_eventually_dyadicPoint_lt
    {Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [PseudoMetricSpace E]
    {a b p q : ℝ} {M : ℝ≥0} {X : Icc a b → Ω → E}
    (hab : a < b) (hX : IsAEKolmogorovProcess X P p q M) (hq : 1 < q)
    {γ : ℝ} (hγ : γ < (q - 1) / p) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ (k : ℕ) (hk : k < 2 ^ n),
      dist (X (TauCeti.dyadicPoint hab.le n ⟨k + 1, Nat.succ_lt_succ hk⟩) ω)
        (X (TauCeti.dyadicPoint hab.le n ⟨k, Nat.lt_succ_of_lt hk⟩) ω) <
        (2⁻¹ : ℝ) ^ ((n : ℝ) * γ) := by
  filter_upwards [ae_eventually_notMem
    (hX.tsum_measure_dyadicPoint_ge_lt_top hab hq hγ).ne] with ω hω
  filter_upwards [hω] with n hn k hk
  exact lt_of_not_ge fun hge ↦ hn ⟨k, hk, hge⟩
end DyadicProbabilistic

end ProbabilityTheory
