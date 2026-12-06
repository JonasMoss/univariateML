module

public import PaperLib.Probability.CentralLimitTheorem.LindebergFeller
public import PaperLib.Probability.CentralLimitTheorem.MartingaleArray
public import PaperLib.Probability.CentralLimitTheorem.PolyaSlutsky

import Mathlib.MeasureTheory.Function.ConditionalExpectation.PullOut
import Mathlib.Probability.BorelCantelli
import Mathlib.Probability.Independence.InfinitePi

/-!
# Conditional Lindeberg Martingale Array CLTs, Integer Reindexing, and Slutsky Perturbations

Truncating large jumps of a square-integrable martingale difference array at an asymptotically
vanishing deterministic level `ε n → 0` reduces the Hall–Heyde / Dvoretzky central limit theorem
under the conditional Lindeberg condition (`ProbabilityTheory.IsCondLindebergArray`) directly to
the bounded-jump martingale array theorem
`ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum`.
This module further establishes the Markov–conditional-expectation bridge from unconditional to
conditional Lindeberg arrays, `ℤ`-indexed `Finset.Icc 1 n` wrappers, varying-space additive and
Gaussian ratio Slutsky perturbations, and nontrivial witnesses on `ℝ` and `(ℕ → ℝ)`.

## Main declarations

* `ProbabilityTheory.IsCondLindebergArray`, `ProbabilityTheory.IsUncondLindebergArray`,
  `ProbabilityTheory.isLindebergArray_iff_memLp_and_isUncondLindebergArray`,
  `ProbabilityTheory.IsUncondLindebergArray.isCondLindebergArray`: conditional and unconditional
  triangular-array Lindeberg conditions and the Markov–conditional-expectation bridge.
* `ProbabilityTheory.IsMartingaleDiffArray.tendsto_measureReal_abs_sum_ge_zero`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum_of_condLindeberg`,
  `ProbabilityTheory.IsMartingaleDiffArray.tendstoInDistribution_sum_of_uncondLindeberg`:
  predictable-cutoff negligibility and Hall–Heyde conditional/unconditional Lindeberg CLTs.
* `ProbabilityTheory.tendstoInDistribution_sum_Icc_of_condLindeberg`,
  `ProbabilityTheory.tendstoInDistribution_sum_Icc_of_uncondLindeberg`: `ℤ`-indexed martingale
  difference array central limit theorems over `Finset.Icc (1 : ℤ) n`.
* `MeasureTheory.TendstoInDistribution.add_of_tendstoInMeasure_zero`,
  `ProbabilityTheory.TendstoInDistribution.add_div_gaussianReal_of_tendstoInMeasure`:
  varying-space additive and additive-ratio Gaussian Slutsky perturbation theorems.
* `ProbabilityTheory.exists_condLindebergArray_and_not_condLindebergArray`,
  `ProbabilityTheory.exists_martingaleDiffArray_condLindeberg_gaussianReal_std_witness`,
  `ProbabilityTheory.exists_add_div_gaussianReal_slutsky_witness`: `[Nontrivial]` non-vacuity and
  sharpness witnesses on `ℝ` and `(ℕ → ℝ)`.
-/

public section

open Filter MeasureTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

section Helpers

private lemma sum_indicator_prefix_le {v : ℕ → ℝ} {m : ℕ} {K : ℝ} (hK : 0 ≤ K)
    (hv : ∀ j < m, 0 ≤ v j) :
    ∑ j ∈ Finset.range m,
      (if ∑ r ∈ Finset.range (j + 1), v r ≤ K then (1 : ℝ) else 0) * v j ≤ K := by
  induction m with
  | zero => simp [hK]
  | succ m ih =>
    by_cases hlast : ∑ r ∈ Finset.range (m + 1), v r ≤ K
    · refine (Finset.sum_le_sum fun j hj ↦ ?_).trans hlast
      have hsub : ∑ r ∈ Finset.range (j + 1), v r ≤ K :=
        (Finset.sum_le_sum_of_subset_of_nonneg
          (Finset.range_mono (Nat.succ_le_of_lt (Finset.mem_range.mp hj)))
          fun r hr _ ↦ hv r (Finset.mem_range.mp hr)).trans hlast
      rw [ite_eq_left hsub, one_mul]
    · rw [Finset.sum_range_succ, ite_eq_right hlast, zero_mul, add_zero]
      exact ih fun j hj ↦ hv j (Nat.lt_succ_of_lt hj)

private lemma condExp_sub_condExp_sq_le {Ω₀ : Type*} {m m₀ : MeasurableSpace Ω₀}
    {μ : Measure Ω₀} [IsProbabilityMeasure μ] (hm : m ≤ m₀) {Y : Ω₀ → ℝ}
    (hY : MemLp Y 2 μ) :
    μ[fun ω ↦ (Y ω - μ[Y | m] ω) ^ 2 | m] ≤ᵐ[μ] μ[fun ω ↦ Y ω ^ 2 | m] := by
  let mY : Ω₀ → ℝ := μ[Y | m]
  have hmY2 : MemLp mY 2 μ := hY.condExp one_le_two
  have hY2 : Integrable (fun ω ↦ Y ω ^ 2) μ := hY.integrable_sq
  have hmY_sq : Integrable (fun ω ↦ mY ω ^ 2) μ := hmY2.integrable_sq
  have hprod : Integrable (fun ω ↦ mY ω * Y ω) μ := hmY2.integrable_mul hY
  have hpull : μ[fun ω ↦ mY ω * Y ω | m] =ᵐ[μ] fun ω ↦ mY ω ^ 2 :=
    (condExp_mul_of_stronglyMeasurable_left stronglyMeasurable_condExp hprod
      (hY.integrable one_le_two)).trans (.of_forall fun ω ↦ by simp [mY, sq])
  have hself : μ[fun ω ↦ mY ω ^ 2 | m] = fun ω ↦ mY ω ^ 2 :=
    condExp_of_stronglyMeasurable hm (stronglyMeasurable_condExp.pow 2) hmY_sq
  have hsub_eq : (fun ω ↦ (Y ω - mY ω) ^ 2) =
      ((fun ω ↦ Y ω ^ 2) - (2 : ℝ) • fun ω ↦ mY ω * Y ω) + fun ω ↦ mY ω ^ 2 := by
    ext ω; simp only [Pi.add_apply, Pi.sub_apply, Pi.smul_apply, smul_eq_mul]; ring
  rw [hsub_eq]
  filter_upwards [condExp_add (hY2.sub (hprod.smul (2 : ℝ))) hmY_sq m,
    condExp_sub hY2 (hprod.smul (2 : ℝ)) m,
    condExp_smul (μ := μ) (2 : ℝ) (fun ω ↦ mY ω * Y ω) m, hpull] with ω ha hs hsm hp
  simp only [Pi.add_apply, Pi.sub_apply, Pi.smul_apply, smul_eq_mul] at ha hs hsm hp
  rw [ha, hs, hsm, hp, hself]
  nlinarith [sq_nonneg (mY ω)]

private lemma abs_condExp_sq_sub_le {Ω₀ : Type*} {m m₀ : MeasurableSpace Ω₀}
    {μ : Measure Ω₀} {X X' : Ω₀ → ℝ}
    (hX : MemLp X 2 μ) (hX' : MemLp X' 2 μ) {c : ℝ} (hc : 0 < c) :
    ∀ᵐ ω ∂μ, |μ[fun ω' ↦ X' ω' ^ 2 | m] ω - μ[fun ω' ↦ X ω' ^ 2 | m] ω| ≤
      c * μ[fun ω' ↦ X ω' ^ 2 | m] ω +
        (1 + c⁻¹) * μ[fun ω' ↦ (X ω' - X' ω') ^ 2 | m] ω := by
  let R : Ω₀ → ℝ := fun ω ↦ X ω - X' ω
  have hX2 : Integrable (fun ω ↦ X ω ^ 2) μ := hX.integrable_sq
  have hX'2 : Integrable (fun ω ↦ X' ω ^ 2) μ := hX'.integrable_sq
  have hR2 : Integrable (fun ω ↦ R ω ^ 2) μ := (hX.sub hX').integrable_sq
  have hpt (ω : Ω₀) : |X' ω ^ 2 - X ω ^ 2| ≤ c * X ω ^ 2 + (1 + c⁻¹) * R ω ^ 2 := by
    have hsq : 0 ≤ (√c * |X ω| - (√c)⁻¹ * |R ω|) ^ 2 := sq_nonneg _
    rw [sub_sq, mul_pow, mul_pow, Real.sq_sqrt hc.le, inv_pow, Real.sq_sqrt hc.le,
      sq_abs, sq_abs] at hsq
    have hsc : √c * (√c)⁻¹ = 1 := mul_inv_cancel₀ (Real.sqrt_pos.mpr hc).ne'
    have hyoung : 2 * |X ω * R ω| ≤ c * X ω ^ 2 + c⁻¹ * R ω ^ 2 := by
      rw [abs_mul]
      calc 2 * (|X ω| * |R ω|) = 2 * (√c * |X ω|) * ((√c)⁻¹ * |R ω|) := by
            rw [show 2 * (√c * |X ω|) * ((√c)⁻¹ * |R ω|) =
              2 * (√c * (√c)⁻¹) * (|X ω| * |R ω|) by ring, hsc, mul_one]
        _ ≤ c * X ω ^ 2 + c⁻¹ * R ω ^ 2 := by linarith
    have hid : X' ω ^ 2 - X ω ^ 2 = R ω ^ 2 - 2 * (X ω * R ω) := by dsimp only [R]; ring
    calc |X' ω ^ 2 - X ω ^ 2| ≤ |R ω ^ 2| + |2 * (X ω * R ω)| := hid ▸ abs_sub _ _
      _ = R ω ^ 2 + 2 * |X ω * R ω| := by rw [abs_of_nonneg (sq_nonneg _), abs_mul, abs_two]
      _ ≤ c * X ω ^ 2 + (1 + c⁻¹) * R ω ^ 2 := by linarith
  have hmono := condExp_mono (m := m) (hX'2.sub hX2).abs
    ((hX2.smul c).add (hR2.smul (1 + c⁻¹))) (.of_forall hpt)
  filter_upwards [condExp_sub hX'2 hX2 m,
    abs_condExp_ae_le_condExp_abs (μ := μ) (m := m)
      ((fun ω ↦ X' ω ^ 2) - fun ω ↦ X ω ^ 2), hmono,
    condExp_add (hX2.smul c) (hR2.smul (1 + c⁻¹)) m,
    condExp_smul (μ := μ) c (fun ω ↦ X ω ^ 2) m,
    condExp_smul (μ := μ) (1 + c⁻¹) (fun ω ↦ R ω ^ 2) m] with ω hs ha hm ha' hs1 hs2
  simp only [Pi.sub_apply, Pi.abs_apply, Pi.add_apply, Pi.smul_apply, smul_eq_mul]
    at hs ha hm ha' hs1 hs2
  exact (congrArg abs hs).symm.trans_le (ha.trans (hm.trans (by rw [ha', hs1, hs2])))

private lemma exists_seq_pos_tendsto_zero_of_condLindeberg {Ω : ℕ → Type*}
    {mΩ : ∀ n, MeasurableSpace (Ω n)} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsFiniteMeasure (P n)] (L : ℝ → (n : ℕ) → Ω n → ℝ)
    (hL : ∀ ε : ℝ, 0 < ε → ∀ δ : ℝ, 0 < δ →
      Tendsto (fun n ↦ (P n).real {ω | δ ≤ L ε n ω}) atTop (𝓝 0)) :
    ∃ ε : ℕ → ℝ, (∀ n, 0 < ε n) ∧ Tendsto ε atTop (𝓝 0) ∧
      ∀ δ : ℝ, 0 < δ → Tendsto (fun n ↦ (P n).real {ω | δ ≤ L (ε n) n ω}) atTop (𝓝 0) := by
  have hN : ∀ m : ℕ, ∃ N : ℕ, ∀ n ≥ N,
      (P n).real {ω | 1 / ((m : ℝ) + 1) ≤ L (1 / ((m : ℝ) + 1)) n ω} < 1 / ((m : ℝ) + 1) := by
    intro m
    have hm : (0 : ℝ) < 1 / ((m : ℝ) + 1) := by positivity
    exact eventually_atTop.mp ((hL _ hm _ hm).eventually (gt_mem_nhds hm))
  choose N hN using hN
  let N' : ℕ → ℕ := Nat.rec (N 0) (fun m r ↦ max (N (m + 1)) (r + 1))
  have hN'_strict : StrictMono N' := strictMono_nat_of_lt_succ fun m ↦
    Nat.lt_of_lt_of_le (Nat.lt_succ_self _) (le_max_right _ _)
  have hN_le : ∀ m, N m ≤ N' m := fun m ↦ by cases m with
    | zero => exact le_rfl
    | succ m => exact le_max_left _ _
  have hm_le_N' : ∀ m, m ≤ N' m := fun m ↦ by
    induction m with
    | zero => exact Nat.zero_le _
    | succ m ih => exact (Nat.succ_le_succ ih).trans (le_max_right _ _)
  let f : ℕ → ℕ → ℕ := fun n m ↦ @ite ℕ (N' m ≤ n) (Nat.decLe (N' m) n) m 0
  let idx : ℕ → ℕ := fun n ↦ (Finset.range (n + 1)).sup (f n)
  have hle_idx : ∀ {m n}, N' m ≤ n → m ≤ idx n := fun {m n} hmn ↦ by
    have hm_le : m ≤ f n m := by simp [f, hmn]
    exact hm_le.trans
      (Finset.le_sup (Finset.mem_range.mpr (Nat.lt_succ_of_le ((hm_le_N' m).trans hmn))))
  have hN'_idx_le : ∀ {n}, N' 0 ≤ n → N' (idx n) ≤ n := fun {n} hn0 ↦ by
    rcases eq_or_ne (idx n) 0 with h0 | hpos
    · rwa [h0]
    · obtain ⟨m, _, hm_eq⟩ := Finset.exists_mem_eq_sup (Finset.range (n + 1))
        ⟨0, Finset.mem_range.mpr (Nat.succ_pos n)⟩ (f n)
      change idx n = f n m at hm_eq
      dsimp only [f] at hm_eq
      split_ifs at hm_eq with hmN
      · rwa [hm_eq]
      · exact absurd hm_eq hpos
  let ε : ℕ → ℝ := fun n ↦ 1 / ((idx n : ℝ) + 1)
  refine ⟨ε, fun _ ↦ by positivity, ?_, fun δ hδ ↦ ?_⟩
  · rw [Metric.tendsto_nhds]; intro η hη
    obtain ⟨m, hm⟩ := exists_nat_one_div_lt hη
    filter_upwards [eventually_ge_atTop (N' m)] with n hn
    rw [Real.dist_eq, sub_zero, abs_of_pos (by positivity : 0 < ε n)]
    exact (one_div_le_one_div_of_le (by positivity)
      (by exact_mod_cast Nat.succ_le_succ (hle_idx hn))).trans_lt hm
  · rw [Metric.tendsto_nhds]; intro η hη
    obtain ⟨m, hm⟩ := exists_nat_one_div_lt (lt_min hδ hη)
    filter_upwards [eventually_ge_atTop (N' m)] with n hn
    rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]
    have hNn : N (idx n) ≤ n :=
      (hN_le _).trans (hN'_idx_le ((hN'_strict.monotone (Nat.zero_le m)).trans hn))
    have h_small : 1 / ((idx n : ℝ) + 1) < min δ η :=
      (one_div_le_one_div_of_le (by positivity)
        (by exact_mod_cast Nat.succ_le_succ (hle_idx hn))).trans_lt hm
    exact (measureReal_mono fun _ hω ↦
      (h_small.trans_le (min_le_left _ _)).le.trans hω).trans_lt
      ((hN (idx n) n hNn).trans (h_small.trans_le (min_le_right _ _)))

private lemma sum_range_add_one_eq_Icc (f : ℤ → ℝ) (n : ℕ) :
    ∑ j ∈ Finset.range n, f ((j : ℤ) + 1) = ∑ t ∈ Finset.Icc (1 : ℤ) n, f t :=
  Finset.sum_bij (fun j _ ↦ (j : ℤ) + 1)
    (fun j hj ↦ by simp only [Finset.mem_range] at hj; simp only [Finset.mem_Icc]; omega)
    (fun _ _ _ _ h ↦ by omega)
    (fun t ht ↦ by
      simp only [Finset.mem_Icc] at ht
      exact ⟨(t - 1).toNat, Finset.mem_range.mpr (by omega), by omega⟩)
    (fun _ _ ↦ rfl)

end Helpers

/-! ### Conditional and Unconditional Triangular-Array Lindeberg Conditions -/

section LindebergConditions

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- A real triangular array `ξ : (n : ℕ) → ℕ → Ω n → ℝ` satisfies the **conditional Lindeberg
condition** with respect to row filtrations `ℱ : (n : ℕ) → Filtration ℕ (mΩ n)`, row lengths
`k : ℕ → ℕ`, and measures `P : (n : ℕ) → Measure (Ω n)` if for all `ε > 0` and `δ > 0`,
`(P n).real {ω | δ ≤ ∑ j < k n, (P n)[ξ_{n,j}^2 1_{|ξ_{n,j}| > ε} | ℱ_{n,j}] ω} → 0` as
`n → ∞`. -/
def IsCondLindebergArray (ξ : (n : ℕ) → ℕ → Ω n → ℝ) (ℱ : (n : ℕ) → Filtration ℕ (mΩ n))
    (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∀ δ : ℝ, 0 < δ →
    Tendsto (fun n ↦ (P n).real {ω | δ ≤ ∑ j ∈ Finset.range (k n),
      ((P n)[fun ω' ↦ (ξ n j ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j ω''|} 1 ω' | ℱ n j]) ω})
      atTop (𝓝 0)

/-- Definitional unfolding of `ProbabilityTheory.IsCondLindebergArray`. -/
theorem isCondLindebergArray_def (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    IsCondLindebergArray ξ ℱ k P =
      (∀ ε : ℝ, 0 < ε → ∀ δ : ℝ, 0 < δ →
        Tendsto (fun n ↦ (P n).real {ω | δ ≤ ∑ j ∈ Finset.range (k n),
          ((P n)[fun ω' ↦ (ξ n j ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j ω''|} 1 ω' |
            ℱ n j]) ω}) atTop (𝓝 0)) := by rfl

/-- Equivalence characterization of `ProbabilityTheory.IsCondLindebergArray`. -/
@[simp, grind =]
theorem isCondLindebergArray_iff {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)} :
    IsCondLindebergArray ξ ℱ k P ↔
      ∀ ε : ℝ, 0 < ε → ∀ δ : ℝ, 0 < δ →
        Tendsto (fun n ↦ (P n).real {ω | δ ≤ ∑ j ∈ Finset.range (k n),
          ((P n)[fun ω' ↦ (ξ n j ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j ω''|} 1 ω' |
            ℱ n j]) ω}) atTop (𝓝 0) := by rfl

/-- The identically zero triangular array satisfies `ProbabilityTheory.IsCondLindebergArray`. -/
theorem isCondLindebergArray_zero (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) : IsCondLindebergArray (fun _ _ _ ↦ 0) ℱ k P := by
  intro _ _ δ hδ
  refine tendsto_const_nhds.congr fun n ↦ ?_
  simp [not_le_of_gt hδ]

/-- Any triangular array with identically zero row lengths satisfies `IsCondLindebergArray`. -/
theorem isCondLindebergArray_zero_length (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (P : (n : ℕ) → Measure (Ω n)) :
    IsCondLindebergArray ξ ℱ (fun _ ↦ 0) P := by
  intro _ _ δ hδ
  refine tendsto_const_nhds.congr fun n ↦ ?_
  simp [not_le_of_gt hδ]

/-- Almost-everywhere congruence invariance of `ProbabilityTheory.IsCondLindebergArray`. -/
theorem IsCondLindebergArray.congr {ξ ζ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    (h : IsCondLindebergArray ξ ℱ k P) (hξζ : ∀ n, ∀ j < k n, ξ n j =ᵐ[P n] ζ n j) :
    IsCondLindebergArray ζ ℱ k P := by
  intro ε hε δ hδ
  refine (h ε hε δ hδ).congr fun n ↦ measureReal_congr ?_
  have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
      ((P n)[fun ω' ↦ (ξ n j.1 ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j.1 ω''|} 1 ω' |
        ℱ n j.1]) ω =
      ((P n)[fun ω' ↦ (ζ n j.1 ω') ^ 2 * Set.indicator {ω'' | ε < |ζ n j.1 ω''|} 1 ω' |
        ℱ n j.1]) ω := fun j ↦
    condExp_congr_ae ((hξζ n j.1 j.2).mono fun ω hω ↦ by simp [Set.indicator_apply, hω])
  filter_upwards [eventually_all.mpr hall] with ω hω
  exact iff_of_eq <| congrArg (δ ≤ ·) <|
    Finset.sum_congr rfl fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩

/-- A real triangular array `ξ : (n : ℕ) → ℕ → Ω n → ℝ` satisfies the **unconditional Lindeberg
condition** with respect to row lengths `k : ℕ → ℕ` and measures `P : (n : ℕ) → Measure (Ω n)` if
for every `ε > 0`, `∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω)^2 ∂P n → 0`
as `n → ∞`. -/
def IsUncondLindebergArray (ξ : (n : ℕ) → ℕ → Ω n → ℝ) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) : Prop :=
  ∀ ε : ℝ, 0 < ε →
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
      ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω) ^ 2 ∂P n) atTop (𝓝 0)

/-- Definitional unfolding of `ProbabilityTheory.IsUncondLindebergArray`. -/
theorem isUncondLindebergArray_def (ξ : (n : ℕ) → ℕ → Ω n → ℝ) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) :
    IsUncondLindebergArray ξ k P =
      (∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω) ^ 2 ∂P n) atTop (𝓝 0)) := by rfl

/-- Equivalence characterization of `ProbabilityTheory.IsUncondLindebergArray`. -/
@[simp, grind =]
theorem isUncondLindebergArray_iff {ξ : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} :
    IsUncondLindebergArray ξ k P ↔
      ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n),
        ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω) ^ 2 ∂P n) atTop (𝓝 0) := by rfl

/-- The identically zero triangular array satisfies `ProbabilityTheory.IsUncondLindebergArray`. -/
theorem isUncondLindebergArray_zero (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    IsUncondLindebergArray (fun _ _ _ ↦ 0) k P := fun _ _ ↦ by simp

/-- Any triangular array with identically zero row lengths satisfies `IsUncondLindebergArray`. -/
theorem isUncondLindebergArray_zero_length (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (P : (n : ℕ) → Measure (Ω n)) : IsUncondLindebergArray ξ (fun _ ↦ 0) P := fun _ _ ↦ by simp

/-- Equivalence relating `ProbabilityTheory.IsLindebergArray` to square-integrability plus
`ProbabilityTheory.IsUncondLindebergArray`. -/
theorem isLindebergArray_iff_memLp_and_isUncondLindebergArray (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    IsLindebergArray ξ k P ↔
      (∀ n, ∀ j < k n, MemLp (ξ n j) 2 (P n)) ∧ IsUncondLindebergArray ξ k P := by
  rw [isLindebergArray_iff, isUncondLindebergArray_iff]

/-- **Markov–conditional-expectation bridge**: on finite measure spaces `(P n)`, the unconditional
Lindeberg condition `ProbabilityTheory.IsUncondLindebergArray` implies the conditional Lindeberg
condition `ProbabilityTheory.IsCondLindebergArray` for any row filtrations `ℱ`. -/
theorem IsUncondLindebergArray.isCondLindebergArray {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsFiniteMeasure (P n)] (h : IsUncondLindebergArray ξ k P) :
    IsCondLindebergArray ξ ℱ k P := by
  intro ε hε δ hδ
  refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
    (by simpa using (h ε hε).const_mul δ⁻¹)
  let g : ℕ → Ω n → ℝ := fun j ω' ↦
    (ξ n j ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j ω''|} 1 ω'
  let Y : Ω n → ℝ := fun ω ↦ ∑ j ∈ Finset.range (k n), ((P n)[g j | ℱ n j]) ω
  have hterm_le (j : ℕ) :
      ∫ ω, ((P n)[g j | ℱ n j]) ω ∂P n ≤ ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω) ^ 2 ∂P n := by
    by_cases hgj : Integrable (g j) (P n)
    · have hset_eq : {ω'' : Ω n | ε < |ξ n j ω''|} = {ω : Ω n | 0 < g j ω} := by
        ext ω; dsimp only [g]
        by_cases hω : ε < |ξ n j ω|
        · simp [hω, sq_pos_iff.mpr (abs_pos.mp (hε.trans hω))]
        · simp [hω]
      have hs : NullMeasurableSet {ω'' : Ω n | ε < |ξ n j ω''|} (P n) :=
        hset_eq ▸ nullMeasurableSet_lt aemeasurable_const hgj.aestronglyMeasurable.aemeasurable
      have hg_eq : g j = {ω'' : Ω n | ε < |ξ n j ω''|}.indicator (fun ω ↦ (ξ n j ω) ^ 2) := by
        ext ω; by_cases hω : ε < |ξ n j ω| <;> simp [g, hω]
      rw [integral_condExp ((ℱ n).le j), hg_eq, integral_indicator₀ hs]
    · simp only [condExp_of_not_integrable hgj, Pi.zero_apply, integral_zero]
      exact integral_nonneg fun _ ↦ sq_nonneg _
  have hY_int : Integrable Y (P n) := integrable_finsetSum _ fun _ _ ↦ integrable_condExp
  have hY_nn : 0 ≤ᵐ[P n] Y := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n, 0 ≤ ((P n)[g j.1 | ℱ n j.1]) ω := fun j ↦
      condExp_nonneg (.of_forall fun ω ↦
        mul_nonneg (sq_nonneg _) (Set.indicator_nonneg (fun _ _ ↦ zero_le_one) _))
    filter_upwards [eventually_all.mpr hall] with ω hω
    exact Finset.sum_nonneg fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
  have hEm : NullMeasurableSet {ω | δ ≤ Y ω} (P n) :=
    nullMeasurableSet_le aemeasurable_const hY_int.aemeasurable
  refine (le_inv_mul_iff₀ hδ).mpr ?_
  calc δ * (P n).real {ω | δ ≤ Y ω}
      = ∫ _ in {ω | δ ≤ Y ω}, δ ∂P n := by rw [setIntegral_const, smul_eq_mul, mul_comm]
    _ ≤ ∫ ω in {ω | δ ≤ Y ω}, Y ω ∂P n :=
        setIntegral_mono_on₀ (integrable_const δ) hY_int.integrableOn hEm fun _ hω ↦ hω
    _ ≤ ∫ ω, Y ω ∂P n := setIntegral_le_integral hY_int hY_nn
    _ = ∑ j ∈ Finset.range (k n), ∫ ω, ((P n)[g j | ℱ n j]) ω ∂P n :=
        integral_finsetSum _ fun _ _ ↦ integrable_condExp
    _ ≤ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |ξ n j ω|}, (ξ n j ω) ^ 2 ∂P n :=
        Finset.sum_le_sum fun j _ ↦ hterm_le j

end LindebergConditions

/-! ### Hall–Heyde / Dvoretzky Martingale Array Central Limit Theorems -/

section MartingaleLindebergCLT

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- **Martingale row-sum negligibility under vanishing predictable quadratic variation**: if `ρ` is
a real square-integrable martingale difference array on probability spaces `(P n)` whose
`rowPredictableQuadVar ρ ℱ k P n` converges to `0` in `(P n)`-probability, then
`∑ j ∈ Finset.range (k n), ρ n j → 0` in `(P n)`-probability. -/
theorem IsMartingaleDiffArray.tendsto_measureReal_abs_sum_ge_zero {ρ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hρ : IsMartingaleDiffArray ρ ℱ k P)
    (hV : ∀ δ : ℝ, 0 < δ →
      Tendsto (fun n ↦ (P n).real {ω | δ ≤ rowPredictableQuadVar ρ ℱ k P n ω}) atTop (𝓝 0)) :
    ∀ η : ℝ, 0 < η →
      Tendsto (fun n ↦ (P n).real {ω | η ≤ |∑ j ∈ Finset.range (k n), ρ n j ω|})
        atTop (𝓝 0) := by
  intro η hη
  rw [Metric.tendsto_nhds]; intro ζ hζ
  let δ : ℝ := ζ * η ^ 2 / 4
  have hδ : 0 < δ := by positivity
  let w : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦
    max 0 (((P n)[fun ω' ↦ ρ n j ω' ^ 2 | ℱ n j]) ω)
  have hw_sm (n j : ℕ) : StronglyMeasurable[ℱ n j] (w n j) :=
    (continuous_const.max continuous_id).comp_stronglyMeasurable stronglyMeasurable_condExp
  have hw_ae (n j : ℕ) : w n j =ᵐ[P n] (P n)[fun ω' ↦ ρ n j ω' ^ 2 | ℱ n j] :=
    (condExp_nonneg (μ := P n) (m := ℱ n j) (.of_forall fun ω ↦ sq_nonneg (ρ n j ω))).mono
      fun _ hω ↦ max_eq_right hω
  let H : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦
    if ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ then 1 else 0
  have hH_sm (n j : ℕ) : StronglyMeasurable[ℱ n j] (H n j) := by
    have hs : MeasurableSet[ℱ n j] {ω | ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ} :=
      (Finset.stronglyMeasurable_fun_sum _ fun r hr ↦
        (hw_sm n r).mono ((ℱ n).mono (Nat.lt_succ_iff.mp (Finset.mem_range.mp hr)))).measurable
        measurableSet_Iic
    have heq : H n j = {ω | ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ}.indicator (fun _ ↦ 1) := by
      ext ω; by_cases hω : ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ <;> simp [H, hω]
    rw [heq]; exact (@stronglyMeasurable_const _ _ (ℱ n j) _ _).indicator hs
  have hH_abs (n j : ℕ) (ω : Ω n) : |H n j ω| ≤ 1 := by
    by_cases hω : ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ <;> simp [H, hω]
  have hH_sq (n j : ℕ) (ω : Ω n) : H n j ω ^ 2 = H n j ω := by
    by_cases hω : ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ <;> simp [H, hω]
  have hρH : IsMartingaleDiffArray (fun n j ω ↦ H n j ω * ρ n j ω) ℱ k P :=
    hρ.bdd_mul (fun n j _ ↦ hH_sm n j) (fun n j _ ↦ ⟨1, hH_abs n j⟩)
  have hV_w_ae (n : ℕ) :
      rowPredictableQuadVar ρ ℱ k P n =ᵐ[P n] fun ω ↦ ∑ j ∈ Finset.range (k n), w n j ω := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
        ((P n)[fun ω' ↦ ρ n j.1 ω' ^ 2 | ℱ n j.1]) ω = w n j.1 ω := fun j ↦ (hw_ae n j.1).symm
    filter_upwards [eventually_all.mpr hall] with ω hω
    rw [rowPredictableQuadVar_def]
    exact Finset.sum_congr rfl fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
  filter_upwards [(hV δ hδ).eventually (gt_mem_nhds (by positivity : 0 < ζ / 4))] with n hnV
  rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]
  let S_tr : Ω n → ℝ := fun ω ↦ ∑ j ∈ Finset.range (k n), H n j ω * ρ n j ω
  have hStr_mem : MemLp S_tr 2 (P n) :=
    memLp_finsetSum _ fun j hj ↦ hρH.memLp n (Finset.mem_range.mp hj)
  have hStr_sq : Integrable (fun ω ↦ S_tr ω ^ 2) (P n) := hStr_mem.integrable_sq
  have hStr_int : ∫ ω, S_tr ω ^ 2 ∂P n ≤ δ := by
    rw [hρH.integral_sum_sq_eq n]
    simp_rw [rowPredictableQuadVar_def]
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
        ((P n)[fun ω' ↦ (H n j.1 ω' * ρ n j.1 ω') ^ 2 | ℱ n j.1]) ω =
          H n j.1 ω * w n j.1 ω := fun j ↦ by
      filter_upwards [hρ.condExp_bdd_mul_sq_ae_eq j.2 (hH_sm n j.1) (hH_abs n j.1),
        hw_ae n j.1] with ω h1 h2
      rw [h1, hH_sq, h2]
    have hsum_ae : (fun ω ↦ ∑ j ∈ Finset.range (k n),
          ((P n)[fun ω' ↦ (H n j ω' * ρ n j ω') ^ 2 | ℱ n j]) ω) =ᵐ[P n]
        fun ω ↦ ∑ j ∈ Finset.range (k n), H n j ω * w n j ω := by
      filter_upwards [eventually_all.mpr hall] with ω hω
      exact Finset.sum_congr rfl fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
    rw [integral_congr_ae hsum_ae]
    have hint_Hw : Integrable (fun ω ↦ ∑ j ∈ Finset.range (k n), H n j ω * w n j ω) (P n) :=
      (integrable_finsetSum _ fun _ _ ↦ integrable_condExp).congr hsum_ae
    exact (integral_mono_ae hint_Hw (integrable_const δ)
      (.of_forall fun ω ↦ sum_indicator_prefix_le hδ.le fun j _ ↦ le_max_left _ _)).trans_eq
      (by simp)
  let E_tr : Set (Ω n) := {ω | η ≤ |S_tr ω|}
  have hE_tr : NullMeasurableSet E_tr (P n) :=
    (continuous_abs.measurable.comp_aemeasurable hStr_mem.aemeasurable).nullMeasurable
      measurableSet_Ici
  have hmarkov : (P n).real E_tr ≤ ζ / 4 := by
    have hle : (P n).real E_tr * η ^ 2 ≤ δ := by
      calc (P n).real E_tr * η ^ 2
          = ∫ _ in E_tr, η ^ 2 ∂P n := by rw [setIntegral_const, smul_eq_mul]
        _ ≤ ∫ ω in E_tr, S_tr ω ^ 2 ∂P n :=
            setIntegral_mono_on₀ (integrable_const _) hStr_sq.integrableOn hE_tr fun ω hω ↦ by
              rw [← sq_abs (S_tr ω)]; exact pow_le_pow_left₀ hη.le hω 2
        _ ≤ ∫ ω, S_tr ω ^ 2 ∂P n := setIntegral_le_integral hStr_sq (.of_forall fun _ ↦ sq_nonneg _)
        _ ≤ δ := hStr_int
    linarith [(le_div_iff₀ (sq_pos_of_pos hη)).mpr hle,
      show δ / η ^ 2 = ζ / 4 by dsimp [δ]; field_simp]
  let B : Set (Ω n) := {ω | δ < ∑ r ∈ Finset.range (k n), w n r ω}
  have hB_le : (P n).real B ≤ (P n).real {ω | δ ≤ rowPredictableQuadVar ρ ℱ k P n ω} := by
    refine ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae ?_)
    filter_upwards [hV_w_ae n] with ω hω hlt
    rw [hω]; exact hlt.le
  have hsub : {ω | η ≤ |∑ j ∈ Finset.range (k n), ρ n j ω|} ⊆ E_tr ∪ B := by
    intro ω hω
    by_cases hA : ∑ r ∈ Finset.range (k n), w n r ω ≤ δ
    · left
      have hS_eq : S_tr ω = ∑ j ∈ Finset.range (k n), ρ n j ω :=
        Finset.sum_congr rfl fun j hj ↦ by
          have hsub_le : ∑ r ∈ Finset.range (j + 1), w n r ω ≤ δ :=
            (Finset.sum_le_sum_of_subset_of_nonneg
              (Finset.range_mono (Nat.succ_le_of_lt (Finset.mem_range.mp hj)))
              fun _ _ _ ↦ le_max_left _ _).trans hA
          simp [H, hsub_le]
      simpa only [E_tr, Set.mem_ofPred_eq, hS_eq] using hω
    · exact Or.inr (lt_of_not_ge hA)
  calc (P n).real {ω | η ≤ |∑ j ∈ Finset.range (k n), ρ n j ω|}
      ≤ (P n).real E_tr + (P n).real B := (measureReal_mono hsub).trans (measureReal_union_le _ _)
    _ < ζ / 4 + ζ / 4 := add_lt_add_of_le_of_lt hmarkov (hB_le.trans_lt hnV)
    _ < ζ := by linarith

/-- **Hall–Heyde / Dvoretzky martingale difference array CLT under the conditional Lindeberg
condition**: if `ξ` is a real square-integrable martingale difference array on probability spaces
`(P n)` satisfying `IsCondLindebergArray ξ ℱ k P` and whose `rowPredictableQuadVar ξ ℱ k P n`
converges in `P n`-probability to `v : ℝ≥0`, then `∑ j ∈ Finset.range (k n), ξ n j` converges in
distribution to any random variable `Z` with law `gaussianReal 0 v`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum_of_condLindeberg
    {ξ : (n : ℕ) → ℕ → Ω n → ℝ} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Z : Ω' → ℝ} {v : ℝ≥0} (hξ : IsMartingaleDiffArray ξ ℱ k P)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (hL : IsCondLindebergArray ξ ℱ k P) (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) atTop Z P P' := by
  let L : ℝ → (n : ℕ) → Ω n → ℝ := fun ε n ω ↦ ∑ j ∈ Finset.range (k n),
    ((P n)[fun ω' ↦ (ξ n j ω') ^ 2 * Set.indicator {ω'' | ε < |ξ n j ω''|} 1 ω' | ℱ n j]) ω
  obtain ⟨ε, hε_pos, hε_lim, hL_diag⟩ :=
    exists_seq_pos_tendsto_zero_of_condLindeberg L (fun δ₁ hδ₁ δ₂ hδ₂ ↦ hL δ₁ hδ₁ δ₂ hδ₂)
  let u : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ↦ {ω | |ξ n j ω| ≤ ε n}.indicator (ξ n j)
  let r : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ↦ {ω | ε n < |ξ n j ω|}.indicator (ξ n j)
  let ξ' : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦ u n j ω - ((P n)[u n j | ℱ n j]) ω
  let r' : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦ ξ n j ω - ξ' n j ω
  have hu_sm (n : ℕ) {j : ℕ} (hj : j < k n) : StronglyMeasurable[ℱ n (j + 1)] (u n j) :=
    (hξ.stronglyMeasurable n hj).indicator
      ((continuous_abs.comp_stronglyMeasurable (hξ.stronglyMeasurable n hj)).measurable
        measurableSet_Iic)
  have hr_sm (n : ℕ) {j : ℕ} (hj : j < k n) : StronglyMeasurable[ℱ n (j + 1)] (r n j) :=
    (hξ.stronglyMeasurable n hj).indicator
      ((continuous_abs.comp_stronglyMeasurable (hξ.stronglyMeasurable n hj)).measurable
        measurableSet_Ioi)
  have hu_mem (n : ℕ) {j : ℕ} (hj : j < k n) : MemLp (u n j) 2 (P n) :=
    (hξ.memLp n hj).mono ((hu_sm n hj).mono ((ℱ n).le (j + 1))).aestronglyMeasurable
      (.of_forall fun ω ↦ norm_indicator_le_norm_self _ _)
  have hr_mem (n : ℕ) {j : ℕ} (hj : j < k n) : MemLp (r n j) 2 (P n) :=
    (hξ.memLp n hj).mono ((hr_sm n hj).mono ((ℱ n).le (j + 1))).aestronglyMeasurable
      (.of_forall fun ω ↦ norm_indicator_le_norm_self _ _)
  have hξ'_mda : IsMartingaleDiffArray ξ' ℱ k P := isMartingaleDiffArray_iff.mpr fun n j hj ↦ by
    have hm := hu_mem n hj
    have hsm : StronglyMeasurable[ℱ n (j + 1)] (ξ' n j) :=
      (hu_sm n hj).sub (stronglyMeasurable_condExp.mono ((ℱ n).mono (Nat.le_succ j)))
    refine ⟨hsm, hm.sub (hm.condExp one_le_two), (hm.integrable one_le_two).sub integrable_condExp,
      ?_⟩
    refine (condExp_sub (hm.integrable one_le_two) integrable_condExp (ℱ n j)).trans ?_
    filter_upwards [condExp_condExp_of_le (μ := P n) (f := u n j) le_rfl ((ℱ n).le j)] with ω hω
    simp [Pi.sub_apply, hω]
  have hr'_mda : IsMartingaleDiffArray r' ℱ k P := isMartingaleDiffArray_iff.mpr fun n j hj ↦ by
    refine ⟨(hξ.stronglyMeasurable n hj).sub (hξ'_mda.stronglyMeasurable n hj),
      (hξ.memLp n hj).sub (hξ'_mda.memLp n hj),
      (hξ.integrable n hj).sub (hξ'_mda.integrable n hj), ?_⟩
    refine (condExp_sub (hξ.integrable n hj) (hξ'_mda.integrable n hj) (ℱ n j)).trans ?_
    filter_upwards [hξ.condExp_ae_eq_zero n hj, hξ'_mda.condExp_ae_eq_zero n hj] with ω h1 h2
    simp [Pi.sub_apply, h1, h2]
  have hur_sum (n j : ℕ) : ξ n j = u n j + r n j := by
    ext ω; dsimp only [u, r, Pi.add_apply]
    by_cases hω : |ξ n j ω| ≤ ε n
    · simp [hω, not_lt.mpr hω]
    · simp [hω, lt_of_not_ge hω]
  have hr'_ae (n : ℕ) {j : ℕ} (hj : j < k n) :
      r' n j =ᵐ[P n] fun ω ↦ r n j ω - ((P n)[r n j | ℱ n j]) ω := by
    have hadd : (P n)[ξ n j | ℱ n j] =ᵐ[P n] (P n)[u n j | ℱ n j] + (P n)[r n j | ℱ n j] := by
      rw [hur_sum n j]
      exact condExp_add ((hu_mem n hj).integrable one_le_two)
        ((hr_mem n hj).integrable one_le_two) (ℱ n j)
    filter_upwards [hξ.condExp_ae_eq_zero n hj, hadd] with ω h0 ha
    have h0' : ((P n)[u n j | ℱ n j]) ω + ((P n)[r n j | ℱ n j]) ω = 0 := ha.symm.trans h0
    dsimp only [r', ξ']
    rw [congrFun (hur_sum n j) ω]
    dsimp only [Pi.add_apply]
    linarith
  have hr'_V_ae (n : ℕ) : rowPredictableQuadVar r' ℱ k P n ≤ᵐ[P n] L (ε n) n := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
        ((P n)[fun ω' ↦ r' n j.1 ω' ^ 2 | ℱ n j.1]) ω ≤
          ((P n)[fun ω' ↦ (ξ n j.1 ω') ^ 2 *
            Set.indicator {ω'' | ε n < |ξ n j.1 ω''|} 1 ω' | ℱ n j.1]) ω := by
      intro j
      have hsq_eq : (P n)[fun ω' ↦ r' n j.1 ω' ^ 2 | ℱ n j.1] =ᵐ[P n]
          (P n)[fun ω' ↦ (r n j.1 ω' - ((P n)[r n j.1 | ℱ n j.1]) ω') ^ 2 | ℱ n j.1] :=
        condExp_congr_ae ((hr'_ae n j.2).mono fun ω hω ↦ by dsimp only; rw [hω])
      have hr_sq : (fun ω' ↦ r n j.1 ω' ^ 2) =
          fun ω' ↦ (ξ n j.1 ω') ^ 2 * Set.indicator {ω'' | ε n < |ξ n j.1 ω''|} 1 ω' := by
        ext ω'; by_cases hω' : ε n < |ξ n j.1 ω'| <;> simp [r, hω']
      filter_upwards [hsq_eq, condExp_sub_condExp_sq_le ((ℱ n).le j.1) (hr_mem n j.2)] with ω h1 h2
      rw [h1]; exact (hr_sq ▸ h2)
    filter_upwards [eventually_all.mpr hall] with ω hω
    rw [rowPredictableQuadVar_def]
    exact Finset.sum_le_sum fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
  have hr'_V_prob : ∀ δ : ℝ, 0 < δ →
      Tendsto (fun n ↦ (P n).real {ω | δ ≤ rowPredictableQuadVar r' ℱ k P n ω}) atTop (𝓝 0) :=
    fun δ hδ ↦ squeeze_zero (fun _ ↦ measureReal_nonneg)
      (fun n ↦ ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae
        ((hr'_V_ae n).mono fun _ hω hle ↦ hle.trans hω))) (hL_diag δ hδ)
  have hr'_sum_prob := hr'_mda.tendsto_measureReal_abs_sum_ge_zero hr'_V_prob
  have hξ'_bdd (n : ℕ) (j : ℕ) (_ : j < k n) : ∀ᵐ ω ∂P n, |ξ' n j ω| ≤ 2 * ε n := by
    have hub (ω : Ω n) : |u n j ω| ≤ ε n := by
      by_cases hω : |ξ n j ω| ≤ ε n <;> simp [u, hω, (hε_pos n).le]
    filter_upwards [ae_bdd_abs_condExp_of_ae_bdd_abs (m := ℱ n j) (.of_forall hub)] with ω hω
    calc |ξ' n j ω| ≤ |u n j ω| + |((P n)[u n j | ℱ n j]) ω| := abs_sub _ _
      _ ≤ ε n + ε n := add_le_add (hub ω) hω
      _ = 2 * ε n := by ring
  have hξ'_V_prob : ∀ η : ℝ, 0 < η →
      Tendsto (fun n ↦ (P n).real {ω | η ≤ |rowPredictableQuadVar ξ' ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0) := by
    intro η hη
    let c : ℝ := η / (4 * ((v : ℝ) + 1))
    have hc : 0 < c := by positivity
    have hV_diff_ae (n : ℕ) : ∀ᵐ ω ∂P n,
        |rowPredictableQuadVar ξ' ℱ k P n ω - rowPredictableQuadVar ξ ℱ k P n ω| ≤
          c * rowPredictableQuadVar ξ ℱ k P n ω +
            (1 + c⁻¹) * rowPredictableQuadVar r' ℱ k P n ω := by
      have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P n,
          |((P n)[fun ω' ↦ ξ' n j.1 ω' ^ 2 | ℱ n j.1]) ω -
              ((P n)[fun ω' ↦ ξ n j.1 ω' ^ 2 | ℱ n j.1]) ω| ≤
            c * ((P n)[fun ω' ↦ ξ n j.1 ω' ^ 2 | ℱ n j.1]) ω +
              (1 + c⁻¹) * ((P n)[fun ω' ↦ r' n j.1 ω' ^ 2 | ℱ n j.1]) ω :=
        fun j ↦ abs_condExp_sq_sub_le (hξ.memLp n j.2) (hξ'_mda.memLp n j.2) hc
      filter_upwards [eventually_all.mpr hall] with ω hω
      rw [rowPredictableQuadVar_def, rowPredictableQuadVar_def, rowPredictableQuadVar_def,
        ← Finset.sum_sub_distrib, Finset.mul_sum, Finset.mul_sum, ← Finset.sum_add_distrib]
      exact (Finset.abs_sum_le_sum_abs _ _).trans
        (Finset.sum_le_sum fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩)
    refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun n ↦ ?_)
      (by
        simpa only [add_zero] using
          (hV_prob (min 1 (η / 4)) (lt_min zero_lt_one (by positivity))).add
            (hr'_V_prob (η / (4 * (1 + c⁻¹))) (by positivity)))
    have hsub_ae : {ω | η ≤ |rowPredictableQuadVar ξ' ℱ k P n ω - (v : ℝ)|} ≤ᵐ[P n]
        ({ω | min 1 (η / 4) ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|} ∪
          {ω | η / (4 * (1 + c⁻¹)) ≤ rowPredictableQuadVar r' ℱ k P n ω}) := by
      filter_upwards [hV_diff_ae n] with ω hdiff hω
      by_contra hnot
      rw [Set.mem_union, Set.mem_ofPred_eq, Set.mem_ofPred_eq] at hnot
      push Not at hnot
      have h1 : |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)| < 1 :=
        hnot.1.trans_le (min_le_left _ _)
      have h2 : |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)| < η / 4 :=
        hnot.1.trans_le (min_le_right _ _)
      have hV_le : rowPredictableQuadVar ξ ℱ k P n ω ≤ (v : ℝ) + 1 := by
        linarith [(abs_lt.mp h1).2]
      have hcV : c * rowPredictableQuadVar ξ ℱ k P n ω ≤ η / 4 := by
        calc c * rowPredictableQuadVar ξ ℱ k P n ω ≤ c * ((v : ℝ) + 1) :=
              mul_le_mul_of_nonneg_left hV_le hc.le
          _ = η / 4 := by dsimp [c]; field_simp
      have hcr' : (1 + c⁻¹) * rowPredictableQuadVar r' ℱ k P n ω ≤ η / 4 := by
        have hpos : 0 < 1 + c⁻¹ := by positivity
        calc (1 + c⁻¹) * rowPredictableQuadVar r' ℱ k P n ω
            ≤ (1 + c⁻¹) * (η / (4 * (1 + c⁻¹))) := mul_le_mul_of_nonneg_left hnot.2.le hpos.le
          _ = η / 4 := by field_simp [hpos.ne']
      have htri := abs_sub_le (rowPredictableQuadVar ξ' ℱ k P n ω)
        (rowPredictableQuadVar ξ ℱ k P n ω) (v : ℝ)
      linarith [hdiff]
    exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub_ae)).trans
      (measureReal_union_le _ _)
  have hξ'_clt := hξ'_mda.tendstoInDistribution_sum (by simpa using hε_lim.const_mul 2) hξ'_bdd
    hξ'_V_prob hZ
  refine tendstoInDistribution_of_tendsto_measure_dist_ge hξ'_clt
    (fun n ↦ Finset.aemeasurable_fun_sum _ fun j hj ↦
      (hξ.memLp n (Finset.mem_range.mp hj)).aemeasurable)
    fun η hη ↦ (hr'_sum_prob η hη).congr fun n ↦ ?_
  congr 1; ext ω; simp only [Set.mem_ofPred_eq, Real.dist_eq, ← Finset.sum_sub_distrib]; rfl

/-- **Hall–Heyde / Dvoretzky martingale difference array CLT under the unconditional Lindeberg
condition**: specialization of `tendstoInDistribution_sum_of_condLindeberg` via
`IsUncondLindebergArray.isCondLindebergArray`. -/
theorem IsMartingaleDiffArray.tendstoInDistribution_sum_of_uncondLindeberg
    {ξ : (n : ℕ) → ℕ → Ω n → ℝ} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {Ω' : Type*} {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Z : Ω' → ℝ} {v : ℝ≥0} (hξ : IsMartingaleDiffArray ξ ℱ k P)
    (hV_prob : ∀ ε : ℝ, 0 < ε →
      Tendsto (fun n ↦ (P n).real {ω | ε ≤ |rowPredictableQuadVar ξ ℱ k P n ω - (v : ℝ)|})
        atTop (𝓝 0))
    (hL : IsUncondLindebergArray ξ k P) (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) atTop Z P P' :=
  hξ.tendstoInDistribution_sum_of_condLindeberg hV_prob hL.isCondLindebergArray hZ

end MartingaleLindebergCLT

/-! ### `ℤ`-Indexed Martingale Difference Array CLT Wrappers -/

section IntegerIndexedMartingaleCLT

/-- **`ℤ`-indexed conditional Lindeberg martingale array CLT**: reindexing `Finset.Icc (1 : ℤ) n`
to `Finset.range n` transfers `IsMartingaleDiffArray.tendstoInDistribution_sum_of_condLindeberg`
to a monotone `ℤ`-indexed family of sub-σ-algebras `ℱ t ≤ m₀`. -/
theorem tendstoInDistribution_sum_Icc_of_condLindeberg {Ω : Type*} {m₀ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'}
    {P' : Measure Ω'} [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {v : ℝ≥0}
    {ℱ : ℤ → MeasurableSpace Ω} (hℱ_mono : Monotone ℱ) (hℱ_le : ∀ t : ℤ, ℱ t ≤ m₀)
    {ξ : ℕ → ℤ → Ω → ℝ}
    (hξ_meas : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → StronglyMeasurable[ℱ t] (ξ n t))
    (hξ_mem : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → MemLp (ξ n t) 2 P)
    (hξ_cond : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → P[ξ n t | ℱ (t - 1)] =ᵐ[P] 0)
    (hV_prob : ∀ ε : ℝ, 0 < ε → Tendsto (fun n : ℕ ↦ P.real {ω | ε ≤
      |(∑ t ∈ Finset.Icc (1 : ℤ) n, P[fun ω' ↦ ξ n t ω' ^ 2 | ℱ (t - 1)] ω) - (v : ℝ)|})
      atTop (𝓝 0))
    (hL : ∀ ε : ℝ, 0 < ε → ∀ δ : ℝ, 0 < δ → Tendsto (fun n : ℕ ↦ P.real {ω | δ ≤
      ∑ t ∈ Finset.Icc (1 : ℤ) n, P[fun ω' ↦ (ξ n t ω') ^ 2 *
        Set.indicator {ω'' | ε < |ξ n t ω''|} 1 ω' | ℱ (t - 1)] ω}) atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun (n : ℕ) ω ↦ ∑ t ∈ Finset.Icc (1 : ℤ) n, ξ n t ω) atTop Z
      (fun _ ↦ P) P' := by
  let ℱ_nat : Filtration ℕ m₀ :=
    ⟨fun j ↦ ℱ (j : ℤ), fun _ _ hij ↦ hℱ_mono (Nat.cast_le.mpr hij), fun j ↦ hℱ_le (j : ℤ)⟩
  let ξ_nat : ℕ → ℕ → Ω → ℝ := fun n j ↦ ξ n ((j : ℤ) + 1)
  have hmda : IsMartingaleDiffArray ξ_nat (fun _ ↦ ℱ_nat) id (fun _ ↦ P) :=
    isMartingaleDiffArray_iff.mpr fun n j hj ↦ by
      have h1 : (1 : ℤ) ≤ (j : ℤ) + 1 := by omega
      have hn : (j : ℤ) + 1 ≤ n := by simp only [id_eq] at hj; omega
      refine ⟨?_, hξ_mem n _ h1 hn, (hξ_mem n _ h1 hn).integrable one_le_two, ?_⟩
      · simpa [ℱ_nat, Nat.cast_succ] using hξ_meas n _ h1 hn
      · simpa [ℱ_nat] using hξ_cond n _ h1 hn
  have hV' : ∀ ε : ℝ, 0 < ε → Tendsto (fun n ↦ P.real {ω | ε ≤
      |rowPredictableQuadVar ξ_nat (fun _ ↦ ℱ_nat) id (fun _ ↦ P) n ω - (v : ℝ)|})
      atTop (𝓝 0) := fun ε hε ↦ (hV_prob ε hε).congr fun n ↦ by
    congr 1; ext ω; simp only [Set.mem_ofPred_eq]
    rw [rowPredictableQuadVar_def, ← sum_range_add_one_eq_Icc _ n]
    simp only [id_eq, add_sub_cancel_right]; rfl
  have hL' : IsCondLindebergArray ξ_nat (fun _ ↦ ℱ_nat) id (fun _ ↦ P) := fun ε hε δ hδ ↦
    (hL ε hε δ hδ).congr fun n ↦ by
      congr 1; ext ω; simp only [Set.mem_ofPred_eq]
      rw [← sum_range_add_one_eq_Icc _ n]
      simp only [id_eq, add_sub_cancel_right]; rfl
  have hsum_eq : (fun (n : ℕ) ω ↦ ∑ j ∈ Finset.range (id n), ξ_nat n j ω) =
      fun (n : ℕ) ω ↦ ∑ t ∈ Finset.Icc (1 : ℤ) n, ξ n t ω := by
    ext n ω
    exact sum_range_add_one_eq_Icc (fun t ↦ ξ n t ω) n
  exact hsum_eq ▸ hmda.tendstoInDistribution_sum_of_condLindeberg hV' hL' hZ

/-- **`ℤ`-indexed unconditional Lindeberg martingale array CLT**: specialization of
`ProbabilityTheory.tendstoInDistribution_sum_Icc_of_condLindeberg` using
`ProbabilityTheory.IsUncondLindebergArray.isCondLindebergArray`. -/
theorem tendstoInDistribution_sum_Icc_of_uncondLindeberg {Ω : Type*} {m₀ : MeasurableSpace Ω}
    {P : Measure Ω} [IsProbabilityMeasure P] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'}
    {P' : Measure Ω'} [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {v : ℝ≥0}
    {ℱ : ℤ → MeasurableSpace Ω} (hℱ_mono : Monotone ℱ) (hℱ_le : ∀ t : ℤ, ℱ t ≤ m₀)
    {ξ : ℕ → ℤ → Ω → ℝ}
    (hξ_meas : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → StronglyMeasurable[ℱ t] (ξ n t))
    (hξ_mem : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → MemLp (ξ n t) 2 P)
    (hξ_cond : ∀ n : ℕ, ∀ t : ℤ, 1 ≤ t → t ≤ n → P[ξ n t | ℱ (t - 1)] =ᵐ[P] 0)
    (hV_prob : ∀ ε : ℝ, 0 < ε → Tendsto (fun n : ℕ ↦ P.real {ω | ε ≤
      |(∑ t ∈ Finset.Icc (1 : ℤ) n, P[fun ω' ↦ ξ n t ω' ^ 2 | ℱ (t - 1)] ω) - (v : ℝ)|})
      atTop (𝓝 0))
    (hL : ∀ ε : ℝ, 0 < ε → Tendsto (fun n : ℕ ↦ ∑ t ∈ Finset.Icc (1 : ℤ) n,
      ∫ ω in {ω | ε < |ξ n t ω|}, (ξ n t ω) ^ 2 ∂P) atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun (n : ℕ) ω ↦ ∑ t ∈ Finset.Icc (1 : ℤ) n, ξ n t ω) atTop Z
      (fun _ ↦ P) P' := by
  let ℱ_nat : Filtration ℕ m₀ :=
    ⟨fun j ↦ ℱ (j : ℤ), fun _ _ hij ↦ hℱ_mono (Nat.cast_le.mpr hij), fun j ↦ hℱ_le (j : ℤ)⟩
  let ξ_nat : ℕ → ℕ → Ω → ℝ := fun n j ↦ ξ n ((j : ℤ) + 1)
  have hL_uncond : IsUncondLindebergArray ξ_nat id (fun _ ↦ P) := fun ε hε ↦
    (hL ε hε).congr fun n ↦ (sum_range_add_one_eq_Icc _ n).symm
  refine tendstoInDistribution_sum_Icc_of_condLindeberg hℱ_mono hℱ_le hξ_meas hξ_mem hξ_cond hV_prob
    (fun ε hε δ hδ ↦ (hL_uncond.isCondLindebergArray (ℱ := fun _ ↦ ℱ_nat) ε hε δ hδ).congr
      fun n ↦ by
        congr 1; ext ω; simp only [Set.mem_ofPred_eq]
        rw [← sum_range_add_one_eq_Icc _ n]
        simp only [id_eq, add_sub_cancel_right]; rfl)
    hZ

end IntegerIndexedMartingaleCLT

end ProbabilityTheory

/-! ### Varying-Space Additive and Gaussian Ratio Slutsky Perturbations -/

namespace MeasureTheory

/-- **Additive Slutsky perturbation across varying probability spaces**: if `X i → Z` in
distribution along a countably generated filter `l` and `(P i).real {ω | ε ≤ ‖W i ω‖} → 0` for
every `ε > 0`, then `X i + W i → Z` in distribution along `l`. -/
theorem TendstoInDistribution.add_of_tendstoInMeasure_zero
    {ι E Ω' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
    {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    [NormedAddCommGroup E] [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
    {l : Filter ι} [l.IsCountablyGenerated] {X W : (i : ι) → Ω i → E} {Z : Ω' → E}
    (hXZ : TendstoInDistribution X l Z P P') (hW : ∀ i, AEMeasurable (W i) (P i))
    (hW0 : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ ‖W i ω‖}) l (𝓝 0)) :
    TendstoInDistribution (fun i ω ↦ X i ω + W i ω) l Z P P' := by
  refine tendstoInDistribution_of_tendsto_measure_dist_ge hXZ
    (fun i ↦ (hXZ.forall_aemeasurable i).add (hW i)) fun ε hε ↦ (hW0 ε hε).congr fun i ↦ ?_
  congr 1; ext ω; simp only [Set.mem_ofPred_eq, dist_eq_norm, add_sub_cancel_left]

end MeasureTheory

namespace ProbabilityTheory

/-- **Additive-ratio Gaussian Slutsky theorem across varying probability spaces**: if `X i → Z`
in distribution where `HasLaw Z (gaussianReal 0 v) P'`, `W i → 0` in `(P i)`-measure, and
`D i → c` (`c ≠ 0`) in `(P i)`-measure, then `(X i + W i) / D i` converges in distribution along
`l` to any `Y` with law `gaussianReal 0 (v / ⟨c ^ 2, sq_nonneg c⟩)`. -/
theorem TendstoInDistribution.add_div_gaussianReal_of_tendstoInMeasure
    {ι Ω' Ω'' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
    {P : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (P i)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    [MeasurableSpace Ω''] {P'' : Measure Ω''} [IsProbabilityMeasure P'']
    {X W D : (i : ι) → Ω i → ℝ} {Z : Ω' → ℝ} {Y : Ω'' → ℝ} {l : Filter ι}
    [l.IsCountablyGenerated] {v : ℝ≥0} {c : ℝ}
    (hXZ : TendstoInDistribution X l Z P P') (hZ : HasLaw Z (gaussianReal 0 v) P') (hc : c ≠ 0)
    (hW : ∀ i, AEMeasurable (W i) (P i))
    (hW0 : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ |W i ω|}) l (𝓝 0))
    (hD : ∀ i, AEMeasurable (D i) (P i))
    (hDc : ∀ ε : ℝ, 0 < ε → Tendsto (fun i ↦ (P i).real {ω | ε ≤ |D i ω - c|}) l (𝓝 0))
    (hY : HasLaw Y (gaussianReal 0 (v / ⟨c ^ 2, sq_nonneg c⟩)) P'') :
    TendstoInDistribution (fun i ω ↦ (X i ω + W i ω) / D i ω) l Y P P'' := by
  have hadd := hXZ.add_of_tendstoInMeasure_zero hW (by simpa [Real.norm_eq_abs] using hW0)
  have hdiv := hadd.div_of_tendsto_measure_abs_sub_ge hc hD hDc
  have hZc : HasLaw (fun ω' ↦ Z ω' / c) (gaussianReal 0 (v / ⟨c ^ 2, sq_nonneg c⟩)) P' := by
    have hv0 : v / NNReal.mk (c ^ 2) (sq_nonneg c) = v / ⟨c ^ 2, sq_nonneg c⟩ := by ext; rfl
    exact congrArg₂ gaussianReal (zero_div c) hv0 ▸ gaussianReal_div_const hZ c
  refine ⟨hdiv.forall_aemeasurable, hY.aemeasurable, ?_⟩
  have hlim_eq : (⟨P'.map (fun ω' ↦ Z ω' / c), inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨P''.map Y, inferInstance⟩ :=
    ProbabilityMeasure.toMeasure_injective (hZc.map_eq.trans hY.map_eq.symm)
  exact hlim_eq ▸ hdiv.tendsto

/-! ### `[Nontrivial]` Non-Vacuity and Sharpness Witnesses -/

section Witnesses

/-- Non-vacuity and sharpness witness on `ℝ`: under `TauCeti.Probability.rademacherMeasure` and
`rademacherStepFiltration`, there exist martingale difference arrays both satisfying and failing
`ProbabilityTheory.IsCondLindebergArray`. -/
theorem exists_condLindebergArray_and_not_condLindebergArray :
    Nontrivial ℝ ∧
      ∃ (P : ℕ → Measure ℝ) (ℱ : ℕ → Filtration ℕ (inferInstance : MeasurableSpace ℝ))
        (k : ℕ → ℕ) (ξ ζ : ℕ → ℕ → ℝ → ℝ),
        (∀ n, IsProbabilityMeasure (P n)) ∧
        IsMartingaleDiffArray ξ ℱ k P ∧ IsCondLindebergArray ξ ℱ k P ∧
        (∀ n, 0 < k n ∧ ∀ j < k n, ∃ x y : ℝ, ξ n j x ≠ ξ n j y) ∧
        IsMartingaleDiffArray ζ ℱ k P ∧ ¬ IsCondLindebergArray ζ ℱ k P := by
  let μ := TauCeti.Probability.rademacherMeasure
  let ξ : ℕ → ℕ → ℝ → ℝ := fun n _ x ↦ ((n : ℝ) + 1)⁻¹ * x
  let ζ : ℕ → ℕ → ℝ → ℝ := fun _ _ x ↦ x
  have hξ_mda : IsMartingaleDiffArray ξ (fun _ ↦ rademacherStepFiltration) (fun _ ↦ 1)
      (fun _ ↦ μ) := isMartingaleDiffArray_iff.mpr fun n j hj ↦ by
    obtain rfl : j = 0 := Nat.lt_one_iff.mp hj
    have hint : Integrable (ξ n 0) μ := TauCeti.Probability.integrable_rademacherMeasure _
    refine ⟨?_, (memLp_two_iff_integrable_sq (by fun_prop)).mpr
        (TauCeti.Probability.integrable_rademacherMeasure _), hint, ?_⟩
    · rw [rademacherStepFiltration_succ]; exact stronglyMeasurable_id.const_mul _
    · rw [rademacherStepFiltration_zero, condExp_bot]
      have h0 : ∫ x, ξ n 0 x ∂μ = 0 := by
        dsimp only [ξ, μ]
        rw [integral_const_mul, TauCeti.Probability.integral_id_rademacherMeasure, mul_zero]
      simp [h0]; rfl
  have hξ_cond : IsCondLindebergArray ξ (fun _ ↦ rademacherStepFiltration) (fun _ ↦ 1)
      (fun _ ↦ μ) := by
    refine IsUncondLindebergArray.isCondLindebergArray fun ε hε ↦ ?_
    obtain ⟨N, hN⟩ := exists_nat_one_div_lt hε
    refine tendsto_const_nhds.congr' ((eventually_ge_atTop N).mono fun n hn ↦ ?_)
    have hle : ((n : ℝ) + 1)⁻¹ ≤ ε := by
      rw [← one_div]
      exact (one_div_le_one_div_of_le (by positivity)
        (by exact_mod_cast Nat.succ_le_succ hn)).trans hN.le
    have hzero : μ {x | ε < |ξ n 0 x|} = 0 := by
      rw [show {x | ε < |ξ n 0 x|} = {x | ¬ |ξ n 0 x| ≤ ε} by ext; simp [not_le]]
      refine ae_iff.mp ?_
      filter_upwards [TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure
        (Measure.map_id (μ := μ))] with x hx
      simp only [ξ, abs_mul, abs_of_pos (by positivity : 0 < ((n : ℝ) + 1)⁻¹)]
      rcases hx with rfl | rfl <;> simpa using hle
    simp [setIntegral_measure_zero _ hzero]
  have hζ_not : ¬ IsCondLindebergArray ζ (fun _ ↦ rademacherStepFiltration) (fun _ ↦ 1)
      (fun _ ↦ μ) := by
    intro h
    have ht := h (1 / 2) (by norm_num) (1 / 2) (by norm_num)
    have hconst : ∀ n, μ.real {ω | (1 / 2 : ℝ) ≤ ∑ j ∈ Finset.range 1,
        ((μ)[fun ω' ↦ (ζ n j ω') ^ 2 * Set.indicator {ω'' | (1 / 2 : ℝ) < |ζ n j ω''|} 1 ω' |
          rademacherStepFiltration j]) ω} = 1 := fun n ↦ by
      simp only [Finset.range_one, Finset.sum_singleton, rademacherStepFiltration_zero, condExp_bot]
      have hae : (fun ω' : ℝ ↦ (ζ n 0 ω') ^ 2 *
          Set.indicator {ω'' | (1 / 2 : ℝ) < |ζ n 0 ω''|} 1 ω') =ᵐ[μ] fun _ ↦ (1 : ℝ) := by
        filter_upwards [TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure
          (Measure.map_id (μ := μ))] with x hx
        rcases hx with rfl | rfl <;> norm_num [ζ]
      rw [integral_congr_ae hae, integral_const, probReal_univ, smul_eq_mul, mul_one]
      have huniv : {ω : ℝ | (1 / 2 : ℝ) ≤ (1 : ℝ)} = Set.univ := by ext; norm_num
      rw [huniv, probReal_univ]
    have h10 := tendsto_nhds_unique (ht.congr fun n ↦ hconst n) tendsto_const_nhds
    norm_num at h10
  exact ⟨inferInstance, fun _ ↦ μ, fun _ ↦ rademacherStepFiltration, fun _ ↦ 1, ξ, ζ,
    fun _ ↦ inferInstance, hξ_mda, hξ_cond,
    fun n ↦ ⟨Nat.zero_lt_one, fun _ _ ↦ ⟨1, -1, by
      dsimp only [ξ]; intro h; linarith [show (0 : ℝ) < ((n : ℝ) + 1)⁻¹ by positivity]⟩⟩,
    isMartingaleDiffArray_id_rademacherMeasure, hζ_not⟩

/-- Active `[Nontrivial]` non-vacuity witness on `(ℕ → ℝ)` for
`IsMartingaleDiffArray.tendstoInDistribution_sum_of_condLindeberg`: standardized Rademacher product
coordinates converge in distribution to `gaussianReal 0 1`. -/
theorem exists_martingaleDiffArray_condLindeberg_gaussianReal_std_witness :
    Nontrivial (ℕ → ℝ) ∧ Nontrivial ℝ ∧
      ∃ (P : ProbabilityMeasure (ℕ → ℝ)) (ℱ : Filtration ℕ inferInstance) (k : ℕ → ℕ)
        (ξ : ℕ → ℕ → (ℕ → ℝ) → ℝ),
        IsMartingaleDiffArray ξ (fun _ ↦ ℱ) k (fun _ ↦ (P : Measure (ℕ → ℝ))) ∧
        IsCondLindebergArray ξ (fun _ ↦ ℱ) k (fun _ ↦ (P : Measure (ℕ → ℝ))) ∧
        (∀ ε > 0, Tendsto (fun n ↦ (P : Measure (ℕ → ℝ)).real {ω | ε ≤
          |rowPredictableQuadVar ξ (fun _ ↦ ℱ) k (fun _ ↦ (P : Measure (ℕ → ℝ))) n ω - 1|})
          atTop (𝓝 0)) ∧
        TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), ξ n j ω) atTop (id : ℝ → ℝ)
          (fun _ ↦ (P : Measure (ℕ → ℝ))) (gaussianReal 0 1) := by
  let ρ : Measure ℝ := TauCeti.Probability.rademacherMeasure
  let P : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ ρ
  let X : ℕ → (ℕ → ℝ) → ℝ := fun j ω ↦ ω j
  have hX_sm (j : ℕ) : StronglyMeasurable (X j) := (measurable_pi_apply j).stronglyMeasurable
  have hind : iIndepFun X P :=
    iIndepFun_infinitePi (P := fun _ : ℕ ↦ ρ) (X := fun _ (x : ℝ) ↦ x) fun _ ↦ measurable_id
  have hmp (j : ℕ) : MeasurePreserving (X j) P ρ :=
    measurePreserving_eval_infinitePi (fun _ : ℕ ↦ ρ) j
  let ℱnat : Filtration ℕ inferInstance := Filtration.natural X hX_sm
  let ℱ : Filtration ℕ inferInstance :=
    { seq := fun j ↦ match j with | 0 => ⊥ | j + 1 => ℱnat j
      mono' := fun i j hij ↦ by
        cases i with
        | zero => exact bot_le
        | succ i =>
          cases j with
          | zero => omega
          | succ j => exact ℱnat.mono (Nat.le_of_succ_le_succ hij)
      le' := fun j ↦ by cases j with | zero => exact bot_le | succ j => exact ℱnat.le j }
  let ξ : ℕ → ℕ → (ℕ → ℝ) → ℝ := fun n j ω ↦ (√((n : ℝ) + 1))⁻¹ * X j ω
  let k : ℕ → ℕ := fun n ↦ n + 1
  have hX_sq_ae (j : ℕ) : ∀ᵐ ω ∂P, X j ω ^ 2 = 1 :=
    (TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure (hmp j).map_eq).mono
      fun _ hω ↦ by rcases hω with h | h <;> simp [h]
  have hX_int (j : ℕ) : Integrable (X j) P :=
    (integrable_map_measure measurable_id.aestronglyMeasurable
      (measurable_pi_apply j).aemeasurable).mp
      ((hmp j).map_eq ▸ TauCeti.Probability.integrable_rademacherMeasure _)
  have hX_mean (j : ℕ) : ∫ ω, X j ω ∂P = 0 := by
    have hm := integral_map (μ := P) (φ := X j) (measurable_pi_apply j).aemeasurable
      (f := fun u : ℝ ↦ u) measurable_id.aestronglyMeasurable
    rw [(hmp j).map_eq] at hm; exact hm.symm.trans TauCeti.Probability.integral_id_rademacherMeasure
  have hmda : IsMartingaleDiffArray ξ (fun _ ↦ ℱ) k (fun _ ↦ P) :=
    isMartingaleDiffArray_iff.mpr fun n j _ ↦ by
      have hsm1 : StronglyMeasurable[ℱ (j + 1)] (X j) :=
        ((comap_measurable (X j)).mono (le_iSup₂ (f := fun i (_ : i ≤ j) ↦
          MeasurableSpace.comap (X i) inferInstance) j le_rfl) le_rfl).stronglyMeasurable
      have hX_mem : MemLp (X j) 2 P :=
        (memLp_two_iff_integrable_sq (hX_sm j).aestronglyMeasurable).mpr
          ((integrable_const (1 : ℝ)).congr ((hX_sq_ae j).mono fun _ h ↦ h.symm))
      have hcondX : P[X j | ℱ j] =ᵐ[P] 0 := by
        cases j with
        | zero =>
          change P[X 0 | ⊥] =ᵐ[P] 0
          rw [condExp_bot, hX_mean 0]; rfl
        | succ j =>
          change P[X (j + 1) | ℱnat j] =ᵐ[P] 0
          refine (hind.condExp_natural_ae_eq_of_lt hX_sm (Nat.lt_succ_self j)).trans ?_
          simp only [hX_mean (j + 1)]; rfl
      refine ⟨hsm1.const_mul _, hX_mem.const_mul _, (hX_int j).const_mul _, ?_⟩
      filter_upwards [condExp_smul (μ := P) (√((n : ℝ) + 1))⁻¹ (X j) (ℱ j), hcondX] with ω h1 h2
      simp only [Pi.smul_apply, smul_eq_mul, Pi.zero_apply] at h1 h2
      change P[(√((n : ℝ) + 1))⁻¹ • X j | ℱ j] ω = 0
      rw [h1, h2, mul_zero]
  have hV_ae (n : ℕ) : rowPredictableQuadVar ξ (fun _ ↦ ℱ) k (fun _ ↦ P) n =ᵐ[P] fun _ ↦ 1 := by
    have hall : ∀ j : Fin (k n), ∀ᵐ ω ∂P,
        (P[fun ω' ↦ ξ n j.1 ω' ^ 2 | ℱ j.1]) ω = ((n : ℝ) + 1)⁻¹ := by
      intro j
      have hsq : (fun ω' ↦ ξ n j.1 ω' ^ 2) =ᵐ[P] fun _ ↦ ((n : ℝ) + 1)⁻¹ :=
        (hX_sq_ae j.1).mono fun ω hω ↦ by
          dsimp only [ξ]; rw [mul_pow, inv_pow, Real.sq_sqrt (by positivity), hω, mul_one]
      filter_upwards [condExp_congr_ae (m := ℱ j.1) hsq] with ω hω
      rwa [condExp_const (ℱ.le j.1)] at hω
    filter_upwards [eventually_all.mpr hall] with ω hω
    rw [rowPredictableQuadVar_def]
    calc ∑ j ∈ Finset.range (k n), (P[fun ω' ↦ ξ n j ω' ^ 2 | ℱ j]) ω
        = ∑ _ ∈ Finset.range (n + 1), ((n : ℝ) + 1)⁻¹ :=
          Finset.sum_congr rfl fun j hj ↦ hω ⟨j, Finset.mem_range.mp hj⟩
      _ = 1 := by simp; field_simp
  have hV_prob : ∀ ε > 0, Tendsto (fun n ↦ P.real {ω | ε ≤
      |rowPredictableQuadVar ξ (fun _ ↦ ℱ) k (fun _ ↦ P) n ω - 1|}) atTop (𝓝 0) := by
    intro ε hε
    refine tendsto_const_nhds.congr fun n ↦ ?_
    have hae : P.real {ω | ε ≤ |rowPredictableQuadVar ξ (fun _ ↦ ℱ) k (fun _ ↦ P) n ω - 1|} =
        P.real (∅ : Set (ℕ → ℝ)) := measureReal_congr <|
      (hV_ae n).mono fun ω hω ↦ by simp [hω, not_le_of_gt hε]
    rw [hae, measureReal_empty]
  have hL : IsCondLindebergArray ξ (fun _ ↦ ℱ) k (fun _ ↦ P) := by
    refine IsUncondLindebergArray.isCondLindebergArray fun ε hε ↦ ?_
    have hsqrt : Tendsto (fun n : ℕ ↦ (√((n : ℝ) + 1))⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp
        (tendsto_natCast_atTop_atTop.atTop_add tendsto_const_nhds))
    refine tendsto_const_nhds.congr' ((hsqrt.eventually (gt_mem_nhds hε)).mono fun n hn ↦ ?_)
    symm
    refine Finset.sum_eq_zero fun j _ ↦ setIntegral_measure_zero _ ?_
    rw [show {ω | ε < |ξ n j ω|} = {ω | ¬ |ξ n j ω| ≤ ε} by ext; simp [not_le]]
    refine ae_iff.mp ?_
    filter_upwards [TauCeti.Probability.ae_eq_one_or_eq_neg_one_of_map_eq_rademacherMeasure
      (hmp j).map_eq] with ω hω
    simp only [ξ, abs_mul, abs_of_pos (by positivity : 0 < (√((n : ℝ) + 1))⁻¹)]
    rcases hω with h | h <;> simpa [X, h] using hn.le
  have hclt :=
    hmda.tendstoInDistribution_sum_of_condLindeberg (v := 1) (by simpa using hV_prob) hL HasLaw.id
  exact ⟨inferInstance, inferInstance, ⟨P, inferInstance⟩, ℱ, k, ξ, hmda, hL, hV_prob, hclt⟩

/-- Active `[Nontrivial]` witness on `ℝ` equipped with `gaussianReal 0 1` for
`ProbabilityTheory.TendstoInDistribution.add_div_gaussianReal_of_tendstoInMeasure`. -/
theorem exists_add_div_gaussianReal_slutsky_witness :
    Nontrivial ℝ ∧
      ∃ (X W D : ℕ → ℝ → ℝ) (c : ℝ), c ≠ 0 ∧
        (∀ n ω, W n ω ≠ 0) ∧ (∀ n ω, D n ω ≠ c) ∧
        TendstoInDistribution (fun n ω ↦ (X n ω + W n ω) / D n ω) atTop (id : ℝ → ℝ)
          (fun _ ↦ gaussianReal 0 1)
          (gaussianReal 0 (1 / ⟨c ^ 2, sq_nonneg c⟩)) := by
  let X : ℕ → ℝ → ℝ := fun _ ω ↦ ω
  let W : ℕ → ℝ → ℝ := fun n _ ↦ 1 / ((n : ℝ) + 1)
  let D : ℕ → ℝ → ℝ := fun n _ ↦ 2 + 1 / ((n : ℝ) + 1)
  have hXZ : TendstoInDistribution X atTop (id : ℝ → ℝ) (fun _ ↦ gaussianReal 0 1)
      (gaussianReal 0 1) := ⟨fun _ ↦ aemeasurable_id, aemeasurable_id, tendsto_const_nhds⟩
  have hW0 : ∀ ε > 0, Tendsto (fun n ↦ (gaussianReal 0 1).real {ω | ε ≤ |W n ω|}) atTop (𝓝 0) :=
    fun ε hε ↦ tendsto_const_nhds.congr' <|
      ((tendsto_one_div_add_atTop_nhds_zero_nat.eventually (gt_mem_nhds hε)).mono fun n hn ↦ by
        have hemp : {ω : ℝ | ε ≤ |W n ω|} = ∅ := by
          ext _; simp only [W, Set.mem_ofPred_eq, Set.mem_empty_iff_false, iff_false, not_le]
          rwa [abs_of_pos (by positivity : (0 : ℝ) < 1 / ((n : ℝ) + 1))]
        dsimp only; rw [hemp, measureReal_empty])
  have hD2 : ∀ ε > 0, Tendsto (fun n ↦ (gaussianReal 0 1).real {ω | ε ≤ |D n ω - 2|}) atTop
      (𝓝 0) := fun ε hε ↦ (hW0 ε hε).congr fun n ↦ by congr 1; ext _; simp [D, W]
  exact ⟨inferInstance, X, W, D, 2, two_ne_zero, fun _ _ ↦ by positivity,
    fun n _ ↦ by dsimp only [D]; linarith [show (0 : ℝ) < 1 / ((n : ℝ) + 1) by positivity],
    ProbabilityTheory.TendstoInDistribution.add_div_gaussianReal_of_tendstoInMeasure
      hXZ HasLaw.id two_ne_zero (fun _ ↦ aemeasurable_const) hW0 (fun _ ↦ aemeasurable_const)
      hD2 HasLaw.id⟩

end Witnesses

end ProbabilityTheory
