module

public import Mathlib.Probability.IdentDistrib
public import Mathlib.Probability.Moments.Variance
import Mathlib.Probability.Distributions.Gaussian.Real
import TauCeti.Probability.Independence.DisjointBlocks
import TauCeti.Probability.Independence.InfinitePi

/-!
# Ottaviani–Skorokhod Maximal Inequality and Innovation Negligibility

Partitioning the maximal exceedance event of independent random elements `X : ℕ → Ω → G` into a
second-countable Borel seminormed additive commutative group by first passage time yields the
two-threshold Ottaviani–Skorokhod maximal inequality in multiplicative `ℝ≥0∞`, divided
`Measure.real`, and symmetric `2 * α` forms under `AEMeasurable (X k) P` (`k < m`). Specializing
to centered `L²` real random variables via Chebyshev's inequality gives the Chebyshev–Ottaviani
variance maximal bound. We also define `ProbabilityTheory.maxNormDivSqrt` and prove its
convergence to `0` in probability for identically distributed `L²` innovations without
independence, together with a standard Gaussian i.i.d. witness on `ℕ → ℝ`.

## Main declarations

* `ProbabilityTheory.mul_measure_exists_le_norm_sum_ge_le_ottaviani`,
  `ProbabilityTheory.measureReal_exists_le_norm_sum_ge_le_ottaviani`,
  `ProbabilityTheory.measure_exists_le_norm_sum_ge_two_mul_le`,
  `ProbabilityTheory.measureReal_exists_le_norm_sum_ge_two_mul_le`: Ottaviani–Skorokhod maximal
  inequalities.
* `ProbabilityTheory.measure_exists_le_abs_sum_ge_le_two_mul_of_variance`,
  `ProbabilityTheory.measureReal_exists_le_abs_sum_ge_le_two_mul_of_variance`:
  Chebyshev–Ottaviani variance maximal inequalities.
* `ProbabilityTheory.maxNormDivSqrt`,
  `ProbabilityTheory.tendsto_measure_exists_lt_norm_ge_mul_sqrt`,
  `ProbabilityTheory.tendstoInMeasure_maxNormDivSqrt`,
  `ProbabilityTheory.exists_iid_unit_variance_ottaviani_and_tendstoInMeasure`.
-/

public section

noncomputable section

open Filter MeasureTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

section Ottaviani

variable {Ω G : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [SeminormedAddCommGroup G] [SecondCountableTopology G] [MeasurableSpace G] [BorelSpace G]

private lemma mul_measure_exists_le_norm_sum_ge_le_ottaviani_of_measurable {Y : ℕ → Ω → G}
    (hindep : iIndepFun Y P) (hY : ∀ k, Measurable (Y k)) {m : ℕ} (α : ℝ) {β : ℝ} {c : ℝ≥0∞}
    (hc : ∀ k ≤ m, c ≤ P {ω | ‖∑ j ∈ Finset.Ico k m, Y j ω‖ ≤ β}) :
    c * P {ω | ∃ k ≤ m, α + β ≤ ‖∑ j ∈ Finset.range k, Y j ω‖} ≤
      P {ω | α ≤ ‖∑ j ∈ Finset.range m, Y j ω‖} := by
  classical
  let S (k : ℕ) (ω : Ω) : G := ∑ j ∈ Finset.range k, Y j ω
  let R (k : ℕ) (ω : Ω) : G := ∑ j ∈ Finset.Ico k m, Y j ω
  let E (k : ℕ) : Set Ω :=
    {ω | α + β ≤ ‖S k ω‖} ∩ ⋂ i ∈ Finset.range k, {ω | ‖S i ω‖ < α + β}
  let B (k : ℕ) : Set Ω := {ω | ‖R k ω‖ ≤ β}
  have hSm (k : ℕ) : Measurable (S k) := Finset.measurable_sum _ fun j _ ↦ hY j
  have hEm (k : ℕ) : MeasurableSet (E k) :=
    (measurableSet_le measurable_const (continuous_norm.measurable.comp (hSm k))).inter
      (Finset.measurableSet_biInter _ fun i _ ↦
        measurableSet_lt (continuous_norm.measurable.comp (hSm i)) measurable_const)
  have hBm (k : ℕ) : MeasurableSet (B k) :=
    measurableSet_le (continuous_norm.measurable.comp (Finset.measurable_sum _ fun j _ ↦ hY j))
      measurable_const
  have hUnion : (⋃ k ∈ Finset.range (m + 1), E k) = {ω | ∃ k ≤ m, α + β ≤ ‖S k ω‖} := by
    ext ω
    simp only [mem_iUnion, Finset.mem_range, Nat.lt_succ_iff, mem_ofPred_eq, E, mem_inter_iff]
    refine ⟨fun ⟨k, hkm, hk, _⟩ ↦ ⟨k, hkm, hk⟩, fun h ↦
      ⟨Nat.find h, (Nat.find_spec h).1, (Nat.find_spec h).2, mem_iInter₂.2 fun i hi ↦
        lt_of_not_ge fun hge ↦ Nat.find_min h hi ⟨hi.le.trans (Nat.find_spec h).1, hge⟩⟩⟩
  have hDisjE : PairwiseDisjoint (↑(Finset.range (m + 1)) : Set ℕ) E := by
    intro k₁ _ k₂ _ hne; rw [Function.onFun, Set.disjoint_left]; intro ω h₁ h₂
    rcases lt_or_gt_of_ne hne with hlt | hgt
    · have hge : α + β ≤ ‖S k₁ ω‖ := h₁.1
      exact (mem_iInter₂.1 h₂.2 k₁ (Finset.mem_range.2 hlt)).not_ge hge
    · have hge : α + β ≤ ‖S k₂ ω‖ := h₂.1
      exact (mem_iInter₂.1 h₁.2 k₂ (Finset.mem_range.2 hgt)).not_ge hge
  have hDisjEB : PairwiseDisjoint (↑(Finset.range (m + 1)) : Set ℕ) (fun k ↦ E k ∩ B k) :=
    fun k₁ hk₁ k₂ hk₂ hne ↦ (hDisjE hk₁ hk₂ hne).mono inter_subset_left inter_subset_left
  have hindEB (k : ℕ) : P (E k ∩ B k) = P (E k) * P (B k) := by
    let I₁ : Set ℕ := {j | j < k}
    let I₂ : Set ℕ := {j | k ≤ j ∧ j < m}
    have hdisjI : Disjoint I₁ I₂ := Set.disjoint_left.2 fun _ hj₁ hj₂ ↦ hj₁.not_ge hj₂.1
    have hind_block := TauCeti.Probability.indep_blockSigma_of_disjoint hindep hY hdisjI
    have hS_blk (i : ℕ) (hik : i ≤ k) :
        Measurable[TauCeti.Probability.blockSigma Y I₁] (S i) :=
      Finset.measurable_sum (m := TauCeti.Probability.blockSigma Y I₁) _ fun j hj ↦
        TauCeti.Probability.measurable_blockSigma_of_mem (S := I₁)
          ((Finset.mem_range.1 hj).trans_le hik)
    have hE_blk : MeasurableSet[TauCeti.Probability.blockSigma Y I₁] (E k) :=
      (measurableSet_le (mδ := TauCeti.Probability.blockSigma Y I₁) measurable_const
        (continuous_norm.measurable.comp (hS_blk k le_rfl))).inter
        (Finset.measurableSet_biInter (m := TauCeti.Probability.blockSigma Y I₁) _ fun i hi ↦
          measurableSet_lt (mδ := TauCeti.Probability.blockSigma Y I₁)
            (continuous_norm.measurable.comp (hS_blk i (Finset.mem_range.1 hi).le))
            measurable_const)
    have hR_blk : Measurable[TauCeti.Probability.blockSigma Y I₂] (R k) :=
      Finset.measurable_sum (m := TauCeti.Probability.blockSigma Y I₂) _ fun j hj ↦
        TauCeti.Probability.measurable_blockSigma_of_mem (S := I₂) (Finset.mem_Ico.1 hj)
    have hB_blk : MeasurableSet[TauCeti.Probability.blockSigma Y I₂] (B k) :=
      measurableSet_le (mδ := TauCeti.Probability.blockSigma Y I₂)
        (continuous_norm.measurable.comp hR_blk) measurable_const
    exact (Indep_iff _ _ _).1 hind_block (E k) (B k) hE_blk hB_blk
  have hSub : (⋃ k ∈ Finset.range (m + 1), E k ∩ B k) ⊆ {ω | α ≤ ‖S m ω‖} := by
    intro ω hω
    rcases mem_iUnion₂.1 hω with ⟨k, hk_mem, hEω, hBω⟩
    have hkm : k ≤ m := Nat.lt_succ_iff.1 (Finset.mem_range.1 hk_mem)
    have hsub : S k ω = S m ω - R k ω :=
      eq_sub_of_add_eq (Finset.sum_range_add_sum_Ico (fun j ↦ Y j ω) hkm)
    have htri : ‖S k ω‖ ≤ ‖S m ω‖ + ‖R k ω‖ := hsub ▸ norm_sub_le (S m ω) (R k ω)
    have hEk : α + β ≤ ‖S k ω‖ := hEω.1
    have hBk : ‖R k ω‖ ≤ β := hBω
    change α ≤ ‖S m ω‖; linarith
  calc c * P {ω | ∃ k ≤ m, α + β ≤ ‖S k ω‖}
      = c * P (⋃ k ∈ Finset.range (m + 1), E k) := by rw [hUnion]
    _ = c * ∑ k ∈ Finset.range (m + 1), P (E k) := by
        rw [measure_biUnion_finset hDisjE fun k _ ↦ hEm k]
    _ = ∑ k ∈ Finset.range (m + 1), c * P (E k) := Finset.mul_sum _ _ _
    _ ≤ ∑ k ∈ Finset.range (m + 1), P (B k) * P (E k) := by
        refine Finset.sum_le_sum fun k hk ↦ ?_; gcongr
        exact hc k (Nat.lt_succ_iff.1 (Finset.mem_range.1 hk))
    _ = ∑ k ∈ Finset.range (m + 1), P (E k ∩ B k) :=
        Finset.sum_congr rfl fun k _ ↦ by rw [mul_comm, hindEB k]
    _ = P (⋃ k ∈ Finset.range (m + 1), E k ∩ B k) := by
        rw [measure_biUnion_finset hDisjEB fun k _ ↦ (hEm k).inter (hBm k)]
    _ ≤ P {ω | α ≤ ‖S m ω‖} := measure_mono hSub

private lemma nullMeasurableSet_lt_norm_sum_Ico {X : ℕ → Ω → G} {m : ℕ}
    (hX : ∀ k < m, AEMeasurable (X k) P) (k : ℕ) (β : ℝ) :
    NullMeasurableSet {ω | β < ‖∑ j ∈ Finset.Ico k m, X j ω‖} P :=
  nullMeasurableSet_lt aemeasurable_const <|
    continuous_norm.measurable.comp_aemeasurable
      (Finset.aemeasurable_fun_sum _ fun j hj ↦ hX j (Finset.mem_Ico.1 hj).2)

/-- **Two-threshold Ottaviani–Skorokhod maximal inequality (multiplicative `ℝ≥0∞` form).**
For mutually independent `X : ℕ → Ω → G` with `AEMeasurable (X k) P` (`k < m`), if
`c ≤ P {ω | ‖∑_{k ≤ j < m} X j ω‖ ≤ β}` for all `k ≤ m`, then
`c * P {ω | ∃ k ≤ m, α + β ≤ ‖∑_{j < k} X j ω‖} ≤ P {ω | α ≤ ‖∑_{j < m} X j ω‖}`. -/
theorem mul_measure_exists_le_norm_sum_ge_le_ottaviani {X : ℕ → Ω → G}
    (hindep : iIndepFun X P) {m : ℕ} (hX : ∀ k < m, AEMeasurable (X k) P)
    (α : ℝ) {β : ℝ} {c : ℝ≥0∞}
    (hc : ∀ k ≤ m, c ≤ P {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ β}) :
    c * P {ω | ∃ k ≤ m, α + β ≤ ‖∑ j ∈ Finset.range k, X j ω‖} ≤
      P {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} := by
  let X' (k : ℕ) : Ω → G := if hk : k < m then (hX k hk).mk (X k) else X k
  have hXX' (k : ℕ) : X k =ᵐ[P] X' k := by
    dsimp only [X']; split_ifs with hk; exacts [(hX k hk).ae_eq_mk, EventuallyEq.rfl]
  let g (k : ℕ) : G → G := if k < m then id else 0
  have hg (k : ℕ) : Measurable (g k) := by
    dsimp only [g]; split_ifs; exacts [measurable_id, measurable_const]
  let Y (k : ℕ) : Ω → G := g k ∘ X' k
  have hindY : iIndepFun Y P := (hindep.congr hXX').comp g hg
  have hYm (k : ℕ) : Measurable (Y k) := by
    dsimp only [Y, g, X']
    by_cases hk : k < m
    · simp only [hk, ↓reduceDIte, ↓reduceIte, Function.id_comp]; exact (hX k hk).measurable_mk
    · simp only [hk, ↓reduceIte]; exact measurable_const
  have hae : ∀ᵐ ω ∂P, ∀ j < m, X j ω = Y j ω := by
    rw [ae_all_iff]; intro j
    by_cases hj : j < m
    · filter_upwards [(hX j hj).ae_eq_mk] with ω hω _
      simpa only [Y, g, X', hj, ↓reduceDIte, ↓reduceIte, Function.comp_apply, id_eq] using hω
    · exact Eventually.of_forall fun _ hlt ↦ (hj hlt).elim
  have hB_eq (k : ℕ) :
      P {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ β} =
        P {ω | ‖∑ j ∈ Finset.Ico k m, Y j ω‖ ≤ β} :=
    measure_congr (hae.mono fun ω hω ↦ by
      change (‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ β) ↔ ‖∑ j ∈ Finset.Ico k m, Y j ω‖ ≤ β
      rw [Finset.sum_congr rfl fun j hj ↦ hω j (Finset.mem_Ico.1 hj).2])
  have hMax_eq :
      P {ω | ∃ k ≤ m, α + β ≤ ‖∑ j ∈ Finset.range k, X j ω‖} =
        P {ω | ∃ k ≤ m, α + β ≤ ‖∑ j ∈ Finset.range k, Y j ω‖} :=
    measure_congr (hae.mono fun ω hω ↦
      exists_congr fun k ↦ and_congr_right fun hk ↦ by
        rw [Finset.sum_congr rfl fun j hj ↦ hω j ((Finset.mem_range.1 hj).trans_le hk)])
  have hEnd_eq :
      P {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} =
        P {ω | α ≤ ‖∑ j ∈ Finset.range m, Y j ω‖} :=
    measure_congr (hae.mono fun ω hω ↦ by
      change (α ≤ ‖∑ j ∈ Finset.range m, X j ω‖) ↔ α ≤ ‖∑ j ∈ Finset.range m, Y j ω‖
      rw [Finset.sum_congr rfl fun j hj ↦ hω j (Finset.mem_range.1 hj)])
  rw [hMax_eq, hEnd_eq]
  exact mul_measure_exists_le_norm_sum_ge_le_ottaviani_of_measurable hindY hYm α fun k hk ↦ by
    rw [← hB_eq k]; exact hc k hk

variable [IsProbabilityMeasure P]

/-- **Two-threshold Ottaviani–Skorokhod maximal inequality (divided `Measure.real` form).**
If `q < 1` and `P.real {ω | β < ‖∑_{k ≤ j < m} X j ω‖} ≤ q` for all `k ≤ m`, then
`P.real {ω | ∃ k ≤ m, α + β ≤ ‖∑_{j < k} X j ω‖} ≤
  (1 - q)⁻¹ * P.real {ω | α ≤ ‖∑_{j < m} X j ω‖}`. -/
theorem measureReal_exists_le_norm_sum_ge_le_ottaviani {X : ℕ → Ω → G}
    (hindep : iIndepFun X P) {m : ℕ} (hX : ∀ k < m, AEMeasurable (X k) P)
    (α : ℝ) {β q : ℝ} (hq1 : q < 1)
    (hq : ∀ k ≤ m, P.real {ω | β < ‖∑ j ∈ Finset.Ico k m, X j ω‖} ≤ q) :
    P.real {ω | ∃ k ≤ m, α + β ≤ ‖∑ j ∈ Finset.range k, X j ω‖} ≤
      (1 - q)⁻¹ * P.real {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} := by
  have h1q : 0 < 1 - q := sub_pos.mpr hq1
  have hc (k : ℕ) (hk : k ≤ m) :
      ENNReal.ofReal (1 - q) ≤ P {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ β} := by
    have hcompl : {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ β} =
        {ω | β < ‖∑ j ∈ Finset.Ico k m, X j ω‖}ᶜ := by ext ω; simp [not_lt]
    rw [hcompl, ← MeasureTheory.ofReal_measureReal,
      measureReal_compl₀ (nullMeasurableSet_lt_norm_sum_Ico hX k β), probReal_univ]
    exact ENNReal.ofReal_le_ofReal (sub_le_sub_left (hq k hk) 1)
  have hle := ENNReal.toReal_mono (measure_ne_top P _)
    (mul_measure_exists_le_norm_sum_ge_le_ottaviani hindep hX α hc)
  rw [ENNReal.toReal_mul, ENNReal.toReal_ofReal h1q.le, ← measureReal_def,
    ← measureReal_def] at hle
  rwa [le_inv_mul_iff₀ h1q]

/-- **Symmetric Ottaviani–Skorokhod maximal inequality (`ℝ≥0∞` form).**
If `P {ω | α < ‖∑_{k ≤ j < m} X j ω‖} ≤ 1 / 2` for all `k ≤ m`, then the maximal exceedance
measure at `2 * α` is at most twice the terminal exceedance measure at `α`. -/
theorem measure_exists_le_norm_sum_ge_two_mul_le {X : ℕ → Ω → G}
    (hindep : iIndepFun X P) {m : ℕ} (hX : ∀ k < m, AEMeasurable (X k) P) {α : ℝ}
    (hα : ∀ k ≤ m, P {ω | α < ‖∑ j ∈ Finset.Ico k m, X j ω‖} ≤ 1 / 2) :
    P {ω | ∃ k ≤ m, 2 * α ≤ ‖∑ j ∈ Finset.range k, X j ω‖} ≤
      2 * P {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} := by
  have hc (k : ℕ) (hk : k ≤ m) :
      (2 : ℝ≥0∞)⁻¹ ≤ P {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ α} := by
    have hcompl : {ω | ‖∑ j ∈ Finset.Ico k m, X j ω‖ ≤ α} =
        {ω | α < ‖∑ j ∈ Finset.Ico k m, X j ω‖}ᶜ := by ext ω; simp [not_lt]
    rw [hcompl, prob_compl_eq_one_sub₀ (nullMeasurableSet_lt_norm_sum_Ico hX k α),
      ← ENNReal.one_sub_inv_two]
    exact tsub_le_tsub_left (by simpa only [one_div] using hα k hk) 1
  have hmul := mul_measure_exists_le_norm_sum_ge_le_ottaviani hindep hX α hc
  simp_rw [← two_mul] at hmul
  let M : Set Ω := {ω | ∃ k ≤ m, 2 * α ≤ ‖∑ j ∈ Finset.range k, X j ω‖}
  calc P M = 2 * ((2 : ℝ≥0∞)⁻¹ * P M) := by
        rw [← mul_assoc, ENNReal.mul_inv_cancel two_ne_zero ENNReal.ofNat_ne_top, one_mul]
    _ ≤ 2 * P {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} := by gcongr

/-- **Symmetric Ottaviani–Skorokhod maximal inequality (`Measure.real` form).**
If `P.real {ω | α < ‖∑_{k ≤ j < m} X j ω‖} ≤ 1 / 2` for all `k ≤ m`, then the maximal exceedance
probability at `2 * α` is at most twice the terminal exceedance probability at `α`. -/
theorem measureReal_exists_le_norm_sum_ge_two_mul_le {X : ℕ → Ω → G}
    (hindep : iIndepFun X P) {m : ℕ} (hX : ∀ k < m, AEMeasurable (X k) P) {α : ℝ}
    (hα : ∀ k ≤ m, P.real {ω | α < ‖∑ j ∈ Finset.Ico k m, X j ω‖} ≤ 1 / 2) :
    P.real {ω | ∃ k ≤ m, 2 * α ≤ ‖∑ j ∈ Finset.range k, X j ω‖} ≤
      2 * P.real {ω | α ≤ ‖∑ j ∈ Finset.range m, X j ω‖} := by
  have h := measureReal_exists_le_norm_sum_ge_le_ottaviani hindep hX α (by norm_num) hα
  have htwo : (1 - (1 / 2 : ℝ))⁻¹ = 2 := by norm_num
  simpa only [two_mul, htwo] using h

end Ottaviani

section VarianceMaximal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- **Chebyshev–Ottaviani variance maximal inequality (`ℝ≥0∞` form).**
For mutually independent centered `L²(P)` real random variables `X j` (`j < m`) and `0 < η`, if
`∑ j ∈ Finset.range m, Var[X j; P] ≤ η ^ 2 / 8`, then the maximal exceedance measure at `η` is at
most twice the terminal exceedance measure at `η / 2`. -/
theorem measure_exists_le_abs_sum_ge_le_two_mul_of_variance {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) {m : ℕ} (hL2 : ∀ j < m, MemLp (X j) 2 P)
    (hmean : ∀ j < m, ∫ ω, X j ω ∂P = 0) {η : ℝ} (hη : 0 < η)
    (hvar : ∑ j ∈ Finset.range m, Var[X j; P] ≤ η ^ 2 / 8) :
    P {ω | ∃ k ≤ m, η ≤ |∑ j ∈ Finset.range k, X j ω|} ≤
      2 * P {ω | η / 2 ≤ |∑ j ∈ Finset.range m, X j ω|} := by
  have hX : ∀ j < m, AEMeasurable (X j) P := fun j hj ↦ (hL2 j hj).aemeasurable
  have htail (k : ℕ) : P {ω | η / 2 < ‖∑ j ∈ Finset.Ico k m, X j ω‖} ≤ 1 / 2 := by
    let Z : Ω → ℝ := ∑ j ∈ Finset.Ico k m, X j
    have hZ_L2 : MemLp Z 2 P := memLp_finsetSum' _ fun j hj ↦ hL2 j (Finset.mem_Ico.1 hj).2
    have hZ_mean : ∫ ω, Z ω ∂P = 0 := by
      simp only [Z, Finset.sum_apply]
      rw [integral_finsetSum _ fun j hj ↦ (hL2 j (Finset.mem_Ico.1 hj).2).integrable one_le_two]
      exact Finset.sum_eq_zero fun j hj ↦ hmean j (Finset.mem_Ico.1 hj).2
    have hZ_var : Var[Z; P] ≤ η ^ 2 / 8 := by
      have hpair : Set.Pairwise (↑(Finset.Ico k m) : Set ℕ) fun i j ↦ X i ⟂ᵢ[P] X j :=
        fun i _ j _ hij ↦ hindep.indepFun hij
      rw [IndepFun.variance_sum (fun j hj ↦ hL2 j (Finset.mem_Ico.1 hj).2) hpair]
      refine (Finset.sum_le_sum_of_subset_of_nonneg ?_ fun j _ _ ↦ variance_nonneg _ _).trans hvar
      exact fun j hj ↦ Finset.mem_range.2 (Finset.mem_Ico.1 hj).2
    have hsub : {ω | η / 2 < ‖∑ j ∈ Finset.Ico k m, X j ω‖} ⊆
        {ω | η / 2 ≤ |Z ω - ∫ x, Z x ∂P|} := fun ω hω ↦ by
      simp only [mem_ofPred_eq, Real.norm_eq_abs] at hω ⊢
      rw [hZ_mean, sub_zero]; simpa only [Z, Finset.sum_apply] using hω.le
    have hdiv : Var[Z; P] / (η / 2) ^ 2 ≤ 1 / 2 :=
      calc Var[Z; P] / (η / 2) ^ 2
          ≤ (η ^ 2 / 8) / (η / 2) ^ 2 := div_le_div_of_nonneg_right hZ_var (sq_nonneg _)
        _ = 1 / 2 := by have := hη.ne'; field_simp; ring
    calc P {ω | η / 2 < ‖∑ j ∈ Finset.Ico k m, X j ω‖}
        ≤ P {ω | η / 2 ≤ |Z ω - ∫ x, Z x ∂P|} := measure_mono hsub
      _ ≤ ENNReal.ofReal (Var[Z; P] / (η / 2) ^ 2) :=
          meas_ge_le_variance_div_sq hZ_L2 (half_pos hη)
      _ ≤ ENNReal.ofReal (1 / 2) := ENNReal.ofReal_le_ofReal hdiv
      _ = 1 / 2 := by
          rw [one_div, ENNReal.ofReal_inv_of_pos zero_lt_two, ENNReal.ofReal_ofNat, ← one_div]
  have hott := measure_exists_le_norm_sum_ge_two_mul_le hindep hX fun k _ ↦ htail k
  have htwo : 2 * (η / 2) = η := by ring
  simpa only [Real.norm_eq_abs, htwo] using hott

/-- **Chebyshev–Ottaviani variance maximal inequality (`Measure.real` form).**
For mutually independent centered `L²(P)` real random variables `X j` (`j < m`) and `0 < η`, if
`∑ j ∈ Finset.range m, Var[X j; P] ≤ η ^ 2 / 8`, then the maximal exceedance probability at `η`
is at most twice the terminal exceedance probability at `η / 2`. -/
theorem measureReal_exists_le_abs_sum_ge_le_two_mul_of_variance {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) {m : ℕ} (hL2 : ∀ j < m, MemLp (X j) 2 P)
    (hmean : ∀ j < m, ∫ ω, X j ω ∂P = 0) {η : ℝ} (hη : 0 < η)
    (hvar : ∑ j ∈ Finset.range m, Var[X j; P] ≤ η ^ 2 / 8) :
    P.real {ω | ∃ k ≤ m, η ≤ |∑ j ∈ Finset.range k, X j ω|} ≤
      2 * P.real {ω | η / 2 ≤ |∑ j ∈ Finset.range m, X j ω|} := by
  have h := measure_exists_le_abs_sum_ge_le_two_mul_of_variance hindep hL2 hmean hη hvar
  have hfin : 2 * P {ω | η / 2 ≤ |∑ j ∈ Finset.range m, X j ω|} ≠ ⊤ :=
    ENNReal.mul_ne_top ENNReal.ofNat_ne_top (measure_ne_top P _)
  simpa only [ENNReal.toReal_mul, ENNReal.toReal_ofNat, measureReal_def] using
    ENNReal.toReal_mono hfin h

end VarianceMaximal

section Deterministic

variable {Ω E : Type*} [SeminormedAddCommGroup E]

/-- Scaled maximum innovation norm `(√n)⁻¹ * sup_{k < n} ‖X k ω‖` over the first `n` indices. -/
noncomputable def maxNormDivSqrt (X : ℕ → Ω → E) (n : ℕ) (ω : Ω) : ℝ :=
  (√(n : ℝ))⁻¹ * (((Finset.range n).sup fun k ↦ ‖X k ω‖₊ : ℝ≥0) : ℝ)

/-- Definitional expansion of `ProbabilityTheory.maxNormDivSqrt`. -/
theorem maxNormDivSqrt_def (X : ℕ → Ω → E) (n : ℕ) (ω : Ω) :
    maxNormDivSqrt X n ω = (√(n : ℝ))⁻¹ * (((Finset.range n).sup fun k ↦ ‖X k ω‖₊ : ℝ≥0) : ℝ) := by
  rfl

/-- At `n = 0`, `ProbabilityTheory.maxNormDivSqrt X 0 ω` vanishes. -/
@[simp, grind =]
theorem maxNormDivSqrt_zero (X : ℕ → Ω → E) (ω : Ω) : maxNormDivSqrt X 0 ω = 0 := by
  simp [maxNormDivSqrt]

/-- For the zero process `0 : ℕ → Ω → E`, `ProbabilityTheory.maxNormDivSqrt 0 n ω` vanishes. -/
@[simp, grind =]
theorem maxNormDivSqrt_zero_fun (n : ℕ) (ω : Ω) : maxNormDivSqrt (0 : ℕ → Ω → E) n ω = 0 := by
  simp [maxNormDivSqrt]

/-- `ProbabilityTheory.maxNormDivSqrt` is everywhere nonnegative. -/
theorem maxNormDivSqrt_nonneg (X : ℕ → Ω → E) (n : ℕ) (ω : Ω) : 0 ≤ maxNormDivSqrt X n ω :=
  mul_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _)) (NNReal.coe_nonneg _)

/-- Every scaled coordinate norm `‖X k ω‖ / √n` (`k < n`) is at most `maxNormDivSqrt X n ω`. -/
theorem norm_div_sqrt_le_maxNormDivSqrt (X : ℕ → Ω → E) {k n : ℕ} (hk : k < n) (ω : Ω) :
    ‖X k ω‖ / √(n : ℝ) ≤ maxNormDivSqrt X n ω := by
  rw [maxNormDivSqrt_def, div_eq_inv_mul, ← coe_nnNorm]
  gcongr
  exact Finset.le_sup (f := fun j ↦ ‖X j ω‖₊) (Finset.mem_range.mpr hk)

/-- For `0 ≤ c`, `maxNormDivSqrt X n ω ≤ c` holds iff `‖X k ω‖ ≤ c * √n` for all `k < n`. -/
theorem maxNormDivSqrt_le_iff (X : ℕ → Ω → E) (n : ℕ) (ω : Ω) {c : ℝ} (hc : 0 ≤ c) :
    maxNormDivSqrt X n ω ≤ c ↔ ∀ k < n, ‖X k ω‖ ≤ c * √(n : ℝ) := by
  rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
  · simp [hc]
  · have hsqrt : 0 < √(n : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    rw [maxNormDivSqrt_def, inv_mul_le_iff₀ hsqrt, mul_comm]
    let C : ℝ≥0 := ⟨c * √(n : ℝ), mul_nonneg hc hsqrt.le⟩
    change (((Finset.range n).sup fun k ↦ ‖X k ω‖₊ : ℝ≥0) : ℝ) ≤ (C : ℝ) ↔ _
    rw [NNReal.coe_le_coe, Finset.sup_le_iff]
    exact ⟨fun h k hk ↦ NNReal.coe_le_coe.mpr (h k (Finset.mem_range.mpr hk)),
      fun h k hk ↦ NNReal.coe_le_coe.mp (h k (Finset.mem_range.mp hk))⟩

/-- For `0 < c`, `c ≤ maxNormDivSqrt X n ω` holds iff `∃ k < n, c * √n ≤ ‖X k ω‖`. -/
theorem le_maxNormDivSqrt_iff (X : ℕ → Ω → E) (n : ℕ) (ω : Ω) {c : ℝ} (hc : 0 < c) :
    c ≤ maxNormDivSqrt X n ω ↔ ∃ k < n, c * √(n : ℝ) ≤ ‖X k ω‖ := by
  rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
  · simp [hc.not_ge]
  · have hsqrt : 0 < √(n : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hne : (Finset.range n).Nonempty := Finset.nonempty_range_iff.mpr hn.ne'
    rw [maxNormDivSqrt_def, le_inv_mul_iff₀ hsqrt, mul_comm,
      ← Finset.sup'_eq_sup hne (fun k ↦ ‖X k ω‖₊)]
    let C : ℝ≥0 := ⟨c * √(n : ℝ), mul_nonneg hc.le hsqrt.le⟩
    change (C : ℝ) ≤ (((Finset.range n).sup' hne fun k ↦ ‖X k ω‖₊ : ℝ≥0) : ℝ) ↔ _
    rw [NNReal.coe_le_coe, Finset.le_sup'_iff]
    exact ⟨fun ⟨k, hk, hle⟩ ↦ ⟨k, Finset.mem_range.mp hk, NNReal.coe_le_coe.mpr hle⟩,
      fun ⟨k, hk, hle⟩ ↦ ⟨k, Finset.mem_range.mpr hk, NNReal.coe_le_coe.mp hle⟩⟩

end Deterministic

section Negligibility

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [SeminormedAddCommGroup E] [MeasurableSpace E] [OpensMeasurableSpace E]

/-- **Tail probability negligibility of maximum innovations.**
For identically distributed random elements `X : ℕ → Ω → E` (`IdentDistrib (X k) (X 0) P P`)
into an opens-measurable seminormed additive commutative group with `MemLp (X 0) 2 P` and
`0 < ε`, `P {ω | ∃ k < n, ε * √n ≤ ‖X k ω‖} → 0` as `n → ∞`. No independence is required. -/
theorem tendsto_measure_exists_lt_norm_ge_mul_sqrt {X : ℕ → Ω → E}
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hL2 : MemLp (X 0) 2 P)
    {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ k < n, ε * √(n : ℝ) ≤ ‖X k ω‖}) atTop (𝓝 0) := by
  have hnorm_ae : AEMeasurable (fun ω ↦ ‖X 0 ω‖) P :=
    continuous_norm.measurable.comp_aemeasurable (hident 0).aemeasurable_fst
  have hnorm_eLp : eLpNorm (fun ω ↦ ‖X 0 ω‖) 2 P = eLpNorm (X 0) 2 P := by
    rw [eLpNorm_eq_lintegral_rpow_eNorm_toReal two_ne_zero ENNReal.ofNat_ne_top
        hnorm_ae.aestronglyMeasurable,
      eLpNorm_eq_lintegral_rpow_eNorm_toReal two_ne_zero ENNReal.ofNat_ne_top
        hL2.aestronglyMeasurable]
    simp_rw [eNorm_norm]
  have hnorm_L2 : MemLp (fun ω ↦ ‖X 0 ω‖) 2 P := by
    rw [MemLp]; exact hnorm_eLp.trans_lt hL2.eLpNorm_lt_top
  have hsq_int : Integrable (fun ω ↦ ‖X 0 ω‖ ^ 2) P := hnorm_L2.integrable_sq
  let A (n : ℕ) : Set Ω := {ω | ε * √(n : ℝ) ≤ ‖X 0 ω‖}
  have hA_null (n : ℕ) : NullMeasurableSet (A n) P :=
    nullMeasurableSet_le aemeasurable_const hnorm_ae
  let ψ (n : ℕ) : Ω → ℝ := (A n).indicator (fun ω ↦ ‖X 0 ω‖ ^ 2)
  have hψ_tendsto : Tendsto (fun n : ℕ ↦ ∫ ω, ψ n ω ∂P) atTop (𝓝 0) := by
    have hdom := tendsto_integral_of_dominated_convergence (F := ψ) (f := 0)
      (fun ω ↦ ‖X 0 ω‖ ^ 2)
      (fun n ↦ hsq_int.aestronglyMeasurable.indicator₀ (hA_null n)) hsq_int
      (fun n ↦ Eventually.of_forall fun ω ↦
        (norm_indicator_le_norm_self (fun x ↦ ‖X 0 x‖ ^ 2) ω).trans_eq
          (Real.norm_of_nonneg (sq_nonneg _)))
      (Eventually.of_forall fun ω ↦ by
        refine tendsto_const_nhds.congr' ?_
        obtain ⟨N, hN⟩ := exists_nat_gt ((‖X 0 ω‖ / ε) ^ 2)
        filter_upwards [Filter.Ici_mem_atTop N] with n hn
        have hdiv_lt : ‖X 0 ω‖ / ε < √(n : ℝ) := by
          rw [← Real.sqrt_sq (div_nonneg (norm_nonneg _) hε.le)]
          exact Real.sqrt_lt_sqrt (sq_nonneg _) (hN.trans_le (Nat.cast_le.mpr hn))
        have hlt : ‖X 0 ω‖ < ε * √(n : ℝ) := by
          simpa only [mul_comm] using (div_lt_iff₀ hε).mp hdiv_lt
        have hnot : ω ∉ A n := not_le.mpr hlt
        exact (indicator_of_notMem hnot _).symm)
    simpa only [Pi.zero_apply, integral_zero] using hdom
  let U (n : ℕ) : Set Ω := {ω | ∃ k < n, ε * √(n : ℝ) ≤ ‖X k ω‖}
  have hbound (n : ℕ) : P.real (U n) ≤ (ε ^ 2)⁻¹ * ∫ ω, ψ n ω ∂P := by
    have hunion : U n = ⋃ k ∈ Finset.range n, {ω | ε * √(n : ℝ) ≤ ‖X k ω‖} := by
      ext ω; simp [U]
    have hmeas_eq (k : ℕ) : P {ω | ε * √(n : ℝ) ≤ ‖X k ω‖} = P (A n) :=
      ((hident k).comp continuous_norm.measurable).measure_mem_eq measurableSet_Ici
    have henn : P (U n) ≤ (n : ℝ≥0∞) * P (A n) := by
      rw [hunion]; refine (measure_biUnion_finset_le (Finset.range n) _).trans ?_; simp [hmeas_eq]
    have hreal_union : P.real (U n) ≤ (n : ℝ) * P.real (A n) := by
      have hfin : (n : ℝ≥0∞) * P (A n) ≠ ⊤ :=
        ENNReal.mul_ne_top (ENNReal.natCast_ne_top n) (measure_ne_top P _)
      simpa only [ENNReal.toReal_mul, ENNReal.toReal_natCast, measureReal_def] using
        ENNReal.toReal_mono hfin henn
    refine hreal_union.trans ((le_inv_mul_iff₀ (sq_pos_of_pos hε)).mpr ?_)
    have hind_eq : ∫ ω, (A n).indicator (fun _ ↦ ε ^ 2 * (n : ℝ)) ω ∂P =
        ε ^ 2 * ((n : ℝ) * P.real (A n)) := by
      rw [integral_indicator₀ (hA_null n), setIntegral_const, smul_eq_mul]; ring
    rw [← hind_eq]
    refine integral_mono ((integrable_const _).indicator₀ (hA_null n))
      (hsq_int.indicator₀ (hA_null n)) fun ω ↦ indicator_le_indicator' fun hω ↦ ?_
    have hsq : (ε * √(n : ℝ)) ^ 2 ≤ ‖X 0 ω‖ ^ 2 :=
      pow_le_pow_left₀ (mul_nonneg hε.le (Real.sqrt_nonneg _)) hω 2
    rwa [mul_pow, Real.sq_sqrt (Nat.cast_nonneg n)] at hsq
  have hreal_tendsto : Tendsto (fun n : ℕ ↦ P.real (U n)) atTop (𝓝 0) := by
    have hmul := hψ_tendsto.const_mul (ε ^ 2)⁻¹
    rw [mul_zero] at hmul
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmul
      (fun _ ↦ measureReal_nonneg) hbound
  exact (ENNReal.tendsto_toReal_zero_iff fun _ ↦ measure_ne_top P _).mp hreal_tendsto

/-- **Asymptotic negligibility in probability of scaled maximum innovations.**
For identically distributed `X : ℕ → Ω → E` (`IdentDistrib (X k) (X 0) P P`) with
`MemLp (X 0) 2 P`, `maxNormDivSqrt X` converges to `0` in probability as `n → ∞`. -/
theorem tendstoInMeasure_maxNormDivSqrt {X : ℕ → Ω → E}
    (hident : ∀ k, IdentDistrib (X k) (X 0) P P) (hL2 : MemLp (X 0) 2 P) :
    MeasureTheory.TendstoInMeasure P (maxNormDivSqrt X) atTop 0 := by
  rw [MeasureTheory.tendstoInMeasure_iff_norm]; intro ε hε
  have hset (n : ℕ) :
      {ω | ε ≤ ‖maxNormDivSqrt X n ω - (0 : Ω → ℝ) ω‖} =
        {ω | ∃ k < n, ε * √(n : ℝ) ≤ ‖X k ω‖} := by
    ext ω
    simp only [Pi.zero_apply, sub_zero, Real.norm_eq_abs,
      abs_of_nonneg (maxNormDivSqrt_nonneg X n ω), mem_ofPred_eq]
    exact le_maxNormDivSqrt_iff X n ω hε
  simp_rw [hset]; exact tendsto_measure_exists_lt_norm_ge_mul_sqrt hident hL2 hε

end Negligibility

section Witnesses

/-- **Non-vacuity witness on the nontrivial sequence space `ℕ → ℝ`.**
The standard Gaussian product law `Measure.infinitePi (fun _ : ℕ ↦ gaussianReal 0 1)` and
coordinate maps `X k ω = ω k` form a non-degenerate (`Var[X k; P] = 1`) centered `L²` i.i.d.
process satisfying both Chebyshev–Ottaviani and `TendstoInMeasure P (maxNormDivSqrt X) atTop 0`. -/
theorem exists_iid_unit_variance_ottaviani_and_tendstoInMeasure :
    ∃ (P : Measure (ℕ → ℝ)) (_ : IsProbabilityMeasure P) (X : ℕ → (ℕ → ℝ) → ℝ),
      iIndepFun X P ∧ (∀ k, IdentDistrib (X k) (X 0) P P) ∧ (∀ k, MemLp (X k) 2 P) ∧
      (∀ k, ∫ ω, X k ω ∂P = 0) ∧ (∀ k, Var[X k; P] = 1) ∧
      (∀ m : ℕ, 1 ≤ m →
        P {ω | ∃ k ≤ m, 2 * √(2 * (m : ℝ)) ≤ |∑ j ∈ Finset.range k, X j ω|} ≤
          2 * P {ω | √(2 * (m : ℝ)) ≤ |∑ j ∈ Finset.range m, X j ω|}) ∧
      MeasureTheory.TendstoInMeasure P (maxNormDivSqrt X) atTop 0 := by
  let μ : Measure ℝ := gaussianReal 0 1
  let P : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ μ
  let X (k : ℕ) (ω : ℕ → ℝ) : ℝ := ω k
  have hmp (k : ℕ) : MeasurePreserving (X k) P μ :=
    measurePreserving_eval_infinitePi (fun _ : ℕ ↦ μ) k
  have hindep : iIndepFun X P := TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ μ
  have hident (k : ℕ) : IdentDistrib (X k) (X 0) P P := μ.identDistrib_eval_infinitePi k 0
  have hL2 (k : ℕ) : MemLp (X k) 2 P :=
    (memLp_id_gaussianReal (μ := 0) (v := 1) 2).comp_measurePreserving (hmp k)
  have hmean (k : ℕ) : ∫ ω, X k ω ∂P = 0 := by
    have hmap : ∫ x, x ∂P.map (X k) = ∫ ω, X k ω ∂P :=
      integral_map (measurable_pi_apply k).aemeasurable measurable_id'.aestronglyMeasurable
    rw [← hmap, (hmp k).map_eq]; exact integral_id_gaussianReal
  have hvar (k : ℕ) : Var[X k; P] = 1 := by
    have h := (hmp k).variance_fun_comp (f := id) measurable_id'.aemeasurable
    simpa only [id_eq, μ, variance_id_gaussianReal, NNReal.coe_one] using h
  refine ⟨P, inferInstance, X, hindep, hident, hL2, hmean, hvar, ?_,
    tendstoInMeasure_maxNormDivSqrt hident (hL2 0)⟩
  intro m hm
  have hm_pos : 0 < (m : ℝ) := Nat.cast_pos.mpr hm
  let η : ℝ := 2 * √(2 * (m : ℝ))
  have hsum_var : ∑ j ∈ Finset.range m, Var[X j; P] ≤ η ^ 2 / 8 := by
    have hsq : η ^ 2 / 8 = (m : ℝ) := by
      dsimp only [η]; rw [mul_pow, Real.sq_sqrt (by positivity)]; ring
    simp [hvar, hsq]
  have hbound := measure_exists_le_abs_sum_ge_le_two_mul_of_variance hindep
    (fun j _ ↦ hL2 j) (fun j _ ↦ hmean j) (by positivity : 0 < η) hsum_var
  have hhalf : η / 2 = √(2 * (m : ℝ)) := by dsimp only [η]; ring
  simpa only [η, hhalf] using hbound

end Witnesses

end ProbabilityTheory
