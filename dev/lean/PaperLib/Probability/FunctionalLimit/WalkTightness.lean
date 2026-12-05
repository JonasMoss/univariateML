module

public import PaperLib.Probability.FunctionalLimit.BrokenLine
public import PaperLib.Probability.FunctionalLimit.Modulus

import PaperLib.Probability.FunctionalLimit.MaximalInequality
import Mathlib.Probability.CentralLimitTheorem
import TauCeti.Probability.Independence.InfinitePi

/-!
# Tightness of Normalized Broken-Line Random-Walk Laws

For an independent and identically distributed sequence `X : ℕ → Ω → ℝ` of centered `L²(P)` real
random variables on a probability space `(Ω, P)`, this module proves that the pushforward laws
`P.map (donskerWalk n X)` of the normalized polygonal Donsker walks form a tight family of Borel
probability measures on `C(unitInterval, ℝ)`:

1. **Uniform modulus-of-continuity tail control**: combining Billingsley's grid-chaining inclusion
   on `unitInterval`, piecewise-affine excursion bounds for `brokenLine`, block-increment
   stationarity, the Chebyshev–Ottaviani variance maximal inequality, the one-dimensional central
   limit theorem with Slutsky rescaling, closed-set Portmanteau upper bounds, fourth-moment Gaussian
   Markov bounds, and continuity from above on finite prefixes yields uniform modulus control over
   all `n : ℕ`.
2. **Path-space tightness**: combining Dirac time-`0` marginals (`donskerWalk n X ω 0 = 0`) with the
   single-basepoint Arzelà–Ascoli tightness criterion on `C(unitInterval, ℝ)` yields tightness of
   `{P.map (donskerWalk n X) : n ∈ ℕ}`, together with positive and negative witnesses on `ℕ → ℝ`.

## Main declarations

* `ProbabilityTheory.forall_modulusOfContinuity_donskerWalk_le`: uniform modulus-of-continuity tail
  bound for `P.map (donskerWalk n X)` over all `n : ℕ`.
* `ProbabilityTheory.isTightMeasureSet_range_map_donskerWalk`: tightness of
  `Set.range fun n : ℕ ↦ P.map (donskerWalk n X)` on `C(unitInterval, ℝ)`.
* `ProbabilityTheory.isTightMeasureSet_donskerWalk_probabilityMeasure`: `ProbabilityMeasure`
  coercion form of `ProbabilityTheory.isTightMeasureSet_range_map_donskerWalk`.
* `ProbabilityTheory.exists_iid_gaussian_isTightMeasureSet_donskerWalk`: non-vacuity witness on the
  nontrivial sequence space `ℕ → ℝ` with unit-variance Gaussian innovations.
* `ProbabilityTheory.exists_iid_memLp_two_not_isTightMeasureSet_donskerWalk`: sharpness witness on
  `ℕ → ℝ` showing failure of tightness when `P[X 0] = 0` is omitted.
-/

public section

open Filter MeasureTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

section Helpers

private lemma integrable_pow_four_gaussianReal :
    Integrable (fun z : ℝ ↦ z ^ 4) (gaussianReal 0 1) := by
  have hmem : MemLp (id : ℝ → ℝ) (4 : ℕ) (gaussianReal 0 1) := by
    simpa using memLp_id_gaussianReal (μ := 0) (v := 1) 4
  have hnorm : (fun z : ℝ ↦ ‖z‖ ^ 4) = fun z : ℝ ↦ z ^ 4 := by
    ext z; rw [Real.norm_eq_abs]
    calc |z| ^ 4 = (|z| ^ 2) ^ 2 := by ring
      _ = z ^ 4 := by rw [sq_abs]; ring
  simpa only [id_eq, hnorm] using hmem.integrable_norm_pow'

private lemma measureReal_map_mul_abs_ge_le {w α : ℝ} (hw : 0 ≤ w) (hα : 0 < α) :
    ((gaussianReal 0 1).map (fun z : ℝ ↦ √w * z)).real {x : ℝ | α ≤ |x|} ≤
      (∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * w ^ 2 / α ^ 4 := by
  have hF_meas : MeasurableSet {x : ℝ | α ≤ |x|} :=
    (isClosed_le continuous_const continuous_abs).measurableSet
  rw [Measure.real, Measure.map_apply (measurable_const_mul _) hF_meas, ← Measure.real]
  have hsub : (fun z : ℝ ↦ √w * z) ⁻¹' {x : ℝ | α ≤ |x|} ⊆
      {z : ℝ | α ^ 4 ≤ w ^ 2 * z ^ 4} := fun z (hz : α ≤ |√w * z|) ↦
    (pow_le_pow_left₀ hα.le hz 4).trans_eq <| by
      calc |√w * z| ^ 4 = (|√w * z| ^ 2) ^ 2 := by ring
        _ = ((√w * z) ^ 2) ^ 2 := by rw [sq_abs]
        _ = w ^ 2 * z ^ 4 := by rw [mul_pow, Real.sq_sqrt hw]; ring
  have hmarkov := mul_meas_ge_le_integral_of_nonneg (μ := gaussianReal 0 1)
    (f := fun z : ℝ ↦ w ^ 2 * z ^ 4) (.of_forall fun z ↦ by positivity)
    (integrable_pow_four_gaussianReal.const_mul (w ^ 2)) (α ^ 4)
  rw [integral_const_mul, mul_comm (w ^ 2)] at hmarkov
  exact (measureReal_mono hsub (measure_ne_top _ _)).trans
    ((le_div_iff₀' (pow_pos hα 4)).mpr hmarkov)

private lemma sum_fin_ite_lt_eq_sum_range {L k : ℕ} (hk : k ≤ L) (f : ℕ → ℝ) :
    (∑ i : Fin L, if i.1 < k then f i.1 else 0) = ∑ j ∈ Finset.range k, f j := by
  rw [← Finset.sum_filter]
  refine Finset.sum_nbij Fin.val (fun _ hi ↦ Finset.mem_range.mpr (Finset.mem_filter.mp hi).2)
    (fun _ _ _ _ h ↦ Fin.ext h) (fun j hj ↦ ?_) (fun _ _ ↦ rfl)
  have hjk : j < k := Finset.mem_range.mp hj
  exact ⟨⟨j, hjk.trans_le hk⟩, Finset.mem_filter.mpr ⟨Finset.mem_univ _, hjk⟩, rfl⟩

private lemma measure_exists_le_abs_sum_Ico_eq_range {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (a L : ℕ) (c α : ℝ) :
    P {ω | ∃ k ≤ L, α ≤ |∑ i ∈ Finset.Ico a (a + k), c * X i ω|} =
      P {ω | ∃ k ≤ L, α ≤ |∑ i ∈ Finset.range k, c * X i ω|} := by
  let U : Ω → Fin L → ℝ := fun ω i ↦ X (a + i.1) ω
  let V : Ω → Fin L → ℝ := fun ω i ↦ X i.1 ω
  have hX_ae (k : ℕ) : AEMeasurable (X k) P := (hident k).aemeasurable_fst
  have hU_ae : AEMeasurable U P := aemeasurable_pi_iff.mpr fun i ↦ hX_ae (a + i.1)
  have hV_ae : AEMeasurable V P := aemeasurable_pi_iff.mpr fun i ↦ hX_ae i.1
  have hU_indep : iIndepFun (fun i : Fin L ↦ X (a + i.1)) P :=
    hindep.precomp (g := fun i : Fin L ↦ a + i.1) fun _ _ hij ↦ Fin.ext (Nat.add_left_cancel hij)
  have hV_indep : iIndepFun (fun i : Fin L ↦ X i.1) P :=
    hindep.precomp (g := Fin.val) Fin.val_injective
  have hmap_eq : P.map U = P.map V := by
    dsimp only [U, V]
    rw [hU_indep.map_fun_eq_pi_map (fun i : Fin L ↦ hX_ae (a + i.1)),
      hV_indep.map_fun_eq_pi_map (fun i : Fin L ↦ hX_ae i.1)]
    congr 1; ext i : 1
    exact (hident (a + i.1)).map_eq.trans (hident i.1).map_eq.symm
  let B : Set (Fin L → ℝ) := ⋃ k : Fin (L + 1),
    {y : Fin L → ℝ | α ≤ |∑ i : Fin L, if i.1 < k.1 then c * y i else 0|}
  have hB_meas : MeasurableSet B := by
    refine MeasurableSet.iUnion fun k ↦ measurableSet_le measurable_const ?_
    refine continuous_abs.measurable.comp (Finset.measurable_sum _ fun i _ ↦ ?_)
    by_cases hik : i.1 < k.1
    · simp only [hik, ↓reduceIte]; exact (measurable_const_mul c).comp (measurable_pi_apply i)
    · simp only [hik, ↓reduceIte]; exact measurable_const
  have hpre_U : U ⁻¹' B = {ω | ∃ k ≤ L, α ≤ |∑ i ∈ Finset.Ico a (a + k), c * X i ω|} := by
    ext ω; simp only [B, mem_preimage, mem_iUnion, mem_ofPred_eq, Fin.exists_iff, Nat.lt_succ_iff]
    refine ⟨fun ⟨k, hk, hle⟩ ↦ ⟨k, hk, ?_⟩, fun ⟨k, hk, hle⟩ ↦ ⟨k, hk, ?_⟩⟩
    · rw [Finset.sum_Ico_eq_sum_range, Nat.add_sub_cancel_left]
      rwa [sum_fin_ite_lt_eq_sum_range hk (fun j ↦ c * X (a + j) ω)] at hle
    · rw [sum_fin_ite_lt_eq_sum_range hk (fun j ↦ c * X (a + j) ω)]
      rwa [Finset.sum_Ico_eq_sum_range, Nat.add_sub_cancel_left] at hle
  have hpre_V : V ⁻¹' B = {ω | ∃ k ≤ L, α ≤ |∑ i ∈ Finset.range k, c * X i ω|} := by
    ext ω; simp only [B, mem_preimage, mem_iUnion, mem_ofPred_eq, Fin.exists_iff, Nat.lt_succ_iff]
    refine ⟨fun ⟨k, hk, hle⟩ ↦ ⟨k, hk, ?_⟩, fun ⟨k, hk, hle⟩ ↦ ⟨k, hk, ?_⟩⟩
    · rwa [sum_fin_ite_lt_eq_sum_range hk (fun j ↦ c * X j ω)] at hle
    · rwa [sum_fin_ite_lt_eq_sum_range hk (fun j ↦ c * X j ω)]
  rw [← hpre_U, ← hpre_V, ← Measure.map_apply_of_aemeasurable hU_ae hB_meas, hmap_eq,
    Measure.map_apply_of_aemeasurable hV_ae hB_meas]

private noncomputable def gridBlockLen (m : ℕ) (j : Fin m) (n : ℕ) : ℕ :=
  min n (⌊((j : ℝ) + 1) * n / m⌋₊ + 1) - ⌊(j : ℝ) * n / m⌋₊

private lemma measure_modulusOfContinuity_donskerWalk_le_sum {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    {m n : ℕ} (hm : 1 ≤ m) (hmn : m ≤ n) {δ : ℝ} (hδ₀ : 0 ≤ δ) (hδ : δ ≤ 1 / (m : ℝ))
    (η : ℝ) :
    (P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤
      ∑ j : Fin m, P {ω | ∃ k ≤ gridBlockLen m j n,
        η / 6 ≤ |∑ i ∈ Finset.range k, (√(n : ℝ))⁻¹ * X i ω|} := by
  have hW_ae : AEMeasurable (donskerWalk n X) P :=
    aemeasurable_donskerWalk fun k ↦ (hident k).aemeasurable_fst
  have hmod_meas : MeasurableSet {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} :=
    measurableSet_le measurable_const (ContinuousMap.measurable_modulusOfContinuity δ)
  rw [Measure.map_apply_of_aemeasurable hW_ae hmod_meas]
  have hsub : donskerWalk n X ⁻¹' {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ⊆
      ⋃ j : Fin m, {ω | ∃ k ≤ gridBlockLen m j n,
        η / 6 ≤ |∑ i ∈ Finset.Ico ⌊(j : ℝ) * n / m⌋₊ (⌊(j : ℝ) * n / m⌋₊ + k),
          (√(n : ℝ))⁻¹ * X i ω|} := fun ω hω ↦ by
    rcases Set.mem_iUnion.mp (ContinuousMap.setOf_modulusOfContinuity_ge_subset_iUnion_unitInterval
      hm hδ₀ hδ η hω) with ⟨j, t, ⟨ht₁, ht₂⟩, hdist⟩
    have hmem : (j : ℝ) / m ∈ Set.Icc (0 : ℝ) 1 :=
      unitInterval.div_mem (Nat.cast_nonneg j) (Nat.cast_nonneg m) (Nat.cast_le.mpr j.isLt.le)
    have hwalk_eq : donskerWalk n X ω = brokenLine n (fun i ↦ (√(n : ℝ))⁻¹ * X i ω) := by
      rw [donskerWalk_def, ← brokenLine_smul]; rfl
    rw [hwalk_eq] at hdist
    obtain ⟨k, hk_le, hk_dist⟩ := exists_le_sub_dist_brokenLine_le_two_mul_norm_sum_Ico hm hmn
      j.isLt (fun i ↦ (√(n : ℝ))⁻¹ * X i ω) hmem ht₁ ht₂
    rw [Real.norm_eq_abs] at hk_dist
    exact Set.mem_iUnion.mpr ⟨j, k, hk_le, by linarith [hdist.trans hk_dist]⟩
  refine (measure_mono hsub).trans ((measure_iUnion_fintype_le P _).trans_eq ?_)
  exact Finset.sum_congr rfl fun j _ ↦
    measure_exists_le_abs_sum_Ico_eq_range hindep hident _ _ _ _

private lemma gridBlockLen_bounds {m : ℕ} (hm : 1 ≤ m) (j : Fin m) (n : ℕ) :
    (n : ℝ) / (m : ℝ) ≤ (gridBlockLen m j n : ℝ) ∧
      (gridBlockLen m j n : ℝ) ≤ (n : ℝ) / (m : ℝ) + 2 := by
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  let a : ℕ := ⌊(j : ℝ) * n / m⌋₊
  let b : ℕ := min n (⌊((j : ℝ) + 1) * n / m⌋₊ + 1)
  have ha_hi : (a : ℝ) ≤ (j : ℝ) * n / m := Nat.floor_le (by positivity)
  have ha_lo : (j : ℝ) * n / m - 1 ≤ (a : ℝ) := by
    linarith [Nat.lt_floor_add_one ((j : ℝ) * n / m)]
  have hj1_le_n : ((j : ℝ) + 1) * n / m ≤ (n : ℝ) := by
    have hj1 : (j : ℝ) + 1 ≤ (m : ℝ) := by exact_mod_cast Nat.succ_le_of_lt j.isLt
    exact (by gcongr : ((j : ℝ) + 1) * n / m ≤ (m : ℝ) * n / m).trans_eq
      (mul_div_cancel_left₀ (n : ℝ) hm_pos.ne')
  have hb_lo : ((j : ℝ) + 1) * n / m ≤ (b : ℝ) := by
    change ((j : ℝ) + 1) * n / m ≤ ((min n (⌊((j : ℝ) + 1) * n / m⌋₊ + 1) : ℕ) : ℝ)
    rw [Nat.cast_min]
    refine le_min hj1_le_n ?_
    push_cast
    exact (Nat.lt_floor_add_one (((j : ℝ) + 1) * n / m)).le
  have hb_hi : (b : ℝ) ≤ ((j : ℝ) + 1) * n / m + 1 := by
    have hmin : b ≤ ⌊((j : ℝ) + 1) * n / m⌋₊ + 1 := Nat.min_le_right _ _
    have hcast : (b : ℝ) ≤ (⌊((j : ℝ) + 1) * n / m⌋₊ : ℝ) + 1 := by exact_mod_cast hmin
    linarith [Nat.floor_le (by positivity : 0 ≤ ((j : ℝ) + 1) * n / m)]
  have hab : a ≤ b := Nat.cast_le.mp <|
    ha_hi.trans ((by gcongr; linarith : (j : ℝ) * n / m ≤ ((j : ℝ) + 1) * n / m).trans hb_lo)
  rw [show (gridBlockLen m j n : ℝ) = (b : ℝ) - (a : ℝ) from Nat.cast_sub hab]
  have hdiff : ((j : ℝ) + 1) * n / m - (j : ℝ) * n / m = (n : ℝ) / (m : ℝ) := by ring
  exact ⟨by linarith, by linarith⟩

private lemma tendsto_gridBlockLen_atTop_and_div {m : ℕ} (hm : 1 ≤ m) (j : Fin m) :
    Tendsto (gridBlockLen m j) atTop atTop ∧
      Tendsto (fun n : ℕ ↦ (gridBlockLen m j n : ℝ) / (n : ℝ)) atTop (𝓝 (1 / (m : ℝ))) := by
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  refine ⟨Filter.tendsto_atTop.mpr fun K ↦ ?_, ?_⟩
  · filter_upwards [Filter.Ici_mem_atTop (K * m)] with n hn
    have hn_le : (K : ℝ) ≤ (n : ℝ) / (m : ℝ) := (le_div_iff₀ hm_pos).mpr (by exact_mod_cast hn)
    exact Nat.cast_le.mp (hn_le.trans (gridBlockLen_bounds hm j n).1)
  · have h2_zero : Tendsto (fun n : ℕ ↦ (2 : ℝ) / (n : ℝ)) atTop (𝓝 0) := by
      simpa only [Function.comp_def, mul_zero, div_eq_mul_inv] using
        (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul (2 : ℝ)
    have hupper : Tendsto (fun n : ℕ ↦ 1 / (m : ℝ) + 2 / (n : ℝ)) atTop (𝓝 (1 / (m : ℝ))) := by
      simpa only [add_zero] using tendsto_const_nhds.add h2_zero
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hupper ?_ ?_
    · filter_upwards [Filter.Ici_mem_atTop 1] with n hn
      have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
      calc 1 / (m : ℝ) = ((n : ℝ) / (m : ℝ)) / (n : ℝ) := by field_simp
        _ ≤ (gridBlockLen m j n : ℝ) / (n : ℝ) :=
            div_le_div_of_nonneg_right (gridBlockLen_bounds hm j n).1 hn_pos.le
    · filter_upwards [Filter.Ici_mem_atTop 1] with n hn
      have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr hn
      calc (gridBlockLen m j n : ℝ) / (n : ℝ)
          ≤ ((n : ℝ) / (m : ℝ) + 2) / (n : ℝ) :=
            div_le_div_of_nonneg_right (gridBlockLen_bounds hm j n).2 hn_pos.le
        _ = 1 / (m : ℝ) + 2 / (n : ℝ) := by field_simp

private lemma tendstoInMeasure_const_of_tendsto {Ω : Type*} [MeasurableSpace Ω] (P : Measure Ω)
    {u : ℕ → ℝ} {c : ℝ} (hu : Tendsto u atTop (𝓝 c)) :
    TendstoInMeasure P (fun n _ ↦ u n) atTop (fun _ ↦ c) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [Metric.tendsto_nhds.mp hu ε hε] with n hn
  rw [dist_eq_norm] at hn
  have hemp : {ω : Ω | ε ≤ ‖u n - c‖} = ∅ := by
    ext ω; simp only [mem_ofPred_eq, mem_empty_iff_false, iff_false, not_le]; exact hn
  change (0 : ℝ≥0∞) = P {ω : Ω | ε ≤ ‖u n - c‖}
  rw [hemp, measure_empty]

private lemma tendstoInDistribution_inv_sqrt_mul_sum_gridBlockLen {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) {m : ℕ} (hm : 1 ≤ m) (j : Fin m) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ (√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω)
      atTop (fun z : ℝ ↦ √(Var[X 0; P] / (m : ℝ)) * z)
      (fun _ ↦ P) (gaussianReal 0 1) := by
  let v : ℝ := Var[X 0; P]
  have hv : 0 ≤ v := variance_nonneg (X 0) P
  have hY_law : HasLaw (fun z : ℝ ↦ √v * z) (gaussianReal 0 v.toNNReal) (gaussianReal 0 1) :=
    { aemeasurable := (measurable_const_mul _).aemeasurable
      map_eq := by
        rw [gaussianReal_map_const_mul]; congr 1
        · simp
        · ext; simp [Real.sq_sqrt hv, Real.coe_toNNReal v hv] }
  have hclt : TendstoInDistribution
      (fun (k : ℕ) ω ↦ (√(k : ℝ))⁻¹ * ∑ i ∈ Finset.range k, X i ω)
      atTop (fun z : ℝ ↦ √v * z) (fun _ ↦ P) (gaussianReal 0 1) :=
    (tendstoInDistribution_inv_sqrt_mul_sum_sub hY_law hL2 hindep hident).congr
      (fun _ ↦ .of_forall fun _ ↦ by simp [hmean]) EventuallyEq.rfl
  obtain ⟨hL_top, hL_div⟩ := tendsto_gridBlockLen_atTop_and_div hm j
  let L : ℕ → ℕ := gridBlockLen m j
  have hclt_L : TendstoInDistribution
      (fun (n : ℕ) ω ↦ (√(L n : ℝ))⁻¹ * ∑ i ∈ Finset.range (L n), X i ω)
      atTop (fun z : ℝ ↦ √v * z) (fun _ ↦ P) (gaussianReal 0 1) :=
    { forall_aemeasurable := fun n ↦ hclt.forall_aemeasurable (L n)
      aemeasurable_limit := hclt.aemeasurable_limit
      tendsto := hclt.tendsto.comp hL_top }
  have hsqrt_div : Tendsto (fun n : ℕ ↦ √((L n : ℝ) / (n : ℝ))) atTop (𝓝 (√(1 / (m : ℝ)))) :=
    (Real.continuous_sqrt.tendsto _).comp hL_div
  have hslutsky := hclt_L.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g := fun p : ℝ × ℝ ↦ p.2 * p.1) (continuous_snd.mul continuous_fst)
    (tendstoInMeasure_const_of_tendsto P hsqrt_div) (fun _ ↦ aemeasurable_const)
  refine hslutsky.congr (fun n ↦ .of_forall fun ω ↦ ?_) (.of_forall fun z ↦ ?_)
  · dsimp only
    rcases eq_or_lt_of_le (Nat.zero_le n) with rfl | hn
    · simp
    · have hL_pos : (0 : ℝ) < L n :=
        (div_pos (Nat.cast_pos.mpr hn) (Nat.cast_pos.mpr hm)).trans_le
          (gridBlockLen_bounds hm j n).1
      have hsqrtL_ne : √(L n : ℝ) ≠ 0 := (Real.sqrt_pos.mpr hL_pos).ne'
      rw [Real.sqrt_div (Nat.cast_nonneg (L n))]
      field_simp [hsqrtL_ne]; rfl
  · dsimp only
    rw [← mul_assoc, ← Real.sqrt_mul (by positivity : 0 ≤ 1 / (m : ℝ)), one_div_mul_eq_div]

private lemma limsup_measure_abs_inv_sqrt_mul_sum_gridBlockLen_le {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ}
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) {m : ℕ} (hm : 1 ≤ m) (j : Fin m)
    {α : ℝ} (hα : 0 < α) :
    (atTop.limsup fun n : ℕ ↦
      P {ω | α ≤ |(√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω|}) ≤
      ENNReal.ofReal
        ((∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1) * (Var[X 0; P] / (m : ℝ)) ^ 2 / α ^ 4) := by
  have htd := tendstoInDistribution_inv_sqrt_mul_sum_gridBlockLen hindep hident hL2 hmean hm j
  let F : Set ℝ := {x : ℝ | α ≤ |x|}
  have hF_closed : IsClosed F := isClosed_le continuous_const continuous_abs
  have hport := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto htd.tendsto hF_closed
  have hlhs_eq : (fun n : ℕ ↦
      P {ω | α ≤ |(√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω|}) =
      fun n : ℕ ↦ (P.map (fun ω ↦
        (√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω)) F := by
    ext n
    exact (Measure.map_apply_of_aemeasurable (htd.forall_aemeasurable n)
      hF_closed.measurableSet).symm
  rw [hlhs_eq]
  refine hport.trans ?_
  change ((gaussianReal 0 1).map (fun z : ℝ ↦ √(Var[X 0; P] / (m : ℝ)) * z)) F ≤ _
  rw [← MeasureTheory.ofReal_measureReal]
  exact ENNReal.ofReal_le_ofReal
    (measureReal_map_mul_abs_ge_le (div_nonneg (variance_nonneg _ _) (Nat.cast_nonneg m)) hα)

private lemma exists_pos_measure_modulusOfContinuity_le
    {T E : Type*} [PseudoMetricSpace T] [CompactSpace T] [PseudoMetricSpace E]
    (μ : Measure C(T, E)) [IsFiniteMeasure μ] {η : ℝ} (hη : 0 < η) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ δ > 0, μ {γ : C(T, E) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
  let s : ℕ → Set C(T, E) := fun k ↦
    {γ : C(T, E) | η ≤ γ.modulusOfContinuity (1 / (k + 1 : ℝ))}
  have hs_meas (k : ℕ) : NullMeasurableSet (s k) μ :=
    (measurableSet_le measurable_const
      (ContinuousMap.measurable_modulusOfContinuity _)).nullMeasurableSet
  have hs_anti : Antitone s := fun k₁ k₂ hk γ hγ ↦
    hγ.trans <| γ.modulusOfContinuity_mono <|
      one_div_le_one_div_of_le (by positivity) (by exact_mod_cast Nat.add_le_add_right hk 1)
  have hs_inter : ⋂ k : ℕ, s k = ∅ := by
    ext γ
    simp only [mem_iInter, mem_empty_iff_false, iff_false, not_forall, s, mem_ofPred_eq, not_le]
    have hd_nhds : Tendsto (fun k : ℕ ↦ 1 / (k + 1 : ℝ)) atTop (𝓝[>] 0) :=
      tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
        tendsto_one_div_add_atTop_nhds_zero_nat (.of_forall fun _ ↦ Set.mem_Ioi.mpr (by positivity))
    exact ((γ.tendsto_modulusOfContinuity_nhdsWithin_zero.comp hd_nhds).eventually
      (gt_mem_nhds hη)).exists
  have hlim := tendsto_measure_iInter_atTop hs_meas hs_anti ⟨0, measure_ne_top μ _⟩
  rw [hs_inter, measure_empty] at hlim
  obtain ⟨k, hk⟩ := (hlim.eventually (Iio_mem_nhds (pos_iff_ne_zero.mpr hε))).exists
  exact ⟨1 / (k + 1 : ℝ), by positivity, le_of_lt hk⟩

end Helpers

/-! ### Uniform modulus bound and tightness of normalized random-walk laws -/

section WalkTightness

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {X : ℕ → Ω → ℝ}

/-- **Uniform modulus-of-continuity bound for normalized Donsker walks.**
For mutually independent, identically distributed real random variables `X : ℕ → Ω → ℝ` with
`MemLp (X 0) 2 P` and `P[X 0] = 0`, for every `0 < η` and `ε ≠ 0` there exists `δ > 0` such that
`(P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε` for all
`n : ℕ`. -/
theorem forall_modulusOfContinuity_donskerWalk_le
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0)
    {η : ℝ} (hη : 0 < η) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ δ > 0, ∀ n : ℕ,
      (P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
  by_cases htop : ε = ⊤
  · subst htop; exact ⟨1, zero_lt_one, fun _ ↦ le_top⟩
  have hε_pos : 0 < ε.toReal := ENNReal.toReal_pos hε htop
  let v : ℝ := Var[X 0; P]
  have hv : 0 ≤ v := variance_nonneg (X 0) P
  let C₄ : ℝ := ∫ z : ℝ, z ^ 4 ∂gaussianReal 0 1
  have hC₄ : 0 ≤ C₄ := integral_nonneg fun z ↦ by positivity
  obtain ⟨m₀, hm₀⟩ := exists_nat_gt
    (max (576 * (v + 1) / η ^ 2) (4 * C₄ * v ^ 2 * 12 ^ 4 / (ε.toReal * η ^ 4)))
  let m : ℕ := m₀ + 1
  have hm : 1 ≤ m := Nat.succ_pos m₀
  have hm_pos : (0 : ℝ) < m := Nat.cast_pos.mpr hm
  have hm_gt : max (576 * (v + 1) / η ^ 2) (4 * C₄ * v ^ 2 * 12 ^ 4 / (ε.toReal * η ^ 4)) <
      (m : ℝ) := hm₀.trans (by exact_mod_cast Nat.lt_succ_self m₀)
  have hm_var : 1 / (m : ℝ) ≤ η ^ 2 / (576 * (v + 1)) := by
    rw [div_le_div_iff₀ hm_pos (by positivity)]
    linarith [(div_lt_iff₀ (sq_pos_of_pos hη)).mp ((le_max_left _ _).trans_lt hm_gt)]
  have hm_tail : 2 * C₄ * v ^ 2 * 12 ^ 4 / ((m : ℝ) * η ^ 4) ≤ ε.toReal / 2 := by
    have hmul := (div_lt_iff₀ (mul_pos hε_pos (pow_pos hη 4))).mp
      ((le_max_right _ _).trans_lt hm_gt)
    rw [div_le_div_iff₀ (mul_pos hm_pos (pow_pos hη 4)) zero_lt_two]; linarith
  let N₁ : ℕ := max m (⌊1152 * (v + 1) / η ^ 2⌋₊ + 1)
  have hcell_ev : ∀ j : Fin m, ∀ᶠ n : ℕ in atTop,
      P {ω | η / 12 ≤ |(√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω|} <
        ENNReal.ofReal (ε.toReal / (2 * (m : ℝ))) := fun j ↦ by
    have hlimsup := limsup_measure_abs_inv_sqrt_mul_sum_gridBlockLen_le hindep hident hL2 hmean hm j
      (by positivity : 0 < η / 12)
    have hnum_lt : C₄ * (v / (m : ℝ)) ^ 2 / (η / 12) ^ 4 < ε.toReal / (2 * (m : ℝ)) := by
      have heq : C₄ * (v / (m : ℝ)) ^ 2 / (η / 12) ^ 4 =
          (2 * C₄ * v ^ 2 * 12 ^ 4 / ((m : ℝ) * η ^ 4)) / (2 * (m : ℝ)) := by
        have hm_ne : (m : ℝ) ≠ 0 := hm_pos.ne'
        have hη_ne : η ≠ 0 := hη.ne'
        field_simp
      rw [heq]
      exact (div_le_div_of_nonneg_right hm_tail (by positivity)).trans_lt
        (div_lt_div_of_pos_right (half_lt_self hε_pos) (by positivity))
    exact eventually_lt_of_limsup_lt
      (hlimsup.trans_lt ((ENNReal.ofReal_lt_ofReal_iff (by positivity)).mpr hnum_lt))
  obtain ⟨N₂, hN₂⟩ := Filter.eventually_atTop.mp (Filter.eventually_all.mpr hcell_ev)
  let N₀ : ℕ := max N₁ N₂
  have htail_large {n : ℕ} (hn : N₀ ≤ n) {δ : ℝ} (hδ : 0 < δ) (hδm : δ ≤ 1 / (m : ℝ)) :
      (P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
    have hn₁ : N₁ ≤ n := (le_max_left N₁ N₂).trans hn
    have hn₂ : N₂ ≤ n := (le_max_right N₁ N₂).trans hn
    have hmn : m ≤ n := (le_max_left m _).trans hn₁
    have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr (hm.trans hmn)
    have h2n : 2 / (n : ℝ) ≤ η ^ 2 / (576 * (v + 1)) := by
      have hlt : 1152 * (v + 1) / η ^ 2 < (n : ℝ) :=
        (Nat.lt_floor_add_one _).trans_le (by exact_mod_cast (le_max_right m _).trans hn₁)
      rw [div_le_div_iff₀ hn_pos (by positivity)]
      linarith [(div_lt_iff₀ (sq_pos_of_pos hη)).mp hlt]
    have hterm_le (j : Fin m) :
        P {ω | ∃ k ≤ gridBlockLen m j n,
          η / 6 ≤ |∑ i ∈ Finset.range k, (√(n : ℝ))⁻¹ * X i ω|} ≤
          ENNReal.ofReal (ε.toReal / (m : ℝ)) := by
      let Y : ℕ → Ω → ℝ := fun i ω ↦ (√(n : ℝ))⁻¹ * X i ω
      have hY_indep : iIndepFun Y P :=
        hindep.comp (fun _ x ↦ (√(n : ℝ))⁻¹ * x) fun _ ↦ measurable_const_mul _
      have hY_L2 (i : ℕ) : MemLp (Y i) 2 P :=
        ((hident i).memLp_iff.mpr hL2).const_mul (√(n : ℝ))⁻¹
      have hY_mean (i : ℕ) : ∫ ω, Y i ω ∂P = 0 := by
        dsimp only [Y]; rw [integral_const_mul, (hident i).integral_eq, hmean, mul_zero]
      have hY_var : ∑ i ∈ Finset.range (gridBlockLen m j n), Var[Y i; P] ≤ (η / 6) ^ 2 / 8 := by
        have hvar_i (i : ℕ) : Var[Y i; P] = (n : ℝ)⁻¹ * v := by
          dsimp only [Y]
          rw [variance_const_mul, inv_pow, Real.sq_sqrt hn_pos.le, (hident i).variance_eq]
        simp_rw [hvar_i, Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← mul_assoc]
        have hv1_ne : v + 1 ≠ 0 := by positivity
        have hLn : (gridBlockLen m j n : ℝ) * (n : ℝ)⁻¹ ≤ η ^ 2 / (288 * (v + 1)) := by
          calc (gridBlockLen m j n : ℝ) * (n : ℝ)⁻¹
              ≤ ((n : ℝ) / (m : ℝ) + 2) / (n : ℝ) := by
                rw [← div_eq_mul_inv]
                exact div_le_div_of_nonneg_right (gridBlockLen_bounds hm j n).2 hn_pos.le
            _ = 1 / (m : ℝ) + 2 / (n : ℝ) := by field_simp
            _ ≤ η ^ 2 / (576 * (v + 1)) + η ^ 2 / (576 * (v + 1)) := add_le_add hm_var h2n
            _ = η ^ 2 / (288 * (v + 1)) := by field_simp; ring
        calc (gridBlockLen m j n : ℝ) * (n : ℝ)⁻¹ * v
            ≤ (η ^ 2 / (288 * (v + 1))) * v := mul_le_mul_of_nonneg_right hLn hv
          _ ≤ (η ^ 2 / (288 * (v + 1))) * (v + 1) := by gcongr; linarith
          _ = (η / 6) ^ 2 / 8 := by field_simp; ring
      have hott := measureReal_exists_le_abs_sum_ge_le_two_mul_of_variance hY_indep
        (fun i _ ↦ hY_L2 i) (fun i _ ↦ hY_mean i) (by positivity : 0 < η / 6) hY_var
      have hsum_pull (ω : Ω) :
          ∑ i ∈ Finset.range (gridBlockLen m j n), Y i ω =
            (√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω :=
        (Finset.mul_sum _ _ _).symm
      simp_rw [show (η / 6) / 2 = η / 12 by ring, hsum_pull] at hott
      have hreal_le : P.real {ω | η / 12 ≤
          |(√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω|} ≤
          ε.toReal / (2 * (m : ℝ)) := by
        simpa only [measureReal_def, ENNReal.toReal_ofReal (by positivity : 0 ≤
          ε.toReal / (2 * (m : ℝ)))] using
          ENNReal.toReal_mono ENNReal.ofReal_ne_top (hN₂ n hn₂ j).le
      rw [← MeasureTheory.ofReal_measureReal]
      refine ENNReal.ofReal_le_ofReal (hott.trans ?_)
      calc 2 * P.real {ω | η / 12 ≤
            |(√(n : ℝ))⁻¹ * ∑ i ∈ Finset.range (gridBlockLen m j n), X i ω|}
          ≤ 2 * (ε.toReal / (2 * (m : ℝ))) := by gcongr
        _ = ε.toReal / (m : ℝ) := by field_simp
    calc (P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ}
        ≤ ∑ j : Fin m, P {ω | ∃ k ≤ gridBlockLen m j n,
            η / 6 ≤ |∑ i ∈ Finset.range k, (√(n : ℝ))⁻¹ * X i ω|} :=
          measure_modulusOfContinuity_donskerWalk_le_sum hindep hident hm hmn hδ.le hδm η
      _ ≤ ∑ _j : Fin m, ENNReal.ofReal (ε.toReal / (m : ℝ)) :=
          Finset.sum_le_sum fun j _ ↦ hterm_le j
      _ = (m : ℝ≥0∞) * ENNReal.ofReal (ε.toReal / (m : ℝ)) := by simp
      _ = ENNReal.ofReal ε.toReal := by
          rw [← ENNReal.ofReal_natCast, ← ENNReal.ofReal_mul (Nat.cast_nonneg m),
            mul_div_cancel₀ _ hm_pos.ne']
      _ = ε := ENNReal.ofReal_toReal htop
  choose δ_seq hδ_pos hδ_le using fun n : ℕ ↦
    exists_pos_measure_modulusOfContinuity_le (P.map (donskerWalk n X)) hη hε
  let S : Finset ℝ := insert (1 / (m : ℝ)) ((Finset.range N₀).image δ_seq)
  let δ : ℝ := S.min' (Finset.insert_nonempty _ _)
  have hδ_gt : 0 < δ := by
    rw [Finset.lt_min'_iff]
    intro r hr
    rcases Finset.mem_insert.mp hr with rfl | hr_im
    · positivity
    · rcases Finset.mem_image.mp hr_im with ⟨n, -, rfl⟩; exact hδ_pos n
  refine ⟨δ, hδ_gt, fun n ↦ ?_⟩
  rcases lt_or_ge n N₀ with hn_lt | hn_ge
  · have hδ_le_n : δ ≤ δ_seq n :=
      S.min'_le _ (Finset.mem_insert_of_mem
        (Finset.mem_image_of_mem _ (Finset.mem_range.mpr hn_lt)))
    refine (measure_mono fun γ hγ ↦ ?_).trans (hδ_le n)
    exact hγ.trans (γ.modulusOfContinuity_mono hδ_le_n)
  · exact htail_large hn_ge hδ_gt (S.min'_le _ (Finset.mem_insert_self _ _))

/-- **Tightness of normalized broken-line random-walk laws on `C(unitInterval, ℝ)`.**
For mutually independent, identically distributed real random variables `X : ℕ → Ω → ℝ` with
`MemLp (X 0) 2 P` and `P[X 0] = 0`, the family `Set.range fun n : ℕ ↦ P.map (donskerWalk n X)` of
path-space pushforward laws is tight on `C(unitInterval, ℝ)`. -/
theorem isTightMeasureSet_range_map_donskerWalk
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) :
    IsTightMeasureSet (Set.range fun n : ℕ ↦ P.map (donskerWalk n X)) := by
  rw [MeasureTheory.isTightMeasureSet_continuousMap_unitInterval_iff_eval_zero_and_modulus]
  refine ⟨isTightMeasureSet_singleton (μ := Measure.dirac (0 : ℝ)).subset ?_,
    fun η hη ε hε ↦ ?_⟩
  · rintro _ ⟨_, ⟨n, rfl⟩, rfl⟩
    dsimp only
    have hW_ae : AEMeasurable (donskerWalk n X) P :=
      aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst
    rw [Set.mem_singleton_iff,
      AEMeasurable.map_map_of_aemeasurable (ContinuousMap.measurable_eval 0).aemeasurable hW_ae]
    have hzero : ((fun γ : C(unitInterval, ℝ) ↦ γ 0) ∘ donskerWalk n X) = fun _ : Ω ↦ (0 : ℝ) := by
      ext ω; exact donskerWalk_apply_zero n X ω
    rw [hzero, Measure.map_const, measure_univ, one_smul]
  · obtain ⟨δ, hδ, hbound⟩ :=
      forall_modulusOfContinuity_donskerWalk_le hindep hident hL2 hmean hη hε.ne'
    exact ⟨δ, hδ, by rintro _ ⟨n, rfl⟩; exact hbound n⟩

/-- **`ProbabilityMeasure` coercion form of tightness for normalized Donsker walk laws.**
Under the hypotheses of `ProbabilityTheory.isTightMeasureSet_range_map_donskerWalk`, the family of
`ProbabilityMeasure C(unitInterval, ℝ)` laws coerced to `Measure C(unitInterval, ℝ)` is tight. -/
theorem isTightMeasureSet_donskerWalk_probabilityMeasure
    (hindep : iIndepFun X P) (hident : ∀ k, IdentDistrib (X k) (X 0) P P)
    (hL2 : MemLp (X 0) 2 P) (hmean : P[X 0] = 0) :
    IsTightMeasureSet
      {((⟨P.map (donskerWalk n X),
          (Measure.isProbabilityMeasure_map_iff
            (aemeasurable_donskerWalk fun j ↦ (hident j).aemeasurable_fst)).mpr inferInstance⟩ :
          ProbabilityMeasure C(unitInterval, ℝ)) : Measure C(unitInterval, ℝ)) | n : ℕ} :=
  isTightMeasureSet_range_map_donskerWalk hindep hident hL2 hmean

end WalkTightness

/-! ### Domain-authentic non-vacuity and sharpness witnesses on `ℕ → ℝ` -/

section Witnesses

/-- **Non-vacuity witness on the nontrivial sequence space `ℕ → ℝ`.**
Equipping `ℕ → ℝ` with the infinite product of standard Gaussian laws `gaussianReal 0 1` and
coordinate projections `X k ω = ω k` yields a centered unit-variance `L²` i.i.d. process whose
Donsker walk laws are non-degenerate (`P.map (donskerWalk 1 X) ≠ Measure.dirac 0`), satisfy uniform
modulus-of-continuity tail control, and form a tight family on `C(unitInterval, ℝ)`. -/
theorem exists_iid_gaussian_isTightMeasureSet_donskerWalk :
    Nontrivial (ℕ → ℝ) ∧
      ∃ (P : Measure (ℕ → ℝ)) (_ : IsProbabilityMeasure P) (X : ℕ → (ℕ → ℝ) → ℝ),
        iIndepFun X P ∧ (∀ k, IdentDistrib (X k) (X 0) P P) ∧
        MemLp (X 0) 2 P ∧ P[X 0] = 0 ∧ Var[X 0; P] = 1 ∧
        P.map (donskerWalk 1 X) ≠ Measure.dirac 0 ∧
        (∀ η > 0, ∀ ε : ℝ≥0∞, ε ≠ 0 → ∃ δ > 0, ∀ n : ℕ,
          (P.map (donskerWalk n X)) {γ : C(unitInterval, ℝ) | η ≤ γ.modulusOfContinuity δ} ≤ ε) ∧
        IsTightMeasureSet (Set.range fun n : ℕ ↦ P.map (donskerWalk n X)) := by
  refine ⟨inferInstance, ?_⟩
  let μ : Measure ℝ := gaussianReal 0 1
  let P : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ μ
  let X (k : ℕ) (ω : ℕ → ℝ) : ℝ := ω k
  have hmp0 : MeasurePreserving (X 0) P μ :=
    measurePreserving_eval_infinitePi (fun _ : ℕ ↦ μ) 0
  have hindep : iIndepFun X P := TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ μ
  have hident (k : ℕ) : IdentDistrib (X k) (X 0) P P := μ.identDistrib_eval_infinitePi k 0
  have hL2 : MemLp (X 0) 2 P :=
    (memLp_id_gaussianReal (μ := 0) (v := 1) 2).comp_measurePreserving hmp0
  have hmean : P[X 0] = 0 := by
    have hmap : ∫ x, x ∂P.map (X 0) = P[X 0] :=
      integral_map (measurable_pi_apply 0).aemeasurable measurable_id'.aestronglyMeasurable
    rw [← hmap, hmp0.map_eq]; exact integral_id_gaussianReal
  have hvar : Var[X 0; P] = 1 := by
    simpa only [id_eq, μ, variance_id_gaussianReal, NNReal.coe_one] using
      hmp0.variance_fun_comp (f := id) measurable_id'.aemeasurable
  have hne_dirac : P.map (donskerWalk 1 X) ≠ Measure.dirac 0 := fun heq ↦ by
    have heval := congrArg (fun ν : Measure C(unitInterval, ℝ) ↦
      ν.map (fun γ : C(unitInterval, ℝ) ↦ γ 1)) heq
    rw [Measure.map_map (ContinuousMap.measurable_eval 1)
        (measurable_donskerWalk fun j ↦ measurable_pi_apply j),
      Measure.map_dirac' (ContinuousMap.measurable_eval 1)] at heval
    have hcomp : ((fun γ : C(unitInterval, ℝ) ↦ γ 1) ∘ donskerWalk 1 X) = X 0 := by
      ext ω; simp [donskerWalk_apply_one, X]
    rw [hcomp, hmp0.map_eq] at heval
    have hv_eq := congrArg (fun ν : Measure ℝ ↦ Var[id; ν]) heval
    simp [μ, variance_id_gaussianReal] at hv_eq
  exact ⟨P, inferInstance, X, hindep, hident, hL2, hmean, hvar, hne_dirac,
    fun _ hη _ hε ↦ forall_modulusOfContinuity_donskerWalk_le hindep hident hL2 hmean hη hε,
    isTightMeasureSet_range_map_donskerWalk hindep hident hL2 hmean⟩

/-- **Sharpness of the zero-mean hypothesis `P[X 0] = 0` on `ℕ → ℝ`.**
Without centering (`P[X 0] = 1`), mutually independent identically distributed `L²(P)` random
variables on `(ℕ → ℝ, Measure.infinitePi (fun _ ↦ gaussianReal 0 1))` can produce normalized
Donsker walk laws whose time-`1` evaluations drift at speed `√n` and fail to be tight on
`C(unitInterval, ℝ)`. -/
theorem exists_iid_memLp_two_not_isTightMeasureSet_donskerWalk :
    Nontrivial (ℕ → ℝ) ∧
      ∃ (P : Measure (ℕ → ℝ)) (_ : IsProbabilityMeasure P) (X : ℕ → (ℕ → ℝ) → ℝ),
        iIndepFun X P ∧ (∀ k, IdentDistrib (X k) (X 0) P P) ∧
        MemLp (X 0) 2 P ∧ P[X 0] = 1 ∧
        ¬ IsTightMeasureSet (Set.range fun n : ℕ ↦ P.map (donskerWalk n X)) := by
  refine ⟨inferInstance, ?_⟩
  let P : Measure (ℕ → ℝ) := Measure.infinitePi fun _ : ℕ ↦ gaussianReal 0 1
  let X : ℕ → (ℕ → ℝ) → ℝ := fun _ _ ↦ 1
  have hindep : iIndepFun X P :=
    (TauCeti.Probability.iIndepFun_eval_infinitePi fun _ : ℕ ↦ gaussianReal 0 1).comp
      (fun _ _ ↦ (1 : ℝ)) fun _ ↦ measurable_const
  have hident (k : ℕ) : IdentDistrib (X k) (X 0) P P :=
    IdentDistrib.refl measurable_const.aemeasurable
  refine ⟨P, inferInstance, X, hindep, hident, memLp_const 1, by simp [X], fun hTight ↦ ?_⟩
  obtain ⟨K, hK, hKS⟩ := isTightMeasureSet_iff_exists_isCompact_measure_compl_le.mp
    (hTight.map (continuous_eval_const (1 : unitInterval))) (1 / 2) (by norm_num)
  obtain ⟨R, hR⟩ := hK.isBounded.subset_closedBall (0 : ℝ)
  obtain ⟨n, hn⟩ := exists_nat_gt (max 1 (R ^ 2))
  have hn_pos : (0 : ℝ) < n := Nat.cast_pos.mpr
    (by exact_mod_cast ((le_max_left _ _).trans_lt hn).le : 1 ≤ n)
  have hmap_n : (P.map (donskerWalk n X)).map (fun γ : C(unitInterval, ℝ) ↦ γ 1) =
      Measure.dirac (√(n : ℝ)) := by
    rw [Measure.map_map (ContinuousMap.measurable_eval 1)
      (measurable_donskerWalk fun _ ↦ measurable_const)]
    have hcomp : ((fun γ : C(unitInterval, ℝ) ↦ γ 1) ∘ donskerWalk n X) =
        fun _ : ℕ → ℝ ↦ √(n : ℝ) := by
      ext ω
      simp only [Function.comp_apply, donskerWalk_apply_one, X, Finset.sum_const, Finset.card_range,
        nsmul_eq_mul, mul_one, smul_eq_mul]
      calc (√(n : ℝ))⁻¹ * (n : ℝ)
          = (√(n : ℝ))⁻¹ * (√(n : ℝ) * √(n : ℝ)) := by rw [Real.mul_self_sqrt hn_pos.le]
        _ = √(n : ℝ) := inv_mul_cancel_left₀ (Real.sqrt_pos.mpr hn_pos).ne' _
    rw [hcomp, Measure.map_const, measure_univ, one_smul]
  have hmemK : √(n : ℝ) ∈ K := by
    by_contra hnotK
    have hle := hKS _ ⟨_, ⟨n, rfl⟩, rfl⟩
    dsimp only at hle
    rw [hmap_n, Measure.dirac_apply_of_mem hnotK] at hle
    norm_num at hle
  have hball := Metric.mem_closedBall.mp (hR hmemK)
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (Real.sqrt_nonneg _)] at hball
  have hsq_lt : (max 0 R) ^ 2 < (n : ℝ) := by
    rcases le_total 0 R with h0R | hR0
    · rw [max_eq_right h0R]; exact (le_max_right _ _).trans_lt hn
    · rw [max_eq_left hR0]; simpa using hn_pos
  have hR_lt : max 0 R < √(n : ℝ) := by
    rw [← Real.sqrt_sq (le_max_left 0 R)]
    exact Real.sqrt_lt_sqrt (sq_nonneg _) hsq_lt
  linarith [le_max_right 0 R]

end Witnesses

end ProbabilityTheory
