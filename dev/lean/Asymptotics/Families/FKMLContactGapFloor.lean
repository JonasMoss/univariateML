module

public import Asymptotics.Families.FKMLRegularGlobal
public import Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Density floor on a physical FKML contact sample, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.AffinityWindow
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t u : ℝ} {p q : Chart}

theorem ratio_measurable (hp : p ∈ domain) (hq : q ∈ domain) :
    Measurable (rootRatio density p q) :=
  ((density_measurable hq).div (density_measurable hp)).sqrt

theorem ratio_integrable (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (rootRatio density p q) (Strong.law p) :=
  Strong.sqrtRatio_integrable hp hq

private theorem density_floor (ht : t ∈ Ico (-1:ℝ) 1) {N : ℝ} (hn : 2 ≤ N)
    (hu : u ∈ Ioo (0:ℝ) 1) (hd : (N^2)⁻¹ ≤ 1-u) :
    (N^10)⁻¹ ≤ density (physical (trueParam 1 t) u) (trueParam 1 t) := by
  have hp : trueParam 1 t ∈ domain := ⟨one_pos,⟨by norm_num [trueParam],le_rfl⟩,ht.1,ht.2.le⟩
  have h0 : 0 < N := by linarith
  have hy := sub_pos.mpr hu.2
  have h := rpow_le_rpow_of_exponent_ge hy (sub_le_self _ hu.1.le)
    (show -2 ≤ t-1 by linarith [ht.1])
  rw [rpow_neg hy.le,rpow_two] at h
  have hh : ((1-u)^2)⁻¹ ≤ N^4 := by
    rw [← inv_pow,show N^4 = (N^2)^2 by ring]
    exact pow_le_pow_left₀ (by positivity) (inv_le_of_inv_le₀ (by positivity) hd) _
  rw [density_on hp hu]
  simp only [FKMLGlobal.weight,trueParam,sub_self,rpow_zero,one_mul]
  apply inv_anti₀ (by positivity)
  have h4 : 1 ≤ N^4 := one_le_pow₀ (by linarith)
  have h5 : N^4*N ≤ N^10 := by rw [← pow_succ]; exact pow_le_pow_right₀ (by linarith) (by decide)
  nlinarith [h.trans hh]

theorem sample_floor (s : IIDSample P (Strong.law (trueParam 1 t))) (ht : t ∈ Ico (-1:ℝ) 1) :
    Tendsto (fun n : ℕ ↦ P {w | ¬ ∀ i ∈ Finset.range n,
      ((n : ℝ)^10)⁻¹ ≤ density (s.obs i w) (trueParam 1 t)}) atTop (𝓝 0) := by
  let p := trueParam 1 t
  have hp : p ∈ domain := ⟨one_pos,⟨by norm_num [p,trueParam],le_rfl⟩,ht.1,ht.2.le⟩
  have htend : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (n:ℝ)⁻¹) atTop (𝓝 0) := by
    simpa only [Function.comp_apply,ENNReal.ofReal_zero] using ENNReal.tendsto_ofReal
      (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htend
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2:ℝ))] with n hn
  have hn' : 2 ≤ (n:ℝ) := hn
  have h0 : 0 < (n:ℝ) := by linarith
  let A := {x | density x p < ((n:ℝ)^10)⁻¹}
  have hm : MeasurableSet A := measurableSet_lt (density_measurable hp) measurable_const
  have h (i : ℕ) : P (s.obs i ⁻¹' A) ≤ ENNReal.ofReal ((n:ℝ)^2)⁻¹ := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable hm,(s.law i).map_eq,
      ← (physical_law hp).map_eq,Measure.map_apply (physical_measurable p) hm,
      unitLaw,Measure.restrict_apply ((physical_measurable p) hm)]
    refine (measure_mono (t:=Ioo (1-((n:ℝ)^2)⁻¹) 1) ?_).trans_eq ?_
    · intro u hu
      refine ⟨?_,hu.2.2⟩
      by_contra! hh
      exact (not_le.mpr hu.1) (density_floor ht hn' hu.2 (by linarith))
    rw [volume_Ioo,sub_sub_cancel]
  refine (measure_mono (t:=⋃ i ∈ Finset.range n, s.obs i ⁻¹' A) ?_).trans
    ((measure_biUnion_finset_le _ _).trans ((Finset.sum_le_sum fun i _ ↦ h i).trans_eq ?_))
  · intro w hw
    simp only [mem_ofPred_eq,not_forall,not_le] at hw
    exact mem_iUnion₂.mpr hw
  rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul,← ENNReal.ofReal_natCast,
    ← ENNReal.ofReal_mul h0.le]
  congr 1
  field_simp

end Asymptotics.FKMLContact
