module

public import Asymptotics.Families.SgedKernelLaw
import Mathlib.MeasureTheory.Measure.WithDensity
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedKernel

theorem law_le_ged {p : Parameter} (hp : p ∈ domain) :
    law p ≤ (2:ℝ≥0∞) • Ged.law (totalChart p) := by
  unfold law Ged.law
  rw [← withDensity_smul _ (Ged.measurable_density _).ennreal_ofReal]
  apply withDensity_mono
  filter_upwards [] with x
  have h := exp_le_exp.mpr (logDensity_le_ged hp x)
  rw [exp_add,exp_log (by norm_num : 0 < (2:ℝ))] at h
  change density p x ≤ Ged.density (totalChart p) x * 2 at h
  have hh := ENNReal.ofReal_le_ofReal h
  rw [ENNReal.ofReal_mul (show 0 ≤ Ged.density (totalChart p) x from (exp_pos _).le)] at hh
  simpa [mul_comm] using hh

theorem integrable_abs_observation {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun x : ℝ ↦ |x|) (law p) :=
  ((integrable_smul_measure (by norm_num : (2:ℝ≥0∞) ≠ 0) (by simp)).mpr
    (Ged.integrable_abs_observation (totalChart_mem hp))).mono_measure (law_le_ged hp)

theorem left_right_loss_integrable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ loss x w) (law p) := by
  let t : Ged.Parameter := (w.2.1,min w.2.2.1 w.2.2.2,w.1)
  have ht : t ∈ Ged.domain := ⟨lt_min hw.2.1 hw.2.2,hw.1⟩
  have hi : Integrable (fun x ↦ (|x-t.1|/t.2.1)^t.2.2) (Ged.law (totalChart p)) := by
    haveI := Ged.law_isProbabilityMeasure (totalChart_mem hp)
    have h := (integrable_const (-log (2*t.2.1*Gamma (1+1/t.2.2)))).sub
      (Ged.integrable_logDensity (totalChart_mem hp) ht)
    apply h.congr
    filter_upwards [] with x
    unfold Ged.logDensity
    simp
  have hi' : Integrable (fun x ↦ (|x-t.1|/t.2.1)^t.2.2) (law p) :=
    ((integrable_smul_measure (by norm_num : (2:ℝ≥0∞) ≠ 0) (by simp)).mpr hi).mono_measure (law_le_ged hp)
  apply hi'.mono' (by unfold loss; fun_prop)
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (loss_nonneg hw _)]
  by_cases hx : x ≤ w.2.1
  · rw [loss_left hw hx]
    change _ ≤ (|x-w.2.1|/min w.2.2.1 w.2.2.2)^w.1
    rw [abs_of_nonpos (sub_nonpos.mpr hx),neg_sub]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hx) hw.2.1.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hx) (lt_min hw.2.1 hw.2.2) (min_le_left _ _))
      (by linarith [hw.1])
  · have h := (lt_of_not_ge hx).le
    rw [loss_right hw h]
    change _ ≤ (|x-w.2.1|/min w.2.2.1 w.2.2.2)^w.1
    rw [abs_of_nonneg (sub_nonneg.mpr h)]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr h) hw.2.2.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr h) (lt_min hw.2.1 hw.2.2) (min_le_right _ _))
      (by linarith [hw.1])

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  letI := probability hp
  exact (integrable_const _).sub (left_right_loss_integrable hp hw)

theorem positive_interval {p : Parameter} (hp : p ∈ domain) {a b : ℝ} (hab : a < b) :
    0 < (law p).real (Ioo a b) := by
  letI := probability hp
  apply ENNReal.toReal_pos
  · intro h
    have hz := (law_null_iff p _).mp h
    exact hab.not_ge (by simpa using hz)
  · exact measure_ne_top _ _

theorem positive_mass_of_interval {p : Parameter} (hp : p ∈ domain) {a b : ℝ} (hab : a < b)
    {U : Set ℝ} (hU : Ioo a b ⊆ U) : 0 < (law p).real U := by
  letI := probability hp
  exact (positive_interval hp hab).trans_le (measureReal_mono hU)

theorem positive_tail {p : Parameter} (hp : p ∈ domain) (M : ℝ) :
    0 < (law p).real {x : ℝ | M ≤ |x|} := by
  apply positive_mass_of_interval hp (a := max 0 M) (b := max 0 M+1) (by linarith)
  intro x hx
  have hxp := lt_of_le_of_lt (le_max_left 0 M) hx.1
  change M ≤ |x|
  rw [abs_of_pos hxp]
  exact (le_max_right 0 M).trans hx.1.le

theorem pair_ae_ne {p : Parameter} (hp : p ∈ domain) :
    ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ law p), z 0 ≠ z 1 := by
  letI := probability hp
  have hh : ∀ᵐ z ∂((law p).prod (law p)), z.1 ≠ z.2 := by
    rw [Measure.ae_prod_iff_ae_ae (by exact (measurableSet_eq_fun (measurable_fst : Measurable (Prod.fst : ℝ × ℝ → ℝ)) measurable_snd).compl)]
    filter_upwards [] with x
    have h : ∀ᵐ y ∂law p, y ≠ x := by
      rw [ae_iff]
      simpa [law_null_iff] using (measure_singleton x : volume {x} = 0)
    filter_upwards [h] with y hy
    exact hy.symm
  have he := measurePreserving_finTwoArrow (law p)
  apply ae_of_ae_map (p := fun z : ℝ × ℝ ↦ z.1 ≠ z.2) he.measurable.aemeasurable
  rwa [he.map_eq]

theorem pair_distance_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z : Fin 2 → ℝ ↦ |z 0-z 1|) (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := probability hp
  have hi := integrable_abs_observation hp
  have h₀ := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 0).integrable_comp_of_integrable hi
  have h₁ := (measurePreserving_eval (fun _ : Fin 2 ↦ law p) 1).integrable_comp_of_integrable hi
  apply (h₀.add h₁).mono' (by fun_prop)
  filter_upwards [] with z
  rw [Real.norm_eq_abs,abs_abs]
  simpa using abs_sub_le (z 0) 0 (z 1)

theorem pair_distance_integral_pos {p : Parameter} (hp : p ∈ domain) :
    0 < ∫ z : Fin 2 → ℝ, |z 0-z 1| ∂(Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := probability hp
  have h := pair_ae_ne hp
  have hi := pair_distance_integrable hp
  apply lt_of_le_of_ne (integral_nonneg fun _ ↦ abs_nonneg _)
  intro he
  have hz := (integral_eq_zero_iff_of_nonneg (fun _ ↦ abs_nonneg _) hi).1 he.symm
  have hfalse : ∀ᵐ z ∂(Measure.pi fun _ : Fin 2 ↦ law p), False := by
    filter_upwards [h,hz] with z hn hz
    exact hn (sub_eq_zero.mp (abs_eq_zero.mp hz))
  rw [ae_iff] at hfalse
  simp at hfalse

theorem pair_log_distance_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z : Fin 2 → ℝ ↦ log |z 0-z 1|) (Measure.pi fun _ : Fin 2 ↦ law p) := by
  letI := probability hp
  let g := Ged.law (totalChart p)
  letI : IsProbabilityMeasure g := Ged.law_isProbabilityMeasure (totalChart_mem hp)
  let f (z : ℝ × ℝ) := log |z.1-z.2|
  have hi : Integrable f (g.prod g) := by
    apply ((measurePreserving_finTwoArrow g).integrable_comp_emb
      MeasurableEquiv.finTwoArrow.measurableEmbedding).mp
    exact Ged.pair_log_distance_integrable (totalChart_mem hp)
  have hdom : (law p).prod (law p) ≤ (4:ℝ≥0∞) • (g.prod g) := by
    have h := Measure.prod_mono (law_le_ged hp) (law_le_ged hp)
    refine h.trans_eq ?_
    change ((2:ℝ≥0∞) • g).prod ((2:ℝ≥0∞) • g) = _
    rw [Measure.prod_smul_left,Measure.prod_smul_right,smul_smul]
    norm_num
  have hi' := ((integrable_smul_measure (by norm_num : (4:ℝ≥0∞) ≠ 0) (by simp)).mpr hi).mono_measure hdom
  exact (measurePreserving_finTwoArrow (law p)).integrable_comp_of_integrable hi'

end Asymptotics.SgedKernel
end
