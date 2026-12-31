module

public import Asymptotics.Families.FKMLGlobalAffinity

set_option linter.style.header false

/-!
# Absence of ties under the true FKML law

Independence gives each pair a product distribution. The density
representation makes every singleton null, so the diagonal is null.

## Deviations
This is a probability-one assertion for an iid sequence. It gives no
guarantee for a sample rounded to a discrete grid.
-/

public section
open MeasureTheory Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

theorem distinct_of_atomless {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν] [NullSingletonClass ν]
    (sample : IIDSample P ν) :
    ∀ᵐ w ∂P, Function.Injective (fun i ↦ sample.obs i w) := by
  let D := {x : ℝ × ℝ | x.1 = x.2}
  have hm : MeasurableSet D := measurableSet_eq_fun measurable_fst measurable_snd
  have hd : (ν.prod ν) D = 0 := by
    apply Measure.measure_prod_null_of_ae_null hm
    filter_upwards with x
    change ν (Prod.mk x ⁻¹' D) = 0
    rw [show Prod.mk x ⁻¹' D = {x} by ext y; simp [D,eq_comm], measure_singleton]
  have hp : ∀ᵐ w ∂P, ∀ i j, sample.obs i w = sample.obs j w → i = j := by
    refine ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ ?_
    by_cases hij : i = j
    · exact ae_of_all _ fun _ _ ↦ hij
    have he := (sample.independent.indepFun hij).map_prod_eq_prod_map_map
      (sample.law i).aemeasurable (sample.law j).aemeasurable
    rw [(sample.law i).map_eq, (sample.law j).map_eq] at he
    rw [ae_iff]
    simp only [hij, imp_false, not_not]
    change P ((fun w ↦ (sample.obs i w, sample.obs j w)) ⁻¹' D) = 0
    rw [← Measure.map_apply_of_aemeasurable
      ((sample.law i).aemeasurable.prodMk (sample.law j).aemeasurable) hm, he, hd]
  filter_upwards [hp] with w hw using fun _ _ h ↦ hw _ _ h

theorem distinct_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) :
    ∀ᵐ w ∂P, Function.Injective (fun i ↦ sample.obs i w) := by
  let : NullSingletonClass (gapLaw t r) := by rw [gapLaw_eq ht hr]; infer_instance
  exact distinct_of_atomless sample

end Asymptotics.FKMLGlobal
