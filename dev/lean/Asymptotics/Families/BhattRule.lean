module

public import Asymptotics.Families.BhattAttainment
public import Asymptotics.Families.BhattWin
import Asymptotics.Threshold.Contact
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Measurable global Bhattacharjee fits under diffuse sampling

Distinct observations ensure attainment, so any sample of size at
least two admits a measurable global maximizer almost surely.

## Deviations

Both scales vary and the centre is either free or fixed at truth.
Selection need not be unique.
-/

@[expose] public section

open Set Filter Topology MeasureTheory UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattClosed
open Bhatt (Param)
open Threshold (uniformLaw)

theorem density_measurable : Measurable (Function.uncurry density) := by
  unfold Function.uncurry density Bhatt.fitDensity Bhatt.density
  apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
  · apply Measurable.ite (measurableSet_le (by fun_prop) (by fun_prop)) <;> fun_prop
  apply Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
  · exact (Bhatt.phi_cont.measurable.comp (by fun_prop)).div (by fun_prop)
  exact ((cdf_continuous.measurable.comp (by fun_prop)).sub
    (cdf_continuous.measurable.comp (by fun_prop))).div (by fun_prop)

theorem product_measurable (n : ℕ) :
    Measurable (fun z : (Fin n → ℝ) × Param ↦ ∏ i, density (z.1 i) z.2) :=
  Finset.measurable_prod _ fun i _ ↦ by
    have h : Measurable (fun z : (Fin n → ℝ) × Param ↦ (z.1 i, z.2)) := by fun_prop
    exact density_measurable.comp h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {m a : ℝ}

/-- The argument needs only absence of point masses. The fitted model is
the closed Bhattacharjee family regardless of the sampling law. -/
theorem exists_global_ae_of_diffuse {μ : Measure ℝ} [NullSingletonClass μ] (held : Bool)
    (m : ℝ) (s : IIDSample P μ) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win held m (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) := by
  choose f hf hmax using exists_rule held m
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,Threshold.ae_injective_obs s] with ω hω hi
  let x : Fin n → ℝ := fun i ↦ obs i ω
  have hx : ∃ i j, x i ≠ x j := by
    refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
    change obs 0 ω ≠ obs 1 ω
    rw [← hω,← hω]
    exact fun h ↦ Nat.zero_ne_one (hi h)
  simp_rw [hω]
  exact ⟨(hmax n x).1,isMaxOn_iff.mp ((hmax n x).2 (attained held m x hx))⟩

theorem exists_global_ae (held : Bool) (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    ∃ e : EstimatorSequence Ω Param, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win held m (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) := by
  let _ : NullSingletonClass (uniformLaw (m - a) (m + a)) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  exact exists_global_ae_of_diffuse held m s

theorem exists_global (held : Bool) (s : IIDSample P (uniformLaw (m - a) (m + a))) :
    ∃ e : EstimatorSequence Ω Param,
      Tendsto (fun n ↦ P {ω | ¬ win held m (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω)})
        atTop (𝓝 0) := by
  obtain ⟨e, he⟩ := exists_global_ae held s
  refine ⟨e, tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

#print axioms product_measurable
#print axioms exists_global_ae_of_diffuse
#print axioms exists_global_ae
#print axioms exists_global

end Asymptotics.BhattClosed
end
