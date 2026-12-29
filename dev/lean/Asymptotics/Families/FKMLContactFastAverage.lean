module

public import Asymptotics.Families.FKMLContactFastSlope
public import Asymptotics.Families.FKMLContactFastScoreDirect
public import Asymptotics.Families.FKMLContactFastFisher
public import Asymptotics.Families.FKMLRegularTail
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample averages in the fast FKML contact expansion, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Fast

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t C ε : ℝ}

theorem slope_lln (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∀ᵐ w ∂P, Tendsto (fun n ↦ empiricalMean s (fun p ↦ slope t (log p)) n w) atTop
      (𝓝 (-(∫ p, J t (log p)^2 ∂unitLaw))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hc : Continuous (Jx t) := continuous_iff_continuousAt.mpr fun x ↦
    (Jx_continuous (q:=(t,x)) ht0).comp (f:=fun y ↦ (t,y)) (by fun_prop)
  have hm : Measurable (fun p ↦ slope t (log p)) := by
    apply (Jb_measurable ht0).add
    apply (hc.measurable.comp measurable_log).mul
    unfold Gb Gx
    fun_prop
  have hi : Integrable (fun p ↦ slope t (log p)) unitLaw :=
    (Jb_integrable ht).add (cross_integrable ht)
  have he : (∫ p, slope t (log p) ∂unitLaw) = -(∫ p, J t (log p)^2 ∂unitLaw) := by
    simp only [slope]
    rw [integral_add (Jb_integrable ht) (cross_integrable ht),Jb_mean ht,cross_mean ht,zero_add]
  rw [← he]
  exact s.empiricalMean_tendsto_ae hm hi

theorem tail_bound (hC : 0 < C) (he : 0 < ε) :
    ∃ d > (0:ℝ), d < 1/2 ∧ ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      ∑ j ∈ Finset.range n, outside d (fun p ↦ C*(1+log p^2)) (s.obs j w) ≤ n*ε := by
  have hi : Integrable (fun p ↦ C*(1+log p^2)) unitLaw :=
    ((integrable_const (1:ℝ)).add FKMLJoint.log_memLp.integrable_sq).const_mul C
  obtain ⟨d,hd,hd',h⟩ := tail_mean s (by fun_prop) hi (fun p ↦ by positivity) he
  refine ⟨d,hd,hd',?_⟩
  filter_upwards [h] with w hw
  filter_upwards [hw,eventually_gt_atTop (0:ℕ)] with n hn hn'
  have hh := hn d le_rfl
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ (Nat.cast_pos.mpr hn')] at hh
  exact hh.le

end Asymptotics.FKMLContact.Fast
