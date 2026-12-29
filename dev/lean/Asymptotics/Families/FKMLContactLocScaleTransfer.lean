module

public import Asymptotics.Families.FKMLContactLocScale
public import Asymptotics.Families.FKMLContactLocation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Recovering both FKML coefficients from a profiled scale law

Issue #142. At every sublinear scale rate, the location error has the
same leading term. The contact displacement survives at its own rate.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart}
  {a : ℕ → ℝ} {Z : Ω' → ℝ × ℝ}

include hr in
theorem loc_scale_transfer (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r locScale Q)
    (ha : Tendsto (fun n : ℕ ↦ a n / (n:ℝ)) atTop (𝓝 0))
    (hl : TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*sampleMin (leftGaps s 1 r) n w,
      a n*((Q n w).1.2-1))) atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      a n*((Q n w).1.1-1),a n*((Q n w).1.2-1))) atTop
      (fun z ↦ ((Z z).1,(Z z).2,(Z z).2)) (fun _ ↦ P) ν := by
  have ht : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ a n / (n:ℝ)) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ ha)
  have hc := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × ℝ ↦ (x.1.1,x.1.2+x.2*x.1.1,x.1.2)) by fun_prop)
    ht (fun _ ↦ aemeasurable_const)
  have hx (n : ℕ) : AEMeasurable (fun w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      a n*((Q n w).1.1-1),a n*((Q n w).1.2-1))) P :=
    (aemeasurable_const.mul ((hm n).fst.fst.sub (hm n).fst.snd)).prodMk
      ((aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)).prodMk
        (aemeasurable_const.mul ((hm n).fst.snd.sub aemeasurable_const)))
  have he := limit_of_sub_tendstoInMeasure hc hx
  refine (he ?_).congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ by simp)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hx n).sub (hc.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [pin_ae hr s (f:=locScale) rfl rfl h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn'
  have hn0 : (n:ℝ) ≠ 0 := by positivity
  simp only [← hn]
  symm
  apply sub_eq_zero.mpr
  congr 2
  field_simp
  ring

end Asymptotics.FKMLContact
