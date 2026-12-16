module

public import Asymptotics.Families.GEVFullProfile
public import Asymptotics.Families.GEVFullFit
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.GEVGlobalLimit
import all Asymptotics.Endpoint.UnitLimit

set_option linter.style.header false

/-!
# Joint selection law for the unrestricted GEV at shape minus one

The efficient shape step is the exponent coordinate of the
inverse-information step. Projection changes that coordinate to its
positive part. The fitted distance scale follows the same projection.

## Deviations

Pointwise for every measurable exact global selection from sample size
two. Existence follows from fits_at. The shape and endpoint decisions
use exact equality with the fitted bound and the observed maximum.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitFull

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b d e m u : ℝ}

open UnitScale (depth offset)
open RealInnerProductSpace Matrix

variable [IsProbabilityMeasure P]

theorem global_limit (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : GlobalFitsAt e s M) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦
      report ((n : ℝ) * Threshold.sampleMin s n w) (depth M n w) (widthError a M n w)
        (offset e s M n w)) atTop
      (fun q : ℝ × Nuisance ↦ limit (a * cross a)
        (q.1, ⟪(!₂[0,1] : Nuisance), q.2⟫, ⟪(!₂[1,-(a * cross a)] : Nuisance), q.2⟫))
      (fun _ ↦ P) ((expMeasure a⁻¹).prod (multivariateGaussian 0 (information a 1)⁻¹)) ∧
    Tendsto (fun n ↦ P {w | (M.estimate n w).2.2 = -1}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | (chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w})
      atTop (𝓝 (1 / 2)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  let v : Nuisance := !₂[0,1]
  let l : Nuisance := !₂[1,-(a * cross a)]
  have hv : v ≠ 0 := by
    intro h
    have he := congrArg (fun x : Nuisance ↦ x 1) h
    norm_num [v] at he
  have hm : Measurable chart := by unfold chart; fun_prop
  have ht (n : ℕ) : AEMeasurable (depth M n) P :=
    (((hm.comp (M.measurable_estimate n)).aemeasurable.snd.snd.sub_const 1).const_mul _)
  have hc (n : ℕ) : AEMeasurable (offset e s M n) P :=
    (((Threshold.aemeasurable_sampleMin s n).add
      (((hm.comp (M.measurable_estimate n)).aemeasurable).fst.sub_const e)).const_mul _).div_const _
  have hy (n : ℕ) : AEMeasurable (widthError a M n) P :=
    ((hm.comp (M.measurable_estimate n)).aemeasurable.snd.fst.sub_const a).const_mul _
  have hp := profile ha s M (e := e) hf
  have hv' (q : Nuisance) : ⟪v,q⟫ = q 1 := by
    simp [v, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply]
  have hl' (q : Nuisance) : ⟪l,q⟫ = q 0 - a * cross a * q 1 := by
    simp [l, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply]
    ring
  obtain ⟨hl,h₁,h₂,_⟩ := unit_of_profile ha s v l hv (a * cross a) _ _ _ ht hc hy
    (by simp only [hv',hl']; exact hp)
  refine ⟨hl, h₁.congr' ?_, h₂.congr' ?_⟩
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply congrArg P
    ext w
    exact UnitScale.depth_zero M hn w
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply congrArg P
  ext w
  exact UnitScale.offset_zero ha e s M hn w

theorem contact_iff (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : GlobalFitsAt e s M) :
    Tendsto (fun n ↦ P {w | ¬ ((chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w ↔
      (M.estimate n w).2.2 = -1)}) atTop (𝓝 0) :=
  UnitScale.contact_iff ha (UnitScale.full ha) s M hf

end Asymptotics.Endpoint.GEV.UnitFull

end
