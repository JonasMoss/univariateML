module

public import Asymptotics.Families.TukeyCurvatureIntegral
public import Asymptotics.Families.TukeyCurvatureEnvelope
public import Asymptotics.Families.TukeyCurvatureContinuous

set_option linter.style.header false

/-! # Expected Tukey Hessian under local curvature control

The local envelope dominates the curvature at the true rank itself.
Its boundary limits remove both endpoint terms in the curvature integral.

## Deviations

The local bounds in `CurvatureControl` are hypotheses. The mean is
computed in the uniform probability coordinate at the true parameter.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p v w : V}

theorem CurvatureControl.integrable (hc : CurvatureControl p v w) (hs : 0 < p 1) :
    IntegrableOn (curvature p v w) (Ioo 0 1) := by
  obtain ⟨h,_,hi,hh⟩ := hc.envelope
  have hcont : ContinuousOn (curvature p v w) (Ioo 0 1) := by
    intro u hu
    have he : ContinuousAt (fun x : ℝ ↦ (p,x)) u :=
      continuousAt_const.prodMk_nhds continuousAt_id
    exact ((curvature_continuous hs v w hu).comp he).continuousWithinAt
  apply hi.mono' (hcont.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [Real.norm_eq_abs]
  apply hh.self_of_nhds u hu u hu
  rw [sub_self,abs_zero]
  exact half_pos (lt_min hu.1 (sub_pos.mpr hu.2))

theorem CurvatureControl.mean (hs : 0 < p 1) (hl : p 2 < 1 / 2) (i j : Fin 3)
    (hc : CurvatureControl p (EuclideanSpace.single i 1) (EuclideanSpace.single j 1)) :
    (∫ u in Ioo (0 : ℝ) 1, curvature p (EuclideanSpace.single i 1)
      (EuclideanSpace.single j 1) u) = -information p i j := by
  rw [curvature_integral hs hl _ _ (hc.integrable hs) hc.limits.1 hc.limits.2,
    score_product_information hs hl]

end Asymptotics.TukeyLambdaRegular.Seam
