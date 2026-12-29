module

public import Asymptotics.Families.FKMLContactFastScoreMoments
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic

set_option linter.style.header false

/-! # Direct variation of the fixed-endpoint FKML score at contact

Issue #142. Differentiating the zero mean identity at fixed probability
leaves only the contribution from changes in the probability coordinate.
-/

public section
noncomputable section
open Real MeasureTheory Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

variable {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)

theorem Jb_measurable (ht0 : 0 < t) : Measurable (fun p ↦ Jb t (log p)) := by
  have hc : Continuous (Jb t) := continuous_iff_continuousAt.mpr fun x ↦
    (Jb_continuous (q:=(t,x)) ht0).comp (f:=fun y ↦ (t,y)) (by fun_prop)
  exact hc.measurable.comp measurable_log

include ht

private theorem direct :
    Integrable (fun p ↦ Jb t (log p)) unitLaw ∧ (∫ p, Jb t (log p) ∂unitLaw) = 0 := by
  obtain ⟨C,hC,h⟩ := J_bounds
  have ht0 : 0 < t := by linarith [ht.1]
  have hs : Ioo (1/3:ℝ) 1 ∈ 𝓝 t := Ioo_mem_nhds (by linarith [ht.1]) ht.2
  have hi : Integrable (fun p ↦ C * (1 + log p ^ 2)) unitLaw :=
    ((integrable_const (1:ℝ)).add FKMLJoint.log_memLp.integrable_sq).const_mul C
  have hd := hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F:=fun a p ↦ J a (log p)) (F':=fun a p ↦ Jb a (log p))
    hs (Eventually.of_forall fun a ↦ (J_measurable a).aestronglyMeasurable)
    ((J_memLp ht).integrable (by norm_num)) (Jb_measurable ht0).aestronglyMeasurable
    (by
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp a ha
      exact (h a ⟨ha.1.le,ha.2.le⟩ _ (log_nonpos hp.1.le hp.2.le)).2)
    hi (Eventually.of_forall fun p a ha ↦ has_Jb (by linarith [ha.1]) (log p))
  have he : (fun a ↦ ∫ p, J a (log p) ∂unitLaw) =ᶠ[𝓝 t] fun _ ↦ (0:ℝ) := by
    filter_upwards [hs] with a ha using J_mean_wide ha
  exact ⟨hd.1,hd.2.unique ((hasDerivAt_const t (0:ℝ)).congr_of_eventuallyEq he)⟩

theorem Jb_integrable : Integrable (fun p ↦ Jb t (log p)) unitLaw := (direct ht).1

theorem Jb_mean : (∫ p, Jb t (log p) ∂unitLaw) = 0 := (direct ht).2

end Asymptotics.FKMLContact.Fast
