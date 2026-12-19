module

public import Asymptotics.Families.HuberJointExpansion
public import Asymptotics.Families.HuberTailProfile
import all Asymptotics.LocScale.Normal
import all UnivariateML.Family.Huber

set_option linter.style.header false

/-! # Convex losses at fixed cutoffs in the normal Huber window

The normalization at a fixed cutoff cancels when nuisance parameters
change. The resulting contrast uses the Huber loss at finite cutoffs
and the Gaussian loss at the normal endpoint.

## Deviations

The data are in standard normal coordinates. The slice identity is
stated for all sufficiently large rows on each fixed window.
-/

public section
open Real Set Filter MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open GB2Cubic (Window width width_bounds lo)
open HuberFaceScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b : ℕ → ℝ} {T : ℝ}
local notation "N" => gaussianReal 0 1

/-- Contrast against the specified normal truth. -/
theorem joint_diff (hb : Base b) (hT : 0 < T) (s : IIDSample P N)
    (n : ℕ) (ω : Ω) (m σ : ℝ) (t : Window) :
    jointLog hb hT n (fun i ↦ s.obs i ω) t (m,σ) -
      jointLog hb hT n (fun i ↦ s.obs i ω) lo (0,1) =
        jointGain hb hT s n ω m σ t := by
  rw [jointGain,← joint_gain hb hT s n ω (m,σ) t]
  have h : jointLog hb hT n (fun i ↦ s.obs i ω) lo (m,σ) -
      jointLog hb hT n (fun i ↦ s.obs i ω) lo (0,1) =
        sharpGain LocScale.Normal.loss s n ω m σ := by
    rw [joint_sharp,joint_sharp,← Finset.sum_sub_distrib,sharpGain]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp only [LocScale.Normal.loss,log_one,sub_zero,div_one]
    ring
  rw [← h]
  ring

/-- A single convex loss works for every location, positive scale and
sample outcome once the cutoff index is fixed. -/
theorem slice (hb : Base b) (hT : 0 < T) (s : IIDSample P N) :
    ∀ᶠ n in atTop, ∀ t : Window, ∃ g : ℝ → ℝ, ConvexOn ℝ univ g ∧
      ∀ (ω : Ω) (m σ : ℝ), 0 < σ →
        jointLog hb hT n (fun i ↦ s.obs i ω) t (m,σ) -
          jointLog hb hT n (fun i ↦ s.obs i ω) t (0,1) = sharpGain g s n ω m σ := by
  filter_upwards [(good_eventually hb T).choose_spec.2] with n hg t
  rcases (width_bounds hT t).1.eq_or_lt with hz|ht
  · refine ⟨LocScale.Normal.loss,LocScale.Normal.convex_loss,?_⟩
    intro ω m σ _
    rw [jointLog,jointLog,← Finset.sum_sub_distrib,sharpGain]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp only [row_zero hz.symm,LocScale.Normal.loss,log_one,sub_zero,div_one]
    ring
  have hc := zero_lt_one.trans_le (hg.cut _ ht (width_bounds hT t).2)
  refine ⟨_,UnivariateML.Huber.convex_rho hc.le,?_⟩
  intro ω m σ _
  rw [jointLog,jointLog,← Finset.sum_sub_distrib,sharpGain]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [row_eq hT hg ht,level,max_eq_right (hg.cut _ ht (width_bounds hT t).2),
    LeftHuberNormalExperiment.loss_identity hc,log_one,sub_zero,div_one]
  ring

end Asymptotics.HuberTail
end
