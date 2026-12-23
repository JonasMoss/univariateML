module

public import Asymptotics.Families.FKMLFractionalPathAssembly
public import Asymptotics.Families.FKMLFractionalPathBall
public import Asymptotics.Families.FKMLFractionalPathNear
public import Asymptotics.Families.FKMLFractionalPathFar
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform FKML path estimates on a common neighborhood

The two endpoint bounds hold simultaneously over every sufficiently
small subset of the four-parameter chart. Reflection interchanges the
two coordinates in each pair and preserves the radius.

## Deviations
The radius is existential and depends on the two true shapes.
-/

public section
open Set
namespace Asymptotics.FKMLFractional

variable {t r : ℝ}

theorem path_estimate (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ ε : ℝ, 0 < ε ∧ PathEstimate t r (Metric.ball (truth t r) ε) := by
  obtain ⟨η,hη,ε,hε,hS⟩ := Path.ball ht hr
  exact ⟨ε,hε,Path.assembly ht hr hη hS (Path.path_compare_near ht hr hη)
    (Path.path_compare_far ht hr hη)⟩

private theorem restrict_path {S T : Set Chart} (hp : PathEstimate t r T) (hs : S ⊆ T) :
    PathEstimate t r S := by
  obtain ⟨C,η,hC,hη,G,hm,hi,hg,h⟩ := hp
  exact ⟨C,η,hC,hη,G,hm,hi,hg,fun q hq ↦ h q (hs hq)⟩

theorem path_pair (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ S ⊆ Metric.ball (truth t r) ε,
      PathEstimate t r S ∧ PathEstimate r t (flipSide '' S) := by
  obtain ⟨a,ha,h⟩ := path_estimate ht hr
  obtain ⟨b,hb,h'⟩ := path_estimate hr ht
  refine ⟨min a b,lt_min ha hb,fun S hs ↦
    ⟨restrict_path h (hs.trans (Metric.ball_subset_ball (min_le_left _ _))),restrict_path h' ?_⟩⟩
  rintro _ ⟨q,hq,rfl⟩
  have he : dist (flipSide q) (truth r t) = dist q (truth t r) := by
    simp only [dist_eq_norm, Prod.norm_def, Prod.fst_sub, Prod.snd_sub, flipSide,
      truth, Prod.fst_swap, Prod.snd_swap]
    rw [max_comm ‖q.1.2-0‖, max_comm ‖q.2.2-r‖]
  rw [Metric.mem_ball, he]
  exact (lt_min_iff.mp (Metric.mem_ball.mp (hs hq))).2

end Asymptotics.FKMLFractional
