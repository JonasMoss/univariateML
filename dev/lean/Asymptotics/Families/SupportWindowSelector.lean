module

public import Asymptotics.Families.SupportCompactSelector
public import Asymptotics.Families.SupportQuadraticSelection

set_option linter.style.header false
@[expose] public section

open Set Filter Topology MeasureTheory
open scoped ENNReal
namespace Asymptotics.SupportWindowSelector

variable {D E : Type*} [TopologicalSpace D] [MeasurableSpace D] [OpensMeasurableSpace D]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- A continuous criterion can be selected measurably on a moving,
data-dependent compact ball. The centre and radius need only be supplied
as measurable extra data; continuity in them is not assumed of the
statistical oracle itself. -/
theorem exists_window_selector {L : D→E→ℝ} (hL : Continuous (fun x : D×E ↦ L x.1 x.2)) :
    ∃ a : (D×E×ℝ)→E, Measurable a ∧
      ∀ d o r, 0<r → a (d,o,r)∈Metric.closedBall o r ∧
        IsMaxOn (L d) (Metric.closedBall o r) (a (d,o,r)) := by
  let F (z : D×E×ℝ) (v : E) := L z.1 (z.2.1+z.2.2•v)
  have hF : Continuous (fun z : (D×E×ℝ)×E ↦ F z.1 z.2) := by
    exact hL.comp (show Continuous (fun z : (D×E×ℝ)×E ↦ (z.1.1,z.1.2.1+z.1.2.2•z.2)) by fun_prop)
  obtain ⟨a,ha,hmax⟩ := SupportCompactSelector.exists_measurable_argmax
    (D:=D×E×ℝ) (E:=E) (K:=Metric.closedBall 0 1) (isCompact_closedBall _ _)
      ⟨0,Metric.mem_closedBall_self zero_le_one⟩ hF
  let b (z : D×E×ℝ) := z.2.1+z.2.2•a z
  have hb : Measurable b := measurable_fst.comp measurable_snd |>.add
    ((measurable_snd.comp measurable_snd).smul ha)
  refine ⟨b,hb,fun d o r hr ↦ ?_⟩
  have H := hmax (d,o,r)
  have he : ‖a (d,o,r)‖≤1 := by simpa [Metric.mem_closedBall,dist_zero_right] using H.1
  refine ⟨?_,?_⟩
  · rw [Metric.mem_closedBall,dist_eq_norm]
    change ‖o+r•a (d,o,r)-o‖≤r
    rw [add_sub_cancel_left,norm_smul,Real.norm_of_nonneg hr.le]
    exact mul_le_of_le_one_right hr.le he
  · intro v hv
    let w := r⁻¹•(v-o)
    have hw : w∈Metric.closedBall (0:E) 1 := by
      rw [Metric.mem_closedBall,dist_zero_right]
      unfold w
      rw [norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hr.le),← div_eq_inv_mul]
      apply (div_le_one hr).mpr
      simpa [Metric.mem_closedBall,dist_eq_norm] using hv
    have he : o+r•w=v := by
      unfold w
      rw [smul_smul,mul_inv_cancel₀ hr.ne',one_smul,add_comm,sub_add_cancel]
    have hh := H.2 hw
    change L d (o+r•w)≤ L d (b (d,o,r)) at hh
    rwa [he] at hh

end Asymptotics.SupportWindowSelector
