module

public import Asymptotics.Families.EdgeBothFit
public import Asymptotics.Families.EdgeLineExist
import all Asymptotics.Families.EdgeShapeConsistent

set_option linter.style.header false

/-! # Local compactness when both moments are held

Inside a closed ball in physical coordinates, impose nonnegative narrow
width, the inclusive shape bound and equality with the local graph.
This gives a compact restriction even when the graph proposes some
infeasible shape values near truth.

## Deviations

Only the restriction near truth has to be a continuous graph. Its
behavior outside the ball is unrestricted.
-/

public section

open Set Filter Topology Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {v m : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}

theorem BothChart.compact (h : BothChart v S G) (hm : 0 < m) (hv : m ≤ v) :
    CompactRestriction v m S := by
  have hv' := hm.trans_le hv
  let p : ShapeTrial := (0, 0, 1, v⁻¹)
  let e := fun z : ShapeTrial ↦ (z.1, z.2.1)
  let J := fun z : ShapeTrial ↦ (e z, chart z)
  let diff := fun z : ShapeTrial ↦ chart z - G (e z)
  have ce : Continuous e := continuous_fst.prodMk continuous_snd.fst
  have hJ : J p = ((0, 0), (jointPoint v).truth) := by simp [J, e, chart, p, jointPoint]
  have cJ : ContinuousAt J p := ce.continuousAt.prodMk_nhds (chart_cont hv')
  have hj : ∀ᶠ z in 𝓝 p, 0 ≤ z.2.1 → (OnLine S z ↔ diff z = 0) := by
    have he := h.2.2
    rw [← hJ] at he
    filter_upwards [cJ.eventually he] with z hz ha
    exact (hz ha).trans sub_eq_zero.symm
  have he : ∀ᶠ z in 𝓝 p, ContinuousAt diff z ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧
      (0 ≤ z.2.1 → (OnLine S z ↔ diff z = 0)) := by
    filter_upwards [hj, continuousAt_snd.snd.fst.eventually (lt_mem_nhds one_pos),
      continuousAt_snd.snd.snd.eventually (lt_mem_nhds (inv_pos.mpr hv')),
      (ce.tendsto p).eventually (h.2.1.eventually (by norm_num))] with z hz hb ht hg
    refine ⟨ContinuousAt.sub ?_ (hg.continuousAt.comp ce.continuousAt), hb, ht, hz⟩
    unfold chart
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp'
    apply continuousAt_pi.mpr
    intro i
    fin_cases i
    · exact continuousAt_snd.snd.fst.log hb.ne'
    · exact continuousAt_snd.snd.snd.inv₀ ht.ne'
  obtain ⟨r, hr, hrb⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp he
  let B := Metric.closedBall p r ∩ {z : ShapeTrial | 0 ≤ z.2.1 ∧ z.2.2.2 ≤ m⁻¹}
  have hB : IsCompact B := (isCompact_closedBall p r).inter_right
    ((isClosed_le continuous_const continuous_snd.fst).inter
      (isClosed_le continuous_snd.snd.snd continuous_const))
  have cd : ContinuousOn diff B := fun _ hz ↦ (hrb hz.1).1.continuousWithinAt
  have ht := cd.preimage_isClosed_of_isClosed hB.isClosed (isClosed_singleton (x := 0))
  refine ⟨B ∩ diff ⁻¹' {0}, Metric.ball p r, hB.of_isClosed_subset ht inter_subset_left,
    Metric.isOpen_ball, ⟨⟨Metric.mem_closedBall_self hr.le, le_rfl, inv_anti₀ hm hv⟩,
      (hj.self_of_nhds le_rfl).mp ?_⟩, Metric.mem_ball_self hr, ?_, ?_⟩
  · change S 0 0 (chart p)
    rw [show chart p = (jointPoint v).truth from congrArg Prod.snd hJ]
    exact h.truth
  · rintro z ⟨⟨hz, ha, hm'⟩, hd⟩
    obtain ⟨_, hb, ht, heq⟩ := hrb hz
    exact ⟨⟨ha, hb.le, add_pos_of_nonneg_of_pos ha hb, ht.le, hm'⟩, hb, ht, (heq ha).mpr hd⟩
  · intro z hz hvz hs
    have hb := Metric.ball_subset_closedBall hz
    exact ⟨⟨hb, hvz.1, hvz.2.2.2.2⟩, ((hrb hb).2.2.2 hvz.1).mp hs⟩

end Asymptotics.ThinEdge
