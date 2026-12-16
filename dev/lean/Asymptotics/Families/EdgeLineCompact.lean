module

public import Asymptotics.Families.EdgeLineFit
public import Asymptotics.Families.EdgeInteriorExist
import all Asymptotics.Families.EdgeShapeConsistent

set_option linter.style.header false

/-! # Compact local restrictions for free shape

The restriction gives a continuous equation for log broad width near
truth. Mapping a compact neighborhood of join, width and shape through
that equation gives a compact set of physical trials containing every
nearby constrained candidate.

## Deviations

Only the local restriction must be a graph. Far from truth there is
no uniqueness, measurability or closedness requirement.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

variable {v m : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

def OnLine (S : ℝ → ℝ → JointParam → Prop) (z : ShapeTrial) : Prop :=
  S z.1 z.2.1 (WithLp.toLp 2 ![log z.2.2.1, z.2.2.2⁻¹])

theorem onLine_trial {n : ℕ} {D A c : ℝ} {r : JointParam} :
    OnLine S (shapeTrial v c n D A r) ↔
      S (D / (n * c)) (A / n) (jointTrial v n r) := by
  change S _ _ (chart (shapeTrial v c n D A r)) ↔ _
  rw [chart_shapeTrial]
  rfl

theorem LineChart.compact (h : LineChart v S G) (hm : 0 < m) (hv : m ≤ v) :
    ∃ T U : Set ShapeTrial, IsCompact T ∧ IsOpen U ∧
      (0, 0, 1, v⁻¹) ∈ T ∧ (0, 0, 1, v⁻¹) ∈ U ∧
      (∀ z ∈ T, ValidShape m z ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧ OnLine S z) ∧
      (∀ z ∈ U, ValidShape m z → OnLine S z → z ∈ T) := by
  have hv' := hm.trans_le hv
  let p : ShapeTrial := (0, 0, 1, v⁻¹)
  let t : LinePoint := ((0, 0), v)
  let F := fun y : LinePoint ↦ (y.1.1, y.1.2, exp (G y), y.2⁻¹)
  let R := fun z : ShapeTrial ↦ ((z.1, z.2.1), z.2.2.2⁻¹)
  let J := fun z : ShapeTrial ↦ ((z.1, z.2.1), chart z)
  have hF : F t = p := by simp [F, p, t, h.1]
  have hR : R p = t := by simp [R, p, t]
  have hJ : J p = ((0, 0), (jointPoint v).truth) := by simp [J, chart, p, jointPoint]
  have cJ : ContinuousAt J p := (continuousAt_fst.prodMk_nhds continuousAt_snd.fst).prodMk_nhds
    (chart_cont hv')
  have cR : ContinuousAt R p := (continuousAt_fst.prodMk_nhds continuousAt_snd.fst).prodMk_nhds
    (continuousAt_snd.snd.snd.inv₀ (inv_ne_zero hv'.ne'))
  have cF : ContinuousAt F t := by
    have hc : ContinuousAt G t := h.2.1.continuousAt
    have hp : t.2 ≠ 0 := hv'.ne'
    unfold F
    fun_prop (disch := assumption)
  have hj : ∀ᶠ z in 𝓝 p, 0 ≤ z.2.1 →
      (OnLine S z ↔ log z.2.2.1 = G (R z)) := by
    have he := h.2.2
    rw [← hJ] at he
    exact cJ.eventually he
  obtain ⟨r, hr, hball⟩ := Metric.nhds_basis_closedBall.eventually_iff.mp
    ((h.2.1.eventually (by norm_num)).and
      (cF.eventually (show ∀ᶠ z in 𝓝 (F t), 0 ≤ z.2.1 →
         (OnLine S z ↔ log z.2.2.1 = G (R z)) from hF.symm ▸ hj)))
  let B := Metric.closedBall t r ∩ {y : LinePoint | 0 ≤ y.1.2 ∧ m ≤ y.2}
  have hB : IsCompact B := (isCompact_closedBall t r).inter_right
    ((isClosed_le continuous_const continuous_fst.snd).inter
      (isClosed_le continuous_const continuous_snd))
  have hb : t ∈ B := ⟨Metric.mem_closedBall_self hr.le, le_rfl, hv⟩
  have hc : ContinuousOn F B := by
    intro y hy
    have cG := (hball hy.1).1.continuousAt
    exact (show ContinuousAt F y from by
      have hp := (hm.trans_le hy.2.2).ne'
      unfold F
      fun_prop (disch := assumption)).continuousWithinAt
  have hu : ∀ᶠ z in 𝓝 p, R z ∈ Metric.ball t r ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧
      (0 ≤ z.2.1 → (OnLine S z ↔ log z.2.2.1 = G (R z))) :=
    (cR.eventually (show Metric.ball t r ∈ 𝓝 (R p) by rw [hR]; exact Metric.ball_mem_nhds _ hr)).and
      ((continuousAt_snd.snd.fst.eventually (lt_mem_nhds one_pos)).and
        ((continuousAt_snd.snd.snd.eventually (lt_mem_nhds (inv_pos.mpr hv'))).and hj))
  obtain ⟨U, hU, ho, hmU⟩ := mem_nhds_iff.mp hu
  refine ⟨F '' B, U, hB.image_of_continuousOn hc, ho, ⟨_, hb, hF⟩, hmU, ?_, ?_⟩
  · rintro _ ⟨y, hy, rfl⟩
    obtain ⟨hay, hmy⟩ := hy.2
    have hp := inv_pos.mpr (hm.trans_le hmy)
    refine ⟨⟨hay, (exp_pos _).le, add_pos_of_nonneg_of_pos hay (exp_pos _), hp.le,
      inv_anti₀ hm hmy⟩, exp_pos _, hp, ((hball hy.1).2 hay).mpr ?_⟩
    simp [F, R]
  · intro z hz hvz hs
    obtain ⟨hy, hzb, hzt, he⟩ := hU hz
    refine ⟨R z, ⟨Metric.ball_subset_closedBall hy, hvz.1,
      (le_inv_comm₀ hzt hm).mp hvz.2.2.2.2⟩, ?_⟩
    have hlog := (he hvz.1).mp hs
    unfold F
    rw [← hlog]
    simp [R, exp_log hzb]

end Asymptotics.ThinEdge
