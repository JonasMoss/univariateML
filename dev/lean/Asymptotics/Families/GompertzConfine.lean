module

public import Asymptotics.Families.Gompertz
public import Asymptotics.Families.ConcaveConfine

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform separation on the entire free domain, including the
exponential face, using concavity to extend a compact sphere argument. -/
theorem full_domain_excludes {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s clippedLog p)
      (domain ∩ {q | ε ≤ dist q p}) δ := by
  have hb : 0 < p 1 := hp
  let r := min ε (p 1/2)
  have hr : 0 < r := lt_min hε (by positivity)
  have hrp : r < p 1 := (min_le_right _ _).trans_lt (by linarith)
  obtain ⟨δ,hδ,hE⟩ := sphere_excludes hp s hr hrp
  have he := excludes_outside_ball_of_concave s hp clippedLog_concave hr hδ
    (hE.mono (show domain ∩ Metric.sphere p r ⊆ Metric.sphere p r from inter_subset_right) le_rfl)
  refine ⟨δ,hδ,he.mono ?_ le_rfl⟩
  intro q hq
  exact ⟨hq.1,show r ≤ dist q p from (min_le_left ε (p 1/2)).trans hq.2⟩

theorem consistent_of_gap {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap s clippedLog p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=domain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n ω hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes hp s hε

end Asymptotics.Gompertz

end
