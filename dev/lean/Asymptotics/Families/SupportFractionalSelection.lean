module

public import Asymptotics.Families.SupportQuadraticSelection

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SupportFractionalSelection

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- Comparison with an oracle-centered, random feasible window. Its
radius and the oracle curvature are bounded away from zero in
probability, not necessarily by deterministic constants. -/
theorem selected_max_limit {L Q : ℕ → Ω → E → ℝ}
    {o m : ℕ → Ω → E} {a : ℕ → Ω → ℝ}
    (hradius : ∀ η : ℝ≥0∞,0<η → ∃ δ>0, ∀ᶠ n in atTop,
      P {w | a n w≤δ}<η)
    (hgap : ∀ η : ℝ≥0∞,0<η → ∃ κ>0, ∀ᶠ n in atTop,
      P {w | ∃ z∈Metric.closedBall (o n w) (a n w),
        Q n w (o n w)-Q n w z<κ*‖z-o n w‖^2}<η)
    (hexp : ∀ δ>0,Tendsto (fun n ↦ P {w | ∃ z∈Metric.closedBall (o n w) (a n w),
      δ≤|L n w z-Q n w z|}) atTop (𝓝 0))
    (hm : Tendsto (fun n ↦ P {w | ¬(m n w∈Metric.closedBall (o n w) (a n w) ∧
      IsMaxOn (L n w) (Metric.closedBall (o n w) (a n w)) (m n w))}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ m n w-o n w) atTop (fun _ ↦ 0) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
  have hcontrol (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
    rw [tendsto_order]
    refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
    intro η hη
    have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨b,hb,hB⟩ := hradius (η/4) hη4
    obtain ⟨κ,hκ,hK⟩ := hgap (η/4) hη4
    let δ := κ*(min ε b)^2/4
    have hδ : 0<δ := by dsimp [δ]; positivity [lt_min hε hb]
    filter_upwards [hB,hK,(hexp δ hδ).eventually (Iio_mem_nhds hη4),
      hm.eventually (Iio_mem_nhds hη4)] with n hB hK hE hMbad
    let A := {w | a n w≤b}
    let B := {w | ∃ z∈Metric.closedBall (o n w) (a n w),
        Q n w (o n w)-Q n w z<κ*‖z-o n w‖^2}
    let D := {w | ∃ z∈Metric.closedBall (o n w) (a n w),δ≤|L n w z-Q n w z|}
    let H := {w | ¬(m n w∈Metric.closedBall (o n w) (a n w) ∧
      IsMaxOn (L n w) (Metric.closedBall (o n w) (a n w)) (m n w))}
    have hsub : {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)}⊆((A∪B)∪D)∪H := by
      intro w hw
      by_contra hbad
      have hA : b<a n w := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inl (Or.inl h)))
      have hM : m n w∈Metric.closedBall (o n w) (a n w) ∧
          IsMaxOn (L n w) (Metric.closedBall (o n w) (a n w)) (m n w) :=
        not_not.mp fun h ↦ hbad (Or.inr h)
      have hG : κ*‖m n w-o n w‖^2≤Q n w (o n w)-Q n w (m n w) :=
        le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl (Or.inr ⟨_,hM.1,h⟩)))
      have hC (z : E) (hz : z∈Metric.closedBall (o n w) (a n w)) : |L n w z-Q n w z|<δ :=
        lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨z,hz,h⟩))
      have hO : o n w∈Metric.closedBall (o n w) (a n w) :=
        Metric.mem_closedBall_self (hb.trans hA).le
      have hmax : L n w (o n w)≤L n w (m n w) := hM.2 hO
      have h1 := abs_lt.mp (hC (m n w) hM.1)
      have h2 := abs_lt.mp (hC (o n w) hO)
      have hdist : ‖m n w-o n w‖<min ε b := by
        by_contra! h
        have hs := pow_le_pow_left₀ (show 0≤min ε b from le_min hε.le hb.le) h 2
        have hκ' := mul_le_mul_of_nonneg_left hs hκ.le
        dsimp [δ] at *
        nlinarith [sq_nonneg (min ε b)]
      have hlocal : IsLocalMax (L n w) (m n w) := by
        apply hM.2.isLocalMax
        have hh : m n w∈Metric.ball (o n w) (a n w) := Metric.mem_ball.mpr
          (by simpa [dist_eq_norm] using (hdist.trans_le (min_le_right _ _)).trans hA)
        exact mem_of_superset (Metric.isOpen_ball.mem_nhds hh) Metric.ball_subset_closedBall
      exact hw.elim (fun h ↦ (hdist.trans_le (min_le_left _ _)).not_ge h) (fun h ↦ h hlocal)
    have hP := (measure_mono (μ:=P) hsub).trans
      ((measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
    have hsum : P A+P B+P D+P H<η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hB hK) hE) hMbad
      have he : η/4+η/4+η/4+η/4=η := by
        rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
        norm_num
        rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
      exact hh.trans_le he.le
    exact hP.trans_lt hsum
  constructor
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hcontrol ε hε) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro w hw
    change ε≤‖m n w-o n w-0‖ at hw
    rw [sub_zero] at hw
    exact Or.inl hw
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (hcontrol 1 one_pos) (fun _ ↦ bot_le)
    intro n
    exact measure_mono fun w hw ↦ Or.inr hw

end Asymptotics.SupportFractionalSelection
