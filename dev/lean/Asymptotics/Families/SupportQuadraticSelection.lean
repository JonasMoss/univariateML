module

public import Asymptotics.Families.SupportCompactSelector
public import Asymptotics.Families.SupportMixedFit

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SupportQuadraticSelection

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- An exact maximum of a unit-radius window centered on the oracle
inherits its scaled limit, and is an interior local maximum with
probability tending to one. The criterion is allowed to be unbounded
outside the window. All comparisons are on fixed bounded scaled sets. -/
theorem selected_max_limit {L C Q : ℕ → Ω → E → ℝ}
    {o m : ℕ → Ω → E} (ho : BoundedInProbability P o)
    {κ : ℝ} (hκ : 0<κ)
    (hquad : ∀ n w z, κ*‖z-o n w‖^2≤Q n w (o n w)-Q n w z)
    (hexp : ∀ M>0, ∀ δ>0, Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧
      δ≤|C n w z-Q n w z|}) atTop (𝓝 0))
    (heq : ∀ M>0, Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0))
    (hm : ∀ n, ∀ᵐ w ∂P, m n w∈Metric.closedBall (o n w) 1 ∧
      IsMaxOn (C n w) (Metric.closedBall (o n w) 1) (m n w)) :
    TendstoInMeasure P (fun n w ↦ m n w-o n w) atTop (fun _ ↦ 0) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
  have hcontrol (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
    rw [tendsto_order]
    refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
    intro η hη
    have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨R,hR,hTail⟩ := ho (η/3) hη3
    let M := R+2
    have hM : 0<M := by dsimp [M]; linarith
    let δ := κ*(min ε 1)^2/4
    have hδ : 0<δ := by dsimp [δ]; positivity [lt_min hε zero_lt_one]
    have hE := hexp M hM δ hδ
    have hL := heq M hM
    filter_upwards [hTail,hE.eventually (Iio_mem_nhds hη3),hL.eventually (Iio_mem_nhds hη3)] with n hT hE hL
    let A := {w | R<‖o n w‖}
    let B := {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-Q n w z|}
    let D := {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}
    have hsub : {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)} ≤ᵐ[P] (A∪B)∪D := by
      filter_upwards [hm n] with w hw hmBad
      by_contra hbad
      have hO : ‖o n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl h))
      have hnorm (z : E) (hz : z∈Metric.closedBall (o n w) 1) : ‖z‖≤M := by
        have h := norm_add_le (z-o n w) (o n w)
        rw [sub_add_cancel] at h
        have hz' : ‖z-o n w‖≤1 := by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hz
        dsimp [M]
        linarith
      have hCb (z : E) (hz : z∈Metric.closedBall (o n w) 1) :
          |C n w z-Q n w z|<δ :=
        lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨z,hnorm z hz,h⟩))
      have hEq (z : E) (hz : z∈Metric.closedBall (o n w) 1) : C n w z=L n w z := by
        by_contra h
        exact hbad (Or.inr ⟨z,hnorm z hz,h⟩)
      have hmax : C n w (o n w)≤C n w (m n w) :=
        hw.2 (Metric.mem_closedBall_self (by norm_num))
      have h1 := abs_lt.mp (hCb (m n w) hw.1)
      have h2 := abs_lt.mp (hCb (o n w) (Metric.mem_closedBall_self (by norm_num)))
      have hgap := hquad n w (m n w)
      have hdist : ‖m n w-o n w‖<min ε 1 := by
        by_contra! h
        have hs := pow_le_pow_left₀ (show 0≤min ε 1 from le_min hε.le zero_le_one) h 2
        have hκ' := mul_le_mul_of_nonneg_left hs hκ.le
        dsimp [δ] at *
        nlinarith [sq_nonneg (min ε 1)]
      have hlocal : IsLocalMax (L n w) (m n w) := by
        have hmax' : IsMaxOn (L n w) (Metric.closedBall (o n w) 1) (m n w) := by
          intro z hz
          change L n w z≤L n w (m n w)
          rw [← hEq z hz,← hEq _ hw.1]
          exact hw.2 hz
        apply hmax'.isLocalMax
        have hh : m n w∈Metric.ball (o n w) 1 := Metric.mem_ball.mpr
          (by simpa [dist_eq_norm] using hdist.trans_le (min_le_right _ _))
        exact mem_of_superset (Metric.isOpen_ball.mem_nhds hh) Metric.ball_subset_closedBall
      exact hmBad.elim (fun h ↦ (hdist.trans_le (min_le_left _ _)).not_ge h) (fun h ↦ h hlocal)
    have hP := (measure_mono_ae hsub).trans
      ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
    have hsum : P A+P B+P D<η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add hT hE) hL
      have he : η / 3 + η / 3 + η / 3 = η := by
        rw [← two_mul,← add_one_mul]
        norm_num
        rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]
      exact hh.trans_le he.le
    exact hP.trans_lt hsum
  constructor
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hcontrol ε hε)
      (fun _ ↦ bot_le)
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

theorem selected_max_limit_prob {L C Q : ℕ → Ω → E → ℝ}
    {o m : ℕ → Ω → E} (ho : BoundedInProbability P o)
    {κ : ℝ} (hκ : 0<κ)
    (hquad : ∀ n w z, κ*‖z-o n w‖^2≤Q n w (o n w)-Q n w z)
    (hexp : ∀ M>0, ∀ δ>0, Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧
      δ≤|C n w z-Q n w z|}) atTop (𝓝 0))
    (heq : ∀ M>0, Tendsto (fun n ↦ P {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}) atTop (𝓝 0))
    (hm : Tendsto (fun n ↦ P {w | ¬(m n w∈Metric.closedBall (o n w) 1 ∧
      IsMaxOn (C n w) (Metric.closedBall (o n w) 1) (m n w))}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ m n w-o n w) atTop (fun _ ↦ 0) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
  have hcontrol (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)}) atTop (𝓝 0) := by
    rw [tendsto_order]
    refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
    intro η hη
    have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨R,hR,hTail⟩ := ho (η/4) hη4
    let M := R+2
    have hM : 0<M := by dsimp [M]; linarith
    let δ := κ*(min ε 1)^2/4
    have hδ : 0<δ := by dsimp [δ]; positivity [lt_min hε zero_lt_one]
    have hE := hexp M hM δ hδ
    have hL := heq M hM
    filter_upwards [hTail,hE.eventually (Iio_mem_nhds hη4),hL.eventually (Iio_mem_nhds hη4),hm.eventually (Iio_mem_nhds hη4)] with n hT hE hL hMbad
    let A := {w | R<‖o n w‖}
    let B := {w | ∃ z,‖z‖≤M ∧ δ≤|C n w z-Q n w z|}
    let D := {w | ∃ z,‖z‖≤M ∧ C n w z≠L n w z}
    let H := {w | ¬(m n w∈Metric.closedBall (o n w) 1 ∧
      IsMaxOn (C n w) (Metric.closedBall (o n w) 1) (m n w))}
    have hsub : {w | ε≤‖m n w-o n w‖ ∨ ¬IsLocalMax (L n w) (m n w)} ⊆ ((A∪B)∪D)∪H := by
      intro w hmBad
      by_cases hw : w∈H
      · exact Or.inr hw
      · left
        have hw : m n w∈Metric.closedBall (o n w) 1 ∧
            IsMaxOn (C n w) (Metric.closedBall (o n w) 1) (m n w) := not_not.mp hw
        by_contra hbad
        have hO : ‖o n w‖≤R := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inl h))
        have hnorm (z : E) (hz : z∈Metric.closedBall (o n w) 1) : ‖z‖≤M := by
          have h := norm_add_le (z-o n w) (o n w)
          rw [sub_add_cancel] at h
          have hz' : ‖z-o n w‖≤1 := by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hz
          dsimp [M]
          linarith
        have hCb (z : E) (hz : z∈Metric.closedBall (o n w) 1) :
            |C n w z-Q n w z|<δ :=
          lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr ⟨z,hnorm z hz,h⟩))
        have hEq (z : E) (hz : z∈Metric.closedBall (o n w) 1) : C n w z=L n w z := by
          by_contra h
          exact hbad (Or.inr ⟨z,hnorm z hz,h⟩)
        have hmax : C n w (o n w)≤C n w (m n w) :=
          hw.2 (Metric.mem_closedBall_self (by norm_num))
        have h1 := abs_lt.mp (hCb (m n w) hw.1)
        have h2 := abs_lt.mp (hCb (o n w) (Metric.mem_closedBall_self (by norm_num)))
        have hgap := hquad n w (m n w)
        have hdist : ‖m n w-o n w‖<min ε 1 := by
          by_contra! h
          have hs := pow_le_pow_left₀ (show 0≤min ε 1 from le_min hε.le zero_le_one) h 2
          have hκ' := mul_le_mul_of_nonneg_left hs hκ.le
          dsimp [δ] at *
          nlinarith [sq_nonneg (min ε 1)]
        have hlocal : IsLocalMax (L n w) (m n w) := by
          have hmax' : IsMaxOn (L n w) (Metric.closedBall (o n w) 1) (m n w) := by
            intro z hz
            change L n w z≤L n w (m n w)
            rw [← hEq z hz,← hEq _ hw.1]
            exact hw.2 hz
          apply hmax'.isLocalMax
          have hh : m n w∈Metric.ball (o n w) 1 := Metric.mem_ball.mpr
            (by simpa [dist_eq_norm] using hdist.trans_le (min_le_right _ _))
          exact mem_of_superset (Metric.isOpen_ball.mem_nhds hh) Metric.ball_subset_closedBall
        exact hmBad.elim (fun h ↦ (hdist.trans_le (min_le_left _ _)).not_ge h) (fun h ↦ h hlocal)
    have hP := (measure_mono (μ:=P) hsub).trans
      ((measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _))
    have hsum : P A+P B+P D+P H<η := by
      have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hT hE) hL) hMbad
      have he : η/4+η/4+η/4+η/4=η := by
        rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul,← add_one_mul]
        norm_num
        rw [mul_comm (4:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)]
      exact hh.trans_le he.le
    exact hP.trans_lt hsum
  constructor
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hcontrol ε hε)
      (fun _ ↦ bot_le)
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

end Asymptotics.SupportQuadraticSelection
