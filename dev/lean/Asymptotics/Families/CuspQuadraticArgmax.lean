module

public import Asymptotics.Basic.Limit
public import Asymptotics.Families.CuspRateTransfer

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.Cusp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The argmax transfer for a scalar LAN experiment does not need
differentiability at the maximizing observation knot. It compares a
near maximizer on growing compacts with the random Gaussian quadratic
oracle. -/
theorem quadratic_approx_linearization (L : ℕ→Ω→ℝ→ℝ) (a z : ℕ→Ω→ℝ)
    {J : ℝ} (hJ : 0<J)
    (ha : BoundedInProbability P a) (hz : BoundedInProbability P z)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | |a n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧ L n w (a n w)+ε<L n w t}) atTop (𝓝 0))
    (huniform : ∀ R>0, ∀ ε>0, Tendsto (fun n ↦ P {w |
       ∃ t : ℝ, |t|≤R ∧ ε ≤ |L n w t-(t*z n w-J*t^2/2)|}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ a n w-z n w/J) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.2 ⟨fun u hu ↦ Eventually.of_forall fun _ ↦ hu.trans_le bot_le,?_⟩
  intro η hη
  let η' := min 1 η/4
  have hη' : 0<η' := ENNReal.div_pos (lt_min (by norm_num) hη).ne' (by norm_num)
  obtain ⟨A,hA,hAt⟩ := ha η' hη'
  obtain ⟨B,hB,hBt⟩ := hz η' hη'
  let R := max 1 (max A (B/J))
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  let δ := J*ε^2/12
  have hδ : 0<δ := by dsimp [δ]; positivity
  filter_upwards [hAt,hBt,(hmax R hR δ hδ).eventually (Iio_mem_nhds hη'),
    (huniform R hR δ hδ).eventually (Iio_mem_nhds hη')] with n hAn hBn hMn hUn
  let AF : Set Ω := {w | A<‖a n w‖}
  let BF : Set Ω := {w | B<‖z n w‖}
  let MF : Set Ω := {w | |a n w|≤R ∧ ∃ t : ℝ, |t|≤R ∧ L n w (a n w)+δ<L n w t}
  let UF : Set Ω := {w | ∃ t : ℝ,|t|≤R ∧ δ ≤ |L n w t-(t*z n w-J*t^2/2)|}
  have hsub : {w | ε≤dist (a n w-z n w/J) 0} ⊆ ((AF∪BF)∪MF)∪UF := by
    intro w hw
    by_contra h
    simp only [mem_union,not_or] at h
    have h1 : |a n w|≤A := by simpa [AF,Real.norm_eq_abs,not_lt] using h.1.1.1
    have h2 : |z n w|≤B := by simpa [BF,Real.norm_eq_abs,not_lt] using h.1.1.2
    have h4 : ∀ t : ℝ,|t|≤R → |L n w t-(t*z n w-J*t^2/2)|<δ := by
      intro t ht
      exact lt_of_not_ge (fun ht' ↦ h.2 ⟨t,ht,ht'⟩)
    have ha' : |a n w|≤R := h1.trans ((le_max_left _ _).trans (le_max_right _ _))
    have hb' : |z n w/J|≤R := by
      rw [abs_div,abs_of_pos hJ]
      exact (div_le_div_of_nonneg_right h2 hJ.le).trans
        ((le_max_right _ _).trans (le_max_right _ _))
    have hM : L n w (z n w/J)≤L n w (a n w)+δ := le_of_not_gt (fun H ↦ h.1.2 ⟨ha',z n w/J,hb',H⟩)
    have hU1 := abs_lt.mp (h4 _ ha')
    have hU2 := abs_lt.mp (h4 _ hb')
    have H : J/2*(a n w-z n w/J)^2<3*δ := by
      have he : (z n w/J)*z n w-J*(z n w/J)^2/2-
          (a n w*z n w-J*(a n w)^2/2)=J/2*(a n w-z n w/J)^2 := by
        field_simp [hJ.ne']; ring
      linarith [he,hU1.2,hU2.1,hM]
    change ε≤dist (a n w-z n w/J) 0 at hw
    rw [Real.dist_eq,sub_zero] at hw
    have hsq := pow_le_pow_left₀ hε.le hw 2
    rw [sq_abs] at hsq
    dsimp [δ] at H
    nlinarith [mul_le_mul_of_nonneg_left hsq (show 0≤J/2 by positivity)]
  have htail : P {w | ε≤dist (a n w-z n w/J) 0} ≤ P AF+P BF+P MF+P UF := by
    calc
      _ ≤ P (((AF∪BF)∪MF)∪UF) := measure_mono hsub
      _ ≤ P ((AF∪BF)∪MF)+P UF := measure_union_le _ _
      _ ≤ (P (AF∪BF)+P MF)+P UF := add_le_add (measure_union_le _ _) le_rfl
      _ ≤ _ := add_le_add (add_le_add (measure_union_le AF BF) le_rfl) le_rfl
  have H : P AF+P BF+P MF+P UF < η'+η'+η'+η' :=
    ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hAn hBn) hMn) hUn
  have he : η'+η'+η'+η'=min 1 η := by
    rw [show η'+η'+η'+η'=4*η' by
      calc
        _ = (η'+η')+(η'+η') := by ac_rfl
        _ = (2:ℝ≥0∞)*(2*η') := by rw [two_mul (2*η'),two_mul η']
        _ = _ := by rw [← mul_assoc]; norm_num]
    dsimp [η']
    rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]
  exact htail.trans_lt (H.trans_le (he.le.trans (min_le_right _ _)))

/-- Exact maximizers. -/
theorem quadratic_argmax_linearization (L : ℕ→Ω→ℝ→ℝ) (a z : ℕ→Ω→ℝ)
    {J : ℝ} (hJ : 0<J)
    (ha : BoundedInProbability P a) (hz : BoundedInProbability P z)
    (hmax : Tendsto (fun n ↦ P {w | ¬ ∀ t : ℝ, L n w t≤L n w (a n w)}) atTop (𝓝 0))
    (huniform : ∀ R>0, ∀ ε>0, Tendsto (fun n ↦ P {w |
       ∃ t : ℝ, |t|≤R ∧ ε≤|L n w t-(t*z n w-J*t^2/2)|}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ a n w-z n w/J) atTop (fun _ ↦ 0) :=
  quadratic_approx_linearization L a z hJ ha hz (fun _ _ _ _ ↦
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hmax (fun _ ↦ zero_le)
      fun _ ↦ measure_mono fun _ ⟨_, t, _, ht⟩ hall ↦
        absurd (hall t) (not_le.mpr (by linarith))) huniform

end Asymptotics.Cusp
end
