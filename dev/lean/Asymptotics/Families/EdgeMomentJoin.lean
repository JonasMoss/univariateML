module

public import Asymptotics.Families.EdgeMomentSlope
public import Asymptotics.Families.EdgeCompactRadial
import Asymptotics.Families.BroadPower
import Asymptotics.Families.BroadStudent
import Asymptotics.Confine.Basic

set_option linter.style.header false

/-! # Uniform join improvement under a small displacement

Count the observations in [1, 2]. For nearby displacements and scales
their broad residuals lie in a fixed positive compact interval where
the loss derivative has a positive minimum. Every other observation
contributes a nonnegative increment by monotonicity.

## Deviations

The slope and the radius can depend on the fixed shape. Only the
clipped broad contribution is covered, before crossing losses and
the width penalty.
-/

public section

open Real Set MeasureTheory Filter Topology

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ} {φ g : ℝ → ℝ → ℝ} {c v : ℝ}

private theorem compact_secant (hv : 0 < v) (h : SmoothLoss φ g)
    (hp : ∀ x > 0, 0 < g v x) :
    ∃ m > 0, ∀ a b : ℝ, 1 / 4 ≤ a → b ≤ 6 → a ≤ b →
      m * (b - a) ≤ φ v b - φ v a := by
  have hg : ContinuousOn (g v) (Icc (1/4) 6) :=
    h.grad.comp (continuous_const.prodMk continuous_id).continuousOn
      (fun x hx ↦ ⟨hv, lt_of_lt_of_le (by norm_num) hx.1⟩)
  obtain ⟨x, hx, hmin⟩ := isCompact_Icc.exists_isMinOn
    (nonempty_Icc.mpr (by norm_num)) hg
  refine ⟨g v x, hp x (lt_of_lt_of_le (by norm_num) hx.1), ?_⟩
  intro a b ha hb hab
  rcases hab.eq_or_lt with rfl | hab
  · simp
  have ha' : 0 < a := by linarith
  have hc : ContinuousOn (φ v) (Icc a b) :=
    h.cont.comp (continuous_const.prodMk continuous_id).continuousOn
      (fun z hz ↦ ⟨hv, ha'.le.trans hz.1⟩)
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope (φ v) (g v) hab hc
    (fun z hz ↦ h.deriv v hv z (ha'.trans hz.1))
  apply (le_div_iff₀ (sub_pos.mpr hab)).mp
  rw [← he]
  exact hmin ⟨ha.trans hz.1.le, hz.2.le.trans hb⟩

private theorem count_pos (h : RadialLoss L (φ v) c) :
    0 < (halfLaw L c (Icc 1 2)).toReal := by
  let _ := h.probability
  apply ENNReal.toReal_pos _ (measure_ne_top _ _)
  have hm : Measurable (halfDensity L c) := by
    have he : halfDensity L c = fun x ↦ c * exp (-φ v x) := by
      funext x
      rw [halfDensity, h.rescale]
    rw [he]
    exact (continuous_const.mul (Real.continuous_exp.comp h.cont.neg)).measurable
  rw [halfLaw, withDensity_apply _ measurableSet_Icc, ← pos_iff_ne_zero,
    setLIntegral_pos_iff hm.ennreal_ofReal]
  have hs : Function.support (fun x ↦ ENNReal.ofReal (halfDensity L c x)) = univ :=
    eq_univ_of_forall fun _ ↦ (ENNReal.ofReal_pos.mpr (mul_pos h.peak (exp_pos _))).ne'
  rw [hs, univ_inter, Measure.restrict_apply measurableSet_Icc,
    inter_eq_left.mpr (show Icc (1 : ℝ) 2 ⊆ Ioi 0 from
      fun _ hx ↦ zero_lt_one.trans_le hx.1), Real.volume_Icc]
  norm_num

private theorem join_lower {m d e t : ℝ} (h : RadialLoss L (φ v) c)
    (hs : ∀ a b : ℝ, 1 / 4 ≤ a → b ≤ 6 → a ≤ b → m * (b - a) ≤ φ v b - φ v a)
    (hm : 0 < m) (hd : |d| ≤ 1 / 2) (he : |e| ≤ 1 / 2) (ht : |t| ≤ log 2)
    (hde : d ≤ e) (x : ℝ) :
    (Icc 1 2).indicator (fun _ ↦ (1 : ℝ)) x * (m / 2 * (e - d)) ≤
      broadGain (φ v) x e t - broadGain (φ v) x d t := by
  have ht' := Real.exp_pos t
  simp only [broadGain, add_sub_add_right_eq_sub, sub_sub_sub_cancel_left]
  by_cases hx : x ∈ Icc (1 : ℝ) 2
  · rw [indicator_of_mem hx, one_mul]
    have ht₁ : 1 / 2 ≤ exp t := by
      rw [one_div, ← exp_log (by norm_num : (0 : ℝ) < 2), ← exp_neg, exp_le_exp]
      exact (abs_le.mp ht).1
    have ht₂ := (le_log_iff_exp_le (by norm_num : (0 : ℝ) < 2)).mp (abs_le.mp ht).2
    have hxe : 0 ≤ x - e := by linarith [hx.1, (abs_le.mp he).2]
    rw [max_eq_left hxe, max_eq_left (show 0 ≤ x - d by linarith)]
    refine le_trans ?_ (hs _ _ ((le_div_iff₀ ht').mpr ?_) ((div_le_iff₀ ht').mpr ?_)
      (div_le_div_of_nonneg_right (by linarith) ht'.le))
    · rw [← sub_div, sub_sub_sub_cancel_left, div_mul_eq_mul_div, mul_div_assoc]
      apply mul_le_mul_of_nonneg_left _ hm.le
      exact div_le_div_of_nonneg_left (sub_nonneg.mpr hde) ht' ht₂
    · linarith [hx.1, (abs_le.mp he).2]
    · linarith [hx.2, (abs_le.mp hd).1]
  · rw [indicator_of_notMem hx, zero_mul]
    apply sub_nonneg.mpr
    exact h.mono (div_nonneg (le_max_right _ _) ht'.le) (div_nonneg (le_max_right _ _) ht'.le)
      (div_le_div_of_nonneg_right (max_le_max (by linarith) le_rfl) ht'.le)

theorem SmoothLoss.join_slope (h : SmoothLoss φ g) (hv : 0 < v)
    (hp : ∀ x > 0, 0 < g v x) (hr : RadialLoss L (φ v) c)
    (s : IIDSample P (halfLaw L c)) : JoinSlopeLaw s (φ v) := by
  let _ := hr.probability
  let H := (Icc (1 : ℝ) 2).indicator (fun _ ↦ (1 : ℝ))
  have hm : Measurable H := measurable_const.indicator measurableSet_Icc
  have hi : Integrable H (halfLaw L c) := (integrable_const _).indicator measurableSet_Icc
  let p := ∫ x, H x ∂halfLaw L c
  have hpos : 0 < p := by
    rw [show p = _ from integral_indicator_one measurableSet_Icc]
    exact count_pos hr
  let G := fun n ↦ {ω | p / 2 ≤ empiricalMean s H n ω}
  have hG (n : ℕ) : NullMeasurableSet (G n) P := by
    apply nullMeasurableSet_le aemeasurable_const
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have ht : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n := by
    filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
    exact (hω.eventually (lt_mem_nhds (half_lt_self hpos))).mono fun _ hn ↦ le_of_lt hn
  obtain ⟨m, hm', hs⟩ := compact_secant hv h hp
  refine ⟨p / 2 * (m / 2), by positivity, min (1 / 2) (log 2),
    lt_min (by norm_num) (log_pos (by norm_num)), ?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (nullEvent_failure hG ht) (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro d e t hd he ht' hde
  have hfreq : p / 2 ≤ empiricalMean s H n ω := hgood
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range
    (fun i ↦ H (s.obs i ω)), ← div_eq_inv_mul, le_div_iff₀ (Nat.cast_pos.mpr hn)] at hfreq
  rw [← Finset.sum_sub_distrib]
  calc
    _ = p / 2 * n * (m / 2 * (e - d)) := by ring
    _ ≤ (∑ i : Fin n, H (s.obs i ω)) * (m / 2 * (e - d)) :=
      mul_le_mul_of_nonneg_right hfreq (mul_nonneg (by positivity) (sub_nonneg.mpr hde))
    _ ≤ _ := by
      rw [Finset.sum_mul]
      exact Finset.sum_le_sum fun i _ ↦ join_lower hr hs hm' (le_min_iff.mp hd).1
        (le_min_iff.mp he).1 (le_min_iff.mp ht').2 hde (s.obs i ω)

theorem power_join_slope (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    JoinSlopeLaw s (powPhi v) :=
  power_smooth.join_slope hv (fun x hx ↦ by unfold powGrad; positivity) (power_radial hv) s

theorem student_join_slope (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    JoinSlopeLaw s (stuPhi v) :=
  student_smooth.join_slope hv (fun x hx ↦ by unfold stuGrad; positivity) (student_radial hv) s

end Asymptotics.ThinEdge
