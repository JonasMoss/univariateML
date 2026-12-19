module

public import Asymptotics.Families.HuberTailLikelihood
public import Asymptotics.Families.HuberTailShell
public import Asymptotics.Families.HuberTailShellDrift

set_option linter.style.header false

/-! # Excluding the far left of the normal Huber tail window

For sufficiently large cutoffs, the drift dominates the centered
fluctuations when the shift is sufficiently negative. The bound
allows an additional gain of one quarter of the rescaled tail energy.

## Deviations

Location and scale are fixed at standardized normal truth. Cutoffs
below a fixed positive threshold require a separate argument.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments LeftHuberNormalExperiment

variable {b : ℕ → ℝ}
local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem cutoff_energy_limit (hb : Base b) (A : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ) / weight (cutoff (b n) A)) atTop (𝓝 (exp (-A))) := by
  have hπ : 0 < sqrt (2*π) := by positivity
  have h := (shift_scale hb A).div_const (sqrt (2*π))
  rw [mul_div_cancel_left₀ _ hπ.ne'] at h
  apply h.congr'
  filter_upwards [((cutoff_limit A).comp hb.1).eventually (eventually_gt_atTop 0)] with n hn
  simp only [Function.comp_apply] at hn
  rw [weight,neg_div,exp_neg]
  field_simp

/-- Every cutoff at or below the chosen shift has large rescaled energy. -/
theorem left_energy (hb : Base b) (B : ℝ) :
    ∃ A : ℝ, ∀ᶠ n : ℕ in atTop, ∀ a : ℝ, 0 < a → b n * (a - b n) ≤ A →
      B < (n:ℝ) / weight a := by
  obtain ⟨t,ht⟩ := (tendsto_exp_atTop.eventually (eventually_gt_atTop B)).exists
  refine ⟨-t,?_⟩
  have h := cutoff_energy_limit hb (-t)
  rw [neg_neg] at h
  filter_upwards [hb.1.eventually (eventually_gt_atTop 0),
    h.eventually (lt_mem_nhds ht)] with n hn he a ha hA
  have hu : a ≤ cutoff (b n) (-t) := by
    rw [cutoff,← sub_le_iff_le_add',le_div_iff₀ hn,mul_comm]
    exact hA
  have hw := weight_strict.monotoneOn ha.le (ha.le.trans hu) hu
  exact he.trans_le (div_le_div_of_nonneg_left (Nat.cast_nonneg _)
    (by unfold weight; positivity) hw)

/-- Exact decomposition using the normalized Huber density. -/
theorem sum_gain (s : IIDSample P N) (n : ℕ) (ω : Ω) {a : ℝ} (ha : 0 < a) :
    (∑ i ∈ Finset.range n, gain a (s.obs i ω)) =
      fluctuation s n ω a + (n:ℝ) * ((∫ z,bump a z ∂N) - log (Z a)) := by
  simp only [gain_eq ha,fluctuation,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul]
  ring

variable [IsProbabilityMeasure P]

theorem cutoff_escape_penalty (hb : Base b) (s : IIDSample P N) :
    ∃ a₀ : ℝ, 0 < a₀ ∧ ∀ W : ℝ, ∀ η : ℝ≥0∞, 0 < η → ∃ A : ℝ, ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ a : ℝ, a₀ ≤ a ∧ b n * (a - b n) ≤ A ∧
        -W ≤ (∑ i ∈ Finset.range n, gain a (s.obs i ω)) + (n:ℝ)/weight a/4} < η := by
  obtain ⟨d,hd,hd'⟩ := shell_drift
  obtain ⟨u,hu,hu'⟩ := fluctuation_bound s (by norm_num : (0:ℝ)<1/2)
  refine ⟨max d u,lt_max_of_lt_left hd,?_⟩
  intro W η hη
  obtain ⟨M,_,hm⟩ := hu' η hη
  obtain ⟨A,hA⟩ := left_energy hb (max M (4*W))
  refine ⟨A,?_⟩
  filter_upwards [hA,hm] with n hn he
  refine (measure_mono ?_).trans_lt he
  rintro ω ⟨a,ha,hb',hw⟩
  obtain ⟨ha₁,ha₂⟩ := max_le_iff.mp ha
  have hp := hd.trans_le ha₁
  obtain ⟨hm',hw'⟩ := max_lt_iff.mp (hn a hp hb')
  refine ⟨a,ha₂,?_⟩
  rw [max_eq_right hm'.le]
  apply le_trans _ (le_abs_self _)
  rw [sum_gain s n ω hp] at hw
  have h := mul_le_mul_of_nonneg_left (hd' a ha₁) (Nat.cast_nonneg (α:=ℝ) n)
  rw [← mul_div_assoc,mul_neg_one,neg_div] at h
  unfold Z at hw
  linarith only [hw,h,hw']

theorem cutoff_escape (hb : Base b) (s : IIDSample P N) :
    ∃ a₀ : ℝ, 0 < a₀ ∧ ∀ W : ℝ, ∀ η : ℝ≥0∞, 0 < η → ∃ A : ℝ, ∀ᶠ n : ℕ in atTop,
      P {ω | ∃ a : ℝ, a₀ ≤ a ∧ b n * (a - b n) ≤ A ∧
        -W ≤ ∑ i ∈ Finset.range n, gain a (s.obs i ω)} < η := by
  obtain ⟨d,hd,h⟩ := cutoff_escape_penalty hb s
  refine ⟨d,hd,?_⟩
  intro W η hη
  obtain ⟨A,hA⟩ := h W η hη
  refine ⟨A,?_⟩
  filter_upwards [hA] with n hn
  refine (measure_mono ?_).trans_lt hn
  rintro ω ⟨a,ha,hs,hw⟩
  have hp := hd.trans_le ha
  exact ⟨a,ha,hs,hw.trans (le_add_of_nonneg_right (by unfold weight; positivity))⟩

end Asymptotics.HuberTail
end
