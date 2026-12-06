module

public import Asymptotics.Families.CuspCriticalRateTools
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.Cusp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem power_rate_boundedInProbability {q θ : ℝ} (hq : 0<q)
    {m : EstimatorSequence Ω ℝ}
    (hrate : ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|m.estimate n w-θ|^q}<η) :
    BoundedInProbability P (fun (n:ℕ) w ↦ (n:ℝ)^q⁻¹*(m.estimate n w-θ)) := by
  intro η hη
  obtain ⟨M,hM,h⟩ := hrate η hη
  refine ⟨M^q⁻¹,rpow_nonneg hM.le _,?_⟩
  filter_upwards [h] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change M^q⁻¹<‖(n:ℝ)^q⁻¹*(m.estimate n w-θ)‖ at hw
  rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (rpow_nonneg (Nat.cast_nonneg n) _)] at hw
  have hh := rpow_lt_rpow (rpow_nonneg hM.le _) hw hq
  rw [rpow_inv_rpow hM.le hq.ne',mul_rpow (rpow_nonneg (Nat.cast_nonneg n) _) (abs_nonneg _),
    rpow_inv_rpow (Nat.cast_nonneg n) hq.ne'] at hh
  exact hh

theorem bounded_mul_vanishing {G : ℕ → Ω → ℝ} (hG : BoundedInProbability P G)
    {a : ℕ → ℝ} (ha : Tendsto a atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ a n*G n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  refine tendsto_order.2 ⟨fun u hu ↦ Eventually.of_forall fun _ ↦ hu.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hG η hη
  have he : 0<ε/(R+1) := by positivity
  have ha' : Tendsto (fun n ↦ |a n|) atTop (𝓝 0) := by simpa using ha.abs
  have ht := ha'.eventually (Iio_mem_nhds he)
  filter_upwards [hRt,ht] with n hn ht
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change ε≤dist (a n*G n w) 0 at hw
  rw [Real.dist_eq,sub_zero,abs_mul] at hw
  change R<‖G n w‖
  rw [Real.norm_eq_abs]
  by_contra! h
  have h1 := mul_le_mul_of_nonneg_left h (abs_nonneg (a n))
  have h2 := mul_lt_mul_of_pos_right ht (show 0<R+1 by positivity)
  have heq : ε/(R+1)*(R+1)=ε := by field_simp
  rw [heq] at h2
  nlinarith [abs_nonneg (a n)]

/-- A strict subcritical location rate makes the root-n join error
negligible. -/
theorem subcritical_rootN_negligible {q θ : ℝ} (hq : 0<q) (hq2 : q<2)
    {m : EstimatorSequence Ω ℝ}
    (hrate : ∀ η : ℝ≥0∞, 0<η → ∃ M>0, ∀ᶠ n : ℕ in atTop,
      P {w | M<(n:ℝ)*|m.estimate n w-θ|^q}<η) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-θ))
      atTop (fun _ ↦ 0) := by
  have hG := power_rate_boundedInProbability hq hrate
  have he : 1/2-q⁻¹<0 := by
    have h := (lt_div_iff₀ hq).mpr (show (1/2:ℝ)*q<1 by linarith)
    simpa [one_div] using sub_neg.mpr h
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)^(1/2-q⁻¹)) atTop (𝓝 0) :=
    by simpa only [neg_neg,Function.comp_def] using (tendsto_rpow_neg_atTop (neg_pos.mpr he)).comp tendsto_natCast_atTop_atTop
  have h := bounded_mul_vanishing hG ht
  apply h.congr' _ (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply ae_of_all
  intro w
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  change (n:ℝ)^(1/2-q⁻¹)*((n:ℝ)^q⁻¹*(m.estimate n w-θ)) = _
  rw [← mul_assoc,← rpow_add hn0,show 1/2-q⁻¹+q⁻¹=1/2 by ring,← sqrt_eq_rpow]

theorem critical_rootN_negligible {θ : ℝ} {m : EstimatorSequence Ω ℝ}
    (hrate : BoundedInProbability P (fun (n:ℕ) w ↦ sqrt ((n:ℝ)*log n)*(m.estimate n w-θ))) :
    TendstoInMeasure P (fun (n:ℕ) w ↦ sqrt (n:ℝ)*(m.estimate n w-θ))
      atTop (fun _ ↦ 0) := by
  have ht : Tendsto (fun n : ℕ ↦ (sqrt (log n))⁻¹) atTop (𝓝 0) :=
    (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop
  have h := bounded_mul_vanishing hrate ht
  apply h.congr' _ (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  apply ae_of_all
  intro w
  have hn0 : 0≤(n:ℝ) := Nat.cast_nonneg _
  have hln : 0<log (n:ℝ) := log_pos (by exact_mod_cast (show 1<n by omega))
  rw [sqrt_mul hn0]
  field_simp [(sqrt_pos_of_pos hln).ne']

end Asymptotics.Cusp
end
