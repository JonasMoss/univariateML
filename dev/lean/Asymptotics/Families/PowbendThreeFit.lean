module

public import Asymptotics.Families.PowbendThreeDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical score inversion and exact zero events

On either side of the one-sided likelihood contact test, the
scaled cutoff is close to a projected rank score. A second scalar
comparison preserves the exact zero event. This avoids taking a
probability limit at the atom of the projected law.

## Deviations

The transfer requires tight scaled cutoff and exponent estimates
and high-probability slice maximization. The applications supply
these bounds for the held and fitted exponent cases.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

def positive (z : ℝ) := max 0 (-z) / J

/-- A continuous-score proxy on each of the two contact events. -/
def flag (n : ℕ) (z w : ℝ) := if w = 0 then max 0 z else min (-(rank n)⁻¹) z

theorem flag_nonneg (n : ℕ) (z w : ℝ) : 0 ≤ flag n z w ↔ w = 0 := by
  unfold flag
  split
  · exact iff_of_true (le_max_left _ _) (by assumption)
  exact iff_of_false (not_le.mpr ((min_le_left _ _).trans_lt
    (neg_neg_of_pos (inv_pos.mpr (rank_pos n))))) (by assumption)

theorem inversion {s t R : ℝ} (x : Fin n → ℕ) (hn : 1 < n) (hs : 2 < s) (ht : 0 ≤ t)
    (hm : IsMaxOn (objective s x) (Ici 0) t)
    (h₀ : |gap n s 0 - criticalScale n * 0 * J| ≤ R)
    (hw : |gap n s t - criticalScale n * t * J| ≤ R) :
    let z := (total x - n * mean 3 0) / criticalScale n
    |criticalScale n * t - positive z| ≤ R / J ∧
      |flag n z t - z| ≤ R + (rank n)⁻¹ := by
  intro z
  have hJ := J_pos
  have hR := (abs_nonneg _).trans hw
  have hr := inv_pos.mpr (rank_pos n)
  have he : z + gap n s 0 = (total x - n * mean s 0) / criticalScale n := by
    unfold z gap
    ring
  rw [mul_zero,zero_mul,sub_zero,abs_le] at h₀
  have hsc := scale_pos hn
  have hT := mul_nonneg hsc.le ht
  have hp : criticalScale n * t * J ≥ 0 := mul_nonneg hT hJ.le
  rw [positive,show criticalScale n*t - max 0 (-z)/J =
    (criticalScale n*t*J - max 0 (-z))/J by field_simp,abs_div,abs_of_pos hJ,
    div_le_div_iff_of_pos_right hJ,abs_le,abs_le]
  rcases ht.eq_or_lt with ht'|ht'
  · subst t
    have hz := div_nonneg (sub_nonneg.mpr (contact hs x hm)) hsc.le
    rw [← he] at hz
    rw [flag,ite_eq_left rfl,mul_zero]
    rcases le_total 0 z with hz'|hz'
    · rw [max_eq_right hz',max_eq_left (neg_nonpos.mpr hz')]
      constructor <;> constructor <;> linarith
    rw [max_eq_left hz',max_eq_right (neg_nonneg.mpr hz')]
    constructor <;> constructor <;> linarith
  obtain ⟨hu,hv⟩ := positive_fit hs x (by omega) ht' hm
  have hz := div_neg_of_neg_of_pos (sub_neg.mpr hv) hsc
  rw [← he] at hz
  have he' : z = -gap n s t := by unfold z gap; rw [hu]; ring
  rw [abs_le] at hw
  rw [flag,ite_eq_right ht'.ne']
  rcases le_total 0 z with hz'|hz'
  · rw [max_eq_left (neg_nonpos.mpr hz')]
    rw [min_eq_left (show -(rank n)⁻¹ ≤ z by linarith)]
    constructor <;> constructor <;> linarith
  rw [max_eq_right (neg_nonneg.mpr hz')]
  rcases le_total (-(rank n)⁻¹) z with h|h
  · rw [min_eq_left h]
    constructor <;> constructor <;> linarith
  rw [min_eq_right h]
  constructor <;> constructor <;> linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {sample : IIDSample P μ} {S W : ℕ → Ω → ℝ}

structure Fit (sample : IIDSample P μ) (S W : ℕ → Ω → ℝ) : Prop where
  measurable : ∀ n, AEMeasurable (W n) P
  exponent : BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * (S n ω - 3))
  cutoff : BoundedInProbability P (fun n ω ↦ criticalScale n * W n ω)
  valid : Tendsto (fun n ↦ P {ω | ¬(0 ≤ W n ω ∧ (2 < S n ω →
    IsMaxOn (objective (S n ω) (data sample n ω)) (Ici 0) (W n ω)))}) atTop (𝓝 0)

theorem Fit.approx (h : Fit sample S W) (E : ℕ → Ω → ℝ) (r : ℕ → ℝ → ℝ)
    (hr : ∀ R, Tendsto (fun n ↦ r n R) atTop (𝓝 0))
    (he : ∀ n > 1, ∀ R, ∀ ω, 2 < S n ω → 0 ≤ W n ω →
      IsMaxOn (objective (S n ω) (data sample n ω)) (Ici 0) (W n ω) →
      |gap n (S n ω) 0 - criticalScale n * 0 * J| ≤ rem n R →
      |gap n (S n ω) (W n ω) - criticalScale n * W n ω * J| ≤ rem n R →
      |E n ω| ≤ r n R) :
    TendstoInMeasure P E atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ ha ↦ .of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  have hk := ENNReal.half_pos hh.ne'
  obtain ⟨R₁,h₁,hs⟩ := h.exponent _ hk
  obtain ⟨R₂,h₂,ht⟩ := h.cutoff _ hk
  let R := max R₁ R₂
  have hR : 0 ≤ R := h₁.trans (le_max_left _ _)
  filter_upwards [hs,ht,h.valid.eventually (Iio_mem_nhds hh),uniform hR,
    (hr R).eventually (eventually_lt_nhds hε),eventually_gt_atTop (1:ℕ)]
    with n hq hw hf hu hc hn
  have hsum := (ENNReal.add_lt_add hq hw).trans_le (ENNReal.add_halves _).le
  refine lt_of_le_of_lt ?_ ((ENNReal.add_lt_add hsum hf).trans_le (ENNReal.add_halves η).le)
  refine (measure_mono ?_).trans ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hbad
  obtain ⟨hbad,hbad'⟩ := not_or.mp hbad
  obtain ⟨hS,hW⟩ := not_or.mp hbad
  obtain ⟨hp,hmax⟩ := not_not.mp hbad'
  have hsr : sqrt (n : ℝ) * |S n ω - 3| ≤ R := by
    have hz := (le_of_not_gt hS).trans (le_max_left _ R₂)
    rwa [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)] at hz
  have hwr : criticalScale n * W n ω ≤ R :=
    (le_abs_self _).trans ((Real.norm_eq_abs _).symm.trans_le
      ((le_of_not_gt hW).trans (le_max_right R₁ _)))
  obtain ⟨hq',hw'⟩ := hu _ _ hsr hp hwr
  have hz := (hu _ 0 hsr le_rfl (by simpa using hR)).2
  have hl := (he n hn R ω hq' hp (hmax hq') hz hw').trans_lt hc
  change ε ≤ ‖E n ω - 0‖ at hω
  rw [sub_zero,Real.norm_eq_abs] at hω
  exact hl.not_ge hω

theorem Fit.cutoff_limit (h : Fit sample S W) :
    TendstoInDistribution (fun n ω ↦ criticalScale n * W n ω) atTop positive
      (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
  have hc : Continuous positive := by unfold positive; fun_prop
  apply limit_of_sub_tendstoInMeasure ((score_clt sample).continuous_comp hc)
    (fun n ↦ (h.measurable n).const_mul _)
  refine h.approx _ (fun n R ↦ rem n R / J) (fun R ↦ by
    simpa only [zero_div] using (remainder_limit R).div_const J) ?_
  intro n hn R ω hs ht hm h₀ hw
  exact (inversion _ hn hs ht hm h₀ hw).1

theorem Fit.zero_probability (h : Fit sample S W) :
    Tendsto (fun n ↦ P {ω | W n ω = 0}) atTop (𝓝 (1 / 2 : ℝ≥0∞)) := by
  let X n ω := flag n (score sample n ω) (W n ω)
  have hf (n : ℕ) : Measurable (fun u : ℝ × ℝ ↦ flag n u.1 u.2) := by
    unfold flag
    apply Measurable.ite (measurableSet_eq_fun measurable_snd measurable_const) <;> fun_prop
  have hm (n : ℕ) : AEMeasurable (X n) P :=
    (hf n).comp_aemeasurable
      (((score_clt sample).forall_aemeasurable n).prodMk (h.measurable n))
  have ht : Tendsto (fun n ↦ (rank n)⁻¹) atTop (𝓝 0) :=
    (tendsto_atTop_mono (show (fun n : ℕ ↦ (n : ℝ)) ≤ rank from fun n ↦ by
      change (n : ℝ) ≤ rank n
      rw [rank,Nat.cast_add,Nat.cast_one]
      linarith) tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hl : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 J.toNNReal) := by
    apply limit_of_sub_tendstoInMeasure (score_clt sample) hm
    refine h.approx _ (fun n R ↦ rem n R + (rank n)⁻¹)
      (fun R ↦ by simpa only [add_zero] using (remainder_limit R).add ht) ?_
    intro n hn R ω hs ht' hmax h₀ hw
    exact (inversion _ hn hs ht' hmax h₀ hw).2
  exact (half hl).congr fun n ↦ congrArg P (Set.ext fun ω ↦ flag_nonneg n (score sample n ω) (W n ω))

end
end Asymptotics.Powbend.Three
end
