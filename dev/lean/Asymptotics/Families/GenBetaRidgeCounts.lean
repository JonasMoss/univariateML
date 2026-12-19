module

public import Asymptotics.Families.GenBetaRidgeSparse
import Asymptotics.Families.HalfEdgeCountLower
import Asymptotics.Families.PowerLayerExperiment

set_option linter.style.header false

/-! # Simultaneous lower bounds for the sparse ridge penalty

At least a constant fraction of the effective count lies within distance
one over the power from the edge, up to an additive random allowance.
Each such observation contributes at least exp(−1) to the penalty.

## Deviations

The finite sample probability bound uses outer measure, so a violation
need not have a measurable witness. Observations are iid unit exponentials.
-/

public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

open Twopiece3UniformCounts (count)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {x : Fin n → ℝ} {a b l q R c : ℝ}

omit [IsProbabilityMeasure P] in
private theorem count_weight (s : IIDSample P (expMeasure 1)) (ha : 0 < a) (w : Ω)
    (hw : ∀ j, 0 < s.obs j w) :
    exp (-1) * count s n (Iic (1 / a)) w ≤ -(∑ i : Fin n, kernel (a * s.obs i w)) := by
  unfold count
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦
    (Iic (1 / a)).indicator (fun _ ↦ (1 : ℝ)) (s.obs i w)), Finset.mul_sum,
    ← Finset.sum_neg_distrib]
  apply Finset.sum_le_sum
  intro i _
  have hi := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha (hw i)))
  have hu : exp (-(a * s.obs i w)) ≤ -kernel (a * s.obs i w) := by
    unfold kernel
    linarith [log_le_sub_one_of_pos (sub_pos.mpr hi)]
  refine le_trans ?_ hu
  by_cases h : s.obs i w ∈ Iic (1 / a)
  · rw [indicator_of_mem h, mul_one]
    exact exp_le_exp.mpr (neg_le_neg ((le_div_iff₀' ha).mp h))
  rw [indicator_of_notMem h, mul_zero]
  exact (exp_pos _).le

theorem kernel_sum_probability (s : IIDSample P (expMeasure 1)) :
    ∃ A > (0 : ℝ), ∃ C > (0 : ℝ), ∀ {n : ℕ}, 0 < n → ∀ {R : ℝ}, 0 < R →
      P {w | ∃ a : ℝ, A ≤ a ∧ R ≤ n / a ∧
        -(∑ i : Fin n, kernel (a * s.obs i w)) < exp (-1) / 4 * (n / a)} ≤
        ENNReal.ofReal (C / R) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  obtain ⟨d, hd, C, hC, h⟩ := HalfEdgeCountLower.count_lower
    (PowerLayerExperiment.exponential_edge one_pos)
    (show (0 : ℝ) < 1 / 2 by norm_num) (by norm_num) s
  have he : ∀ᵐ w ∂P, ∀ j, 0 < s.obs j w :=
    ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (p := fun y ↦ 0 < y) (by fun_prop)).mpr
      (PowerLayerExperiment.exponential_edge one_pos).distance_pos
  refine ⟨2 / d, by positivity, 4 * C, by positivity, fun {n} hn {R} hR ↦ ?_⟩
  rw [show 4 * C / R = C / (R / 4) by ring]
  refine (measure_mono_ae ?_).trans (h hn (show 0 < R / 4 by positivity))
  filter_upwards [he] with w hw
  rintro ⟨a, ha, hr, hbad⟩
  have ha' : 0 < a := lt_of_lt_of_le (by positivity) ha
  have hδ : 1 / a < d := (div_lt_iff₀ ha').mpr (by linarith [(div_le_iff₀ hd).mp ha])
  refine ⟨1 / a, ⟨by positivity, hδ⟩, ?_⟩
  by_contra! hgood
  have hh : (n / a) / 4 ≤ count s n (Iic (1 / a)) w := by
    rw [div_eq_mul_one_div (n : ℝ) a] at hr ⊢
    linarith
  linarith [count_weight (n := n) s ha' w hw, mul_le_mul_of_nonneg_left hh (exp_pos (-1)).le]

theorem kernel_sum_anti (hx : ∀ j, 0 < x j) (hb : 0 < b) (hba : b ≤ a) :
    -(∑ i, kernel (a * x i)) ≤ -(∑ i, kernel (b * x i)) := by
  refine neg_le_neg (Finset.sum_le_sum fun i _ ↦ ?_)
  have h₁ := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hb (hx i)))
  exact log_le_log (sub_pos.mpr h₁) (sub_le_sub_left (exp_le_exp.mpr
    (neg_le_neg (mul_le_mul_of_nonneg_right hba (hx i).le))) _)

/-- One sum at the smallest power and one witness control the full window,
provided the empirical penalty stays above a linear lower envelope. -/
theorem sparse_window (hx : ∀ j, 0 < x j) (hb : 0 < b) (hba : b ≤ a)
    (hl : 0 < l) (hl' : l ≤ 2) (hp' : l / a ≤ 1) (hq : 0 < q)
    (hR : 1 ≤ R) (hc : 0 < c) (j : Fin n)
    (hcount : R ≤ n / a → c * (n / a) ≤ -(∑ i, kernel (a * x i))) :
    gain x a l q - gain x a l 1 ≤ -(∑ i, kernel (b * x i)) +
      2 * (n / b) * max (log (2 / c)) 0 + 2 * R * (1 + log R) + 2 * n * x j := by
  have ha := hb.trans_le hba
  have ht := kernel_sum_anti hx hb hba
  have hn : 0 < n := Nat.zero_lt_of_lt j.isLt
  rcases le_total (n / a) R with hr | hr
  · have hnon : 0 ≤ 2 * (n / b) * max (log (2 / c)) 0 :=
      mul_nonneg (by positivity) (le_max_right _ _)
    linarith [sparse_gain hx ha hl hl' hp' hq hR hr j]
  have ht' := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
    (div_le_div_of_nonneg_left (Nat.cast_nonneg n) hb hba) (show (0 : ℝ) ≤ 2 by norm_num))
    (le_max_right (log (2 / c)) 0)
  have hnon : 0 ≤ 2 * R * (1 + log R) :=
    mul_nonneg (by positivity) (add_nonneg zero_le_one (log_nonneg hR))
  have hn' : 0 ≤ 2 * (n : ℝ) * x j := mul_nonneg (by positivity) (hx j).le
  linarith [moderate_gain hn ha hl hl' hp' hq hc (hcount hr)]

#print axioms kernel_sum_probability
#print axioms sparse_window

end Asymptotics.GenBetaRidge
end
