module

public import Asymptotics.Families.GenBetaRidgeCounts
import Asymptotics.Families.GenBetaRidgeScore
import Asymptotics.Families.GenBetaRidgeVariance
import Asymptotics.Families.PowerLayerExperiment
import Asymptotics.Threshold.Extreme

set_option linter.style.header false

/-! # Uniform probability bound for sparse ridge gains

Only the observed penalty at the smallest power, the first observation
in sorted order, and the empirical count lower bound enter the estimate.

## Deviations

The bound controls the gain over the sharp ridge at the same rate.
The trial rates are positive and at most two. Positive upper shapes
and all powers above the cutoff are compared simultaneously.
-/

public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {b R : ℝ}

omit [IsProbabilityMeasure P] in
private theorem positive_sample (s : IIDSample P (expMeasure 1)) :
    ∀ᵐ w ∂P, ∀ j, 0 < s.obs j w :=
  ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (p := fun y ↦ 0 < y) (by fun_prop)).mpr
    (PowerLayerExperiment.exponential_edge one_pos).distance_pos

private theorem first_tail (s : IIDSample P (expMeasure 1)) (hn : 0 < n) (hR : 0 < R) :
    P {w | ∀ i : Fin n, R < n * s.obs i w} ≤ ENNReal.ofReal (1 / R) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hn' : 0 < (n : ℝ) := by positivity
  have h := Threshold.sampleMin_tail s hn hn' 0 R
  rw [zero_add, cdf_expMeasure_eq one_pos, ite_eq_left (div_pos hR hn').le, sub_sub_cancel,
    ← Real.exp_nat_mul, show (n : ℝ) * -(1 * (R / n)) = -R by field_simp] at h
  have hb : exp (-R) ≤ 1 / R := by
    rw [exp_neg, ← one_div]
    exact one_div_le_one_div_of_le hR (by linarith [Real.add_one_le_exp R])
  apply (measure_mono ?_).trans ((ENNReal.le_ofReal_iff_toReal_le
    (measure_ne_top P {w | R < n * (Threshold.sampleMin s n w - 0)}) (by positivity)).mpr
      (h.le.trans hb))
  intro w hw
  simp only [mem_ofPred_eq, sub_zero]
  rw [← div_lt_iff₀' hn', Threshold.lt_sampleMin_iff s hn]
  exact fun i hi ↦ (div_lt_iff₀' hn').mpr (hw ⟨i, hi⟩)

private theorem sum_tail (s : IIDSample P (expMeasure 1)) (hn : 0 < n) (hb : 0 < b)
    (hR : 0 < R) :
    P {w | R * (n / b) ≤ -(∑ i : Fin n, kernel (b * s.obs i w))} ≤
      ENNReal.ofReal (|deriv psi 1| / R) := by
  let := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have hi : Integrable (fun y ↦ kernel (b * y)) (expMeasure 1) := by
    simpa only [Pi.sub_def, add_sub_cancel_right] using
      (kernel_integrable hb).sub (integrable_const (center (1 / b)))
  let F (i : Fin n) (w : Ω) := kernel (b * s.obs i w)
  have hf (i : Fin n) (_ : i ∈ Finset.univ) : Integrable (F i) P :=
    (s.law i).integrable_comp hi
  have hm (i : Fin n) : (∫ w, F i w ∂P) = -center (1 / b) :=
    ((s.law i).integral_comp hi.aestronglyMeasurable).trans (kernel_mean hb)
  have hp : ∀ᵐ w ∂P, 0 ≤ -(∑ i, F i w) := by
    filter_upwards [positive_sample s] with w hw
    exact (exp_pos _).le.trans
      (kernel_sum_lower (x := fun i : Fin n ↦ s.obs i w) (fun i ↦ hw i) hb ⟨0, hn⟩)
  have h := mul_meas_ge_le_integral_of_nonneg hp (integrable_finsetSum _ hf).neg (R * (n / b))
  rw [integral_neg, integral_finsetSum _ hf] at h
  simp only [hm, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    mul_neg, neg_neg] at h
  apply (ENNReal.le_ofReal_iff_toReal_le (measure_ne_top _ _) (by positivity)).mpr
  apply le_of_mul_le_mul_left _ (show 0 < R * (n / b) by positivity)
  refine h.trans ?_
  have hbound := (center_bounds hb).2.trans (div_le_div_of_nonneg_right (le_abs_self _) hb.le)
  refine (mul_le_mul_of_nonneg_left hbound (Nat.cast_nonneg n)).trans ?_
  apply le_of_eq
  field_simp

private theorem combine {κ u z t K : ℝ} (hκ : 0 ≤ κ) (hu : 0 ≤ u) (hR : 1 ≤ R)
    (hz : z ≤ R) (ht : t ≤ R * u) (hK : 5 + 2 * κ ≤ K) :
    t + 2 * u * κ + 2 * R * (1 + log R) + 2 * z ≤ K * R * (1 + log R + u) := by
  have hr : 0 < R := one_pos.trans_le hR
  have hw : 0 ≤ log R := log_nonneg hR
  have h₁ : u ≤ R * (1 + log R + u) := by
    exact (show u ≤ 1 + log R + u by linarith).trans (le_mul_of_one_le_left (by positivity) hR)
  have h₂ : R ≤ R * (1 + log R + u) := le_mul_of_one_le_right hr.le (by linarith)
  have h₃ : R * u ≤ R * (1 + log R + u) := by gcongr; linarith
  have h₄ : R * (1 + log R) ≤ R * (1 + log R + u) :=
    mul_le_mul_of_nonneg_left (le_add_of_nonneg_right hu) hr.le
  refine le_trans ?_ (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right hK hr.le) (show 0 ≤ 1 + log R + u by positivity))
  linarith [mul_le_mul_of_nonneg_right h₁ hκ]

/-- The shape gain is bounded in probability on scale one plus the largest
effective count. This is uniform over the cutoff, the rate and the upper shape. -/
theorem sparse_tail (s : IIDSample P (expMeasure 1)) :
    ∃ A ≥ (2 : ℝ), ∃ C > (0 : ℝ), ∀ {n : ℕ}, 0 < n → ∀ {b : ℝ}, A ≤ b →
      ∀ {R : ℝ}, 1 ≤ R →
      P {w | ∃ a l q : ℝ, b ≤ a ∧ 0 < l ∧ l ≤ 2 ∧ 0 < q ∧
        C * R * (1 + log R + n / b) <
          gain (fun i : Fin n ↦ s.obs i w) a l q - gain (fun i : Fin n ↦ s.obs i w) a l 1} ≤
        ENNReal.ofReal (C / R) := by
  obtain ⟨A, _, D, hD, hh⟩ := kernel_sum_probability s
  let c := exp (-1) / 4
  let κ := max (log (2 / c)) 0
  let C := max (5 + 2 * κ) (D + |deriv psi 1| + 1)
  have hC : 0 < C := lt_of_lt_of_le (by positivity) (le_max_right _ _)
  refine ⟨max A 2, le_max_right _ _, C, hC, fun {n} hn {b} hb {R} hR ↦ ?_⟩
  have hb' : 0 < b := lt_of_lt_of_le (by norm_num) ((le_max_right A 2).trans hb)
  have hR' := one_pos.trans_le hR
  let E₁ := {w | ∃ a : ℝ, A ≤ a ∧ R ≤ n / a ∧
    -(∑ i : Fin n, kernel (a * s.obs i w)) < c * (n / a)}
  let E₂ := {w | R * (n / b) ≤ -(∑ i : Fin n, kernel (b * s.obs i w))}
  let E₃ := {w | ∀ i : Fin n, R < n * s.obs i w}
  have he : P (E₁ ∪ E₂ ∪ E₃) ≤ ENNReal.ofReal (C / R) := by
    refine (measure_union_le _ _).trans ((add_le_add ((measure_union_le _ _).trans
      (add_le_add (hh hn hR') (sum_tail s hn hb' hR'))) (first_tail s hn hR')).trans ?_)
    rw [← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity), ← add_div, ← add_div]
    exact ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (le_max_right _ _) hR'.le)
  apply le_trans _ he
  apply measure_mono_ae
  filter_upwards [positive_sample s] with w hw
  rintro ⟨a, l, q, ha, hl, hl', hq, hbad⟩
  by_contra hex
  obtain ⟨⟨h₁, h₂⟩, h₃⟩ := not_or.mp hex |>.imp_left not_or.mp
  obtain ⟨j, hj⟩ : ∃ j : Fin n, n * s.obs j w ≤ R := by
    by_contra! h
    exact h₃ h
  have hp : l / a ≤ 1 := (div_le_one (hb'.trans_le ha)).mpr
    (hl'.trans ((le_max_right A 2).trans (hb.trans ha)))
  have hcount (hr : R ≤ n / a) : c * (n / a) ≤ -(∑ i : Fin n, kernel (a * s.obs i w)) :=
    le_of_not_gt fun h ↦ h₁ ⟨a, (le_max_left _ _).trans (hb.trans ha), hr, h⟩
  have ht : -(∑ i : Fin n, kernel (b * s.obs i w)) ≤ R * (n / b) := le_of_not_ge h₂
  have h := sparse_window (x := fun i : Fin n ↦ s.obs i w) (fun i ↦ hw i)
    hb' ha hl hl' hp hq hR (show 0 < c by unfold c; positivity) j hcount
  rw [mul_assoc 2 (n : ℝ) (s.obs j w)] at h
  exact hbad.not_ge (h.trans (combine (κ := κ) (le_max_right _ _) (by positivity)
    hR hj ht (le_max_left _ _)))

#print axioms sparse_tail

end Asymptotics.GenBetaRidge
end
