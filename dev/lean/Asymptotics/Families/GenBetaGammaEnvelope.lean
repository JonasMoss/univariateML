module

public import Asymptotics.Families.GenBetaGammaChange

set_option linter.style.header false

/-! # Two envelopes for the generalized beta gamma face

A quadratic bound on the hyperbolic correction controls the size of
a log likelihood change relative to the displacement. A linear bound
keeps the exponential of the centered change integrable.

## Deviations

Both bounds apply on a sufficiently small ball in the half-space of
nonnegative squared powers. The upper shape and the rate are positive.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open GenBetaGammaScore (V raw score)
open GenBetaGammaFaceChart (correction correction_bounds correction_upper)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

private def K (q : ℝ) := |q - 1| + 1
private def bound (q y : ℝ) := (1 + K q) * (1 + |log y| + y ^ 2)

private theorem K_pos (q : ℝ) : 0 < K q := by unfold K; positivity

private theorem K_control (q : ℝ) (hh : ‖h‖ ≤ 1) : |q + h 1 - 1| ≤ K q := by
  rw [show q + h 1 - 1 = q - 1 + h 1 by ring]
  exact (abs_add_le _ _).trans (add_le_add le_rfl ((coord h 1).trans hh))

private theorem bound_le (q y : ℝ) :
    |y| + |log y| + K q * y ^ 2 ≤ bound q y := by
  have hy : |y| ≤ 1 + y ^ 2 := by
    nlinarith [sq_nonneg (|y| - 1), sq_abs y]
  unfold bound
  linarith only [hy, show 0 ≤ K q * (1 + |log y|) from
    mul_nonneg (K_pos q).le (by positivity)]

private theorem raw_bound (q y : ℝ) : ‖raw q y‖ ≤ bound q y := by
  have h : |(q - 1) / 24 * y ^ 2| ≤ K q * y ^ 2 := by
    rw [abs_mul, abs_div, abs_of_nonneg (sq_nonneg y), abs_of_pos (by norm_num : (0 : ℝ) < 24)]
    exact mul_le_mul_of_nonneg_right (by unfold K; linarith [abs_nonneg (q - 1)]) (sq_nonneg _)
  refine le_trans ?_ (bound_le q y)
  refine le_trans (b := |y| + |log y| + |(q - 1) / 24 * y ^ 2|) ?_ (add_le_add le_rfl h)
  apply le_of_sq_le_sq _ (by positivity)
  rw [EuclideanSpace.norm_sq_eq, Fin.sum_univ_three]
  change ‖-y‖ ^ 2 + ‖log y‖ ^ 2 + ‖(q - 1) / 24 * y ^ 2‖ ^ 2 ≤ _
  simp only [Real.norm_eq_abs, abs_neg]
  nlinarith only [show 0 ≤ |y| * |log y| by positivity,
    show 0 ≤ (|y| + |log y|) * |(q - 1) / 24 * y ^ 2| by positivity]

private theorem change_bound (q y : ℝ) (hs : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |changeRaw q y h| ≤ bound q y * ‖h‖ := by
  have hc : 0 ≤ √(h 2) * |y| := by positivity
  have ht : |correction (√(h 2) * |y|)| ≤ y ^ 2 * ‖h‖ := by
    rw [abs_of_nonneg (correction_bounds hc).1]
    refine (correction_upper hc).trans ?_
    rw [mul_pow, sq_sqrt (show 0 ≤ h 2 from hs), sq_abs, mul_comm (h 2), mul_div_assoc]
    have h2 : h 2 ≤ ‖h‖ := (le_abs_self _).trans (coord h 2)
    exact mul_le_mul_of_nonneg_left (by linarith [norm_nonneg h]) (sq_nonneg _)
  unfold changeRaw
  refine le_trans ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) ?_
  simp only [abs_mul, abs_neg]
  refine le_trans (b := (|y| + |log y| + K q * y ^ 2) * ‖h‖) ?_
    (mul_le_mul_of_nonneg_right (bound_le q y) (norm_nonneg _))
  rw [add_mul, add_mul, mul_assoc (K q)]
  exact add_le_add (add_le_add (mul_le_mul_of_nonneg_left (coord h 0) (abs_nonneg _))
    (mul_le_mul_of_nonneg_left (coord h 1) (abs_nonneg _)))
    (mul_le_mul (K_control q hh) ht (abs_nonneg _) (K_pos q).le)

private theorem change_linear (y : ℝ) (hr : 0 < r) (hh : ‖h‖ ≤ 1) (hq' : ‖h‖ ≤ q / 2)
    (hr' : ‖h‖ ≤ r / 4) (ht : ‖h‖ ≤ (r / (2 * K q)) ^ 2) :
    |changeRaw q y h| ≤ q / 2 * |log y| + r / 2 * |y| := by
  have hk := K_pos q
  have hu : √(h 2) ≤ r / (2 * K q) :=
    Real.sqrt_le_iff.mpr ⟨by positivity, (le_abs_self _).trans ((coord h 2).trans ht)⟩
  have he := (le_div_iff₀ (show 0 < 2 * K q by positivity)).mp hu
  have hc : 0 ≤ √(h 2) * |y| := by positivity
  have hcorr := (correction_bounds hc).2
  have hl : |q + h 1 - 1| * |correction (√(h 2) * |y|)| ≤ r / 4 * |y| := by
    refine le_trans (mul_le_mul (K_control q hh) le_rfl (abs_nonneg _) hk.le) ?_
    rw [abs_of_nonneg (correction_bounds hc).1]
    refine (mul_le_mul_of_nonneg_left hcorr hk.le).trans ?_
    linarith only [mul_le_mul_of_nonneg_right he (abs_nonneg y)]
  unfold changeRaw
  refine le_trans ((abs_add_le _ _).trans (add_le_add (abs_add_le _ _) le_rfl)) ?_
  simp only [abs_mul, abs_neg]
  linarith only [hl, mul_le_mul_of_nonneg_left ((coord h 0).trans hr') (abs_nonneg y),
    mul_le_mul_of_nonneg_left ((coord h 1).trans hq') (abs_nonneg (log y))]

private theorem bound_int (hq : 0 < q) (hr : 0 < r) : Integrable (bound q) μ := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hl : Integrable (fun y ↦ |log y|) μ := by
    simpa using GenBetaGammaScore.integrable_abs_log_pow hq hr 1
  exact (((integrable_const (1 : ℝ)).add hl).add
    (GenBetaGammaScore.integrable_pow hq hr 2)).const_mul _

private theorem change_mean (hq : 0 < q) (hr : 0 < r) (hs : h ∈ space) (hh : ‖h‖ ≤ 1) :
    |∫ y, changeRaw q y h ∂μ| ≤ |∫ y, bound q y ∂μ| * ‖h‖ := by
  have hm : ‖∫ y, changeRaw q y h ∂μ‖ ≤ ∫ y, bound q y * ‖h‖ ∂μ :=
    norm_integral_le_of_norm_le ((bound_int hq hr).mul_const _)
      (ae_of_all _ fun y ↦ by rw [Real.norm_eq_abs]; exact change_bound q y hs hh)
  rw [integral_mul_const, Real.norm_eq_abs] at hm
  exact hm.trans (mul_le_mul_of_nonneg_right (le_abs_self _) (norm_nonneg _))

/-- Uniform score and log change bounds, with a separate upper estimate
whose exponential fits inside the gamma tails. -/
theorem envelope (hq : 0 < q) (hr : 0 < r) :
    ∃ c > (0 : ℝ), ∃ ρ > (0 : ℝ),
      (∀ y, ‖score q r y‖ ≤ c * (1 + |log y| + y ^ 2)) ∧
      ∀ h ∈ space, ‖h‖ ≤ ρ → ∀ y,
        |centered q r y h| ≤ c * (1 + |log y| + y ^ 2) * ‖h‖ ∧
        centered q r y h ≤ c + q / 2 * |log y| + r / 2 * |y| := by
  let M := |∫ y, bound q y ∂μ|
  have hM : 0 ≤ M := abs_nonneg _
  let c := 1 + K q + M
  have hk := K_pos q
  have hc : 0 < c := by unfold c; positivity
  have hB (y : ℝ) : bound q y + M ≤ c * (1 + |log y| + y ^ 2) := by
    unfold c bound
    linarith only [show 0 ≤ M * (|log y| + y ^ 2) by positivity]
  refine ⟨c, hc, min 1 (min (q / 2) (min (r / 4) ((r / (2 * K q)) ^ 2))), by positivity,
    ?_, ?_⟩
  · intro y
    have hm : ‖∫ x, raw q x ∂μ‖ ≤ M :=
      (norm_integral_le_of_norm_le (bound_int hq hr)
        (ae_of_all _ fun x ↦ raw_bound q x)).trans (le_abs_self _)
    exact (norm_sub_le _ _).trans ((add_le_add (raw_bound q y) hm).trans (hB y))
  intro h hs hh y
  simp only [le_min_iff] at hh
  have hm := change_mean hq hr hs hh.1
  change _ ≤ M * ‖h‖ at hm
  have hl := abs_sub (changeRaw q y h) (∫ x, changeRaw q x h ∂μ)
  constructor
  · refine hl.trans ((add_le_add (change_bound q y hs hh.1) hm).trans ?_)
    rw [← add_mul]
    exact mul_le_mul_of_nonneg_right (hB y) (norm_nonneg _)
  · have hu := change_linear y hr hh.1 hh.2.1 hh.2.2.1 hh.2.2.2
    have hm' : M * ‖h‖ ≤ c := by
      unfold c
      exact (mul_le_of_le_one_right hM hh.1).trans (by linarith only [hk])
    exact (le_abs_self _).trans (hl.trans ((add_le_add hu (hm.trans hm')).trans (by
      apply le_of_eq
      ring)))

end
end Asymptotics.GenBetaGamma
end
