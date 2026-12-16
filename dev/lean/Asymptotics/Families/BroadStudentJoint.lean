module

public import Asymptotics.Families.BroadStudentScale
public import Asymptotics.Families.BroadScore

set_option linter.style.header false

/-! # Joint log-scale and shape scores at a Student half face

The shape score before centering is a sum of a logarithm and an affine
function of the scale score. A smaller exponent in the Student kernel
absorbs the squared logarithm at every positive shape. Three observations
with kernel bases 2, 4 and 8 suffice to check affine independence.

## Deviations

The score is centered by its expectation under the half law. No derivative
of the Student normalizing constant is needed here.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

noncomputable def stuShape (v x : ℝ) :=
  -log (1 + x^2 / v) / 2 + (v + 1) * x^2 / (2 * v * (v + x^2))

variable {v : ℝ}

theorem stuShape_continuous (hv : 0 < v) : Continuous (stuShape v) := by
  unfold stuShape
  fun_prop (disch := intros; positivity)

theorem stuShape_measurable (v : ℝ) : Measurable (stuShape v) := by
  unfold stuShape
  fun_prop

theorem stuShape_eq (hv : 0 < v) (x : ℝ) :
    stuShape v x = (-1 / 2) * log (1 + x^2 / v) + (1 / (2 * v)) * (stuScore v x 0 + 1) := by
  rw [stuShape, stuScore, exp_zero]
  field_simp
  ring

theorem student_base_integrable (hv : 0 < v) {k : ℝ} (hk : k < v / 2) :
    Integrable (fun x : ℝ ↦ (1 + x^2 / v) ^ k)
      (halfLaw (student (studentScale v) v) (studentScale v)) := by
  let a := (v + 1) / 2 - k
  have ha : 1 / 2 < a := by unfold a; linarith
  have hm := Face.StudentT.student_kernel_integral ha (inv_pos.mpr hv)
  have hg := Gamma_pos_of_pos (sub_pos.mpr ha)
  have hg' := Gamma_pos_of_pos (show 0 < a by linarith)
  have hi := Integrable.of_integral_ne_zero (hm.trans_ne (by positivity))
  have hs := studentScale_pos hv
  have hf := student_family hv
  rw [halfLaw, integrable_withDensity_iff_integrable_smul' hf.density_cont.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply (hi.restrict.const_mul (studentScale v)).congr
  filter_upwards with x
  simp only [ENNReal.toReal_ofReal (hf.density_pos _), smul_eq_mul]
  rw [student_density hs, ← div_eq_inv_mul, mul_assoc, rpow_def_of_pos (by positivity),
    rpow_def_of_pos (by positivity), ← exp_add]
  unfold a
  congr 2
  ring

theorem student_log_memLp (hv : 0 < v) :
    MemLp (fun x : ℝ ↦ log (1 + x^2 / v)) 2
      (halfLaw (student (studentScale v) v) (studentScale v)) := by
  let t := v / 8
  have ht : 0 < t := by unfold t; positivity
  have hi := student_base_integrable hv (k := t + t) (by unfold t; linarith)
  apply (memLp_two_iff_integrable_sq (by apply Measurable.aestronglyMeasurable; fun_prop)).mpr
  apply (hi.mul_const ((t ^ 2)⁻¹)).mono' (by apply Measurable.aestronglyMeasurable; fun_prop)
  filter_upwards with x
  have hy : 1 ≤ 1 + x^2 / v := le_add_of_nonneg_right (by positivity)
  have hy' := zero_le_one.trans hy
  rw [Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _), rpow_add (zero_lt_one.trans_le hy),
    ← sq, ← div_eq_mul_inv, ← div_pow]
  exact pow_le_pow_left₀ (log_nonneg hy) (log_le_rpow_div hy' ht) _

theorem stuShape_memLp (hv : 0 < v) :
    MemLp (stuShape v) 2 (halfLaw (student (studentScale v) v) (studentScale v)) := by
  let _ := student_probability hv
  obtain ⟨hm, _, hsq⟩ := student_score_moments hv
  have hi := Integrable.of_integral_ne_zero (hsq.trans_ne (by positivity))
  have hs := (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr hi
  rw [funext (stuShape_eq hv)]
  exact ((student_log_memLp hv).const_mul (-1 / 2 : ℝ)).add
    ((hs.add (memLp_const 1)).const_mul (1 / (2 * v)))

private theorem student_base_rank {a b d : ℝ}
    (h : ∀ t : ℝ, 0 < t → a * (t / (1 + t)) + b * log (1 + t) = d) :
    a = 0 ∧ b = 0 := by
  have h₁ := h 1 one_pos
  have h₂ := h 3 (by norm_num)
  have h₃ := h 7 (by norm_num)
  rw [show (1 : ℝ) + 1 = 2 by norm_num] at h₁
  rw [show (1 : ℝ) + 3 = 2 ^ 2 by norm_num, log_pow] at h₂
  rw [show (1 : ℝ) + 7 = 2 ^ 3 by norm_num, log_pow] at h₃
  norm_num at h₁ h₂ h₃
  refine ⟨by linarith, ?_⟩
  have he : b * log 2 = 0 := by linarith
  exact (mul_eq_zero.mp he).resolve_right (Real.log_pos one_lt_two).ne'

theorem student_affine_rank (hv : 0 < v) (a b d : ℝ)
    (h : ∀ x : ℝ, 0 < x → a * stuScore v x 0 + b * stuShape v x = d) :
    a = 0 ∧ b = 0 := by
  have hr : ∀ t : ℝ, 0 < t →
      ((a + b / (2 * v)) * (v + 1)) * (t / (1 + t)) + (-b / 2) * log (1 + t) = d + a := by
    intro t ht
    have he := h (sqrt (v * t)) (by positivity)
    have hs : stuScore v (sqrt (v * t)) 0 = (v + 1) * (t / (1 + t)) - 1 := by
      rw [stuScore, exp_zero, sq_sqrt (by positivity)]
      field_simp
    rw [stuShape_eq hv, hs, sq_sqrt (by positivity), mul_div_cancel_left₀ _ hv.ne'] at he
    rw [← he]
    ring
  obtain ⟨ha, hb⟩ := student_base_rank hr
  have hb' : b = 0 := by linarith
  rw [hb', zero_div, add_zero] at ha
  exact ⟨(mul_eq_zero.mp ha).resolve_right (by positivity), hb'⟩

theorem stuShape_deriv (hv : 0 < v) (x : ℝ) :
    HasDerivAt (fun u ↦ -stuPhi u x) (stuShape v x) v := by
  have h := ((hasDerivAt_const v (x ^ 2)).div (hasDerivAt_id' v) hv.ne').const_add 1
  have hlog := h.log (show 1 + x^2 / v ≠ 0 by positivity)
  apply (((((hasDerivAt_id' v).add_const 1).div_const 2).mul hlog).neg).congr_deriv
  norm_num [stuShape]
  field_simp
  ring

theorem student_joint_moments (hv : 0 < v) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let F := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    ScoreMoments μ F (scoreCovariance μ F) := by
  apply (student_family hv).joint_moments (I := 2 * v / (v + 3)) (by positivity)
    (student_score_moments hv) (stuShape_measurable v) (stuShape_memLp hv) _
    (stuShape_continuous hv).continuousOn (student_affine_rank hv)
  apply Continuous.continuousOn
  unfold stuScore
  fun_prop (disch := intros; positivity)

end Asymptotics.ThinEdge
