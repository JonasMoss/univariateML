module

public import Asymptotics.Families.BroadScale

set_option linter.style.header false

/-! # Broad Student log-scale score and information

At fixed degrees of freedom the scale curvature is uniformly bounded.
The mean curvature at truth follows by integrating the difference of
two Student kernels with consecutive exponents.

## Deviations

The calculation uses ordinary Student scale and holds for every positive
degree of freedom. It requires no positive moment of the sample itself.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

noncomputable def stuScore (v x r : ℝ) := (v + 1) * x^2 / (v * (exp r)^2 + x^2) - 1

noncomputable def stuCurv (v x r : ℝ) :=
  2 * (v + 1) * v * (exp r)^2 * x^2 / (v * (exp r)^2 + x^2)^2

noncomputable def stuInfo (v : ℝ) :=
  ∫ x, stuCurv v x 0 ∂halfLaw (student (studentScale v) v) (studentScale v)

private theorem stuScore_deriv {v : ℝ} (hv : 0 < v) (x r : ℝ) :
    HasDerivAt (scaleLog (stuPhi v) x) (stuScore v x r) r := by
  have hx := (hasDerivAt_const r x).div (Real.hasDerivAt_exp r) (exp_pos _).ne'
  have ht := ((hx.pow 2).div_const v).const_add 1
  have hp : 0 < 1 + (x / exp r)^2 / v := by positivity
  apply ((hasDerivAt_id' r).neg.sub ((ht.log hp.ne').const_mul ((v + 1) / 2))).congr_deriv
  norm_num [Pi.pow_apply, Pi.div_apply, stuScore]
  field_simp
  ring

private theorem stuCurv_deriv {v : ℝ} (hv : 0 < v) (x r : ℝ) :
    HasDerivAt (stuScore v x) (-stuCurv v x r) r := by
  have hd := (((Real.hasDerivAt_exp r).pow 2).const_mul v).add_const (x^2)
  have hp : 0 < v * (exp r)^2 + x^2 := by positivity
  apply (((hasDerivAt_const r ((v + 1) * x^2)).div hd hp.ne').sub_const 1).congr_deriv
  norm_num [Pi.pow_apply, stuCurv]
  ring

private theorem stuCurv_bound {v : ℝ} (hv : 0 < v) (x r : ℝ) :
    |stuCurv v x r| ≤ (v + 1) / 2 := by
  unfold stuCurv
  rw [abs_of_nonneg (by positivity), div_le_div_iff₀ (by positivity) two_pos]
  nlinarith only [mul_nonneg (show 0 ≤ v + 1 by positivity) (sq_nonneg (v * (exp r)^2 - x^2))]

private noncomputable def kernel (v a x : ℝ) := (1 + v⁻¹ * x^2)^(-a)

private theorem kernel_mass {v a : ℝ} (hv : 0 < v) (ha : 1 / 2 < a) :
    (∫ x in Ioi (0 : ℝ), kernel v a x) =
      sqrt (π * v) * Gamma (a - 1 / 2) / Gamma a / 2 := by
  have h := Face.StudentT.student_kernel_integral ha (inv_pos.mpr hv)
  rw [div_inv_eq_mul] at h
  change (∫ x, kernel v a x) = _ at h
  have hg := Gamma_pos_of_pos (sub_pos.mpr ha)
  have hg' := Gamma_pos_of_pos (show 0 < a by linarith)
  have hi := Integrable.of_integral_ne_zero (h.trans_ne (by positivity))
  have hhalf := integral_add_compl (s := Iic (0 : ℝ)) measurableSet_Iic hi
  have heven (x : ℝ) : kernel v a (-x) = kernel v a x := by simp [kernel]
  have hleft := integral_comp_neg_Iic (0 : ℝ) (kernel v a)
  simp_rw [heven, neg_zero] at hleft
  rw [compl_Iic, hleft, h] at hhalf
  linarith

private theorem kernel_succ {v a : ℝ} (hv : 0 < v) (ha : 1 / 2 < a) :
    (∫ x in Ioi (0 : ℝ), kernel v (a + 1) x) =
      ((a - 1 / 2) / a) * ∫ x in Ioi (0 : ℝ), kernel v a x := by
  rw [kernel_mass hv (by linarith : 1 / 2 < a + 1), kernel_mass hv ha,
    show a + 1 - 1 / 2 = a - 1 / 2 + 1 by ring, Gamma_add_one (sub_pos.mpr ha).ne',
    Gamma_add_one (by linarith : a ≠ 0)]
  ring

private theorem curvature_kernels {v : ℝ} (hv : 0 < v) (x : ℝ) :
    halfDensity (student (studentScale v) v) (studentScale v) x * stuCurv v x 0 =
      2 * (v + 1) * studentScale v *
        (kernel v ((v + 1) / 2 + 1) x - kernel v ((v + 1) / 2 + 1 + 1) x) := by
  have hp : 0 < 1 + v⁻¹ * x^2 := by positivity
  have h (a : ℝ) : kernel v (a + 1) x = kernel v a x / (1 + v⁻¹ * x^2) := by
    unfold kernel
    rw [neg_add, ← sub_eq_add_neg, rpow_sub_one hp.ne']
  have h₀ : exp (-((v + 1) / 2 * log (1 + x^2 / v))) = kernel v ((v + 1) / 2) x := by
    rw [kernel, rpow_def_of_pos hp, ← div_eq_inv_mul]
    congr 1
    ring
  rw [student_density (studentScale_pos hv), h₀, h ((v + 1) / 2 + 1), h, stuCurv, exp_zero]
  field_simp
  ring

theorem stuInfo_eq {v : ℝ} (hv : 0 < v) : stuInfo v = 2 * v / (v + 3) := by
  let a := (v + 1) / 2
  have ha : 1 / 2 < a := by unfold a; linarith
  have hs := studentScale_pos hv
  have h₀ : studentScale v * (∫ x in Ioi (0 : ℝ), kernel v a x) = 1 := by
    have hg := Gamma_pos_of_pos (show 0 < v / 2 by positivity)
    have hg' := Gamma_pos_of_pos (show 0 < (v + 1) / 2 by positivity)
    rw [kernel_mass hv ha, studentScale]
    unfold a
    rw [show (v + 1) / 2 - 1 / 2 = v / 2 by ring]
    field_simp
  have hi (b : ℝ) (hb : 1 / 2 < b) :
      Integrable (kernel v b) (volume.restrict (Ioi 0)) := by
    have h₁ := Gamma_pos_of_pos (sub_pos.mpr hb)
    have h₂ := Gamma_pos_of_pos (show 0 < b by linarith)
    exact Integrable.of_integral_ne_zero ((kernel_mass hv hb).trans_ne (by positivity))
  have hD : Continuous (halfDensity (student (studentScale v) v) (studentScale v)) :=
    continuous_const.mul (continuous_exp.comp
      ((student_cont hs hv).comp (continuous_const.mul continuous_id)).neg)
  have hp (x : ℝ) : 0 ≤ halfDensity (student (studentScale v) v) (studentScale v) x :=
    (mul_pos hs (exp_pos _)).le
  rw [stuInfo, halfLaw, integral_withDensity_eq_integral_toReal_smul hD.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hp _), smul_eq_mul, curvature_kernels hv]
  rw [integral_const_mul, integral_sub (hi (a + 1) (by linarith)) (hi (a + 1 + 1) (by linarith)),
    kernel_succ hv (by linarith : 1 / 2 < a + 1), kernel_succ hv ha]
  have hm : (∫ x in Ioi (0 : ℝ), kernel v a x) = 1 / studentScale v :=
    (eq_div_iff hs.ne').mpr (by rw [mul_comm]; exact h₀)
  rw [hm]
  unfold a
  field_simp
  ring

theorem student_scale {v : ℝ} (hv : 0 < v) :
    ScaleLoss (halfLaw (student (studentScale v) v) (studentScale v))
      (stuPhi v) (stuScore v) (stuCurv v) (stuInfo v) := by
  let _ := student_probability hv
  refine ⟨fun x _ ↦ stuScore_deriv hv x, fun x _ ↦ stuCurv_deriv hv x, ?_, ?_,
    ⟨fun _ ↦ (v + 1) / 2, integrable_const _, fun x r _ ↦ stuCurv_bound hv x r⟩, rfl, ?_⟩
  · intro x
    unfold stuCurv
    fun_prop (disch := intros; positivity)
  · intro r
    unfold stuCurv
    fun_prop
  · rw [stuInfo_eq hv]
    positivity

private theorem student_weight_mean {v : ℝ} (hv : 0 < v) :
    (∫ x, (1 + v⁻¹ * x^2)⁻¹ ∂halfLaw (student (studentScale v) v) (studentScale v)) =
      v / (v + 1) := by
  let a := (v + 1) / 2
  let L := student (studentScale v) v
  have ha : 1 / 2 < a := by unfold a; linarith
  have hs := studentScale_pos hv
  have hD : Continuous (halfDensity L (studentScale v)) :=
    continuous_const.mul (continuous_exp.comp
      ((student_cont hs hv).comp (continuous_const.mul continuous_id)).neg)
  have hp (x : ℝ) : 0 ≤ halfDensity L (studentScale v) x := (mul_pos hs (exp_pos _)).le
  have hd (x : ℝ) : halfDensity L (studentScale v) x = studentScale v * kernel v a x := by
    unfold L a kernel
    rw [student_density hs, rpow_def_of_pos (by positivity), ← div_eq_inv_mul]
    congr 2
    ring
  have hmass : (∫ x in Ioi (0 : ℝ), halfDensity L (studentScale v) x) = 1 :=
    half_integral hs (student_mass hv)
  simp_rw [hd] at hmass
  rw [integral_const_mul] at hmass
  have hk (x : ℝ) : halfDensity L (studentScale v) x * (1 + v⁻¹ * x^2)⁻¹ =
      studentScale v * kernel v (a + 1) x := by
    rw [hd, mul_assoc, ← div_eq_mul_inv, kernel, kernel, neg_add, ← sub_eq_add_neg,
      rpow_sub_one (show 1 + v⁻¹ * x^2 ≠ 0 by positivity)]
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hD.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hp _), smul_eq_mul, hk]
  rw [integral_const_mul, kernel_succ hv ha, mul_left_comm, hmass, mul_one]
  unfold a
  field_simp
  ring

/-- The broad log-scale score has mean zero and second moment equal to its
expected curvature. Both identities hold without a moment assumption on the
Student observation. -/
theorem student_score_moments {v : ℝ} (hv : 0 < v) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let f := fun x ↦ stuScore v x 0
    Measurable f ∧ (∫ x, f x ∂μ) = 0 ∧ (∫ x, f x ^ 2 ∂μ) = 2 * v / (v + 3) := by
  intro μ f
  let _ : IsProbabilityMeasure μ := student_probability hv
  let g := fun x : ℝ ↦ (1 + v⁻¹ * x^2)⁻¹
  have hm : (∫ x, g x ∂μ) = v / (v + 1) := student_weight_mean hv
  have hi : Integrable g μ := Integrable.of_integral_ne_zero (hm.trans_ne (by positivity))
  have hf : f = fun x ↦ v - (v + 1) * g x := by
    funext x
    unfold f g stuScore
    rw [exp_zero]
    field_simp
    ring
  have hi' : Integrable f μ := by
    rw [hf]
    exact (integrable_const v).sub (hi.const_mul _)
  have hmean : (∫ x, f x ∂μ) = 0 := by
    rw [hf, integral_sub (integrable_const _) (hi.const_mul _), integral_const,
      integral_const_mul, hm]
    simp [mul_div_cancel₀ _ (show v + 1 ≠ 0 by positivity)]
  refine ⟨by unfold f stuScore; fun_prop, hmean, ?_⟩
  have hJ : (∫ x, stuCurv v x 0 ∂μ) = 2 * v / (v + 3) := stuInfo_eq hv
  have hj := Integrable.of_integral_ne_zero (hJ.trans_ne (by positivity))
  have hsq (x : ℝ) :
      f x ^ 2 = (v + (v - 1) * f x) - ((v + 1) / 2) * stuCurv v x 0 := by
    unfold f stuScore stuCurv
    rw [exp_zero]
    field_simp
    ring
  have hlin : Integrable (fun x ↦ v + (v - 1) * f x) μ :=
    (integrable_const v).add (hi'.const_mul _)
  simp_rw [hsq]
  rw [integral_sub hlin (hj.const_mul _),
    integral_add (integrable_const _) (hi'.const_mul _), integral_const,
    integral_const_mul, integral_const_mul, hmean, hJ]
  simp
  field_simp
  ring

end Asymptotics.ThinEdge
