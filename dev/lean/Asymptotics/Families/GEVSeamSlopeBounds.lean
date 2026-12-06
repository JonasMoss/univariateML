module

public import Asymptotics.Families.GEVSeamMajorant

set_option linter.style.header false
public section
open Set Filter Topology Real
open scoped ContDiff

namespace Asymptotics.GEVRegular

theorem seamLogGap_derivative (w : ℝ) :
    HasDerivAt seamLogGap (boundedGapD (1/2) (1+w)/seamGap (1+w)) w := by
  have h := (boundedGap_hasDerivAt (by norm_num : 0<(1/2:ℝ)) (1+w)).comp w
    ((hasDerivAt_id w).const_add 1)
  exact (h.log (seamGap_pos _).ne').congr_deriv (by simp [seamGap])

theorem seamLogGap_second (w : ℝ) :
    HasDerivAt (deriv seamLogGap)
      (boundedGapDD (1/2) (1+w)/seamGap (1+w)-
        (boundedGapD (1/2) (1+w)/seamGap (1+w))^2) w := by
  rw [show deriv seamLogGap = fun w ↦ boundedGapD (1/2) (1+w)/seamGap (1+w)
    from funext fun w ↦ (seamLogGap_derivative w).deriv]
  have h := (boundedGap_hasDerivAt (by norm_num : 0<(1/2:ℝ)) (1+w)).comp w
    ((hasDerivAt_id w).const_add 1)
  have h' := (boundedGapD_hasDerivAt (by norm_num : 0<(1/2:ℝ)) (1+w)).comp w
    ((hasDerivAt_id w).const_add 1)
  convert h'.div h (seamGap_pos _).ne' using 1
  · rfl
  · simp
    unfold seamGap
    have hn : boundedGap (1/2) (1+w)≠0 := (seamGap_pos _).ne'
    field_simp [hn]

theorem seamLogGap_deriv_bound (w : ℝ) : |deriv seamLogGap w|≤4 := by
  rw [(seamLogGap_derivative w).deriv,abs_div,abs_of_pos (seamGap_pos _)]
  apply (div_le_iff₀ (seamGap_pos _)).mpr
  have h : (1/4:ℝ)≤seamGap (1+w) :=
    (by norm_num : (1/4:ℝ)=(1/2)/2) ▸ (boundedGap_bounds (by norm_num : 0<(1/2:ℝ)) (1+w)).1
  linarith [boundedGapD_bound (1/2) (1+w)]

theorem seamLogGap_second_bound (w : ℝ) : |deriv (deriv seamLogGap) w|≤64 := by
  rw [(seamLogGap_second w).deriv]
  have h : (1/4:ℝ)≤seamGap (1+w) := by
    have H := (boundedGap_bounds (by norm_num : 0<(1/2:ℝ)) (1+w)).1
    norm_num at H
    exact H
  have h₁ : |boundedGapDD (1/2) (1+w)/seamGap (1+w)|≤48 := by
    rw [abs_div,abs_of_pos (seamGap_pos _)]
    apply (div_le_iff₀ (seamGap_pos _)).mpr
    have H := boundedGapDD_bound (by norm_num : 0<(1/2:ℝ)) (1+w)
    norm_num at H
    linarith
  have h₂ : (boundedGapD (1/2) (1+w)/seamGap (1+w))^2≤16 := by
    have H := seamLogGap_deriv_bound w
    rw [(seamLogGap_derivative w).deriv] at H
    have HH := pow_le_pow_left₀ (abs_nonneg _) H 2
    norm_num [sq_abs] at HH
    exact HH
  have H := abs_sub (boundedGapDD (1/2) (1+w)/seamGap (1+w))
    ((boundedGapD (1/2) (1+w)/seamGap (1+w))^2)
  rw [abs_of_nonneg (sq_nonneg (boundedGapD (1/2) (1+w)/seamGap (1+w)))] at H
  linarith

theorem seamLogGap_abs_bound (w : ℝ) : |seamLogGap w|≤4*|w| := by
  have H := convex_univ.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (f:=seamLogGap) (f':=fun x ↦ (deriv seamLogGap x) • (ContinuousLinearMap.id ℝ ℝ))
    (fun x _ ↦ by
      have H := (seamLogGap_derivative x)
      rw [H.deriv]
      convert H.hasFDerivAt.hasFDerivWithinAt using 1
      ext y
      simp [ContinuousLinearMap.smul_apply]
    )
    (fun x _ ↦ by
      rw [norm_smul,ContinuousLinearMap.norm_id]
      simpa [Real.norm_eq_abs] using seamLogGap_deriv_bound x)
    (show (0:ℝ)∈univ from mem_univ _) (show w∈univ from mem_univ _)
  have h0 : seamLogGap 0=0 := by rw [seamLogGap_eq (by norm_num : (-1/2:ℝ)≤0)]; norm_num
  simpa [h0,Real.norm_eq_abs] using H

theorem seamSlope_derivative_nonzero {w : ℝ} (hw : w≠0) :
    HasDerivAt seamSlope (deriv seamLogGap w/w-seamLogGap w/w^2) w := by
  have H := (seamLogGap_derivative w)
  have h := H.div (hasDerivAt_id w) hw
  have he : seamSlope=ᶠ[𝓝 w] (fun w ↦ seamLogGap w/w) :=
    (eventually_ne_nhds hw).mono fun t ht ↦ seamSlope_nonzero ht
  apply (h.congr_deriv ?_).congr_of_eventuallyEq he
  rw [← H.deriv]
  simp only [id_eq,mul_one]
  field_simp [hw] <;> ring

theorem seamSlope_second_nonzero {w : ℝ} (hw : w≠0) :
    HasDerivAt (deriv seamSlope)
      (deriv (deriv seamLogGap) w/w-2*deriv seamLogGap w/w^2+2*seamLogGap w/w^3) w := by
  have H := seamLogGap_second w
  have H' := seamLogGap_derivative w
  have h := (H.div (hasDerivAt_id w) hw).sub
    (H'.div ((hasDerivAt_id w).pow 2) (pow_ne_zero _ hw))
  have he : deriv seamSlope=ᶠ[𝓝 w] (fun w ↦ deriv seamLogGap w/w-seamLogGap w/w^2) :=
    (eventually_ne_nhds hw).mono fun t ht ↦ (seamSlope_derivative_nonzero ht).deriv
  apply (h.congr_deriv ?_).congr_of_eventuallyEq he
  rw [← H.deriv,← H'.deriv]
  simp only [id_eq,mul_one,Pi.pow_apply]
  field_simp [hw] <;> ring

/-- The clipped divided difference and its first two derivatives are
globally bounded, including across zero. No inverse support-argument
factor survives in these bounds. -/
theorem seamSlope_uniform_bounds :
    ∃ C>0, ∀ w : ℝ, |seamSlope w|≤C ∧ |deriv seamSlope w|≤C ∧
      |deriv (deriv seamSlope) w|≤C := by
  have hcD : ContDiff ℝ 1 (deriv seamSlope) := by
    have H := contDiff_succ_iff_deriv.mp (show ContDiff ℝ (1+1) seamSlope from
      by rw [show (1+1:ℕ∞ω)=2 by norm_num]; exact seamSlope_contDiff)
    exact H.2.2
  have hcDD : Continuous (deriv (deriv seamSlope)) := (contDiff_one_iff_deriv.mp hcD).2
  obtain ⟨C₀,hC₀⟩ := isCompact_Icc.exists_bound_of_continuousOn
    (seamSlope_contDiff.continuous.continuousOn : ContinuousOn seamSlope (Icc (-1:ℝ) 1))
  obtain ⟨C₁,hC₁⟩ := isCompact_Icc.exists_bound_of_continuousOn
    (hcD.continuous.continuousOn : ContinuousOn (deriv seamSlope) (Icc (-1:ℝ) 1))
  obtain ⟨C₂,hC₂⟩ := isCompact_Icc.exists_bound_of_continuousOn
    (hcDD.continuousOn : ContinuousOn (deriv (deriv seamSlope)) (Icc (-1:ℝ) 1))
  let C := max 80 (max C₀ (max C₁ C₂))
  refine ⟨C,(by norm_num : (0:ℝ)<80).trans_le (le_max_left _ _),?_⟩
  intro w
  by_cases hw : w∈Icc (-1:ℝ) 1
  · exact ⟨(by simpa [Real.norm_eq_abs] using hC₀ w hw : |seamSlope w|≤C₀).trans
      ((le_max_left _ _).trans (le_max_right _ _)),
      (by simpa [Real.norm_eq_abs] using hC₁ w hw : |deriv seamSlope w|≤C₁).trans
      ((le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _))),
      (by simpa [Real.norm_eq_abs] using hC₂ w hw : |deriv (deriv seamSlope) w|≤C₂).trans
      ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))⟩
  have hw1 : 1≤|w| := by
    by_contra! h
    exact hw (abs_le.mp (show |w|≤1 from h.le))
  have hw0 : w≠0 := by intro h; rw [h,abs_zero] at hw1; norm_num at hw1
  have h0 : 0 < |w| := abs_pos.mpr hw0
  have h1 : |seamSlope w|≤4 := by
    rw [seamSlope_nonzero hw0,abs_div]
    exact (div_le_iff₀ h0).mpr (seamLogGap_abs_bound w)
  have h2 : |deriv seamSlope w|≤8 := by
    rw [(seamSlope_derivative_nonzero hw0).deriv]
    apply (abs_sub _ _).trans
    rw [abs_div,abs_div,abs_pow]
    have hA : |deriv seamLogGap w|/|w|≤4 :=
      (div_le_iff₀ h0).mpr (by linarith [seamLogGap_deriv_bound w])
    have hB : |seamLogGap w|/|w|^2≤4 :=
      (div_le_iff₀ (sq_pos_of_pos h0)).mpr (by
        have h := seamLogGap_abs_bound w
        nlinarith [mul_le_mul_of_nonneg_right hw1 h0.le])
    linarith
  have h3 : |deriv (deriv seamSlope) w|≤80 := by
    rw [(seamSlope_second_nonzero hw0).deriv]
    have hA : |deriv (deriv seamLogGap) w/w|≤64 := by
      rw [abs_div]
      exact (div_le_iff₀ h0).mpr (by linarith [seamLogGap_second_bound w])
    have hB : |2*deriv seamLogGap w/w^2|≤8 := by
      rw [abs_div,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_pow]
      apply (div_le_iff₀ (sq_pos_of_pos h0)).mpr
      nlinarith [seamLogGap_deriv_bound w,one_le_pow₀ hw1 (n:=2)]
    have hC : |2*seamLogGap w/w^3|≤8 := by
      rw [abs_div,abs_mul,abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_pow]
      apply (div_le_iff₀ (pow_pos h0 3)).mpr
      have h := mul_le_mul_of_nonneg_right (one_le_pow₀ hw1 (n:=2)) h0.le
      nlinarith [seamLogGap_abs_bound w]
    have ht := abs_add_le (deriv (deriv seamLogGap) w/w-2*deriv seamLogGap w/w^2)
      (2*seamLogGap w/w^3)
    have ht' := abs_sub (deriv (deriv seamLogGap) w/w) (2*deriv seamLogGap w/w^2)
    linarith
  exact ⟨h1.trans (by dsimp [C]; exact (by norm_num : (4:ℝ)≤80).trans (le_max_left _ _)),
    h2.trans (by dsimp [C]; exact (by norm_num : (8:ℝ)≤80).trans (le_max_left _ _)),
    h3.trans (le_max_left _ _)⟩

end Asymptotics.GEVRegular
end
