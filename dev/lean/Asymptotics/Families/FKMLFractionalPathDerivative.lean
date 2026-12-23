module

public import Asymptotics.Families.FKMLFractionalMLE
public import Asymptotics.Families.FKMLFractionalRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Derivative of the pole-corrected FKML endpoint score

At fixed shapes, differentiation in distance uses the inverse gap
Jacobian. Both the curvature error and the first derivative error
gain the same power over the leading singularity.

## Deviations
The quantitative estimate is local to the active edge.
-/

@[expose] public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLFractional.Path

variable {t r v p η : ℝ}

/-- Full endpoint score in gap units after removing its leading pole. -/
def residual (t r v : ℝ) :=
  endpointScore t r (cdfGap t r v) / (1+t/r) - (1/t-1)/v

theorem residual_deriv (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1)
    (he : gap t r p = v) :
    HasDerivAt (residual t r)
      ((1-v/(1+t/r)) * (FKMLFractionalDensity.curvature t r p + (1/t-1)/v^2) -
        (FKMLFractionalDensity.score t r p - (1/t-1)/v)/(1+t/r)) v := by
  subst v
  have hc := cdfGap_deriv ht r hp
  have he : cdfGap t r (gap t r p) = p := gap_cdf_eq ht r hp
  have hj := jac_pos (r := r) ht hp
  have hg := (gap_inside ht hr hp).1
  have hd : HasDerivAt (gap t r) (jac t r p) (cdfGap t r (gap t r p)) := by
    rw [he]
    exact gap_deriv ht hp
  have hs : HasDerivAt (FKMLFractionalDensity.score t r)
      (FKMLFractionalDensity.curvature t r p * jac t r p) (cdfGap t r (gap t r p)) := by
    rw [he]
    exact FKMLFractionalDensity.curvature_derivative ht hp
  have h₁ := ((((hd.comp _ hc).const_sub (1+t/r)).mul (hs.comp _ hc)).sub_const 1).div_const
    (1+t/r)
  have h₂ := (hasDerivAt_const (gap t r p) (1/t-1)).div (hasDerivAt_id' _) hg.ne'
  convert h₁.sub h₂ using 1
  · rfl
  simp only [Function.comp_apply, he]
  field_simp
  ring

private theorem residual_estimate {W A B : ℝ} (hW : 1 ≤ W) (hv : v ∈ Ioc (0 : ℝ) 1)
    (ha : |A| ≤ 7400 * v ^ (1 / t - 3)) (hb : |B| ≤ 56 * v ^ (1 / t - 2))
    (hη : η ≤ 1 / t - 1) :
    |(1-v/W)*A-B/W| ≤ 7456 * v ^ (η-2) := by
  have hw : 0 < W := zero_lt_one.trans_le hW
  have h₁ : |1-v/W| ≤ 1 := by
    rw [abs_of_nonneg (sub_nonneg.mpr ((div_le_one hw).mpr (hv.2.trans hW)))]
    exact sub_le_self _ (div_pos hv.1 hw).le
  refine (abs_sub _ _).trans ?_
  rw [abs_mul, abs_div, abs_of_pos hw]
  have h₂ := (mul_le_of_le_one_left (abs_nonneg A) h₁).trans ha
  have h₃ := (div_le_self (abs_nonneg B) hW).trans hb
  have h₄ := rpow_le_rpow_of_exponent_ge hv.1 hv.2 (show η-2 ≤ 1/t-3 by linarith)
  have h₅ := rpow_le_rpow_of_exponent_ge hv.1 hv.2 (show η-2 ≤ 1/t-2 by linarith)
  linarith

theorem residual_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hv : v ∈ Ioc (0 : ℝ) (1 / 2)) (hη : η ≤ 1 / t - 1) :
    DifferentiableAt ℝ (residual t r) v ∧ |deriv (residual t r) v| ≤ 7456 * v ^ (η-2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith,hr.2.le⟩
  have hW : 1 ≤ 1+t/r := le_add_of_nonneg_right (by positivity)
  obtain ⟨p,hp,he⟩ := solve_gap ht0 hr0 (show v ∈ Ioo 0 (1+t/r) from
    ⟨hv.1,by linarith [hv.2]⟩)
  have hd := residual_deriv ht0 hr0 hp he
  have hp' : p ∈ Ioc (0 : ℝ) (1/2) := by
    have h := Real.self_le_rpow_of_le_one hp.1.le hp.2.le ht.2.le
    exact ⟨hp.1,h.trans ((power_le_gap ht0 hr' ⟨hp.1.le,hp.2⟩).trans (he.trans_le hv.2))⟩
  refine ⟨hd.differentiableAt, ?_⟩
  rw [hd.deriv]
  subst v
  exact residual_estimate hW ⟨hv.1,by linarith [hv.2]⟩
    (FKMLFractionalDensity.curvature_error ht hr' hp')
    (FKMLFractionalDensity.score_error ht hr' hp') hη

/-- At a trial span L, normalize the leading pole to have coefficient β. -/
def pathR (t r L β v : ℝ) :=
  endpointScore t r (cdfGap t r ((1+t/r)*v/L)) * (β / (L * (1/t-1))) - β/v

private theorem scale_error {k D β b : ℝ} (hk : k ∈ Ioc (0 : ℝ) 3)
    (hβ : β ∈ Ioc (0 : ℝ) 1) (hη : η ∈ Ioo (0 : ℝ) 1) (hb : η ≤ b)
    (hv : 0 < v) (hD : |D| ≤ 7456 * (k * v) ^ (η - 2)) :
    |k * (β / b) * (D * k)| ≤ (24000/η) * v ^ (η-2) := by
  have hk0 := hk.1
  have hb0 := hη.1.trans_le hb
  have hβ0 := hβ.1
  have hη0 := hη.1
  have hp : k ^ η ≤ 3 := by
    rcases le_total 1 k with h | h
    · exact (rpow_le_rpow_of_exponent_le h hη.2.le).trans (by rw [rpow_one]; exact hk.2)
    · exact (rpow_le_one hk0.le h hη0.le).trans (by norm_num)
  have he : k^2 * (k*v) ^ (η-2) = k ^ η * v ^ (η-2) := by
    rw [Real.mul_rpow hk0.le hv.le, ← mul_assoc, ← Real.rpow_two,
      ← Real.rpow_add hk0, add_sub_cancel]
  rw [abs_mul, abs_mul D k, abs_of_pos hk0, abs_of_pos (show 0 < k*(β/b) by positivity)]
  calc
    _ ≤ k*(β/b)*((7456*(k*v)^(η-2))*k) := by gcongr
    _ = (7456*(β/b)*k^η)*v^(η-2) := by
      rw [mul_assoc (7456*(β/b)), ← he]
      ring
    _ ≤ _ := by
      apply mul_le_mul_of_nonneg_right _ (by positivity)
      have hi : β/b ≤ 1/η := by gcongr; exact hβ.2
      have h := mul_le_mul (mul_le_mul_of_nonneg_left hi (by norm_num : (0 : ℝ) ≤ 7456)) hp
        (by positivity) (by positivity)
      refine h.trans ?_
      field_simp
      norm_num

theorem pathR_bound {L β : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hL : L ∈ Icc (1 : ℝ) 4) (hβ : β ∈ Ioc (0 : ℝ) 1) (hη : η ∈ Ioo (0 : ℝ) 1)
    (htη : η ≤ 1 / t - 1) (hv : v ∈ Ioc (0 : ℝ) (1 / 8)) :
    DifferentiableAt ℝ (pathR t r L β) v ∧
      |deriv (pathR t r L β) v| ≤ (24000/η) * v ^ (η-2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hL0 := zero_lt_one.trans_le hL.1
  have hb := hη.1.trans_le htη
  let k := (1+t/r)/L
  have hk : k ∈ Ioc (0 : ℝ) 3 := by
    have h : t/r ≤ 2 := (div_le_iff₀ hr0).mpr (by linarith [hr.1,ht.2])
    exact ⟨by unfold k; positivity, (div_le_iff₀ hL0).mpr (by linarith [hL.1])⟩
  have hkv : k*v ∈ Ioc (0 : ℝ) (1/2) :=
    ⟨mul_pos hk.1 hv.1, (mul_le_mul hk.2 hv.2 hv.1.le (by norm_num)).trans (by norm_num)⟩
  have he : pathR t r L β = fun x ↦ k*(β/(1/t-1))*residual t r (k*x) := by
    ext x
    unfold pathR residual k
    rw [div_mul_eq_mul_div]
    by_cases hx : x = 0
    · simp only [hx, mul_zero, zero_div, div_zero, sub_zero]
      field_simp
    have ht1 := sub_pos.mpr ht.2
    field_simp
  obtain ⟨hd,hu⟩ := residual_bound ht hr hkv htη
  have h := (hd.hasDerivAt.comp v ((hasDerivAt_id' v).const_mul k)).const_mul (k*(β/(1/t-1)))
  rw [he]
  refine ⟨h.differentiableAt, ?_⟩
  simp only [Function.comp_def, mul_one] at h
  rw [h.deriv]
  exact scale_error hk hβ hη htη hv.1 hu

end Asymptotics.FKMLFractional.Path
