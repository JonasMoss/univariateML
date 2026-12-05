module

public import Asymptotics.Families.SgedCuspLimit
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedKernel

/-- The exact signed moments of the two-piece power kernel in join coordinates. -/
theorem right_kernel_moment {v b : ℝ} (hv : 0 < v) (hb : 0 < b) (k : ℕ) :
    (∫ x in Ioi (0:ℝ), x^k*exp (-(x/b)^v)) =
      b^(k+1)*(1/v)*Gamma ((k+1)/v) := by
  have hs := integral_comp_mul_left_Ioi (fun x : ℝ ↦ x^k*exp (-x^v)) 0 (inv_pos.mpr hb)
  simp only [mul_zero,inv_inv,smul_eq_mul,mul_pow] at hs
  have hh := integral_rpow_mul_exp_neg_rpow hv (q := (k:ℝ)) (by linarith [Nat.cast_nonneg (α := ℝ) k])
  simp only [rpow_natCast] at hh
  rw [hh] at hs
  have he : (∫ x in Ioi (0:ℝ), (b⁻¹)^k*(x^k*exp (-(x/b)^v))) =
      b*(1/v*Gamma ((k+1)/v)) := by
    rw [← hs]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro x hx
    dsimp only; rw [div_eq_mul_inv,mul_comm x b⁻¹,mul_assoc]
  rw [integral_const_mul] at he
  have hbp : (b⁻¹)^k ≠ 0 := pow_ne_zero _ (inv_ne_zero hb.ne')
  apply (mul_left_cancel₀ hbp)
  rw [he]
  rw [pow_succ,inv_pow]
  field_simp
  <;> ring

theorem centered_kernel_moment {q : Parameter} (hq : q ∈ domain) (k : ℕ) :
    (∫ x, (x-q.2.1)^k ∂law q) =
    ((-1:ℝ)^k*q.2.2.1^(k+1)+q.2.2.2^(k+1))/width q *
      (Gamma ((k+1)/q.1)/Gamma (1/q.1)) := by
  have hv : 0 < q.1 := by linarith [hq.1]
  have hg := Gamma_pos_of_pos (one_div_pos.mpr hv)
  have hg' := Gamma_pos_of_pos (show 0 < 1+1/q.1 by positivity)
  let f (y : ℝ) := y^k*exp (-loss (y+q.2.1) q)
  have hright : (∫ y in Ioi (0:ℝ), f y) =
      q.2.2.2^(k+1)*(1/q.1)*Gamma ((k+1)/q.1) := by
    rw [← right_kernel_moment hv hq.2.2]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : q.2.1 ≤ y+q.2.1 := by linarith [show 0 < y from hy]
    change y^k*exp (-loss (y+q.2.1) q) = _
    rw [loss_right hq h,add_sub_cancel_right]
  have hleft : (∫ y in Iio (0:ℝ), f y) =
      (-1:ℝ)^k*(q.2.2.1^(k+1)*(1/q.1)*Gamma ((k+1)/q.1)) := by
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have he : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ) = Iio 0 := by ext x; simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ f (-y))
    rw [he] at hh
    simp only [Function.comp_def,neg_neg] at hh
    rw [hh,← right_kernel_moment hv hq.2.1,← integral_const_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : -y+q.2.1 ≤ q.2.1 := by linarith [show 0 < y from hy]
    change (-y)^k*exp (-loss (-y+q.2.1) q) = _
    rw [loss_left hq h,show q.2.1-(-y+q.2.1)=y by ring,neg_eq_neg_one_mul y,mul_pow,mul_assoc]
  have hleft' : (∫ y in Iic (0:ℝ), f y) = (-1:ℝ)^k*(q.2.2.1^(k+1)*(1/q.1)*Gamma ((k+1)/q.1)) := by
    rw [integral_Iic_eq_integral_Iio]
    exact hleft
  have hgk := Gamma_pos_of_pos (show 0 < ((k:ℝ)+1)/q.1 by positivity)
  have hir : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (hright.trans_ne (mul_ne_zero (mul_ne_zero (pow_ne_zero _ hq.2.2.ne') (one_div_ne_zero hv.ne')) hgk.ne'))
  have hil : IntegrableOn f (Iic 0) :=
    Integrable.of_integral_ne_zero (hleft'.trans_ne (by
      exact mul_ne_zero (pow_ne_zero _ (by norm_num)) (mul_ne_zero (mul_ne_zero (pow_ne_zero _ hq.2.1.ne') (one_div_ne_zero hv.ne')) hgk.ne')))
  have hu := setIntegral_union (μ := (volume : Measure ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hil hir
  rw [Iic_union_Ioi,Measure.restrict_univ,hleft',hright] at hu
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos q _).le,smul_eq_mul]
  have htrans := (measurePreserving_add_right (volume : Measure ℝ) q.2.1).integral_comp
    (Homeomorph.addRight q.2.1).measurableEmbedding (fun x ↦ density q x*(x-q.2.1)^k)
  rw [← htrans]
  have he (y : ℝ) : density q (y+q.2.1)*((y+q.2.1)-q.2.1)^k =
      (width q*Gamma (1+1/q.1))⁻¹*f y := by
    rw [density_eq hq,add_sub_cancel_right]
    unfold f
    ring
  simp only [Function.comp_def,he]
  rw [integral_const_mul,hu,add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  field_simp [(width_pos hq).ne', hv.ne',hg.ne']
  <;> ring

end Asymptotics.SgedKernel

namespace Asymptotics.SgedRegular

/-- The chart is not merely a smooth set of coordinates: its first two
reported components are the mean and standard deviation of its law. -/
theorem reported_moments {p : V} (hp : p ∈ fullDomain) :
    (∫ x : ℝ, x ∂law p) = p 0 ∧
    (∫ x : ℝ, (x-p 0)^2 ∂law p) = (p 1)^2 := by
  letI := probability hp
  let q := chart p
  have hq : q ∈ SgedKernel.domain := chart_mem hp
  let c := q.2.1
  let l := q.2.2.1
  let r := q.2.2.2
  let B := SgedKernel.width q
  let w := fraction (p 3)
  have hv : 0 < p 2 := by linarith [hp.2.1]
  have hw := fraction_mem hp.2.2
  have hF := sdFactor_pos hv hw
  have hB : 0 < B := SgedKernel.width_pos hq
  have hBl : B = p 1/sdFactor (p 2) w := chart_width
  have hl : l = B*w := by rw [hBl]; rfl
  have hr : r = B*(1-w) := by rw [hBl]; rfl
  have hc : p 0-c = halfMoment (p 2)*(r-l) := by
    dsimp [c,q,l,r,chart]
    ring
  have hfirst := SgedKernel.centered_kernel_moment hq 1
  norm_num at hfirst
  change (∫ x, x-c ∂law p) = (-l^2+r^2)/B*(Gamma (2/p 2)/Gamma (p 2)⁻¹) at hfirst
  rw [← one_div] at hfirst
  have h1 : (∫ x, x-c ∂law p) = halfMoment (p 2)*(r-l) := by
    rw [hfirst,hl,hr,halfMoment,UnivariateML.TwoPieceSGED.halfMoment]
    field_simp [hB.ne', (Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']
    <;> ring
  have hsecond := SgedKernel.centered_kernel_moment hq 2
  norm_num at hsecond
  change (∫ x, (x-c)^2 ∂law p) = (l^3+r^3)/B*(Gamma (3/p 2)/Gamma (p 2)⁻¹) at hsecond
  rw [← one_div] at hsecond
  have h2 : (∫ x, (x-c)^2 ∂law p) =
      B^2*secondMoment (p 2)*(w^3+(1-w)^3) := by
    rw [hsecond,hl,hr,secondMoment]
    field_simp [hB.ne', (Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']
    <;> ring
  have hi : Integrable (fun x : ℝ ↦ x) (law p) := by
    apply (power_integrable hp 1).mono' continuous_id.aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by simp [Real.norm_eq_abs]
  have hic : Integrable (fun x : ℝ ↦ x-c) (law p) := hi.sub (integrable_const _)
  have hic2 : Integrable (fun x : ℝ ↦ (x-c)^2) (law p) := by
    apply ((power_integrable hp 2).const_mul ((1+|c|)^2)).mono'
      ((continuous_id.sub continuous_const).pow 2).aestronglyMeasurable
    filter_upwards [] with x
    change ‖(x-c)^2‖ ≤ (1+|c|)^2*(1+|x|)^2
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    have hb : |x-c| ≤ (1+|c|)*(1+|x|) := by
      calc
        _ ≤ |x|+|c| := abs_sub _ _
        _ ≤ _ := by nlinarith [abs_nonneg x,abs_nonneg c,mul_nonneg (abs_nonneg c) (abs_nonneg x)]
    simpa [mul_pow,sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hb 2
  constructor
  · rw [integral_sub hi (integrable_const _),integral_const,probReal_univ,one_smul] at h1
    linarith
  · let a := p 0-c
    have ha : a = halfMoment (p 2)*(r-l) := hc
    have he (x : ℝ) : (x-p 0)^2 = (x-c)^2 - 2*a*(x-c)+a^2 := by dsimp [a]; ring
    simp_rw [he]
    rw [integral_add (f := fun x ↦ (x-c)^2-2*a*(x-c))
      (hic2.sub (hic.const_mul (2*a))) (integrable_const _),
      integral_sub hic2 (hic.const_mul (2*a)),integral_const_mul,h2,h1,
      integral_const,probReal_univ,one_smul]
    rw [← ha,ha,hl,hr]
    have hvf : sdFactor (p 2) w ^ 2 = varianceFactor (p 2) w :=
      Real.sq_sqrt (varianceFactor_pos hv hw).le
    have hBw : B*sdFactor (p 2) w = p 1 := by rw [hBl]; exact div_mul_cancel₀ _ hF.ne'
    have hh := congrArg (fun x : ℝ ↦ x^2) hBw
    rw [mul_pow,hvf] at hh
    rw [← hh]
    unfold varianceFactor
    ring

end Asymptotics.SgedRegular
end
