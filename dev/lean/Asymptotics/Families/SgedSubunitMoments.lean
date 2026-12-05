module

public import Asymptotics.Families.SgedKernelLaw
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedSubunit

open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable right_kernel_integral)
def domain : Set Parameter := {q | 0<q.1 ∧ 0<q.2.2.1 ∧ 0<q.2.2.2}

theorem width_pos {q : Parameter} (hq : q ∈ domain) : 0 < width q := add_pos hq.2.1 hq.2.2

theorem loss_nonneg {q : Parameter} (hq : q ∈ domain) (x : ℝ) : 0 ≤ loss x q := by
  unfold loss
  exact add_nonneg (rpow_nonneg (div_nonneg (le_max_right _ _) hq.2.1.le) _)
    (rpow_nonneg (div_nonneg (le_max_right _ _) hq.2.2.le) _)

theorem loss_left {q : Parameter} (hq : q ∈ domain) {x : ℝ} (hx : x ≤ q.2.1) :
    loss x q = ((q.2.1-x)/q.2.2.1)^q.1 := by
  unfold loss
  rw [max_eq_left (sub_nonneg.mpr hx),max_eq_right (sub_nonpos.mpr hx),
    zero_div,zero_rpow (by linarith [hq.1] : q.1 ≠ 0),add_zero]

theorem loss_right {q : Parameter} (hq : q ∈ domain) {x : ℝ} (hx : q.2.1 ≤ x) :
    loss x q = ((x-q.2.1)/q.2.2.2)^q.1 := by
  unfold loss
  rw [max_eq_right (sub_nonpos.mpr hx),max_eq_left (sub_nonneg.mpr hx),
    zero_div,zero_rpow (by linarith [hq.1] : q.1 ≠ 0),zero_add]

theorem density_eq {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    density q x = (width q*Gamma (1+1/q.1))⁻¹*exp (-loss x q) := by
  have hg := Gamma_pos_of_pos (show 0 < 1+1/q.1 by have := hq.1; positivity)
  unfold density logDensity
  rw [show -log (width q)-log (Gamma (1+1/q.1))-loss x q =
    -log (width q*Gamma (1+1/q.1))+ -loss x q by
    rw [log_mul (width_pos hq).ne' hg.ne']; ring,
    exp_add,exp_neg,exp_log (mul_pos (width_pos hq) hg)]

theorem density_upper {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    density q x ≤ (width q*Gamma (1+1/q.1))⁻¹ := by
  rw [density_eq hq]
  have hg := Gamma_pos_of_pos (show 0 < 1+1/q.1 by have := hq.1; positivity)
  exact mul_le_of_le_one_right (inv_pos.mpr (mul_pos (width_pos hq) hg)).le
    (exp_le_one_iff.mpr (neg_nonpos.mpr (loss_nonneg hq x)))

theorem integral_density {q : Parameter} (hq : q ∈ domain) :
    (∫ x, density q x) = 1 := by
  have hv : 0 < q.1 := hq.1
  let f (y : ℝ) := exp (-loss (y+q.2.1) q)
  have hright : (∫ y in Ioi (0:ℝ), f y) = q.2.2.2*Gamma (1+1/q.1) := by
    rw [← right_kernel_integral hv hq.2.2]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : q.2.1 ≤ y+q.2.1 := by linarith [show 0 < y from hy]
    change exp (-loss (y+q.2.1) q) = _
    rw [loss_right hq h,add_sub_cancel_right]
  have hleft : (∫ y in Iio (0:ℝ), f y) = q.2.2.1*Gamma (1+1/q.1) := by
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have he : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ) = Iio 0 := by ext x; simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ f (-y))
    rw [he] at hh
    simp only [neg_neg] at hh
    rw [hh,← right_kernel_integral hv hq.2.1]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : -y+q.2.1 ≤ q.2.1 := by linarith [show 0 < y from hy]
    change exp (-loss (-y+q.2.1) q) = _
    rw [loss_left hq h]
    rw [show q.2.1-(-y+q.2.1)=y by ring]
  have hleft' : (∫ y in Iic (0:ℝ), f y) = q.2.2.1*Gamma (1+1/q.1) := by
    rw [integral_Iic_eq_integral_Iio]
    exact hleft
  have hg := Gamma_pos_of_pos (by positivity : 0 < 1+1/q.1)
  have hir : IntegrableOn f (Ioi 0) :=
    Integrable.of_integral_ne_zero (hright.trans_ne (mul_pos hq.2.2 hg).ne')
  have hil : IntegrableOn f (Iic 0) :=
    Integrable.of_integral_ne_zero (hleft'.trans_ne (mul_pos hq.2.1 hg).ne')
  have hu := setIntegral_union (μ := (volume : Measure ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hil hir
  rw [Iic_union_Ioi,Measure.restrict_univ,hleft',hright] at hu
  have he : (∫ x, exp (-loss x q)) = width q*Gamma (1+1/q.1) := by
    have hh := (measurePreserving_add_right (volume : Measure ℝ) q.2.1).integral_comp
      (Homeomorph.addRight q.2.1).measurableEmbedding (fun x ↦ exp (-loss x q))
    change (∫ x, f x) = (∫ x, exp (-loss x q)) at hh
    rw [← hh,hu]
    unfold width
    ring
  simp_rw [density_eq hq]
  rw [integral_const_mul,he,inv_mul_cancel₀ (mul_pos (width_pos hq) hg).ne']

theorem probability {q : Parameter} (hq : q ∈ domain) : IsProbabilityMeasure (law q) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal
      (Integrable.of_integral_ne_zero ((integral_density hq).trans_ne one_ne_zero))
      (ae_of_all _ fun x ↦ (density_pos q x).le),integral_density hq,ENNReal.ofReal_one]


/-- Real-order standardized moments of a single positive half kernel. -/
theorem right_standardized_moment {v b k : ℝ} (hv : 0<v) (hb : 0<b) (hk : -1<k) :
    (∫ x in Ioi (0:ℝ), (x/b)^k*exp (-(x/b)^v)) =
      b*(1/v)*Gamma ((k+1)/v) := by
  have hs := integral_comp_mul_left_Ioi (fun x : ℝ ↦ x^k*exp (-x^v)) 0 (inv_pos.mpr hb)
  simp only [div_eq_mul_inv,mul_zero,inv_inv,smul_eq_mul] at hs ⊢
  rw [show (fun x : ℝ ↦ (x*b⁻¹)^k*exp (-(x*b⁻¹)^v)) =
      fun x ↦ (b⁻¹*x)^k*exp (-(b⁻¹*x)^v) by funext x; rw [mul_comm x]]
  rw [hs,integral_rpow_mul_exp_neg_rpow hv hk]
  ring

/-- Actual score of the moving join, in the two-piece kernel coordinates. -/
noncomputable def joinScore (q : Parameter) (x : ℝ) :=
  if x<q.2.1 then -(q.1/q.2.2.1)*((q.2.1-x)/q.2.2.1)^(q.1-1)
  else if q.2.1<x then (q.1/q.2.2.2)*((x-q.2.1)/q.2.2.2)^(q.1-1) else 0

theorem joinScore_measurable (q : Parameter) : Measurable (joinScore q) := by
  unfold joinScore
  exact Measurable.ite measurableSet_Iio (by fun_prop)
    (Measurable.ite measurableSet_Ioi (by fun_prop) measurable_const)

/-- The signed first and second moments are obtained by integrating each
half separately. In particular negative powers at the cusp are allowed. -/
theorem joinScore_moment {q : Parameter} (hq : q∈domain) (k : ℕ)
    (hk : -1<(k:ℝ)*(q.1-1)) :
    (∫ x,joinScore q x^k ∂law q) =
      (((-(q.1/q.2.2.1))^k*q.2.2.1+(q.1/q.2.2.2)^k*q.2.2.2)/width q)*
      (Gamma (((k:ℝ)*(q.1-1)+1)/q.1)/Gamma (1/q.1)) := by
  have hv := hq.1
  have hl := hq.2.1
  have hr := hq.2.2
  let f (y : ℝ) := (joinScore q (y+q.2.1))^k * exp (-loss (y+q.2.1) q)
  let K := (k:ℝ)*(q.1-1)
  have hright : (∫ y in Ioi (0:ℝ), f y) =
      (q.1/q.2.2.2)^k*(q.2.2.2*(1/q.1)*Gamma ((K+1)/q.1)) := by
    rw [← right_standardized_moment hv hr hk,← integral_const_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : q.2.1<y+q.2.1 := by linarith [show 0<y from hy]
    unfold f joinScore
    rw [ite_eq_right (not_lt_of_ge h.le),ite_eq_left h,loss_right hq h.le,add_sub_cancel_right,
      mul_pow,mul_assoc,← rpow_natCast ((y/q.2.2.2)^(q.1-1)) k,
      ← rpow_mul (div_nonneg hy.le hr.le)]
    rw [mul_comm (q.1-1) (k:ℝ)]
  have hleft : (∫ y in Iio (0:ℝ), f y) =
      (-(q.1/q.2.2.1))^k*(q.2.2.1*(1/q.1)*Gamma ((K+1)/q.1)) := by
    have hn : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
      ⟨measurable_neg,Measure.map_neg_eq_self volume⟩
    have he : (fun x : ℝ ↦ -x) ⁻¹' Ioi (0:ℝ) = Iio 0 := by ext x; simp
    have hh := hn.setIntegral_preimage_emb (Homeomorph.neg ℝ).measurableEmbedding
      (s := Ioi (0:ℝ)) (fun y ↦ f (-y))
    rw [he] at hh
    simp only [neg_neg] at hh
    rw [hh,← right_standardized_moment hv hl hk,← integral_const_mul]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : -y+q.2.1<q.2.1 := by linarith [show 0<y from hy]
    change joinScore q (-y+q.2.1)^k*exp (-loss (-y+q.2.1) q) = _
    unfold joinScore
    rw [ite_eq_left h,loss_left hq h.le,show q.2.1-(-y+q.2.1)=y by ring,
      mul_pow,mul_assoc,← rpow_natCast ((y/q.2.2.1)^(q.1-1)) k,
      ← rpow_mul (div_nonneg hy.le hl.le)]
    rw [mul_comm (q.1-1) (k:ℝ)]
  have hleft' : (∫ y in Iic (0:ℝ), f y) =
      (-(q.1/q.2.2.1))^k*(q.2.2.1*(1/q.1)*Gamma ((K+1)/q.1)) := by
    rw [integral_Iic_eq_integral_Iio]
    exact hleft
  have hgk : 0<Gamma ((K+1)/q.1) := Gamma_pos_of_pos (div_pos (by dsimp [K]; linarith) hv)
  have hir : IntegrableOn f (Ioi 0) := Integrable.of_integral_ne_zero
    (hright.trans_ne (mul_ne_zero (pow_ne_zero _ (div_ne_zero hv.ne' hr.ne'))
      (mul_ne_zero (mul_ne_zero hr.ne' (one_div_ne_zero hv.ne')) hgk.ne')))
  have hil : IntegrableOn f (Iic 0) := Integrable.of_integral_ne_zero
    (hleft'.trans_ne (mul_ne_zero (pow_ne_zero _ (neg_ne_zero.mpr (div_ne_zero hv.ne' hl.ne')))
      (mul_ne_zero (mul_ne_zero hl.ne' (one_div_ne_zero hv.ne')) hgk.ne')))
  have hu := setIntegral_union (μ := (volume : Measure ℝ))
    (disjoint_left.mpr (fun x hx hy ↦ (not_lt_of_ge hx) hy)) measurableSet_Ioi hil hir
  rw [Iic_union_Ioi,Measure.restrict_univ,hleft',hright] at hu
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos q _).le,smul_eq_mul]
  have htrans := (measurePreserving_add_right (volume : Measure ℝ) q.2.1).integral_comp
    (Homeomorph.addRight q.2.1).measurableEmbedding (fun x ↦ density q x*joinScore q x^k)
  rw [← htrans]
  have he (y : ℝ) : density q (y+q.2.1)*joinScore q (y+q.2.1)^k =
      (width q*Gamma (1+1/q.1))⁻¹*f y := by
    rw [density_eq hq]
    unfold f
    ring
  simp only [he]
  rw [integral_const_mul,hu,add_comm 1 _,Gamma_add_one (one_div_ne_zero hv.ne')]
  unfold K
  field_simp [(width_pos hq).ne',hv.ne',(Gamma_pos_of_pos (one_div_pos.mpr hv)).ne']


theorem joinScore_mean {q : Parameter} (hq : q∈domain) :
    (∫ x,joinScore q x ∂law q)=0 := by
  have h := joinScore_moment hq 1 (by push_cast; linarith [hq.1])
  simp only [pow_one,Nat.cast_one,one_mul] at h
  rw [h]
  have he : -(q.1/q.2.2.1)*q.2.2.1+(q.1/q.2.2.2)*q.2.2.2=0 := by
    field_simp [hq.2.1.ne',hq.2.2.ne']
    ring
  rw [he,zero_div,zero_mul]

theorem joinScore_information {q : Parameter} (hq : q∈domain) (hv : 1/2<q.1) :
    (∫ x,joinScore q x^2 ∂law q)=
      q.1^2/(q.2.2.1*q.2.2.2)*Gamma ((2*q.1-1)/q.1)/Gamma (1/q.1) := by
  have h := joinScore_moment hq 2 (by push_cast; linarith)
  rw [h]
  simp only [Nat.cast_ofNat]
  rw [show 2*(q.1-1)+1=2*q.1-1 by ring]
  unfold width
  field_simp [hq.2.1.ne',hq.2.2.ne',(add_pos hq.2.1 hq.2.2).ne']
  <;> ring

theorem joinScore_memLp {q : Parameter} (hq : q∈domain) (hv : 1/2<q.1) :
    MemLp (joinScore q) 2 (law q) := by
  apply (memLp_two_iff_integrable_sq (joinScore_measurable q).aestronglyMeasurable).mpr
  apply Integrable.of_integral_ne_zero
  rw [joinScore_information hq hv]
  exact (div_pos (mul_pos (div_pos (sq_pos_of_pos hq.1) (mul_pos hq.2.1 hq.2.2))
    (Gamma_pos_of_pos (div_pos (by linarith) hq.1))) (Gamma_pos_of_pos (one_div_pos.mpr hq.1))).ne'

theorem joinScore_variance {q : Parameter} (hq : q∈domain) (hv : 1/2<q.1) :
    Var[joinScore q;law q]=
      q.1^2/(q.2.2.1*q.2.2.2)*Gamma ((2*q.1-1)/q.1)/Gamma (1/q.1) := by
  let := probability hq
  rw [variance_eq_sub (joinScore_memLp hq hv),joinScore_mean hq]
  simpa only [Pi.pow_apply,zero_pow (by decide : 2≠0),sub_zero] using joinScore_information hq hv

end Asymptotics.SgedSubunit
end
