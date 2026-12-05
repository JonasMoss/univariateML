module

public import Asymptotics.Families.GedRegularLaw
public import UnivariateML.Family.AE4SGED
public import UnivariateML.Family.TwoPieceSGED
import all UnivariateML.Family.AE4SGED
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedKernel

/-- Shape, join (mode), left width, right width, in the existence
library's chart. -/
abbrev Parameter := ℝ × ℝ × ℝ × ℝ

def domain : Set Parameter := {q | 1 ≤ q.1 ∧ 0 < q.2.2.1 ∧ 0 < q.2.2.2}
def width (q : Parameter) := q.2.2.1+q.2.2.2
def totalChart (q : Parameter) : Ged.Parameter := (q.2.1,width q,q.1)

noncomputable def loss (x : ℝ) (q : Parameter) :=
  (max (q.2.1-x) 0/q.2.2.1)^q.1 + (max (x-q.2.1) 0/q.2.2.2)^q.1

noncomputable def logDensity (x : ℝ) (q : Parameter) :=
  -log (width q)-log (Gamma (1+1/q.1))-loss x q

noncomputable def density (q : Parameter) (x : ℝ) := exp (logDensity x q)
noncomputable def law (q : Parameter) := volume.withDensity (fun x ↦ ENNReal.ofReal (density q x))

theorem finLogLikelihood_eq (x : Fin n → ℝ) (q : Parameter) :
    finLogLikelihood logDensity x q =
      UnivariateML.AE4SGED.logLik (fun _ : Fin n ↦ 1) q x := by
  simp [finLogLikelihood,logDensity,width,loss,UnivariateML.AE4SGED.logLik]

theorem totalChart_mem {q : Parameter} (hq : q ∈ domain) : totalChart q ∈ Ged.domain :=
  ⟨add_pos hq.2.1 hq.2.2,hq.1⟩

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

/-- Both unequal side widths are bounded by the total width. The
symmetric power penalty is a simultaneous lower bound on both sides. -/
theorem total_loss_bound {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    (|x-q.2.1|/width q)^q.1 ≤ loss x q := by
  by_cases hx : x ≤ q.2.1
  · rw [loss_left hq hx,abs_of_nonpos (sub_nonpos.mpr hx),neg_sub]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hx) (width_pos hq).le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hx) hq.2.1 (by unfold width; linarith [hq.2.2]))
      (by linarith [hq.1])
  · have h := (lt_of_not_ge hx).le
    rw [loss_right hq h,abs_of_nonneg (sub_nonneg.mpr h)]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr h) (width_pos hq).le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr h) hq.2.2 (by unfold width; linarith [hq.2.1]))
      (by linarith [hq.1])

/-- A single comparison controls the two-piece model by GED with total
width, at the cost of log 2 in the log peak. -/
theorem logDensity_le_ged {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    logDensity x q ≤ Ged.logDensity x (totalChart q)+log 2 := by
  have hG := Gamma_pos_of_pos (show 0 < 1+1/q.1 by have := hq.1; positivity)
  have hW := width_pos hq
  have h := total_loss_bound hq x
  unfold logDensity Ged.logDensity totalChart
  simp only [Prod.fst,Prod.snd]
  rw [log_mul (mul_ne_zero (by norm_num) hW.ne') hG.ne',
    log_mul (by norm_num) hW.ne']
  linarith

theorem logDensity_measurable (q : Parameter) : Measurable (fun x ↦ logDensity x q) := by
  unfold logDensity loss
  fun_prop

theorem density_measurable (q : Parameter) : Measurable (density q) :=
  continuous_exp.measurable.comp (logDensity_measurable q)

theorem density_pos (q : Parameter) (x : ℝ) : 0 < density q x := exp_pos _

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

/-- Half-line normalization of the unit power kernel at positive scale. -/
theorem right_kernel_integral {v b : ℝ} (hv : 0 < v) (hb : 0 < b) :
    (∫ x in Ioi (0:ℝ), exp (-(x/b)^v)) = b*Gamma (1+1/v) := by
  have hs := integral_comp_mul_left_Ioi (fun x : ℝ ↦ exp (-x^v)) 0 (inv_pos.mpr hb)
  simp only [div_eq_mul_inv, mul_zero,inv_inv,smul_eq_mul] at hs ⊢
  rw [show (fun x : ℝ ↦ exp (-(x*b⁻¹)^v)) = fun x ↦ exp (-(b⁻¹*x)^v) by
    funext x; rw [mul_comm x]] 
  rw [hs]
  have hh := integral_rpow_mul_exp_neg_rpow hv (q := 0) (by norm_num)
  simp only [rpow_zero,one_mul,zero_add] at hh
  rw [hh,one_mul,add_comm 1 _,Gamma_add_one (inv_ne_zero hv.ne')]
  simp [one_div]

theorem integral_density {q : Parameter} (hq : q ∈ domain) :
    (∫ x, density q x) = 1 := by
  have hv : 0 < q.1 := by linarith [hq.1]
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
    simp only [Function.comp_def,neg_neg] at hh
    rw [hh,← right_kernel_integral hv hq.2.1]
    apply setIntegral_congr_fun measurableSet_Ioi
    intro y hy
    have h : -y+q.2.1 ≤ q.2.1 := by linarith [show 0 < y from hy]
    change exp (-loss (-y+q.2.1) q) = _
    rw [loss_left hq h]
    congr 3 <;> ring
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

theorem law_null_iff (p : Parameter) (A : Set ℝ) : law p A = 0 ↔ volume A = 0 := by
  rw [law,withDensity_apply_eq_zero (density_measurable p).ennreal_ofReal]
  have h : {x : ℝ | ENNReal.ofReal (density p x) ≠ 0} = univ := by
    ext x
    simp [density_pos]
  rw [h,univ_inter]

end Asymptotics.SgedKernel
end
