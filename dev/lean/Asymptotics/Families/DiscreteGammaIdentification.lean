module

public import Asymptotics.Families.DiscreteGammaRegular
public import UnivariateML.Family.AllFreeDGamma
import all UnivariateML.Family.AllFreeDGamma
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Analysis.Calculus.LocalExtr.Rolle

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma UnivariateML.AllFreeDGamma

theorem gammaPDF_continuousAt_pos (a r : ℝ) {x : ℝ} (hx : 0 < x) :
    ContinuousAt (gammaPDFReal a r) x := by
  apply ContinuousAt.congr_of_eventuallyEq
    (f:=fun y : ℝ ↦ r^a/Gamma a*y^(a-1)*Real.exp (-(r*y)))
  · have h₁ : ContinuousAt (fun y : ℝ ↦ y^(a-1)) x := continuousAt_id.rpow_const (Or.inl hx.ne')
    have h₂ : ContinuousAt (fun y : ℝ ↦ Real.exp (-(r*y))) x := by fun_prop
    exact (continuousAt_const.mul h₁).mul h₂
  · filter_upwards [Ioi_mem_nhds hx] with y hy
    simp [gammaPDFReal,hy.le]

theorem scaled_gammaPDF {a r x : ℝ} (hr : 0 < r) (hx : 0 < x) :
    r*gammaPDFReal a 1 (x*r)=gammaPDFReal a r x := by
  rw [gammaPDFReal,gammaPDFReal,ite_eq_left (mul_pos hx hr).le,ite_eq_left hx.le,
    Real.mul_rpow hx.le hr.le]
  simp only [Real.one_rpow,one_mul]
  have he : r*r^(a-1)=r^a := by
    conv_lhs => lhs; rw [← Real.rpow_one r]
    rw [← Real.rpow_add hr]
    congr 1
    ring
  rw [show (-(x*r)) = -(r*x) by ring]
  calc
    _ = (r*r^(a-1))/Gamma a*x^(a-1)*Real.exp (-(r*x)) := by ring
    _ = _ := by rw [he]

theorem cell_fixed_integral {a r : ℝ} (ha : 0 < a) (hr : 0 < r) {k : ℕ} (hk : 0 < k) :
    cellProb a r k = ∫ x in (k:ℝ)..((k:ℝ)+1), gammaPDFReal a r x := by
  rw [cell_integral ha hr,← intervalIntegral.integral_of_le (mul_le_mul_of_nonneg_right (by linarith : (k:ℝ) ≤ (k:ℝ)+1) hr.le),← intervalIntegral.smul_integral_comp_mul_right]
  rw [smul_eq_mul,← intervalIntegral.integral_const_mul]
  apply intervalIntegral.integral_congr
  intro x hx
  rw [uIcc_of_le (by linarith : (k:ℝ) ≤ (k:ℝ)+1)] at hx
  exact scaled_gammaPDF hr ((Nat.cast_pos.mpr hk).trans_le hx.1)

theorem exists_cell_crossing {a r b t : ℝ} (ha : 0 < a) (hr : 0 < r)
    (hb : 0 < b) (ht : 0 < t) {k : ℕ} (hk : 0 < k)
    (he : cellProb a r k=cellProb b t k) :
    ∃ x ∈ Ioo (k:ℝ) ((k:ℝ)+1), gammaPDFReal a r x=gammaPDFReal b t x := by
  let f (x : ℝ) := gammaPDFReal a r x-gammaPDFReal b t x
  have hkc : 0 < (k:ℝ) := Nat.cast_pos.mpr hk
  have hc (x : ℝ) (hx : 0 < x) : ContinuousAt f x :=
    (gammaPDF_continuousAt_pos a r hx).sub (gammaPDF_continuousAt_pos b t hx)
  let F (x : ℝ) := ∫ y in (k:ℝ)..x, f y
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt F (f x) x := by
    apply intervalIntegral.integral_hasDerivAt_right
    · apply ContinuousOn.intervalIntegrable
      intro y hy
      have hy' : 0 < y := (lt_min hkc hx).trans_le hy.1
      exact (hc y hy').continuousWithinAt
    · exact ((measurable_gammaPDFReal a r).sub (measurable_gammaPDFReal b t)).stronglyMeasurable.stronglyMeasurableAtFilter
    · exact hc x hx
  have hF : ContinuousOn F (Icc (k:ℝ) ((k:ℝ)+1)) :=
    fun x hx ↦ (hd x (hkc.trans_le hx.1)).continuousAt.continuousWithinAt
  have hEq : F (k:ℝ)=F ((k:ℝ)+1) := by
    unfold F
    rw [intervalIntegral.integral_same,intervalIntegral.integral_sub]
    · rw [← cell_fixed_integral ha hr hk,← cell_fixed_integral hb ht hk,he,sub_self]
    all_goals
      apply ContinuousOn.intervalIntegrable
      intro x hx
      rw [uIcc_of_le (by linarith : (k:ℝ) ≤ (k:ℝ)+1)] at hx
      exact (gammaPDF_continuousAt_pos _ _ (hkc.trans_le hx.1)).continuousWithinAt
  obtain ⟨x,hx,hzero⟩ := exists_hasDerivAt_eq_zero (by linarith : (k:ℝ)<(k:ℝ)+1)
    hF hEq (fun x hx ↦ hd x (hkc.trans hx.1))
  exact ⟨x,hx,sub_eq_zero.mp hzero⟩

theorem gamma_log_eq {a r x : ℝ} (ha : 0 < a) (hr : 0 < r) (hx : 0 < x) :
    Real.log (gammaPDFReal a r x) =
      a*Real.log r-Real.log (Gamma a)+(a-1)*Real.log x-r*x := by
  rw [gammaPDFReal,ite_eq_left hx.le,Real.log_mul (by positivity [Gamma_pos_of_pos ha])
    (Real.exp_pos _).ne',Real.log_mul (by positivity [Gamma_pos_of_pos ha])
    (Real.rpow_pos_of_pos hx _).ne',Real.log_div (Real.rpow_pos_of_pos hr _).ne'
    (Gamma_pos_of_pos ha).ne',Real.log_rpow hr,Real.log_rpow hx,Real.log_exp]
  ring

/-- A constant plus a multiple of log x plus a multiple of x can have
three distinct positive zeros only if the two slope coefficients vanish. -/
theorem three_loglinear_zeros {A B C x y z : ℝ}
    (hx : 0 < x) (hxy : x < y) (hyz : y < z)
    (h1 : A+B*Real.log x+C*x=0) (h2 : A+B*Real.log y+C*y=0)
    (h3 : A+B*Real.log z+C*z=0) : B=0 ∧ C=0 := by
  let f (v : ℝ) := A+B*Real.log v+C*v
  have hd (v : ℝ) (hv : 0 < v) : HasDerivAt f (B/v+C) v := by
    convert (((Real.hasDerivAt_log hv.ne').const_mul B).const_add A).add
      ((hasDerivAt_id v).const_mul C) using 1
    · rfl
    · simp [div_eq_mul_inv]
  obtain ⟨u,hu,hu0⟩ := exists_hasDerivAt_eq_zero hxy
    (fun v hv ↦ (hd v (hx.trans_le hv.1)).continuousAt.continuousWithinAt)
    (show f x=f y by unfold f; rw [h1,h2])
    (fun v hv ↦ hd v (hx.trans hv.1))
  obtain ⟨v,hv,hv0⟩ := exists_hasDerivAt_eq_zero hyz
    (fun v hv ↦ (hd v ((hx.trans hxy).trans_le hv.1)).continuousAt.continuousWithinAt)
    (show f y=f z by unfold f; rw [h2,h3])
    (fun v hv ↦ hd v ((hx.trans hxy).trans hv.1))
  have hup : 0 < u := hx.trans hu.1
  have hvp : 0 < v := (hx.trans hxy).trans hv.1
  have h1' : B+C*u=0 := by field_simp [hup.ne'] at hu0; linarith
  have h2' : B+C*v=0 := by field_simp [hvp.ne'] at hv0; linarith
  have hneq : u-v ≠ 0 := sub_ne_zero.mpr (hu.2.trans hv.1).ne
  have hc : C=0 := (mul_eq_zero.mp (show C*(u-v)=0 by linarith)).resolve_right hneq
  rw [hc,zero_mul,add_zero] at h1'
  exact ⟨h1',hc⟩

/-- Three separated cell probabilities identify the physical parameters. -/
theorem three_cells_identifiable {a r b t : ℝ} (ha : 0 < a) (hr : 0 < r)
    (hb : 0 < b) (ht : 0 < t)
    (h1 : cellProb a r 1=cellProb b t 1)
    (h3 : cellProb a r 3=cellProb b t 3)
    (h5 : cellProb a r 5=cellProb b t 5) : a=b ∧ r=t := by
  obtain ⟨x,hx,he1⟩ := exists_cell_crossing ha hr hb ht (by omega) h1
  obtain ⟨y,hy,he3⟩ := exists_cell_crossing ha hr hb ht (by omega) h3
  obtain ⟨z,hz,he5⟩ := exists_cell_crossing ha hr hb ht (by omega) h5
  norm_num at hx hy hz
  have hzero (v : ℝ) (hv : 0 < v) (he : gammaPDFReal a r v=gammaPDFReal b t v) :
      (a*Real.log r-Real.log (Gamma a)-(b*Real.log t-Real.log (Gamma b)))+
      (a-b)*Real.log v+(t-r)*v=0 := by
    have hh := congrArg Real.log he
    rw [gamma_log_eq ha hr hv,gamma_log_eq hb ht hv] at hh
    linarith
  obtain ⟨hA,hR⟩ := three_loglinear_zeros (by linarith [hx.1])
    (by linarith [hx.2,hy.1]) (by linarith [hy.2,hz.1])
    (hzero x (by linarith [hx.1]) he1) (hzero y (by linarith [hy.1]) he3)
    (hzero z (by linarith [hz.1]) he5)
  exact ⟨sub_eq_zero.mp hA,(sub_eq_zero.mp hR).symm⟩

end Asymptotics.DiscreteGamma

end
