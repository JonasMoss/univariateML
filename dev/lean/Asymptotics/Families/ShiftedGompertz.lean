module

public import UnivariateML.Family.ShapeFacesShiftedGompertz
public import Mathlib.Analysis.Calculus.ContDiff.Basic
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ShiftedGompertz

abbrev Param := ℝ × ℝ

@[expose] def domain : Set Param := Ioi 0 ×ˢ Ici 0

@[expose] noncomputable def logDensity (x : ℝ) (p : Param) : ℝ :=
  Real.log p.1 - p.1*x - p.2*Real.exp (-p.1*x) +
    Real.log (1+p.2*(1-Real.exp (-p.1*x)))

theorem logDensity_contDiffAt {p : Param} (hb : 0 < p.1) (hη : 0 < p.2) {x : ℝ}
    (hx : 0 ≤ x) : ContDiffAt ℝ 2 (logDensity x) p := by
  have hn : 0 ≤ 1-Real.exp (-p.1*x) :=
    sub_nonneg.mpr (Real.exp_le_one_iff.mpr (by nlinarith))
  have hpos : 0 < 1+p.2*(1-Real.exp (-p.1*x)) :=
    add_pos_of_pos_of_nonneg one_pos (mul_nonneg hη.le hn)
  unfold logDensity
  fun_prop (disch := first | exact hb.ne' | exact hpos.ne')

theorem sum_logDensity_eq {n : ℕ} (x : Fin n → ℝ) (p : Param) :
    (∑ i, logDensity (x i) p) = UnivariateML.ShapeFacesShiftedGompertz.logLik x p.1 p.2 := by
  unfold logDensity UnivariateML.ShapeFacesShiftedGompertz.logLik
    UnivariateML.ShapeFacesShiftedGompertz.survivalSum
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]

/-- The shifted Gompertz CDF has the stated positive density on its
fixed support. -/
@[expose] noncomputable def cdf (p : Param) (x : ℝ) : ℝ :=
  (1-Real.exp (-p.1*x))*Real.exp (-p.2*Real.exp (-p.1*x))

theorem cdf_derivative {p : Param} (hb : 0 < p.1) (hη : 0 ≤ p.2) {x : ℝ}
    (hx : 0 ≤ x) : HasDerivAt (cdf p) (Real.exp (logDensity x p)) x := by
  have hd := (((hasDerivAt_id x).const_mul (-p.1)).exp)
  have h := (hd.const_sub 1).mul ((hd.const_mul (-p.2)).exp)
  have hn : 0 ≤ 1-Real.exp (-p.1*x) :=
    sub_nonneg.mpr (Real.exp_le_one_iff.mpr (by nlinarith))
  have hpos : 0 < 1+p.2*(1-Real.exp (-p.1*x)) :=
    add_pos_of_pos_of_nonneg one_pos (mul_nonneg hη hn)
  convert h using 1
  · rfl
  · rw [logDensity,Real.exp_add,Real.exp_log hpos,Real.exp_sub,Real.exp_sub,Real.exp_log hb]
    simp only [id_eq, mul_one]
    rw [div_eq_mul_inv,div_eq_mul_inv,← Real.exp_neg (p.1*x),← Real.exp_neg (p.2*Real.exp (-p.1*x))]
    ring

theorem density_integral {p : Param} (hb : 0 < p.1) (hη : 0 ≤ p.2) :
    (∫ x in Ioi (0:ℝ), Real.exp (logDensity x p)) = 1 := by
  have htail : Tendsto (fun x : ℝ ↦ Real.exp (-p.1*x)) atTop (𝓝 0) :=
    Real.tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos hb))
  have hlim : Tendsto (cdf p) atTop (𝓝 1) := by
    have h := (tendsto_const_nhds (x := (1:ℝ))).sub htail
    have h' := Real.continuous_exp.continuousAt.tendsto.comp (htail.const_mul (-p.2))
    unfold cdf
    simpa [Function.comp_def,neg_mul] using h.mul h'
  have h := integral_Ioi_of_hasDerivAt_of_nonneg'
    (a:=0) (fun x hx ↦ cdf_derivative hb hη hx)
    (fun x _ ↦ (Real.exp_pos _).le) hlim
  simpa [cdf] using h

end Asymptotics.ShiftedGompertz

end
