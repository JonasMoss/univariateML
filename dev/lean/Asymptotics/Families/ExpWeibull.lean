module

public import UnivariateML.Family.ShapeFacesExpWeibull
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

public section

open Set

namespace Asymptotics.ExpWeibull

/-- Shape, physical scale, exponent (the existence-library order). -/
abbrev Param := ℝ × ℝ × ℝ

@[expose] def domain : Set Param := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}

@[expose] noncomputable def logDensity (x : ℝ) (p : Param) : ℝ :=
  UnivariateML.Weibull.logDensity p.1 p.2.1 x + Real.log p.2.2 +
    (p.2.2-1)*Real.log (1-Real.exp (-((x/p.2.1)^p.1)))

theorem logDensity_eq {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    logDensity x p = Real.log p.1+Real.log p.2.2-Real.log x+
      p.1*Real.log (x/p.2.1)-Real.exp (Real.log (x/p.2.1)*p.1)+
      (p.2.2-1)*Real.log (1-Real.exp (-Real.exp (Real.log (x/p.2.1)*p.1))) := by
  rw [logDensity,UnivariateML.Weibull.logDensity,Real.rpow_def_of_pos (div_pos hx hp.2.1)]
  rw [Real.log_div hx.ne' hp.2.1.ne']
  ring

theorem logDensity_contDiffAt {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    ContDiffAt ℝ 2 (logDensity x) p := by
  have hpos : 0 < x/p.2.1 := div_pos hx hp.2.1
  have hL : 0 < 1-Real.exp (-Real.exp (Real.log (x/p.2.1)*p.1)) :=
    sub_pos.mpr (Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _)))
  let F : Param → ℝ := fun q ↦ Real.log q.1+Real.log q.2.2-Real.log x+
      q.1*Real.log (x/q.2.1)-Real.exp (Real.log (x/q.2.1)*q.1)+
      (q.2.2-1)*Real.log (1-Real.exp (-Real.exp (Real.log (x/q.2.1)*q.1)))
  have hF : ContDiffAt ℝ 2 F p := by
    unfold F
    have h1 := hp.1.ne'
    have h2 := hp.2.1.ne'
    have h3 := hp.2.2.ne'
    have h4 := hpos.ne'
    have h5 := hL.ne'
    fun_prop (disch := assumption)
  apply hF.congr_of_eventuallyEq
  have ho : IsOpen domain := by
    unfold domain
    exact (isOpen_lt continuous_const continuous_fst).inter
      ((isOpen_lt continuous_const continuous_snd.fst).inter (isOpen_lt continuous_const continuous_snd.snd))
  filter_upwards [ho.mem_nhds hp] with q hq
  exact logDensity_eq hq hx

theorem sum_logDensity_eq {n : ℕ} (x : Fin n → ℝ) (p : Param) :
    (∑ i,logDensity (x i) p) = UnivariateML.ShapeFacesExpWeibull.logLik x p.1 p.2.1 p.2.2 := by
  unfold logDensity UnivariateML.ShapeFacesExpWeibull.logLik UnivariateML.Weibull.logLik
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul,← Finset.mul_sum]

end Asymptotics.ExpWeibull

end
