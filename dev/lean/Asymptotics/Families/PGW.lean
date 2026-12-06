module

public import UnivariateML.Family.ShapeFacesPGW
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

public section

open Set

namespace Asymptotics.PGW

abbrev Param := ℝ × ℝ × ℝ

@[expose] def domain : Set Param := {p | 0 < p.1 ∧ 0 < p.2.1 ∧ 0 < p.2.2}

@[expose] noncomputable def logDensity (x : ℝ) (p : Param) : ℝ :=
  UnivariateML.ShapeFacesPGW.logDensity p.1 p.2.1 p.2.2 x

theorem logDensity_eq {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    logDensity x p = Real.log p.1+Real.log p.2.2-Real.log x+
      p.1*Real.log (x/p.2.1)+(p.2.2-1)*Real.log (1+Real.exp (Real.log (x/p.2.1)*p.1)) -
      (Real.exp (Real.log (1+Real.exp (Real.log (x/p.2.1)*p.1))*p.2.2)-1) := by
  unfold logDensity UnivariateML.ShapeFacesPGW.logDensity
  rw [Real.rpow_def_of_pos (div_pos hx hp.2.1),Real.rpow_def_of_pos (by positivity)]

theorem logDensity_contDiffAt {p : Param} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    ContDiffAt ℝ 2 (logDensity x) p := by
  have hpos : 0 < x/p.2.1 := div_pos hx hp.2.1
  have hL : 0 < 1+Real.exp (Real.log (x/p.2.1)*p.1) := by positivity
  let F : Param → ℝ := fun q ↦ Real.log q.1+Real.log q.2.2-Real.log x+
      q.1*Real.log (x/q.2.1)+(q.2.2-1)*Real.log (1+Real.exp (Real.log (x/q.2.1)*q.1)) -
      (Real.exp (Real.log (1+Real.exp (Real.log (x/q.2.1)*q.1))*q.2.2)-1)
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

end Asymptotics.PGW

end
