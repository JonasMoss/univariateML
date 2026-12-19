module

public import UnivariateML.Family.Beta
public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Analysis.Analytic.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! # The real digamma function

`psi` is $\Gamma'/\Gamma$ on the reals. On $(0,\infty)$ it is analytic and
is the derivative of $\log\Gamma$. `logBeta_eq` writes the log beta
normalizer through $\log\Gamma$.
-/

@[expose] public section

open Set Filter Topology Real

namespace Asymptotics.Special

noncomputable section

def psi (k : ℝ) : ℝ := deriv Real.Gamma k / Real.Gamma k

theorem analyticAt_Gamma {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ Real.Gamma k := by
  have h : AnalyticAt ℂ Complex.Gamma (k : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (k : ℂ).re from hk))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    have hz' : 0 < z.re := hz
    linarith [Nat.cast_nonneg (α := ℝ) i]
  exact h.re_ofReal

theorem analyticAt_psi {k : ℝ} (hk : 0 < k) : AnalyticAt ℝ psi k := by
  exact (analyticAt_Gamma hk).deriv.div (analyticAt_Gamma hk)
    (Real.Gamma_pos_of_pos hk).ne'

theorem hasDerivAt_logGamma {a : ℝ} (ha : 0 < a) :
    HasDerivAt (log ∘ Real.Gamma) (psi a) a := by
  have h := Real.hasDerivAt_Gamma_of_pos ha
  rw [psi,h.deriv]
  exact h.log (Gamma_pos_of_pos ha).ne'

theorem logBeta_eq {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    UnivariateML.Beta.logBeta (p,q) =
      log (Real.Gamma p)+log (Real.Gamma q)-log (Real.Gamma (p+q)) := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']

end

end Asymptotics.Special
