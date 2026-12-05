module

public import Asymptotics.Families.GenBetaConditionalHeldUpperBounds
public import Asymptotics.Families.GenBetaGapCurvature
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.GenBetaConditionalAllFreeShape
open GenBetaPowerLocal GenBetaMoving GenBetaGapCurvature

noncomputable def gapLog (a x : ℝ) := log (1-exp (-(a*x)))

theorem gapLog_deriv {a x : ℝ} (ha : 0<a) (hx : 0<x) :
    HasDerivAt (gapLog a) (pole a x) x := by
  have H := ((((hasDerivAt_id x).const_mul a).neg.exp).const_sub 1).log (base_pos ha hx).ne'
  convert H using 1
  · rfl
  · unfold pole
    simp
    ring

theorem gapLog_strictConcave {a : ℝ} (ha : 0<a) : StrictConcaveOn ℝ (Ioi 0) (gapLog a) := by
  apply strictConcaveOn_of_deriv2_neg (convex_Ioi (0:ℝ))
    (fun x hx ↦ (gapLog_deriv ha hx).continuousAt.continuousWithinAt)
  rw [interior_Ioi]
  intro x hx
  have he : deriv (gapLog a)=ᶠ[𝓝 x] pole a := by
    filter_upwards [Ioi_mem_nhds (show 0<x from hx)] with y hy
    exact (gapLog_deriv ha hy).deriv
  rw [Function.iterate_succ_apply',Function.iterate_one,he.deriv_eq,(pole_deriv ha hx).deriv]
  have hp : 0<pole a x := by
    unfold pole
    exact div_pos (mul_pos ha (exp_pos _)) (base_pos ha hx)
  nlinarith [mul_pos ha hp]

noncomputable def curvatureContrast (p : V) :=
  log (density 0 p 1)+log (density 0 p 3)-2*log (density 0 p 2)

theorem curvature_identity (p : V) :
    curvatureContrast p=(p 2-1)*(gapLog (p 0) 1+gapLog (p 0) 3-2*gapLog (p 0) 2) := by
  have h (x : ℝ) (hx : 0<x) : log (density 0 p x)=
      log (p 0)-UnivariateML.Beta.logBeta (p 1,p 2)-p 0*p 1*x+(p 2-1)*gapLog (p 0) x := by
    rw [density,ite_eq_left hx,log_exp,sub_zero]
    unfold logDensity Kumar.base gapLog
    rw [exp_log hx]
    ring
  unfold curvatureContrast
  rw [h 1 (by norm_num),h 3 (by norm_num),h 2 (by norm_num)]
  ring

theorem gap_curvature_negative {a : ℝ} (ha : 0<a) :
    gapLog a 1+gapLog a 3-2*gapLog a 2<0 := by
  have h := gapLog_strictConcave ha
  have H := h.2 (show (1:ℝ)∈Ioi 0 by norm_num) (show (3:ℝ)∈Ioi 0 by norm_num)
    (by norm_num : (1:ℝ)≠3) (show (0:ℝ)<1/2 by norm_num) (show (0:ℝ)<1/2 by norm_num)
    (show (1/2:ℝ)+1/2=1 by norm_num)
  norm_num [smul_eq_mul] at H
  linarith

/-- The physical log-density of a subunit truth has strictly positive
three-point curvature. Any candidate with upper shape at least one
has nonpositive curvature. This separates that entire shape region
pointwise, rather than only along the unit alias. -/
theorem separates_upper_ge_one {p q : V} (hp : p∈positiveDomain) (ha : p 2<1)
    (hq : q∈positiveDomain) (hqa : 1≤q 2) :
    0<curvatureContrast p ∧ curvatureContrast q≤0 := by
  rw [curvature_identity p,curvature_identity q]
  exact ⟨mul_pos_of_neg_of_neg (by linarith) (gap_curvature_negative hp.1),
    mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hqa) (gap_curvature_negative hq.1).le⟩

/-- A candidate cannot match the three positive-gap log density values
arbitrarily well while its upper shape is at least one. This is a
deterministic separation, not yet a uniform empirical likelihood gap. -/
theorem three_point_gap {p : V} (hp : p∈positiveDomain) (ha : p 2<1) :
    ∃ ε>0,∀ q∈positiveDomain,1≤q 2 →
      ε≤max |log (density 0 q 1)-log (density 0 p 1)|
        (max |log (density 0 q 2)-log (density 0 p 2)|
          |log (density 0 q 3)-log (density 0 p 3)|) := by
  have hP : 0<curvatureContrast p := by
    rw [curvature_identity]
    exact mul_pos_of_neg_of_neg (by linarith) (gap_curvature_negative hp.1)
  refine ⟨curvatureContrast p/4,by positivity,?_⟩
  intro q hq hqa
  have hQ := (separates_upper_ge_one hp ha hq hqa).2
  by_contra! h
  have h1 := (le_max_left (|log (density 0 q 1)-log (density 0 p 1)|) _).trans_lt h
  have h2 := ((le_max_left (|log (density 0 q 2)-log (density 0 p 2)|) _).trans (le_max_right _ _)).trans_lt h
  have h3 := ((le_max_right (|log (density 0 q 2)-log (density 0 p 2)|) _).trans (le_max_right _ _)).trans_lt h
  unfold curvatureContrast at hQ h1 h2 h3
  linarith [(neg_abs_le (log (density 0 q 1)-log (density 0 p 1))),
    neg_abs_le (log (density 0 q 3)-log (density 0 p 3)),
    le_abs_self (log (density 0 q 2)-log (density 0 p 2))]

end Asymptotics.GenBetaConditionalAllFreeShape
