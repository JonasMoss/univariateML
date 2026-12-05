module

public import Asymptotics.Families.GEVSeamSlopeBounds
public import Asymptotics.Families.FrechetMajorantMoments

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ContDiff

namespace Asymptotics.GEVRegular

@[expose] noncomputable def zD (d : ℝ) (p h : Param) : ℝ :=
  -(h.1+standardized d p*h.2.1)/p.2.1

@[expose] noncomputable def zDD (d : ℝ) (p h : Param) : ℝ :=
  -2*zD d p h*h.2.1/p.2.1

@[expose] noncomputable def wD (d : ℝ) (p h : Param) : ℝ :=
  h.2.2*standardized d p+p.2.2*zD d p h

@[expose] noncomputable def wDD (d : ℝ) (p h : Param) : ℝ :=
  2*h.2.2*zD d p h+p.2.2*zDD d p h

@[expose] noncomputable def u (d : ℝ) (p : Param) : ℝ :=
  standardized d p*seamSlope (p.2.2*standardized d p)

@[expose] noncomputable def uD (d : ℝ) (p h : Param) : ℝ :=
  zD d p h*seamSlope (p.2.2*standardized d p)+
    standardized d p*deriv seamSlope (p.2.2*standardized d p)*wD d p h

@[expose] noncomputable def uDD (d : ℝ) (p h : Param) : ℝ :=
  zDD d p h*seamSlope (p.2.2*standardized d p)+
    2*zD d p h*deriv seamSlope (p.2.2*standardized d p)*wD d p h+
    standardized d p*(deriv (deriv seamSlope) (p.2.2*standardized d p)*(wD d p h)^2+
      deriv seamSlope (p.2.2*standardized d p)*wDD d p h)

@[expose] noncomputable def seamScoreD (d : ℝ) (p h : Param) : ℝ :=
  -h.2.1/p.2.1-deriv seamLogGap (p.2.2*standardized d p)*wD d p h-
    uD d p h+exp (-u d p)*uD d p h

@[expose] noncomputable def seamHessianD (d : ℝ) (p h : Param) : ℝ :=
  (h.2.1/p.2.1)^2-
    (deriv (deriv seamLogGap) (p.2.2*standardized d p)*(wD d p h)^2+
      deriv seamLogGap (p.2.2*standardized d p)*wDD d p h)-
    uDD d p h+exp (-u d p)*(uDD d p h-(uD d p h)^2)

private theorem line_first (p h : Param) (t : ℝ) :
    HasDerivAt (fun r : ℝ ↦ (p+r • h).1) h.1 t := by
  convert ((hasDerivAt_id t).mul_const h.1).const_add p.1 using 1 <;> simp

private theorem line_scale (p h : Param) (t : ℝ) :
    HasDerivAt (fun r : ℝ ↦ (p+r • h).2.1) h.2.1 t := by
  convert ((hasDerivAt_id t).mul_const h.2.1).const_add p.2.1 using 1 <;> simp

private theorem line_shape (p h : Param) (t : ℝ) :
    HasDerivAt (fun r : ℝ ↦ (p+r • h).2.2) h.2.2 t := by
  convert ((hasDerivAt_id t).mul_const h.2.2).const_add p.2.2 using 1 <;> simp

theorem standardized_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ standardized d (p+r • h)) (zD d (p+t • h) h) t := by
  have H := ((line_first p h t).const_sub (-d)).div (line_scale p h t) hs.ne'
  convert H using 1
  · rfl
  · unfold zD standardized
    field_simp [hs.ne']
    ring

theorem zD_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ zD d (p+r • h) h) (zDD d (p+t • h) h) t := by
  have H := (((standardized_line d p h t hs).mul_const h.2.1).const_add h.1).neg.div
    (line_scale p h t) hs.ne'
  convert H using 1
  · rfl
  · unfold zDD zD
    simp only [Pi.neg_apply]
    field_simp [hs.ne']
    ring

theorem w_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ (p+r • h).2.2*standardized d (p+r • h)) (wD d (p+t • h) h) t :=
  (line_shape p h t).mul (standardized_line d p h t hs)

theorem wD_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ wD d (p+r • h) h) (wDD d (p+t • h) h) t := by
  have H := ((standardized_line d p h t hs).const_mul h.2.2).add
    ((line_shape p h t).mul (zD_line d p h t hs))
  convert H using 1
  · rfl
  · unfold wDD
    ring

private theorem slope_derivative (w : ℝ) : HasDerivAt seamSlope (deriv seamSlope w) w :=
  (seamSlope_contDiff.differentiable (by norm_num) w).hasDerivAt

private theorem slope_second (w : ℝ) : HasDerivAt (deriv seamSlope) (deriv (deriv seamSlope) w) w := by
  have hc : ContDiff ℝ 1 (deriv seamSlope) := by
    have H := contDiff_succ_iff_deriv.mp (show ContDiff ℝ (1+1) seamSlope from
      by rw [show (1+1:ℕ∞ω)=2 by norm_num]; exact seamSlope_contDiff)
    exact H.2.2
  exact (hc.differentiable (by norm_num) w).hasDerivAt

theorem u_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ u d (p+r • h)) (uD d (p+t • h) h) t := by
  have H := (standardized_line d p h t hs).mul
    ((slope_derivative ((p+t • h).2.2*standardized d (p+t • h))).comp t (w_line d p h t hs))
  convert H using 1
  · rfl
  · unfold uD
    simp only [Function.comp_apply]
    ring

theorem uD_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ uD d (p+r • h) h) (uDD d (p+t • h) h) t := by
  let w := (p+t • h).2.2*standardized d (p+t • h)
  have hS := (slope_derivative w).comp t (w_line d p h t hs)
  have hS' := (slope_second w).comp t (w_line d p h t hs)
  have H := ((zD_line d p h t hs).mul hS).add
    (((standardized_line d p h t hs).mul hS').mul (wD_line d p h t hs))
  convert H using 1
  · rfl
  · unfold uDD
    dsimp [w]
    ring

theorem seamUpper_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ seamUpper d (p+r • h)) (seamScoreD d (p+t • h) h) t := by
  let w := (p+t • h).2.2*standardized d (p+t • h)
  have hL := ((seamLogGap_derivative w).congr_deriv (seamLogGap_derivative w).deriv.symm).comp t
    (w_line d p h t hs)
  have H := ((((line_scale p h t).log hs.ne').neg.sub hL).sub
    (u_line d p h t hs)).sub (u_line d p h t hs).neg.exp
  convert H using 1
  · rfl
  · unfold seamScoreD
    dsimp [w]
    ring

theorem seamScoreD_line (d : ℝ) (p h : Param) (t : ℝ) (hs : 0<(p+t • h).2.1) :
    HasDerivAt (fun r ↦ seamScoreD d (p+r • h) h) (seamHessianD d (p+t • h) h) t := by
  let w := (p+t • h).2.2*standardized d (p+t • h)
  have hL := ((seamLogGap_second w).congr_deriv (seamLogGap_second w).deriv.symm).comp t
    (w_line d p h t hs)
  have H := (((((hasDerivAt_const t (-h.2.1)).div (line_scale p h t) hs.ne').sub
    (hL.mul (wD_line d p h t hs))).sub (uD_line d p h t hs)).add
      ((u_line d p h t hs).neg.exp.mul (uD_line d p h t hs)))
  convert H using 1
  · rfl
  · unfold seamHessianD
    dsimp [w]
    field_simp [hs.ne']
    ring

end Asymptotics.GEVRegular
end
