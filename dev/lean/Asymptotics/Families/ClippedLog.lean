module

public import Asymptotics.Families.CMBGrowingExpansion
import Mathlib.Analysis.Calculus.FDeriv.Extend
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

@[expose] public section
open Set Filter Topology Real
open scoped ContDiff

namespace Asymptotics.ClippedLog
noncomputable section

/-- Continue log below a positive threshold by its quadratic Taylor
polynomial. This is C², upper bounds the log, and has uniformly bounded
second derivative even on the negative real axis. -/
def f (d x : ℝ) := log (max x d)+min (x-d) 0/d-(min (x-d) 0)^2/(2*d^2)

def g (d x : ℝ) := (max x d)⁻¹-min (x-d) 0/d^2

def H (d x : ℝ) := -(max x d)⁻¹^2

theorem high_f {d x : ℝ} (h : d≤x) : f d x=log x := by
  simp [f,max_eq_left h,min_eq_right (sub_nonneg.mpr h)]

theorem low_f {d x : ℝ} (h : x≤d) :
    f d x=log d+(x-d)/d-(x-d)^2/(2*d^2) := by
  simp [f,max_eq_right h,min_eq_left (sub_nonpos.mpr h)]

theorem high_g {d x : ℝ} (h : d≤x) : g d x=x⁻¹ := by
  simp [g,max_eq_left h,min_eq_right (sub_nonneg.mpr h)]

theorem low_g {d x : ℝ} (h : x≤d) : g d x=d⁻¹-(x-d)/d^2 := by
  simp [g,max_eq_right h,min_eq_left (sub_nonpos.mpr h)]

theorem H_bound {d : ℝ} (hd : 0<d) (x : ℝ) : |H d x|≤d⁻¹^2 := by
  unfold H
  rw [abs_neg,abs_of_nonneg (sq_nonneg _)]
  exact pow_le_pow_left₀ (inv_nonneg.mpr (hd.le.trans (le_max_right _ _))) (inv_anti₀ hd (le_max_right _ _)) 2

theorem continuous_f {d : ℝ} (hd : 0<d) : Continuous (f d) := by
  unfold f
  have hm : ∀ x : ℝ, max x d≠0 := fun x ↦ (hd.trans_le (le_max_right _ _)).ne'
  fun_prop (disch := first | exact hm _ | positivity)

theorem continuous_g {d : ℝ} (hd : 0<d) : Continuous (g d) := by
  unfold g
  have hm : ∀ x : ℝ, max x d≠0 := fun x ↦ (hd.trans_le (le_max_right _ _)).ne'
  fun_prop (disch := first | exact hm _ | positivity)

theorem continuous_H {d : ℝ} (hd : 0<d) : Continuous (H d) := by
  unfold H
  have hm : ∀ x : ℝ, max x d≠0 := fun x ↦ (hd.trans_le (le_max_right _ _)).ne'
  fun_prop (disch := first | exact hm _ | positivity)

theorem hasDerivAt_f {d : ℝ} (hd : 0<d) (x : ℝ) : HasDerivAt (f d) (g d x) x := by
  apply hasDerivAt_of_hasDerivAt_of_ne' (x:=d) _ (continuous_f hd).continuousAt (continuous_g hd).continuousAt
  intro y hy
  rcases lt_or_gt_of_ne hy with hy|hy
  · rw [low_g hy.le]
    have h := (((hasDerivAt_id y).sub_const d).div_const d).const_add (log d) |>.sub
      ((((hasDerivAt_id y).sub_const d).pow 2).div_const (2*d^2))
    have h' : HasDerivAt (fun z : ℝ ↦ log d+(z-d)/d-(z-d)^2/(2*d^2)) (d⁻¹-(y-d)/d^2) y := by
      convert h using 1 <;> first | rfl | (simp; ring)
    apply h'.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hy] with z hz
    exact low_f hz.le
  · rw [high_g hy.le]
    apply (Real.hasDerivAt_log (hd.trans hy).ne').congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hy] with z hz
    exact high_f hz.le

theorem hasDerivAt_g {d : ℝ} (hd : 0<d) (x : ℝ) : HasDerivAt (g d) (H d x) x := by
  apply hasDerivAt_of_hasDerivAt_of_ne' (x:=d) _ (continuous_g hd).continuousAt (continuous_H hd).continuousAt
  intro y hy
  rcases lt_or_gt_of_ne hy with hy|hy
  · unfold H
    rw [max_eq_right hy.le]
    have h := (((hasDerivAt_id y).sub_const d).div_const (d^2)).const_sub d⁻¹
    have h' : HasDerivAt (fun z : ℝ ↦ d⁻¹-(z-d)/d^2) (-d⁻¹^2) y := by
      convert h using 1 <;> first | rfl | (simp [inv_pow] <;> ring)
    apply h'.congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hy] with z hz
    exact low_g hz.le
  · unfold H
    rw [max_eq_left hy.le]
    have h := hasDerivAt_inv (hd.trans hy).ne'
    rw [inv_pow] 
    apply h.congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hy] with z hz
    exact high_g hz.le

theorem contDiff_f {d : ℝ} (hd : 0<d) : ContDiff ℝ 2 (f d) := by
  have hg : ContDiff ℝ 1 (g d) := by
    apply contDiff_one_iff_deriv.mpr
    refine ⟨fun x ↦ (hasDerivAt_g hd x).differentiableAt,?_⟩
    have he : deriv (g d)=H d := funext fun x ↦ (hasDerivAt_g hd x).deriv
    rw [he]
    exact continuous_H hd
  rw [show (2:WithTop ℕ∞)=1+1 by norm_num,contDiff_succ_iff_deriv]
  refine ⟨fun x ↦ (hasDerivAt_f hd x).differentiableAt,?_⟩
  have he : deriv (f d)=g d := funext fun x ↦ (hasDerivAt_f hd x).deriv
  rw [he]
  exact ⟨by norm_num,hg⟩

theorem upper {d x : ℝ} (hd : 0<d) (hx : 0<x) : log x≤f d x := by
  by_cases h : d≤x
  · rw [high_f h]
  · have hlt : x<d := lt_of_not_ge h
    let u := 1-x/d
    have hu : 0≤u := by dsimp [u]; linarith [(div_lt_one hd).mpr hlt]
    have hu' : u<1 := by dsimp [u]; linarith [div_pos hx hd]
    have h := CMBGrowingFace.log_upper_second hu hu'
    have he : 1-u=x/d := by dsimp [u]; ring
    rw [he,log_div hx.ne' hd.ne'] at h
    rw [low_f hlt.le]
    dsimp [u] at h
    have he' : -(1-x/d)-(1-x/d)^2/2=(x-d)/d-(x-d)^2/(2*d^2) := by field_simp; ring
    rw [he'] at h
    linarith

end
end Asymptotics.ClippedLog
end
