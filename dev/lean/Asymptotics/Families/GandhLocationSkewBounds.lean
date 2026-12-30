module

public import Asymptotics.Families.GandhScaleSkewModel
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform large-skew bounds at fixed positive scale and tail

In the positive orientation the density peak grows strictly more
slowly than v². To reach that scale, the direct term of the Jacobian
forces v z to be very negative. The residual then has magnitude at
least σ/(2v) and the tail term is too large. At a fixed distance from
the median, the two sides have different logarithmic penalties.

## Deviations

The bounds require h > 0. Reflection gives the negative orientation.
Scores omit the common normal constant.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GandhScaleSkew

namespace Asymptotics.GandhLocationSkew

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ h v m t y z d : ℝ}

theorem peak (hh : 0 < h) (hs : 0 < σ) (R : ℝ) :
    ∀ᶠ v : ℝ in atTop, ∀ y, L h y v σ ≤ 2*log v - R := by
  let T := 2*exp R / (h*σ)
  have ht : 0 < T := by unfold T; positivity
  have ht' : h*σ*T = 2*exp R := by unfold T; field_simp
  filter_upwards [eventually_ge_atTop 1,eventually_ge_atTop (exp R/(σ * exp (-T))),
    eventually_ge_atTop (exp R/(σ/2))] with v hv h₀ h₁ y
  have hv' : 0 < v := by linarith
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs v y
  have hj := jpos hh hs v z
  have ha : exp R ≤ v*v*J h v σ z := by
    have hb : v ≤ v*v := le_mul_of_one_le_right hv'.le hv
    rcases le_total (-T) (v*z) with hg|hg
    · have he : σ * exp (-T) ≤ J h v σ z := by
        apply le_trans _ (UnivariateML.GandhTail.jac_floor v z hs hh.le)
        exact mul_le_mul (le_mul_of_one_le_right hs.le (wge hh z))
          (exp_le_exp.mpr hg) (exp_pos _).le (by positivity)
      exact ((div_le_iff₀ (by positivity)).mp h₀).trans
        (mul_le_mul hb he (by positivity) (by positivity))
    rcases le_total (σ/2) (σ+v*y) with hy|hy
    · exact ((div_le_iff₀ (by positivity)).mp h₁).trans
        (mul_le_mul hb (hy.trans (jbound hh hs hz)) (by positivity) (by positivity))
    have hd : σ/2 ≤ v*|y| := by linarith [mul_le_mul_of_nonneg_left (neg_le_abs y) hv'.le]
    have he : T ≤ v*|z| := by linarith [mul_le_mul_of_nonneg_left (neg_le_abs z) hv'.le]
    linarith only [ht',mul_le_mul_of_nonneg_left
      (mul_le_mul hd he ht.le (by positivity)) hh.le,
      mul_le_mul_of_nonneg_left (jtail hs hz) (show 0 ≤ v*v by positivity)]
  have hl := log_le_log (exp_pos _) ha
  rw [log_exp,log_mul (by positivity) hj.ne',log_mul hv'.ne' hv'.ne'] at hl
  rw [log_at hh hs hz]
  linarith [sq_nonneg z]

def loss (h σ d : ℝ) := max (-log d) ((log σ - log d)/h - log (h*d))

theorem right (hh : 0 < h) (hs : 0 < σ) (hv : 0 < v) (hd : 0 < d) (hy : d ≤ y) :
    L h y v σ ≤ loss h σ d - log v := by
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs v y
  have hj := jbound hh hs hz
  have hl := log_le_log (mul_pos hv hd) (show v*d ≤ J h v σ z by
    linarith [mul_le_mul_of_nonneg_left hy hv.le])
  rw [log_mul hv.ne' hd.ne'] at hl
  rw [log_at hh hs hz]
  linarith [sq_nonneg z,show -log d ≤ loss h σ d from le_max_left _ _]

theorem left (hh : 0 < h) (hs : 0 < σ) (hd : 0 < d) :
    ∀ᶠ v : ℝ in atTop, ∀ y ≤ -d, L h y v σ ≤ loss h σ d - log v / h := by
  filter_upwards [eventually_gt_atTop 0,eventually_ge_atTop (σ * W h 1 / d)] with v hv ht y hy
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs v y
  have h₀ := identity hz
  have he : v*d < σ*W h z := by
    linarith [mul_le_mul_of_nonneg_left hy hv.le,
      mul_pos (mul_pos hs (wpos h z)) (exp_pos (v*z))]
  have hz' : 1 ≤ |z| := by
    by_contra! hu
    apply he.not_ge
    refine le_trans ?_ ((div_le_iff₀ hd).mp ht)
    unfold W
    rw [← sq_abs z]
    gcongr
  have hd' : d ≤ |y| := by linarith [neg_le_abs y]
  have hj : h*d ≤ J h v σ z := by
    apply le_trans _ (jtail hs hz)
    exact (mul_le_mul_of_nonneg_left hd' hh.le).trans (le_mul_of_one_le_right
      (by positivity) hz')
  have hl := log_le_log (mul_pos hv hd) he.le
  rw [log_mul hv.ne' hd.ne',log_mul hs.ne' (wpos _ _).ne',W,log_exp] at hl
  have hc : ((log σ - log d)/h - log (h*d)) ≤ loss h σ d := le_max_right _ _
  rw [log_at hh hs hz]
  apply le_trans _ (sub_le_sub hc le_rfl)
  field_simp
  linarith [mul_le_mul_of_nonneg_left (log_le_log (mul_pos hh hd) hj) hh.le]

end
end Asymptotics.GandhLocationSkew
end
