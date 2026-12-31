module

public import Asymptotics.Families.GKSkewLimit
import all Asymptotics.Families.GKTailSkewLimits
import all UnivariateML.Family.GKFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The g-and-k likelihood at infinite skew and a moving median

If an observation equals the limiting median, the product of skew
and latent coordinate changes the limiting Jacobian. Every finite
value of this product can be realized while moving the median.
With median held the product is necessarily zero.

## Deviations

The paths change only skew and, when allowed, median. A later comparison
will also bound paths that vary scale and tail.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


def offset (p : Param) (y : ℝ) : Param := ((p.1.1 + y,p.1.2),p.2)

theorem offset_zero (p : Param) : offset p 0 = p := by simp [offset]

theorem offset_mem (hp : p ∈ D) (y : ℝ) : offset p y ∈ D := hp

def endValue (a t x : ℝ) (p : Param) :=
  if x = p.1.1 then -log p.1.2 - log ((GK.shape t).D 1) else endScore a x p

def limitSum (a t : ℝ) (x : Fin n → ℝ) (p : Param) := ∑ i, endValue a t (x i) p

theorem slope_eq (g z : ℝ) : (GK.shape g).D z = (GK.shape (g * z)).D 1 := by
  simp [GK.shape,mul_assoc]

theorem slope_pos (t : ℝ) : 0 < (GK.shape t).D 1 :=
  lt_of_lt_of_le (by norm_num : (0 : ℝ) < 1/500) (GKFit.slope t 1)

theorem bound_center (hp : p ∈ D) (g x : ℝ) :
    L g x p ≤ -log p.1.2 - log ((GK.shape (g * inv g x p)).D 1) := by
  let z := inv g x p
  have h := slope_pos (g * z)
  rw [L_inv hp,score,← slope_eq]
  have hd : 0 < (GK.shape g).D z := by rwa [slope_eq]
  have hh : p.1.2 * (GK.shape g).D z ≤ jac (GK.shape g) p.1.2 p.2 z :=
    mul_le_mul (le_mul_of_one_le_right hp.1.le (UnivariateML.GKTail.expansion g z hp.2))
      (le_add_of_nonneg_right (mul_nonneg hp.2 ((GK.regular g).monoP z))) hd.le
      (mul_nonneg hp.1.le (exp_pos _).le)
  have hv := log_le_log (mul_pos hp.1 hd) hh
  rw [log_mul hp.1.ne' hd.ne'] at hv
  linarith [sq_nonneg z]

def slide (p : Param) (t g : ℝ) :=
  -(p.1.2 * exp (p.2 * log (1 + (t / g)^2)) * (t / g * ((9 * exp t + 1) / (5 * (exp t + 1)))))

theorem slide_zero (p : Param) (g : ℝ) : slide p 0 g = 0 := by simp [slide]

theorem slides (p : Param) (t a : ℝ) :
    Tendsto (fun y ↦ offset p (slide p t (a * y))) atTop (𝓝 p) := by
  have hz : Tendsto (fun y : ℝ ↦ t / (a * y)) atTop (𝓝 0) := by
    simp_rw [← div_div]
    exact tendsto_const_nhds.div_atTop tendsto_id
  have hu : Tendsto (fun y ↦ slide p t (a * y)) atTop (𝓝 0) := by
    unfold slide
    simpa only [zero_mul,mul_zero,neg_zero] using
      (((((hz.pow 2).const_add 1).log (by norm_num)).const_mul p.2).rexp.const_mul p.1.2).mul
        (hz.mul_const ((9 * exp t + 1) / (5 * (exp t + 1)))) |>.neg
  simpa only [Function.comp_def,offset_zero] using
    ((show Continuous (offset p) by unfold offset; fun_prop).tendsto 0).comp hu

theorem slide_eval (hp : p ∈ D) (hg : g ≠ 0) (t : ℝ) :
    inv g p.1.1 (offset p (slide p t g)) = t / g := by
  apply (mono (offset_mem hp _) g).injective
  rw [eval_inv (offset_mem hp _)]
  simp [offset,slide,Q,forward,GK.shape,mul_div_cancel₀ t hg]

theorem slide_score (hp : p ∈ D) (ha : a ≠ 0) (t : ℝ) :
    Tendsto (fun y ↦ L (a * y) p.1.1 (offset p (slide p t (a * y)))) atTop
      (𝓝 (-log p.1.2 - log ((GK.shape t).D 1))) := by
  have hz : Tendsto (fun y : ℝ ↦ t / (a * y)) atTop (𝓝 0) := by
    simp_rw [← div_div]
    exact tendsto_const_nhds.div_atTop tendsto_id
  have hs : slope t = (GK.shape t).D 1 := by simp [GKTail.slope,GK.shape]
  have hj : J p 0 (coeff t) (slope t) = p.1.2 * (GK.shape t).D 1 := by simp [J,hs]
  have hc : Continuous (fun z ↦ J p z (coeff t) (slope t)) := by
    unfold J
    fun_prop (disch := intros; positivity)
  have hJ := ((hc.tendsto 0).comp hz).log
    (show J p 0 (coeff t) (slope t) ≠ 0 by rw [hj]; exact (mul_pos hp.1 (slope_pos t)).ne')
  have he := ((hz.pow 2).neg.div_const 2).sub hJ
  rw [hj,log_mul hp.1.ne' (slope_pos t).ne',show -((0 : ℝ)^2) / 2 -
    (log p.1.2 + log ((GK.shape t).D 1)) = -log p.1.2 - log ((GK.shape t).D 1) by ring] at he
  apply he.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with y hy
  have hn := mul_ne_zero ha hy.ne'
  rw [L_inv (offset_mem hp _),slide_eval hp hn,score,J_eq,mul_div_cancel₀ t hn]
  rfl

theorem realized (hp : p ∈ D) (ha : a ≠ 0) (t : ℝ) (x : Fin n → ℝ) :
    Tendsto (fun y ↦ total (a * y) x (offset p (slide p t (a * y)))) atTop
      (𝓝 (limitSum a t x p)) := by
  apply tendsto_finsetSum
  intro i _
  by_cases h : x i = p.1.1
  · rw [endValue,ite_eq_left h]
    simp_rw [h]
    exact slide_score hp ha t
  · rw [endValue,ite_eq_right h]
    exact off_center hp (.of_forall fun _ ↦ offset_mem hp _) (slides p t a) ha tendsto_id h

end
end Asymptotics.GKSkew
end
