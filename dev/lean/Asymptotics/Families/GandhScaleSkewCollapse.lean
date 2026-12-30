module

public import Asymptotics.Families.GandhScaleSkewAttainment
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Unbounded Tukey likelihood at median collapse

Use the path with skew v and scale v exp(−v). The positive observations
have bounded latent coordinates, while the Gaussian cost at each negative
observation is at most v divided by h up to constants. The Jacobian costs
at most log v plus a constant in either case.

## Deviations

A strictly positive central gain is required. The zero gain limit is
controlled by the upper bounds in the attainment proof.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

variable {R : ℝ}

def cap (h R y : ℝ) := R * W h 1 + 2*|y| + 1

theorem cap_ge (h y : ℝ) (hR : 0 < R) : 1 ≤ cap h R y := by
  unfold cap
  linarith [mul_pos hR (wpos h 1), abs_nonneg y]

theorem cap_bound (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r) (hR : r ≤ R)
    (hz : F h v (v * r) z = y) : r * W h z ≤ cap h R y := by
  have hv' : 0 < v := one_pos.trans_le hv
  have hp := mul_pos (hr.trans_le hR) (wpos h 1)
  have hq := mul_pos hr (wpos h z)
  unfold cap
  by_cases hd : |z| ≤ 1
  · have hw : W h z ≤ W h 1 := by
      unfold W
      rw [← sq_abs z]
      gcongr
    linarith [mul_le_mul hR hw (wpos h z).le (hr.trans_le hR).le, abs_nonneg y]
  have he := scaled_eq hv' hz
  rcases le_total 0 z with ht|ht
  · rw [abs_of_nonneg ht] at hd
    have hn : 2 ≤ exp (v*z) := by nlinarith [add_one_le_exp (v*z)]
    linarith [mul_le_mul_of_nonneg_left hn hq.le, le_abs_self y]
  rw [abs_of_nonpos ht] at hd
  have hn : 2 ≤ exp (-(v*z)) := by nlinarith [add_one_le_exp (-(v*z))]
  have hm := mul_le_mul_of_nonneg_right hn (exp_pos (v*z)).le
  rw [← exp_add, neg_add_cancel, exp_zero] at hm
  linarith [mul_le_mul_of_nonneg_left hm hq.le, neg_le_abs y]

theorem latent_bound (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r) (hR : r ≤ R)
    (hz : F h v (v * r) z = y) :
    h*(z^2/2) ≤ log (cap h R y) - log r ∧
    h * |z| ≤ log (cap h R y) - log r + h := by
  have he := log_le_log (mul_pos hr (wpos h z)) (cap_bound hh hv hr hR hz)
  rw [log_mul hr.ne' (wpos h z).ne', W, log_exp] at he
  have hs : |z| ≤ z^2/2 + 1 := by linarith [sq_nonneg (|z|-1), sq_abs z]
  constructor <;> linarith [mul_le_mul_of_nonneg_left hs hh.le]

def cost (h R y : ℝ) := cap h R y + |y| + (log (cap h R y) + h + 1) * |y|

theorem cost_pos (hh : 0 < h) (hR : 0 < R) (y : ℝ) : 0 < cost h R y := by
  have hc := cap_ge h y hR
  have hl := Real.log_nonneg hc
  have hp := one_pos.trans_le hc
  unfold cost
  positivity

theorem cost_bound (hh : 0 < h) (hv : 1 ≤ v) (hr : 0 < r) (hR : r ≤ R)
    (hl : -v ≤ log r) (hz : F h v (v * r) z = y) :
    J h v (v * r) z ≤ v * cost h R y := by
  have hp := hr.trans_le hR
  have he := (latent_bound hh hv hr hR hz).2
  have h1 : h*|z| ≤ v * (log (cap h R y) + h + 1) := by
    linarith [le_mul_of_one_le_left (add_nonneg (Real.log_nonneg (cap_ge h y hp)) hh.le) hv]
  have h2 := mul_le_mul_of_nonneg_right h1 (abs_nonneg y)
  have h3 : h*z*y ≤ h * |z| * |y| := by
    rw [mul_assoc, mul_assoc h, ← abs_mul]
    exact mul_le_mul_of_nonneg_left (le_abs_self _) hh.le
  rw [scaled_jac hz, cost]
  linarith only [h2, h3, mul_le_mul_of_nonneg_left
    (add_le_add (cap_bound hh hv hr hR hz) (le_abs_self y)) (one_pos.trans_le hv).le]

theorem favorable (hh : 0 < h) (hv : 1 ≤ v) (hy : 0 < y)
    (hz : F h v (v * exp (-v)) z = y) : z^2/2 ≤ (1 + log (1+y))^2/2 := by
  have hv' := one_pos.trans_le hv
  have hs := mul_pos hv' (exp_pos (-v))
  have he := scaled_eq hv' hz
  have ht := pos_side hh hs hz hy
  have hw := wge hh z
  have h1 : exp (v*z + -v) ≤ 1 + y := by
    have hu : exp (-v) ≤ 1 := exp_le_one_iff.mpr (by linarith)
    rw [exp_add]
    apply le_of_mul_le_mul_right _ (wpos h z)
    linarith [mul_le_mul_of_nonneg_right hu (wpos h z).le,
      le_mul_of_one_le_right hy.le hw]
  have hl := log_le_log (exp_pos _) h1
  rw [log_exp] at hl
  have hn := Real.log_nonneg (show 1 ≤ 1+y by linarith)
  have h2 : z ≤ 1 + log (1+y) := by
    apply (mul_le_mul_iff_right₀ hv').mp
    linarith [le_mul_of_one_le_left hn hv]
  gcongr

theorem collapse_cell (hh : 0 < h) (y : ℝ) :
    ∃ A : ℝ, ∀ v : ℝ, 1 ≤ v →
      central h y * v - h * log v - A ≤ h * L h y v (v * exp (-v)) := by
  by_cases hy : y = 0
  · subst y
    refine ⟨0, fun v hv ↦ ?_⟩
    have hv' := one_pos.trans_le hv
    rw [center hh (mul_pos hv' (exp_pos _)), log_mul hv'.ne' (exp_pos _).ne', log_exp]
    simp [central]
    linarith
  let A := log (cap h 1 y) + h*((1+log (1+y))^2/2)
  refine ⟨A + h * log (cost h 1 y), fun v hv ↦ ?_⟩
  have hv' := one_pos.trans_le hv
  have hr := exp_pos (-v)
  have hr' : exp (-v) ≤ 1 := exp_le_one_iff.mpr (by linarith)
  have hs := mul_pos hv' hr
  let z := Z h y v (v * exp (-v))
  have hz : F h v (v * exp (-v)) z = y := evaluate hh hs v y
  have hj := log_le_log (jpos hh hs v z) (cost_bound hh hv hr hr'
    (by rw [log_exp]) hz)
  rw [log_mul hv'.ne' (cost_pos hh one_pos y).ne'] at hj
  have hl : central h y * v + h*(z^2/2) ≤ A := by
    unfold central A
    rw [ite_eq_right hy]
    split
    · have ht := (latent_bound hh hv hr hr' hz).1
      rw [log_exp] at ht
      linarith [mul_nonneg hh.le (sq_nonneg (1 + log (1+y)))]
    · have hp : 0 < y := by grind
      linarith [Real.log_nonneg (cap_ge h y one_pos),
        mul_le_mul_of_nonneg_left (favorable hh hv hp hz) hh.le]
  rw [log_at hh hs hz]
  linarith [mul_le_mul_of_nonneg_left hj hh.le]

theorem linear_gain {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (B : ℝ) :
    ∀ᶠ t : ℝ in atTop, B < a*t - b * log t := by
  have ht := isLittleO_log_id_atTop.tendsto_div_nhds_zero
  filter_upwards [eventually_gt_atTop (0:ℝ), eventually_gt_atTop (2*B/a),
    ht.eventually (gt_mem_nhds (show 0 < a/(2*b) by positivity))] with t ht h₁ h₂
  change log t / t < a/(2*b) at h₂
  linarith [(div_lt_div_iff₀ ht (by positivity)).mp h₂, (div_lt_iff₀ ha).mp h₁]

def Diverges (h : ℝ) (x : Fin n → ℝ) :=
  ∀ b : ℝ, ∃ v σ, 0 < σ ∧ b < total h x v σ

theorem collapse {x : Fin n → ℝ} (hn : 0 < n) (hh : 0 < h)
    (hp : 0 < ∑ i, central h (x i)) : Diverges h x := by
  intro b
  choose A hA using fun i ↦ collapse_cell hh (x i)
  have hn' : (0 : ℝ) < n := by positivity
  obtain ⟨v, hv, hu⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (linear_gain hp (mul_pos hn' hh) (b*h + ∑ i, A i))).exists
  refine ⟨v, v * exp (-v), mul_pos (one_pos.trans hv) (exp_pos _), ?_⟩
  have he := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hA i v hv.le
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul, ← Finset.mul_sum] at he
  apply (mul_lt_mul_iff_right₀ hh).mp
  unfold total
  linarith

end
end Asymptotics.GandhScaleSkew
end
