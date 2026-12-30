module

public import UnivariateML.Family.GandhSkewBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape likelihood bounds for the tail and skew together

For small tail the density may spike near the median when the skew
is very large. The opposite side pays a penalty proportional to 1/h.
The logarithmic upper cost elsewhere can be made less than any fixed
fraction of that penalty by increasing the additive constant.

## Deviations

All bounds hold on the graph with fixed positive scale. The
logarithmic dip bound is needed only off the median.
-/

@[expose] public section

namespace UnivariateML.GandhSkew

open Real GQuantile Gandh GandhTail Set Filter Topology

noncomputable section

variable {μ σ g h z x d c b : ℝ}

def dip (μ x : ℝ) := max 0 (-log |x - μ|)

def constant (σ : ℝ) := 2 + |log σ|

theorem dip_nonneg (μ x : ℝ) : 0 ≤ dip μ x := le_max_left _ _

theorem skew_mul (hs : 0 < σ) (hx : forward (shape g) μ σ h z = x) (hz : g * z ≤ 0) :
    |g| * |x - μ| ≤ σ * exp (h * (shape g).L z) := by
  have hj := skew_identity hx
  have hl := mul_le_mul_of_nonneg_left (exp_le_one_iff.mpr hz)
    (show 0 ≤ σ * exp (h * (shape g).L z) by positivity)
  rw [← abs_mul,abs_le]
  constructor <;> linarith [show 0 < σ * exp (h * (shape g).L z) * exp (g * z) by positivity,
    show 0 < σ * exp (h * (shape g).L z) by positivity]

theorem far (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (he : x ≠ μ) (hz : 1 < h * (shape g).L z) :
    score (shape g) σ h z ≤ constant σ + 2*dip μ x - z^2 / 4 := by
  have hd := abs_pos.mpr (sub_ne_zero.mpr he)
  have hj := (regular g).positive hs hh z
  change 1 < h * (z^2/2) at hz
  have hv : 0 < |z| := abs_pos.mpr (by rintro rfl; norm_num at hz)
  have hb : |x - μ| ≤ jac (shape g) σ h z * |z| := by
    have ha := mul_le_mul_of_nonneg_right (tail_part hs hx) hv.le
    rw [mul_assoc _ |z|,← sq,sq_abs] at ha
    linarith [mul_lt_mul_of_pos_right hz hd]
  have hl := log_le_log hd hb
  rw [log_mul hj.ne' hv.ne'] at hl
  unfold constant score
  linarith [log_le_sub_one_of_pos hv,sq_nonneg (|z|-2),sq_abs z,
    show -log |x - μ| ≤ dip μ x from le_max_right _ _,dip_nonneg μ x,abs_nonneg (log σ)]

theorem near (hs : 0 < σ) (hh : 0 < h) (hx : forward (shape g) μ σ h z = x)
    (he : x ≠ μ) (hz : h * (shape g).L z ≤ 1) (hg : g * z < -1) :
    score (shape g) σ h z ≤ constant σ + 2*dip μ x - log h := by
  have hd := abs_pos.mpr (sub_ne_zero.mpr he)
  have hj := (regular g).positive hs hh.le z
  have hl : |x - μ| ≤ σ * exp 1 * |z| := by
    have h₁ : 1 ≤ |g| * |z| := by rw [← abs_mul]; linarith [neg_le_abs (g * z)]
    have h₂ := skew_mul hs hx (by linarith)
    calc
      _ ≤ |g| * |x - μ| * |z| := by linarith [mul_le_mul_of_nonneg_left h₁ hd.le]
      _ ≤ σ * exp 1 * |z| := by
        exact mul_le_mul_of_nonneg_right (h₂.trans (by gcongr)) (abs_nonneg _)
  have h₃ : h * (|x - μ| * |x - μ|) ≤ σ * exp 1 * jac (shape g) σ h z := by
    linarith only [mul_le_mul_of_nonneg_left hl (show 0 ≤ h * |x - μ| by positivity),
      mul_le_mul_of_nonneg_left (tail_part hs hx) (show 0 ≤ σ * exp 1 by positivity)]
  have h₄ := log_le_log (by positivity) h₃
  rw [log_mul hh.ne' (by positivity),log_mul hd.ne' hd.ne',log_mul (by positivity) hj.ne',
    log_mul hs.ne' (exp_pos _).ne',log_exp] at h₄
  unfold score constant
  linarith [sq_nonneg z,le_abs_self (log σ),show -log |x - μ| ≤ dip μ x from le_max_right _ _]

theorem dip_bound (hs : 0 < σ) (hh : 0 < h) (hx : forward (shape g) μ σ h z = x)
    (he : x ≠ μ) :
    score (shape g) σ h z ≤ constant σ + 2*dip μ x + max 0 (-log h) := by
  rcases lt_or_ge 1 (h * (shape g).L z) with hz|hz
  · linarith [far hs hh.le hx he hz,sq_nonneg z,le_max_left (0:ℝ) (-log h)]
  rcases lt_or_ge (g*z) (-1) with hg|hg
  · linarith [near hs hh hx he hz hg,le_max_right (0:ℝ) (-log h)]
  have hl := log_le_log (by positivity) (jac_floor g z hs hh.le)
  rw [log_mul (by positivity) (exp_pos _).ne',log_mul hs.ne' (exp_pos _).ne',log_exp,log_exp] at hl
  unfold score constant
  have ht : 0 ≤ h * (shape g).L z := by dsimp [shape]; positivity
  linarith [sq_nonneg z,neg_le_abs (log σ),dip_nonneg μ x,le_max_left (0:ℝ) (-log h)]

theorem opposite (hs : 0 < σ) (hx : forward (shape g) μ σ h z = x)
    (hg : g * (x - μ) < -(σ * exp 1)) : 1 < h * (shape g).L z := by
  have hi := skew_identity hx
  have he : 0 < σ * exp (h * (shape g).L z) * exp (g*z) := by positivity
  apply exp_lt_exp.mp
  apply lt_of_mul_lt_mul_left _ hs.le
  linarith

def budget (σ a : ℝ) := constant σ + |log (a/4)|

def slack (g h : ℝ) := if h = 0 then (|g|+1)^2 else if h < 1 then 1/(4*h) else 0

theorem slack_nn (g : ℝ) (hh : 0 ≤ h) : 0 ≤ slack g h := by
  unfold slack
  split_ifs <;> positivity

theorem charge {a : ℝ} (ha : 0 < a) (hs : 0 < σ) (hh : 0 < h)
    (hx : forward (shape g) μ σ h z = x) (he : x ≠ μ) :
    score (shape g) σ h z ≤ budget σ a + 2*dip μ x + a*slack g h := by
  apply (dip_bound hs hh hx he).trans
  unfold budget slack
  rw [ite_eq_right hh.ne']
  split
  next hk =>
    have hl := log_le_sub_one_of_pos (div_pos (show 0 < a/4 by positivity) hh)
    rw [log_div (by positivity) hh.ne',show a/4/h = a*(1/(4*h)) by ring] at hl
    rw [max_eq_right (neg_nonneg.mpr (log_nonpos hh.le hk.le))]
    linarith [neg_le_abs (log (a/4))]
  next hk =>
    rw [max_eq_left (neg_nonpos.mpr (log_nonneg (le_of_not_gt hk)))]
    linarith [abs_nonneg (log (a/4))]

theorem penalty (hs : 0 < σ) (hh : 0 < h)
    (hx : forward (shape g) μ σ h z = x) (he : x ≠ μ)
    (hg : g * (x - μ) < -(σ * exp 1)) :
    score (shape g) σ h z ≤ constant σ + 2*dip μ x - 2*slack g h := by
  have hz := opposite hs hx hg
  have hu := far hs hh.le hx he hz
  unfold slack
  rw [ite_eq_right hh.ne']
  split
  · have h₂ : 2*(1/(4*h)) ≤ z^2/4 := by
      change 1 < h * (z^2/2) at hz
      field_simp
      linarith
    linarith
  · linarith [sq_nonneg z]

def toll (g h a : ℝ) : ℝ := if h = 0 then (|g|+1)^2 / a else slack g h

theorem toll_nn (g : ℝ) (hh : 0 ≤ h) {a : ℝ} (ha : 0 < a) : 0 ≤ toll g h a := by
  unfold toll
  split
  · positivity
  exact slack_nn g hh

theorem uniform {a : ℝ} (ha : 0 < a) (hs : 0 < σ) (hh : 0 ≤ h)
    (hx : forward (shape g) μ σ h z = x) (he : x ≠ μ) :
    score (shape g) σ h z ≤ budget σ a + 2*dip μ x + a*toll g h a := by
  rcases hh.eq_or_lt with rfl|hh
  · rw [toll,ite_eq_left rfl,mul_div_cancel₀ _ ha.ne']
    unfold budget constant
    linarith [score_scale hs le_rfl hs le_rfl g z,neg_le_abs (log σ),dip_nonneg μ x,
      abs_nonneg z,abs_nonneg (log (a/4)),sq_nonneg (|g|+1)]
  rw [toll,ite_eq_right hh.ne']
  exact charge ha hs hh hx he

def radius (σ d R : ℝ) :=
  max (σ*exp 1 / d) (max 1 (max (G σ d (-(2*R))) (H σ d (-(2*R)))))

theorem outside {R a : ℝ} (ha : 0 < a) (hs : 0 < σ) (hh : 0 ≤ h)
    (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) (hg : g * (x - μ) ≤ 0)
    (hu : radius σ d R < |g| ∨ radius σ d R < h) :
    score (shape g) σ h z ≤ budget σ a + 2*dip μ x - R - toll g h a := by
  have hb : score (shape g) σ h z < -(2*R) := by
    by_contra! hl
    have h₀ := pair_bound hs hh hx hd hx' hl
    exact hu.elim (fun h ↦ h.not_ge (h₀.1.trans
      ((le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))))
      (fun h ↦ h.not_ge (h₀.2.trans
        ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))))
  have he := sub_ne_zero.mp (abs_pos.mp (hd.trans_le hx'))
  have hv : 0 ≤ budget σ a + 2*dip μ x := by
    unfold budget constant
    have := dip_nonneg μ x
    positivity
  by_cases h₁ : 1 ≤ h
  · rw [toll,ite_eq_right (zero_lt_one.trans_le h₁).ne',slack,
      ite_eq_right (zero_lt_one.trans_le h₁).ne',ite_eq_right h₁.not_gt]
    have h₂ := uniform ha hs hh hx he
    rw [toll,ite_eq_right (zero_lt_one.trans_le h₁).ne',slack,
      ite_eq_right (zero_lt_one.trans_le h₁).ne',ite_eq_right h₁.not_gt] at h₂
    linarith
  have hm : 1 ≤ radius σ d R := (le_max_left _ _).trans (le_max_right _ _)
  have h₃ := hu.resolve_right (fun h' ↦ h₁ (hm.trans h'.le))
  have hw : g * (x - μ) < -(σ*exp 1) := by
    have hd' := (div_lt_iff₀ hd).mp ((le_max_left _ _).trans_lt h₃)
    have hf := hd'.trans_le (mul_le_mul_of_nonneg_left hx' (abs_nonneg g))
    rw [← abs_mul,abs_of_nonpos hg] at hf
    linarith
  have hp : 0 < h := by
    rcases hh.eq_or_lt with rfl|hp
    · have := opposite hs hx hw
      norm_num at this
    exact hp
  rw [toll,ite_eq_right hp.ne']
  have hc : constant σ ≤ budget σ a := le_add_of_nonneg_right (abs_nonneg _)
  linarith [penalty hs hp hx he hw]

end
end UnivariateML.GandhSkew
end
