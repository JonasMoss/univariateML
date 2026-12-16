module

public import UnivariateML.Family.Fatigue
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-!
# Exterior bounds for Birnbaum–Saunders likelihoods

One envelope covers both moving-threshold planes with shape or scale
held. The only data inputs are a small left-tail fraction, at least one
low observation, and positive mass far to the right. The effective
scale is the product of squared shape and scale.

## Deviations

These are deterministic estimates on the strictly feasible part.
An infeasible trial has extended log likelihood equal to bottom.
-/

@[expose] public section

open Real Set Filter Topology

namespace Asymptotics.FatigueExterior

noncomputable section

def small (h x : ℝ) : ℝ := if x < 2*h then 1 else 0
def large (h b x : ℝ) : ℝ := if h + 2*b + 1 ≤ x then 1 else 0

def cost (b y : ℝ) := y/b + b/y - 2

theorem cost_nonneg {b y : ℝ} (hb : 0 < b) (hy : 0 < y) :
    0 ≤ cost b y := by
  unfold cost
  field_simp
  nlinarith [sq_nonneg (y-b)]

/-- Keep one quarter of the reciprocal-scale penalty, even near contact. -/
theorem log_bound {a b y : ℝ} (ha : 0 < a) (hb : 0 < b) (hy : 0 < y) :
    log (1 + b/y) ≤ log 6 + 2 * max 0 (log a) + cost b y / (6*a^2) := by
  let A := max 1 a
  have hA : 1 ≤ A := le_max_left _ _
  have haA : a ≤ A := le_max_right _ _
  have hA' : 0 < A := by linarith
  have hlog : log A ≤ max 0 (log a) := by
    rcases le_total a 1 with h|h
    · simp [A,max_eq_left h]
    · simp [A,max_eq_right h]
  have h := log_le_sub_one_of_pos (show 0 < (1+b/y)/(6*A^2) by positivity)
  rw [log_div (by positivity) (by positivity), log_mul (by norm_num) (by positivity),
    log_pow] at h
  push_cast at h
  have h1 : (1+b/y)/(6*A^2)-1 ≤ cost b y/(6*A^2) := by
    rw [sub_le_iff_le_add, div_le_iff₀ (by positivity : 0 < 6*A^2), add_mul,
      div_mul_cancel₀ _ (by positivity : 6*A^2 ≠ 0)]
    unfold cost
    nlinarith [div_pos hy hb]
  have h2 := div_le_div_of_nonneg_left (cost_nonneg hb hy)
    (by positivity : 0 < 6*a^2) (show 6*a^2 ≤ 6*A^2 by nlinarith)
  linarith

def cap (a b h : ℝ) :=
  log 6 + 2 * max 0 (log a) + |log (1 + b/h)|

theorem cap_bound {a b A B h x w : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hh : 0 < h) (hw : 0 ≤ w)
    (hy : 0 < x - h + w) (hold : a = A ∨ b = B) :
    log (1 + b/(x-h+w)) ≤ cap A B h + 2*max 0 (log a)*small h x +
      cost b (x-h+w) / (6*a^2) := by
  have hbnd := log_bound ha hb hy
  unfold cap small
  split_ifs with hx
  · linarith [le_max_left (0:ℝ) (log A), abs_nonneg (log (1+B/h))]
  rcases hold with rfl|rfl
  · linarith [abs_nonneg (log (1+B/h))]
  · have hle := log_le_log (by positivity : 0 < 1 + b/(x-h+w))
      (add_le_add le_rfl (div_le_div_of_nonneg_left hb.le hh (show h ≤ x-h+w by linarith)))
    have hc := div_nonneg (cost_nonneg hb hy) (by positivity : 0 ≤ 6*a^2)
    linarith [le_max_left (0:ℝ) (log A), le_abs_self (log (1+b/h)),
      log_nonneg (by norm_num : (1:ℝ) ≤ 6)]

theorem far_bound {a b A B h x w : ℝ}
    (ha : 0 < a) (hb : 0 < b) (_hw : 0 ≤ w)
    (hy : 0 < x - h + w) (hB : 0 < B) (hold : a = A ∨ b = B) :
    large h B x * ((1+w)/(4*(a^2*b))) ≤
      cost b (x-h+w)/(4*a^2) + 1/(2*A^2) := by
  have hn := div_nonneg (cost_nonneg hb hy) (by positivity : 0 ≤ 4*a^2)
  have h0 : 0 ≤ 1/(2*A^2) := by positivity
  unfold large
  split_ifs with hx
  · rw [one_mul, show (1+w)/(4*(a^2*b)) = ((1+w)/b)/(4*a^2) by ring]
    have hpos := div_pos hb hy
    rcases hold with rfl|rfl
    · rw [show 1/(2*a^2) = 2/(4*a^2) by ring, ← add_div]
      apply div_le_div_of_nonneg_right _ (by positivity)
      unfold cost
      linarith [div_le_div_of_nonneg_right (by linarith : 1+w ≤ x-h+w) hb.le]
    · apply le_trans _ (le_add_of_nonneg_right h0)
      apply div_le_div_of_nonneg_right _ (by positivity)
      unfold cost
      have h := div_le_div_of_nonneg_right (by linarith : 1+w+2*b ≤ x-h+w) hb.le
      rw [add_div, mul_div_cancel_right₀ _ hb.ne'] at h
      linarith
  · rw [zero_mul]
    exact add_nonneg hn h0

def constant (A B h : ℝ) :=
  3/2 * cap A B h + 1/(2*A^2) - log 2 - log (2*π)/2

theorem envelope {a b A B h x w : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hh : 0 < h) (hw : 0 ≤ w)
    (hy : 0 < x - h + w) (hB : 0 < B) (hold : a = A ∨ b = B) :
    UnivariateML.Fatigue.logDensity a b (x-h+w) ≤
      constant A B h - log a - log b + 3*max 0 (log a)*small h x -
        large h B x * ((1+w)/(4*(a^2*b))) := by
  have hc := cap_bound ha hb hh hw hy hold
  have hf := far_bound ha hb hw hy hB hold
  have hl := log_le_log (div_pos hb hy) (show b/(x-h+w) ≤ 1+b/(x-h+w) by linarith)
  rw [log_div hb.ne' hy.ne'] at hl
  have he : log (x-h+w+b) = log (1+b/(x-h+w)) + log (x-h+w) := by
    rw [← log_mul (by positivity) hy.ne', add_mul, one_mul, div_mul_cancel₀ _ hy.ne']
  unfold UnivariateML.Fatigue.logDensity constant
  rw [he, log_mul (by norm_num : (2:ℝ) ≠ 0) ha.ne']
  unfold cost at hc hf
  simp only [div_mul_eq_div_div_swap] at hc hf ⊢
  linarith only [hc, hf, hl]

/-- The two shape planes share a coercive scalar coordinate. -/
theorem scale_bounds (l k : ℝ) (hk : 0 < k) :
    ∃ d R W : ℝ, 0 < d ∧ ∀ u w : ℝ, 0 < u → 0 ≤ w →
      l ≤ -log u + 3/4 * max 0 (log u) - k * (1+w)/u →
      u ∈ Icc d R ∧ w ∈ Icc 0 W := by
  let M := |log (k/2)| + 4*|l| + 1
  let R := exp (4*|l|)
  have hM : 0 < M := by unfold M; positivity
  refine ⟨k/(2*M),R,R*M/k,by positivity,?_⟩
  intro u w hu hw h
  have hp : 0 ≤ k*(1+w)/u := by positivity
  have hlog : max 0 (log u) ≤ 4*|l| := by
    rcases le_total 0 (log u) with h0|h0
    · rw [max_eq_right h0] at h ⊢
      linarith [neg_le_abs l]
    · rw [max_eq_left h0]
      positivity
  have huR : u ≤ R := (log_le_iff_le_exp hu).mp ((le_max_right _ _).trans hlog)
  have ht := log_le_self (show 0 ≤ k/2/u by positivity)
  rw [log_div (by positivity) hu.ne'] at ht
  have hbound : k/2 + k*w ≤ M*u := by
    rw [← div_le_iff₀ hu,add_div]
    rw [mul_add, mul_one,add_div] at h
    unfold M
    rw [show k/u = 2*(k/2/u) by ring] at h
    linarith [neg_le_abs l,neg_le_abs (log (k/2))]
  refine ⟨⟨(div_le_iff₀ (by positivity : 0 < 2*M)).mpr ?_,huR⟩,hw,
    (le_div_iff₀ hk).mpr ?_⟩
  · nlinarith [mul_nonneg hk.le hw]
  · nlinarith [mul_le_mul_of_nonneg_left huR hM.le]

def base (A B h : ℝ) :=
  constant A B h + 3/2 * (|log A| + |log B|)

theorem scale_reduce {a b A B h w ρ l : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hold : a = A ∨ b = B)
    (hfit : l ≤ constant A B h - log a - log b +
      3 * max 0 (log a) * (1 / 6) - ρ * ((1 + w) / (4 * (a ^ 2 * b)))) :
    l - base A B h ≤ -log (a^2*b) + 3/4 * max 0 (log (a^2*b)) -
      (ρ/4)*(1+w)/(a^2*b) := by
  have hlog : log (a^2*b) = 2*log a + log b := by
    rw [log_mul (by positivity) hb.ne',log_pow]; norm_num
  have h : max 0 (log a) ≤ |log A| + |log B| + max 0 (log (a^2*b))/2 := by
    refine max_le (by positivity) ?_
    rcases hold with rfl|rfl
    · linarith [le_abs_self (log a), abs_nonneg (log B), le_max_left 0 (log (a^2*b))]
    · linarith [neg_le_abs (log b), abs_nonneg (log b), abs_nonneg (log A),
        le_max_right 0 (log (a^2*b))]
  rw [show (ρ/4)*(1+w)/(a^2*b) = ρ * ((1+w)/(4*(a^2*b))) by ring]
  unfold base
  linarith [le_max_right 0 (log a)]

/-- Sum the envelope before any maximization. Only three sample
statistics enter, and the compact interval bounds are deterministic. -/
theorem sample_bounds {A B h ρ : ℝ} (hh : 0 < h) (hB : 0 < B) (hρ : 0 < ρ) (l : ℝ) :
    ∃ d R W : ℝ, 0 < d ∧ ∀ (n : ℕ) (x : ℕ → ℝ) (a b w : ℝ),
      0 < n → 0 < a → 0 < b → (a = A ∨ b = B) →
      (∃ i ∈ Finset.range n, x i ≤ h) →
      (∑ i ∈ Finset.range n, small h (x i)) ≤ n * (1/6 : ℝ) →
      (n : ℝ)*ρ ≤ ∑ i ∈ Finset.range n, large h B (x i) →
      (∀ i ∈ Finset.range n, 0 < x i-h+w) →
      (n : ℝ)*l ≤ ∑ i ∈ Finset.range n, UnivariateML.Fatigue.logDensity a b (x i-h+w) →
      a^2*b ∈ Icc d R ∧ w ∈ Icc 0 W := by
  obtain ⟨d,R,W,hd,hs⟩ := scale_bounds (l-base A B h) (ρ/4) (by positivity)
  refine ⟨d,R,W,hd,?_⟩
  rintro n x a b w hn ha hb hold ⟨j,hj,hxj⟩ hlo hhi hy hf
  have hw : 0 ≤ w := by linarith [hy j hj]
  refine hs _ w (by positivity) hw (scale_reduce ha hb hold ?_)
  have hle := hf.trans (Finset.sum_le_sum fun i hi ↦
    envelope ha hb hh hw (hy i hi) hB hold)
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_range,
    nsmul_eq_mul, ← Finset.mul_sum, ← Finset.sum_mul] at hle
  have hs₁ := mul_le_mul_of_nonneg_left hlo (show 0 ≤ 3*max 0 (log a) by positivity)
  have hs₂ := mul_le_mul_of_nonneg_right hhi (show 0 ≤ (1+w)/(4*(a^2*b)) by positivity)
  apply le_of_mul_le_mul_left _ (show 0 < (n:ℝ) by positivity)
  linarith only [hle,hs₁,hs₂]

/-! With threshold held the objective is concave in the two positive
coordinates below. Every competitive trial can be joined to the truth
without decreasing the objective below the worse of the two values.
This avoids a likelihood comparison at the axes of the closed quadrant. -/

def left (a b : ℝ) := 1/(a*√b)
def right (a b : ℝ) := b * left a b
def shape (u v : ℝ) := 1/(u*√(v/u))

theorem left_pos {a b : ℝ} (ha : 0 < a) (hb : 0 < b) : 0 < left a b := by
  unfold left; positivity

theorem right_pos {a b : ℝ} (ha : 0 < a) (hb : 0 < b) : 0 < right a b :=
  mul_pos hb (left_pos ha hb)

theorem shape_pos {u v : ℝ} (hu : 0 < u) (hv : 0 < v) : 0 < shape u v := by
  unfold shape; positivity

theorem inverse {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    shape (left a b) (right a b) = a ∧ right a b / left a b = b := by
  unfold shape right
  rw [mul_div_cancel_right₀ _ (left_pos ha hb).ne']
  unfold left
  constructor
  · field_simp
  · rfl

def kernel (u v x : ℝ) :=
  log (x*u+v) - 3 * log x / 2 - log 2 - log (2*π)/2 - (x*u-v)^2/(2*x)

theorem kernel_eq {a b x : ℝ} (ha : 0 < a) (hb : 0 < b) (hx : 0 < x) :
    kernel (left a b) (right a b) x = UnivariateML.Fatigue.logDensity a b x := by
  have hsq : (x * left a b - right a b)^2 / (2*x) =
      (x/b+b/x-2)/(2*a^2) := by
    unfold right left
    field_simp
    ring_nf
    rw [sq_sqrt hb.le]
    ring
  unfold kernel UnivariateML.Fatigue.logDensity
  rw [hsq, right, ← add_mul, log_mul (by positivity) (left_pos ha hb).ne', left,
    log_div one_ne_zero (by positivity),log_one, log_mul ha.ne' (by positivity),
    log_sqrt hb.le, log_mul (by norm_num : (2:ℝ) ≠ 0) ha.ne']
  ring

theorem recover_kernel {u v x : ℝ} (hu : 0 < u) (hv : 0 < v) (hx : 0 < x) :
    UnivariateML.Fatigue.logDensity (shape u v) (v/u) x = kernel u v x := by
  rw [← kernel_eq (shape_pos hu hv) (div_pos hv hu) hx]
  have he : left (shape u v) (v/u) = u := by unfold left shape; field_simp
  rw [right,he,div_mul_cancel₀ _ hu.ne']

theorem kernel_concave {u v U V x s : ℝ} (hu : 0 < u) (hv : 0 < v)
    (hU : 0 < U) (hV : 0 < V) (hx : 0 < x) (hs : s ∈ Icc (0 : ℝ) 1) :
    (1-s)*kernel u v x + s*kernel U V x ≤
      kernel ((1-s)*u + s*U) ((1-s)*v + s*V) x := by
  have hl := strictConcaveOn_log_Ioi.concaveOn.2
    (show x*u+v ∈ Ioi (0:ℝ) from by exact add_pos (mul_pos hx hu) hv)
    (show x*U+V ∈ Ioi (0:ℝ) from by exact add_pos (mul_pos hx hU) hV)
    (sub_nonneg.mpr hs.2) hs.1 (sub_add_cancel 1 s)
  simp only [smul_eq_mul] at hl
  have hq : (x*((1-s)*u+s*U)-((1-s)*v+s*V))^2 ≤
      (1-s)*(x*u-v)^2+s*(x*U-V)^2 := by
    linarith only [mul_nonneg (mul_nonneg (sub_nonneg.mpr hs.2) hs.1)
      (sq_nonneg (x*u-v-(x*U-V)))]
  unfold kernel
  rw [show x*((1-s)*u+s*U)+((1-s)*v+s*V) = (1-s)*(x*u+v)+s*(x*U+V) by ring]
  have hq' := div_le_div_of_nonneg_right hq (show 0 ≤ 2*x by positivity)
  rw [add_div, mul_div_assoc, mul_div_assoc s] at hq'
  linarith only [hl,hq']

end
end Asymptotics.FatigueExterior
end
