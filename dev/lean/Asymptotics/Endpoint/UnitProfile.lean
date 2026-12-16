module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A profile comparison for a free exponent at a moving endpoint

Use t = √n (α − 1), c = n√n (e − M)/a₀, and twice the profiled
likelihood gain over contact divided by efficient information. The
efficient unconstrained step is z. A small error proportional to t
in the upper comparison is essential for exact selection.

## Deviations

The comparison inequalities and the endpoint score equation must hold
at the winning trial. No bound on its rescaled depth or clearance is
assumed. The optional remaining scalar coordinate y has affine prediction
r + k t. Take y = r = k = 0 in the scalar problem.
-/

@[expose] public section

open Set Filter Topology Real

namespace Asymptotics.Endpoint.UnitProfile

/-- The lower trial need only approach the quadratic peak in value.
The upper estimate must touch zero at depth zero. The endpoint balance
uses a smooth drift d and a residual inverse gap sum b. -/
structure Comparison (z r k t c y δ : ℝ) : Prop where
  depth : 0 ≤ t
  clearance : 0 ≤ c
  gain : ∃ g : ℝ, 0 ≤ g ∧ (max z 0) ^ 2 ≤ g + δ ∧
    g ≤ 2 * z * t - t ^ 2 + δ * (t + t ^ 2)
  balance : ∃ d b : ℝ, |d - 1| ≤ δ ∧ |b| ≤ δ ∧ t = c * (d - t * b)
  regular : |y - (r + k * t)| ≤ δ * (1 + t)

variable {z r k t c y δ R : ℝ}

/-- The singular part of the endpoint derivative has a single pole
at the unique sample maximum. Isolating this term produces the balance
above, also valid for a simultaneous zero depth and zero clearance. -/
theorem endpoint_balance {n : ℕ} (hn : 0 < n) {a α h d S : ℝ} (ha : 0 < a)
    (he : (h = 0 ∧ α = 1) ∨
      (0 < h ∧ (α - 1) * (h⁻¹ + S) = (n : ℝ) / a * d)) :
    let t := sqrt n * (α - 1)
    let c := (n : ℝ) * sqrt n * h / a
    t = c * (d - t * (a * S / ((n : ℝ) * sqrt n))) := by
  intro t c
  rcases he with ⟨rfl, rfl⟩ | ⟨hh, he⟩
  · simp [t, c]
  have hs : (0 : ℝ) < sqrt n := by positivity
  dsimp [t, c]
  field_simp at he ⊢
  linear_combination he

/-- A negative step excludes every positive depth, however small.
A positive step beats every depth-zero fit by the lower trial. -/
theorem Comparison.sign (h : Comparison z r k t c y δ) (hd : δ ≤ 1 / 2)
    (hm : δ < |z|) (hp : δ < z ^ 2) : t = 0 ↔ z ≤ 0 := by
  obtain ⟨g, hg, hl, hu⟩ := h.gain
  constructor
  · intro ht
    by_contra! hz
    rw [max_eq_left hz.le] at hl
    rw [ht] at hu
    linarith
  · intro hz
    rw [abs_of_nonpos hz] at hm
    by_contra hne
    have ht := lt_of_le_of_ne h.depth (Ne.symm hne)
    nlinarith only [hg, hu, mul_neg_of_neg_of_pos (show 2 * z + δ < 0 by linarith) ht,
      mul_nonneg (show 0 ≤ 1 - δ by linarith) (sq_nonneg t)]

theorem Comparison.contact (h : Comparison z r k t c y δ) (hd : δ ≤ 1 / 2) :
    c = 0 ↔ t = 0 := by
  obtain ⟨d, b, hd', _, he⟩ := h.balance
  constructor
  · intro hc
    simpa [hc] using he
  · intro ht
    rw [ht, zero_mul, sub_zero] at he
    exact (mul_eq_zero.mp he.symm).resolve_right (by linarith [(abs_le.mp hd').1])

theorem Comparison.bound (h : Comparison z r k t c y δ) (hd : δ ≤ 1 / 2)
    (hz : |z| ≤ R) : t ≤ 4 * R + 1 := by
  obtain ⟨g, hg, _, hu⟩ := h.gain
  by_contra! hh
  have ht : 0 < t := by linarith [abs_nonneg z]
  nlinarith only [hg, hu, mul_le_mul_of_nonneg_right hd (show 0 ≤ t + t ^ 2 by positivity),
    mul_lt_mul_of_pos_right (show 4 * z + 1 < t by linarith [(abs_le.mp hz).2]) ht]

theorem Comparison.gap (h : Comparison z r k t c y δ) :
    (t - max z 0) ^ 2 ≤ δ * (1 + t + t ^ 2) := by
  obtain ⟨g, _, hl, hu⟩ := h.gain
  nlinarith only [hl, hu, mul_le_mul_of_nonneg_right (le_max_left z 0) h.depth]

/-- The residual pole sum only needs to be small after dividing by
n√n. No moment condition on its untruncated expectation is used. -/
theorem Comparison.offset (h : Comparison z r k t c y δ) (hδ : 0 ≤ δ)
    {T : ℝ} (ht : t ≤ T) (hs : δ * (1 + T) ≤ 1 / 2) :
    |c - t| ≤ 2 * T * (δ * (1 + T)) := by
  obtain ⟨d, b, hd, hb, he⟩ := h.balance
  have hu : |1 - (d - t * b)| ≤ δ * (1 + T) := by
    rw [show 1 - (d - t * b) = -(d - 1) + t * b by ring]
    apply (abs_add_le _ _).trans
    rw [abs_neg, abs_mul, abs_of_nonneg h.depth]
    nlinarith only [hd, mul_le_mul_of_nonneg_left hb h.depth, mul_le_mul_of_nonneg_left ht hδ]
  have hc : c ≤ 2 * T := by
    nlinarith only [he, ht, mul_le_mul_of_nonneg_left
      (show 1 - (d - t * b) ≤ 1 / 2 from (le_abs_self _).trans (hu.trans hs)) h.clearance]
  rw [show c - t = c * (1 - (d - t * b)) by linear_combination -he,
    abs_mul, abs_of_nonneg h.clearance]
  exact mul_le_mul hc hu (abs_nonneg _) (by linarith [h.depth])

/-- Uniform separation on bounded score sets. Neither the winner nor
its endpoint coordinate needs a preliminary tightness estimate. -/
theorem approximation (k : ℝ) (hR : 0 ≤ R) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > (0 : ℝ), ∀ z r t c y, |z| ≤ R → Comparison z r k t c y δ →
      |t - max z 0| < ε ∧ |c - max z 0| < ε ∧ |y - (r + k * max z 0)| < ε := by
  let T := 4 * R + 1
  let η := ε / (2 + |k|)
  have hη : 0 < η := by unfold η; positivity
  have hη' : η * (2 + |k|) = ε := div_mul_cancel₀ _ (by positivity)
  have hηε : η ≤ ε / 2 := by nlinarith [abs_nonneg k]
  have small (a b : ℝ) (hb : 0 < b) : ∀ᶠ d in 𝓝[>] (0 : ℝ), d * a < b :=
    ((Tendsto.mono_left
      (show Tendsto (fun d : ℝ ↦ d * a) (𝓝 0) (𝓝 (0 * a)) from
        (continuous_id.mul continuous_const).continuousAt) nhdsWithin_le_nhds).eventually
      (gt_mem_nhds (by simpa using hb)))
  have hpos : ∀ᶠ d in 𝓝[>] (0 : ℝ), 0 < d := self_mem_nhdsWithin
  obtain ⟨δ, hd, h₁, h₂, h₃, h₄, h₅⟩ := (hpos.and
    ((small 1 _ (show (0 : ℝ) < 1 / 2 by norm_num)).and
    ((small (1 + T) _ (show (0 : ℝ) < 1 / 2 by norm_num)).and
    ((small (1 + T + T ^ 2) _ (sq_pos_of_pos hη)).and
    ((small (2 * T * (1 + T)) _ (half_pos hε)).and
    (small (1 + T) _ hη)))))).exists
  change 0 < δ at hd
  refine ⟨δ, hd, ?_⟩
  intro z r t c y hz h
  have ht : t ≤ T := h.bound (by simpa using h₁.le) hz
  have hq : |t - max z 0| < η := by
    have hv : (t - max z 0) ^ 2 < η ^ 2 :=
      h.gap.trans_lt ((mul_le_mul_of_nonneg_left
        (show 1 + t + t ^ 2 ≤ 1 + T + T ^ 2 by
          nlinarith [h.depth]) hd.le).trans_lt h₃)
    exact abs_lt.mpr ⟨by nlinarith, by nlinarith⟩
  refine ⟨by linarith, ?_, ?_⟩
  · apply lt_of_le_of_lt (abs_sub_le c t (max z 0))
    linarith only [h.offset hd.le ht h₂.le, h₄, hq, hηε]
  · apply lt_of_le_of_lt (abs_sub_le y (r + k * t) (r + k * max z 0))
    rw [add_sub_add_left_eq_sub, ← mul_sub, abs_mul]
    have hb := h.regular.trans_lt
      ((mul_le_mul_of_nonneg_left (add_le_add_right ht 1) hd.le).trans_lt h₅)
    nlinarith only [hb, hη', hη, mul_le_mul_of_nonneg_left hq.le (abs_nonneg k)]

end Asymptotics.Endpoint.UnitProfile

end
