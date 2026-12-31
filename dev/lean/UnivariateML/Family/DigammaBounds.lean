module

public import UnivariateML.Family.Gamma
public import UnivariateML.Generic.RationalExp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Certified positive digamma enclosures

The polynomials approximate log x minus digamma x at u = 1/x.
Their recurrence defects have opposite signs, proved by differentiating
on the nonnegative half-line. The error tends to zero under shifts.

## Deviations

Only positive real arguments are covered. No asymptotic remainder
assumption is needed. The width at small arguments motivates shifting.
-/

@[expose] public section
namespace UnivariateML.Gamma.Bounds
open Set Filter Topology Real Generic.RationalExp

def upper {K : Type} [Field K] (u : K) : K :=
  u / 2 + u^2 / 12 - u^4 / 120 + u^6 / 252 - u^8 / 240 + u^10 / 132

def lower {K : Type} [Field K] (u : K) : K :=
  upper u - 691 * u^12 / 32760

noncomputable section

private def slope (u : ℝ) :=
  1 / 2 + 2*u / 12 - 4*u^3 / 120 + 6*u^5 / 252 - 8*u^7 / 240 + 10*u^9 / 132

private theorem upper_deriv (u : ℝ) : HasDerivAt upper (slope u) u := by
  have h := hasDerivAt_id' u
  convert (((((h.div_const 2).add ((h.pow 2).div_const 12)).sub
    ((h.pow 4).div_const 120)).add ((h.pow 6).div_const 252)).sub
    ((h.pow 8).div_const 240)).add ((h.pow 10).div_const 132) using 1
  · rfl
  norm_num [slope]

private theorem lower_deriv (u : ℝ) :
    HasDerivAt lower (slope u - 691*(12*u^11) / 32760) u := by
  convert (upper_deriv u).sub
    ((((hasDerivAt_id' u).pow 12).const_mul 691).div_const 32760) using 1
  · rfl
  norm_num

private def defect (p : ℝ → ℝ) (u : ℝ) :=
  p u - p (u / (1 + u)) - u + log (1 + u)

private theorem defect_deriv {p dp : ℝ → ℝ} (hd : ∀ u, HasDerivAt p (dp u) u)
    (u : ℝ) (hu : 0 ≤ u) :
    HasDerivAt (defect p) (dp u - dp (u / (1 + u)) / (1 + u)^2 - 1 + 1 / (1 + u)) u := by
  have h := hasDerivAt_id' u
  have g := h.const_add 1
  have ne : 1 + u ≠ 0 := by positivity
  convert (((hd u).sub ((hd _).comp u (h.div g ne))).sub h).add (g.log ne) using 1
  · rfl
  dsimp
  ring

private theorem upper_step {u : ℝ} (hu : 0 ≤ u) : 0 ≤ defect upper u := by
  have hd := defect_deriv upper_deriv
  have mono : MonotoneOn (defect upper) (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    intro x hx
    have h : 0 ≤ x := interior_subset hx
    rw [(hd x h).deriv]
    unfold slope
    field_simp
    ring_nf
    positivity
  simpa [defect] using mono (show (0 : ℝ) ∈ Ici 0 from le_rfl) hu hu

private theorem lower_step {u : ℝ} (hu : 0 ≤ u) : defect lower u ≤ 0 := by
  have hd := defect_deriv (dp := fun t ↦ slope t - 691*(12*t^11) / 32760) lower_deriv
  have anti : AntitoneOn (defect lower) (Ici 0) := by
    apply antitoneOn_of_deriv_nonpos (convex_Ici 0)
      (fun x hx ↦ (hd x hx).continuousAt.continuousWithinAt)
      (fun x hx ↦ (hd x (interior_subset hx)).differentiableAt.differentiableWithinAt)
    intro x hx
    have h : 0 ≤ x := interior_subset hx
    rw [(hd x h).deriv, ← neg_nonneg]
    unfold slope
    field_simp
    ring_nf
    positivity
  simpa [defect] using anti (show (0 : ℝ) ∈ Ici 0 from le_rfl) hu hu

private theorem defect_eq (p : ℝ → ℝ) {x : ℝ} (hx : 0 < x) :
    defect p x⁻¹ = (p x⁻¹ - scoreGap x) - (p (x + 1)⁻¹ - scoreGap (x + 1)) := by
  have a : x⁻¹ / (1 + x⁻¹) = (x + 1)⁻¹ := by field_simp
  have b : 1 + x⁻¹ = (x + 1) / x := by field_simp
  rw [defect, a, b, log_div (by positivity) hx.ne', scoreGap, scoreGap, digamma_add_one hx]
  ring

private theorem nonneg_of_steps {g : ℝ → ℝ}
    (step : ∀ x > 0, g (x + 1) ≤ g x) (lim : Tendsto g atTop (𝓝 0))
    {x : ℝ} (hx : 0 < x) : 0 ≤ g x := by
  have h : Antitone (fun n : ℕ ↦ g (x + n)) := by
    apply antitone_nat_of_succ_le
    intro n
    push_cast
    rw [← add_assoc]
    exact step _ (by positivity)
  have L : Tendsto (fun n : ℕ ↦ g (x + n)) atTop (𝓝 0) :=
    lim.comp (tendsto_atTop_add_const_left atTop x tendsto_natCast_atTop_atTop)
  apply le_of_tendsto L
  exact Eventually.of_forall fun n ↦ by simpa using h (Nat.zero_le n)

theorem gap_bounds {x : ℝ} (hx : 0 < x) :
    lower x⁻¹ ≤ scoreGap x ∧ scoreGap x ≤ upper x⁻¹ := by
  have lo : Continuous (lower : ℝ → ℝ) := by unfold lower upper; fun_prop
  have hi : Continuous (upper : ℝ → ℝ) := by unfold upper; fun_prop
  constructor
  · apply sub_nonneg.mp
    apply nonneg_of_steps (g := fun t ↦ scoreGap t - lower t⁻¹) _ _ hx
    · intro t ht
      have h := lower_step (inv_nonneg.mpr ht.le)
      rw [defect_eq _ ht] at h
      linarith
    · simpa [Function.comp_def, lower, upper] using
        scoreGap_tendsto_atTop.sub ((lo.tendsto 0).comp tendsto_inv_atTop_zero)
  · apply sub_nonneg.mp
    apply nonneg_of_steps (g := fun t ↦ upper t⁻¹ - scoreGap t) _ _ hx
    · intro t ht
      have h := upper_step (inv_nonneg.mpr ht.le)
      rw [defect_eq _ ht] at h
      exact sub_nonneg.mp h
    · simpa [Function.comp_def, upper] using
        ((hi.tendsto 0).comp tendsto_inv_atTop_zero).sub scoreGap_tendsto_atTop

end

def shiftSum (x : ℚ) (k : ℕ) := ∑ i ∈ Finset.range k, (x + i)⁻¹

def enclosure (x : ℚ) (k : ℕ) (z : Box) : Box :=
  let t := (x + k)⁻¹
  let s := shiftSum x k
  ⟨z.lo - upper t - s, z.hi - lower t - s⟩

theorem shift_eq {x : ℚ} (hx : 0 < x) (k : ℕ) :
    digamma (x + (k : ℝ)) = digamma x + (shiftSum x k : ℝ) := by
  induction k with
  | zero => simp [shiftSum]
  | succ k ih =>
    have hp : 0 < (x : ℝ) := Rat.cast_pos.mpr hx
    rw [Nat.cast_succ, ← add_assoc, digamma_add_one (by positivity), ih]
    unfold shiftSum
    rw [Finset.sum_range_succ]
    push_cast
    ring

theorem enclosure_correct {x : ℚ} {m d k : ℕ} {z : Box} (hx : 0 < x)
    (hz : LogCheck m d (x + k) z) : (enclosure x k z).Has (digamma x) := by
  have h := log_correct (show 0 < x + (k : ℚ) by positivity) hz
  have p : 0 < (x : ℝ) := Rat.cast_pos.mpr hx
  have b := gap_bounds (show 0 < (x : ℝ) + k by positivity)
  rw [scoreGap, shift_eq hx] at b
  simp only [Box.Has, mem_Icc, enclosure] at h ⊢
  push_cast at h ⊢
  unfold lower upper at b ⊢
  push_cast
  constructor <;> linarith

/-- Check a proposed outer box using a witness for log(x + k). -/
def Accept (m d k : ℕ) (x : ℚ) (z out : Box) :=
  0 < x ∧ LogCheck m d (x + k) z ∧
    out.lo ≤ (enclosure x k z).lo ∧ (enclosure x k z).hi ≤ out.hi

instance (m d k : ℕ) (x : ℚ) (z out : Box) : Decidable (Accept m d k x z out) := by
  unfold Accept
  infer_instance

theorem Accept.correct {m d k : ℕ} {x : ℚ} {z out : Box} (h : Accept m d k x z out) :
    out.Has (digamma x) := by
  have b := enclosure_correct h.1 h.2.1
  exact ⟨(Rat.cast_le.mpr h.2.2.1).trans b.1, b.2.trans (Rat.cast_le.mpr h.2.2.2)⟩

end UnivariateML.Gamma.Bounds
