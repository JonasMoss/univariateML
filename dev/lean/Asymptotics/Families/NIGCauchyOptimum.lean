module

public import Asymptotics.Families.NIGCauchyRadial
public import Asymptotics.Families.NIGBoundaryProfiles
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint Cauchy tail optimizer for NIG

The signed sum fixes a direction in the shape and tilt cone. A single
strict supporting comparison certifies a global win over the full closed
cone, including the two side faces and the apex.

## Deviations

The signed sum is an input here. The deterministic argument works for
every real value of this input, including zero. The location and scale
scores form a separate Gaussian block.
-/

@[expose] public section
open Real Set
namespace Asymptotics.NIGCauchy
open NIGBoundaryProfiles

noncomputable def signal (held : Bool) (s : ℝ) := if held then 0 else s
noncomputable def height (held : Bool) (s : ℝ) := √(1^2 + (signal held s)^2)
noncomputable def fit (held : Bool) (s t : ℝ) :=
  (t, t * signal held s / height held s)

def cone (held : Bool) : Set (ℝ × ℝ) :=
  {p | |p.2| ≤ p.1 ∧ (held = true → p.2 = 0)}

noncomputable def objective (w : ℕ → ℝ) (s : ℝ) (p : ℝ × ℝ) :=
  √(p.1^2 - p.2^2) + s * p.2 - penalty w p.1

theorem height_pos (held : Bool) (s : ℝ) : 0 < height held s := by
  unfold height
  positivity

variable {held : Bool} {w : ℕ → ℝ} {s t : ℝ} {p : ℝ × ℝ}

theorem fit_interior (ht : 0 < t) (held : Bool) (s : ℝ) :
    |(fit held s t).2| < t ∧ fit held s t ∈ cone held := by
  have h := (skew_tilt_attains (S := signal held s) ht zero_lt_one).1
  exact ⟨h,h.le,fun hh ↦ by simp [hh,fit,signal]⟩

private theorem signal_mul (hp : p ∈ cone held) (s : ℝ) :
    signal held s * p.2 = s * p.2 := by
  unfold signal
  split
  · rename_i h
    rw [hp.2 h,mul_zero,mul_zero]
  · rfl

theorem fit_value (ht : 0 < t) (held : Bool) (s : ℝ) (w : ℕ → ℝ) :
    objective w s (fit held s t) = t * height held s - penalty w t := by
  rw [objective,← signal_mul (fit_interior ht held s).2 s]
  have h := (skew_tilt_attains (S := signal held s) ht zero_lt_one).2
  rw [one_mul] at h
  exact congrArg (fun x ↦ x - penalty w t) h

theorem upper (hp : p ∈ cone held) (s : ℝ) (w : ℕ → ℝ) :
    objective w s p ≤ p.1 * height held s - penalty w p.1 := by
  rw [objective,← signal_mul hp s]
  rw [sub_le_sub_iff_right]
  rcases (abs_nonneg p.2).trans hp.1 |>.eq_or_lt with h | h
  · have hz := abs_eq_zero.mp (le_antisymm (hp.1.trans_eq h.symm) (abs_nonneg p.2))
    simp [← h,hz]
  · simpa only [one_mul,height] using skew_tilt_profile (S := signal held s) h zero_lt_one hp.1

theorem eq_fit (hp : p ∈ cone held)
    (he : objective w s p = p.1 * height held s - penalty w p.1) : p = fit held s p.1 := by
  rw [objective,← signal_mul hp s,sub_left_inj] at he
  let Q := √(p.1^2 - p.2^2)
  let H := height held s
  let a := signal held s
  have hp2 : p.2^2 ≤ p.1^2 := by
    rw [← sq_abs p.2]
    exact pow_le_pow_left₀ (abs_nonneg _) hp.1 2
  have hq : Q^2 = p.1^2 - p.2^2 := sq_sqrt (sub_nonneg.mpr hp2)
  have hh : H^2 = 1^2 + a^2 := sq_sqrt (by positivity)
  have hid : (p.2 * H - p.1 * a)^2 + (Q * H - p.1)^2 = 0 := by
    change Q + a * p.2 = p.1 * H at he
    linear_combination H^2 * hq - p.1^2 * hh - 2 * p.1 * H * he
  have hz : (p.2 * H - p.1 * a)^2 = 0 := by
    linarith only [hid,sq_nonneg (p.2 * H - p.1 * a),sq_nonneg (Q * H - p.1)]
  refine Prod.ext rfl ((eq_div_iff (height_pos held s).ne').mpr ?_)
  exact sub_eq_zero.mp (sq_eq_zero_iff.mp hz)

theorem strict_winner (hw : Sizes w) (ht : 0 < t)
    (he : score w t = height held s) (hp : p ∈ cone held) (hne : p ≠ fit held s t) :
    objective w s p < objective w s (fit held s t) := by
  rw [fit_value ht]
  rcases eq_or_ne p.1 t with h | h
  · subst t
    exact (upper hp s w).lt_of_ne (fun heq ↦ hne (eq_fit hp heq))
  exact (upper hp s w).trans_lt (radial_strict hw ht he ((abs_nonneg _).trans hp.1) h)

theorem optimum (hw : Sizes w) (held : Bool) (s : ℝ) :
    ∃ t > 0, score w t = height held s ∧
      |(fit held s t).2| < t ∧ 0 < objective w s (fit held s t) ∧
      ∀ p, p ∈ cone held ∧ IsMaxOn (objective w s) (cone held) p ↔ p = fit held s t := by
  obtain ⟨t,⟨ht,he⟩,_⟩ := unique_root hw (height_pos held s)
  obtain ⟨hb,hc⟩ := fit_interior ht held s
  refine ⟨t,ht,he,hb,by rw [fit_value ht]; exact improvement hw ht he,fun p ↦ ?_⟩
  constructor
  · rintro ⟨hp,hm⟩
    by_contra hne
    exact (strict_winner hw ht he hp hne).not_ge (hm hc)
  · rintro rfl
    refine ⟨hc,fun q hq ↦ ?_⟩
    rcases eq_or_ne q (fit held s t) with e | e
    · exact (congrArg _ e).le
    · exact (strict_winner hw ht he hq e).le

end Asymptotics.NIGCauchy
