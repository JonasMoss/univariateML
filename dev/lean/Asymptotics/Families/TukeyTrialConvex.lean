module

public import Asymptotics.Families.TukeyWideWald

set_option linter.style.header false

/-!
# Tukey trial slices and score signs

All trial slices are convex. Below the uniform face, free coordinates can
be varied in both directions except at the lower shape cutoff. That cutoff
applies only when both location and shape are free.

## Deviations

The score sign result takes the first-order variational inequality as a
hypothesis. It applies to trial points strictly below shape one.
-/

public section

open Set
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular

theorem fitDomain_convex : Convex ℝ fitDomain := by
  intro p hp q hq a b ha hb hab
  exact ⟨convex_Ioi (0 : ℝ) hp.1 hq.1 ha hb hab,
    convex_Icc (-1 : ℝ) 1 hp.2 hq.2 ha hb hab⟩

theorem wideDomain_convex : Convex ℝ wideDomain := by
  intro p hp q hq a b ha hb hab
  exact ⟨convex_Ioi (0 : ℝ) hp.1 hq.1 ha hb hab,
    convex_Iic (1 : ℝ) hp.2 hq.2 ha hb hab⟩

theorem trialSlice_convex {k : ℕ} (e : Fin k ↪ Fin 3) (p : V) :
    Convex ℝ (trialDomain e ∩ range (slice e p)) := by
  apply Convex.inter
  · unfold trialDomain
    split
    · exact fitDomain_convex
    · exact wideDomain_convex
  rw [slice, Held.chart_range]
  intro x hx y hy a b ha hb hab i hi
  change a * x i + b * y i = p i
  rw [hx i hi, hy i hi, ← add_mul, hab, one_mul]

theorem trialSlice_score_sign {k : ℕ} (e : Fin k ↪ Fin 3) {p q g : V}
    (hq : q ∈ trialDomain e ∩ range (slice e p)) (hl : q 2 < 1)
    (hv : ∀ z ∈ trialDomain e ∩ range (slice e p), ⟪g, z - q⟫_ℝ ≤ 0) :
    ∀ i ∈ range e, g i = 0 ∨ (i = 2 ∧ 0 ∈ range e ∧ q 2 = -1 ∧ g i ≤ 0) := by
  have hs := (trialDomain_wide e hq.1).1
  have hlow (h : 0 ∈ range e ∧ 2 ∈ range e) : -1 ≤ q 2 := by
    have hfit : q ∈ fitDomain := by simpa [trialDomain, h] using hq.1
    exact hfit.2.1
  have hstep (i : Fin 3) (hi : i ∈ range e) (t : ℝ)
      (h1 : 0 < q 1 + (if 1 = i then t else 0))
      (h2 : q 2 + (if 2 = i then t else 0) ≤ 1)
      (h3 : 0 ∈ range e ∧ 2 ∈ range e → -1 ≤ q 2 + (if 2 = i then t else 0)) :
      t * g i ≤ 0 := by
    let z := q + EuclideanSpace.single i t
    have hz (j : Fin 3) : z j = q j + (if j = i then t else 0) := by
      simp [z, EuclideanSpace.single]
    have hd : z ∈ trialDomain e := by
      rw [← hz] at h1 h2 h3
      unfold trialDomain
      split
      · next h => exact ⟨h1, h3 h, h2⟩
      · exact ⟨h1, h2⟩
    have hr : z ∈ range (slice e p) := by
      rw [slice, Held.chart_range]
      intro j hj
      obtain ⟨y, hy⟩ := hq.2
      have hji : j ≠ i := fun h ↦ hj (h.symm ▸ hi)
      rw [hz, ite_eq_right hji, add_zero, ← hy]
      exact Held.chart_held e p y hj
    simpa [z, EuclideanSpace.inner_single_right] using hv z ⟨hd, hr⟩
  intro i hi
  fin_cases i
  · left
    have h (t : ℝ) : t * g 0 ≤ 0 := hstep 0 hi t (by simpa using hs)
      (by simpa using hl.le) (by simpa using hlow)
    change g 0 = 0
    linarith only [h 1, h (-1)]
  · left
    have h (t : ℝ) (ht : 0 < q 1 + t) : t * g 1 ≤ 0 :=
      hstep 1 hi t (by simpa using ht) (by simpa using hl.le) (by simpa using hlow)
    change g 1 = 0
    have hneg := h (-q 1 / 2) (by linarith)
    have hpos := h (q 1) (by linarith)
    exact (mul_eq_zero.mp (show q 1 * g 1 = 0 by linarith only [hneg, hpos])).resolve_left hs.ne'
  · have h (t : ℝ) (ht : q 2 + t ≤ 1) (ht' : 0 ∈ range e → -1 ≤ q 2 + t) :
        t * g 2 ≤ 0 := hstep 2 hi t (by simpa using hs) (by simpa using ht)
          (fun hmu ↦ by simpa using ht' hmu.1)
    have hpos := h (1 - q 2) (by linarith) (by intro; linarith)
    have hle : g 2 ≤ 0 := nonpos_of_mul_nonpos_right hpos (sub_pos.mpr hl)
    by_cases hmu : 0 ∈ range e
    · rcases (hlow ⟨hmu, hi⟩).eq_or_lt with heq | hlt
      · exact Or.inr ⟨rfl, hmu, heq.symm, hle⟩
      have hneg := h (-1 - q 2) (by linarith) (by intro; linarith)
      exact Or.inl (le_antisymm hle (nonneg_of_mul_nonpos_right hneg (sub_neg.mpr hlt)))
    · have hneg := h (-1) (by linarith) (fun hm ↦ (hmu hm).elim)
      exact Or.inl (le_antisymm hle (show 0 ≤ g 2 by linarith only [hneg]))

end Asymptotics.TukeyLambdaRegular

end
