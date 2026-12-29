module

public import Asymptotics.Families.TukeyUniqueHigh
public import UnivariateML.Generic.AEContactMeasurable
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Measurability of the FKML and Tukey likelihood comparisons

Split each observation between the interior and the closed contact locus.
For Tukey shapes above one, clearing the shape denominator gives a closed
polynomial equation at each endpoint.

## Deviations
None.
-/

public section
open Set Asymptotics.FKMLGlobal Asymptotics.FKMLFractional UnivariateML.AEContact

namespace Asymptotics.FKMLUnique

variable {D : Set Chart} {n : ℕ}

private theorem two_pieces {f : ℝ → Chart → ℝ} (hD : IsLocallyClosed D)
    {E : Set (Chart × ℝ)} (hE : IsClosed E)
    (hpos : ∀ p ∈ D, ∀ x, 0 < f x p ↔ (p,x) ∈ inside ∨ (p,x) ∈ E)
    (hint : ∀ p ∈ D, ∀ x, (p,x) ∈ inside → f x p = density x p)
    (hend : ContinuousOn (fun z : Chart × ℝ ↦ Real.log (f z.2 z.1))
      ({z : Chart × ℝ | z.1 ∈ D} ∩ (insideᶜ ∩ E)))
    (w : Fin n → ℕ) (g : Sample n → ℝ) (hg : Continuous g) :
    MeasurableSet {x | ∃ p, Valid f D x p ∧ g x < total f w x p} := by
  let S := {z : Chart × ℝ | z.1 ∈ D}
  have hS : IsLocallyClosed S := hD.preimage continuous_fst
  let U : Bool → Set (Chart × ℝ) := fun b ↦
    if b then S ∩ inside else S ∩ (insideᶜ ∩ E)
  refine measurable_height hD U ?_ ?_ ?_ w hg
  · rintro (_|_)
    · exact hS.inter (isOpen_inside.isClosed_compl.inter hE).isLocallyClosed
    · exact hS.inter isOpen_inside.isLocallyClosed
  · intro p hp x
    rw [hpos p hp]
    constructor
    · rintro (hi|he)
      · exact ⟨true, hp, hi⟩
      · by_cases hi : (p,x) ∈ inside
        · exact ⟨true, hp, hi⟩
        · exact ⟨false, hp, hi, he⟩
    · rintro ⟨(_|_), h⟩
      · exact .inr h.2.2
      · exact .inl h.2
  · rintro (_|_)
    · exact hend
    · have hc : ContinuousOn ell (S ∩ inside) :=
        fun z hz ↦ (ell_analytic hz.2).continuousAt.continuousWithinAt
      exact hc.congr fun z hz ↦ congrArg Real.log (hint _ hz.1 _ hz.2)

theorem density_measurable (hD : IsLocallyClosed D) (hs : ∀ q ∈ D, 0 < q.1.2)
    (w : Fin n → ℕ) (g : Sample n → ℝ) (hg : Continuous g) :
    MeasurableSet {x | ∃ p, Valid density D x p ∧ g x < total density w x p} := by
  classical
  have he : IsClosed {z : Chart × ℝ | contact z.1 z.2} := by
    unfold contact
    simp only [ofPred_or, ofPred_and]
    exact ((isClosed_eq (by fun_prop) continuous_const).inter
      (isClosed_eq continuous_snd (by fun_prop))).union
      ((isClosed_eq (by fun_prop) continuous_const).inter (isClosed_eq continuous_snd (by fun_prop)))
  have hoff (p) (hp : p ∈ D) (x) (hi : (p,x) ∉ inside) :
      density x p = if contact p x then (2 * p.1.2)⁻¹ else 0 := by
    have hn : ¬∃ u ∈ Ioo (0 : ℝ) 1, physical p u = x := fun h ↦ hi ⟨hs _ hp, h⟩
    exact dite_eq_right hn
  refine two_pieces hD he ?_ (fun _ _ _ _ ↦ rfl) ?_ w g hg
  · intro p hp x
    by_cases hi : (p,x) ∈ inside
    · exact iff_of_true (density_pos hi) (.inl hi)
    rw [hoff p hp x hi, or_iff_right hi]
    by_cases hc : contact p x <;> simp [hc, hs _ hp]
  · intro z hz
    have hp := mul_pos (show (0 : ℝ) < 2 by norm_num) (hs _ hz.1)
    have hc : ContinuousAt (fun y : Chart × ℝ ↦ Real.log ((2 * y.1.1.2)⁻¹)) z :=
      ((show ContinuousAt (fun y : Chart × ℝ ↦ 2 * y.1.1.2) z by fun_prop).inv₀ hp.ne').log (inv_ne_zero hp.ne')
    apply hc.continuousWithinAt.congr
    · intro y hy
      rw [hoff _ hy.1 _ hy.2.1, ite_eq_left (show contact y.1 y.2 from hy.2.2)]
    · rw [hoff _ hz.1 _ hz.2.1, ite_eq_left (show contact z.1 z.2 from hz.2.2)]

theorem high_measurable (hD : IsLocallyClosed D)
    (hs : ∀ q ∈ D, 0 < q.1.2 ∧ q.2.1 = q.2.2 ∧ 1 < q.2.1)
    (w : Fin n → ℕ) (g : Sample n → ℝ) (hg : Continuous g) :
    MeasurableSet {x | ∃ p, Valid high D x p ∧ g x < total high w x p} := by
  let E := {z : Chart × ℝ | (z.1.1.1 - z.2) * z.1.2.1 = z.1.1.2 ∨
    (z.2 - z.1.1.1) * z.1.2.1 = z.1.1.2}
  have he : IsClosed E := by
    unfold E
    rw [ofPred_or]
    exact (isClosed_eq (by fun_prop) (by fun_prop)).union (isClosed_eq (by fun_prop) (by fun_prop))
  have heq (p) (hp : p ∈ D) (x) : (p,x) ∈ E ↔
      x = p.1.1 - p.1.2 / p.2.1 ∨ x = p.1.1 + p.1.2 / p.2.1 := by
    have ha := (zero_lt_one.trans (hs _ hp).2.2).ne'
    simp only [E, mem_ofPred_eq, ← eq_div_iff ha]
    grind
  have hend (z : Chart × ℝ) (hz : z.1 ∈ D) (he' : z ∈ E) :
      high z.2 z.1 = z.1.1.2⁻¹ := ite_eq_left ((heq _ hz _).mp he')
  refine two_pieces hD he ?_ ?_ ?_ w g hg
  · intro p hp x
    obtain ⟨hs', hd, ha⟩ := hs _ hp
    rw [heq _ hp, high_pos_iff hd ha hs']
  · intro p hp x
    exact high_inside (hs _ hp).2.1 (hs _ hp).2.2
  · intro z hz
    have hp := (hs _ hz.1).1
    have hc : ContinuousAt (fun y : Chart × ℝ ↦ Real.log (y.1.1.2⁻¹)) z :=
      ((show ContinuousAt (fun y : Chart × ℝ ↦ y.1.1.2) z by fun_prop).inv₀ hp.ne').log (inv_ne_zero hp.ne')
    apply hc.continuousWithinAt.congr
    · intro y hy
      rw [hend _ hy.1 hy.2.2]
    · rw [hend _ hz.1 hz.2.2]

end Asymptotics.FKMLUnique
