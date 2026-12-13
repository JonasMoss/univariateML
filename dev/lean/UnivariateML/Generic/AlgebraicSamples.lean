module

public import Mathlib.Basic.Real.Basic
public import Mathlib.FieldTheory.AlgebraicClosure
public import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-!
# Rational sample grids and rational functions over real algebraic numbers

A common denominator gives a positive mesh even for empty or all-zero samples.
On a specified domain we retain denominator witnesses throughout arithmetic.
An equality at a point forces algebraicity if the two functions differ elsewhere
on that domain.

Deviations: none. The nonidentity hypothesis rules out a zero cleared polynomial.
-/

@[expose] public section

open Polynomial

namespace UnivariateML.AlgebraicSamples

noncomputable section

/-- Every finite nonnegative rational sample lies on a single rational grid. -/
theorem exists_grid {n : ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (hq : ∀ i, ∃ q : ℚ, x i = q) :
    ∃ d : ℚ, 0 < d ∧ ∃ k : Fin n → ℕ, ∀ i, x i = (d : ℝ) * k i := by
  choose q h using hq
  let N := ∏ i, (q i).den
  have hN : 0 < N := Finset.prod_pos fun i _ ↦ (q i).den_pos
  have hd (i : Fin n) : (q i).den ∣ N :=
    Finset.dvd_prod_of_mem (fun j ↦ (q j).den) (Finset.mem_univ i)
  choose m hm using hd
  refine ⟨1 / N, one_div_pos.mpr (by exact_mod_cast hN), fun i ↦ (q i).num.toNat * m i, ?_⟩
  intro i
  have hi : 0 ≤ (q i).num := Rat.num_nonneg.mpr (Rat.cast_nonneg.mp (h i ▸ hx i : (0 : ℝ) ≤ q i))
  have hden : ((q i).den : ℚ) ≠ 0 := by exact_mod_cast (q i).den_pos.ne'
  have hN' : (N : ℚ) ≠ 0 := by exact_mod_cast hN.ne'
  rw [h i, ← Rat.cast_natCast (α := ℝ), ← Rat.cast_mul]
  apply congrArg ((↑) : ℚ → ℝ)
  rw [Nat.cast_mul, ← Int.cast_natCast (q i).num.toNat, Int.toNat_of_nonneg hi]
  field_simp
  rw [hm i, Nat.cast_mul, ← mul_assoc, ((div_eq_iff hden).mp (q i).num_div_den).symm]

/-- Real algebraic numbers as a coefficient field. -/
abbrev Alg := algebraicClosure ℚ ℝ

/-- Evaluating at an algebraic argument stays in the coefficient field. -/
theorem algebraic_aeval (P : Polynomial Alg) {x : ℝ} (hx : IsAlgebraic ℚ x) :
    IsAlgebraic ℚ (aeval x P) := by
  let a : Alg := ⟨x, mem_algebraicClosure_iff.mpr hx⟩
  change IsAlgebraic ℚ (aeval (algebraMap Alg ℝ a) P)
  rw [aeval_algebraMap_apply]
  exact mem_algebraicClosure_iff.mp (aeval a P).property

/-- A real root of a nonzero polynomial with algebraic coefficients is algebraic. -/
theorem algebraic_of_root {P : Polynomial Alg} (hP : P ≠ 0) {x : ℝ}
    (hx : aeval x P = 0) : IsAlgebraic ℚ x := by
  by_contra hn
  exact ((Algebra.IsAlgebraic.transcendental_iff ℚ Alg).mp hn) ⟨P, hP, hx⟩

/-- A quotient of polynomials with algebraic coefficients and no poles on `s`. -/
def RationalOn (s : Set ℝ) (f : ℝ → ℝ) : Prop :=
  ∃ A B : Polynomial Alg, ∀ x ∈ s, aeval x B ≠ 0 ∧ f x = aeval x A / aeval x B

namespace RationalOn

variable {s : Set ℝ} {f g : ℝ → ℝ}

theorem poly (P : Polynomial Alg) : RationalOn s (fun x ↦ aeval x P) :=
  ⟨P, 1, fun _ _ ↦ by simp⟩

theorem const {c : ℝ} (hc : IsAlgebraic ℚ c) : RationalOn s (fun _ ↦ c) :=
  ⟨C (⟨c, mem_algebraicClosure_iff.mpr hc⟩ : Alg), 1, fun _ _ ↦ by simp⟩

theorem id : RationalOn s (fun x ↦ x) := by
  simpa using (poly (s := s) X)

theorem add (hf : RationalOn s f) (hg : RationalOn s g) :
    RationalOn s (fun x ↦ f x + g x) := by
  obtain ⟨A, B, h⟩ := hf
  obtain ⟨U, V, k⟩ := hg
  refine ⟨A * V + U * B, B * V, fun x hx ↦ ?_⟩
  obtain ⟨hB, hA⟩ := h x hx
  obtain ⟨hV, hU⟩ := k x hx
  simp only [map_mul, map_add, hA, hU]
  exact ⟨mul_ne_zero hB hV, by field_simp⟩

theorem mul (hf : RationalOn s f) (hg : RationalOn s g) :
    RationalOn s (fun x ↦ f x * g x) := by
  obtain ⟨A, B, h⟩ := hf
  obtain ⟨U, V, k⟩ := hg
  refine ⟨A * U, B * V, fun x hx ↦ ?_⟩
  simp only [map_mul, (h x hx).2, (k x hx).2]
  exact ⟨mul_ne_zero (h x hx).1 (k x hx).1, div_mul_div_comm ..⟩

theorem div (hf : RationalOn s f) (hg : RationalOn s g) (hz : ∀ x ∈ s, g x ≠ 0) :
    RationalOn s (fun x ↦ f x / g x) := by
  obtain ⟨A, B, h⟩ := hf
  obtain ⟨U, V, k⟩ := hg
  refine ⟨A * V, B * U, fun x hx ↦ ?_⟩
  have hu : aeval x U ≠ 0 := fun he ↦ hz x hx (by rw [(k x hx).2, he, zero_div])
  simp only [map_mul, (h x hx).2, (k x hx).2]
  exact ⟨mul_ne_zero (h x hx).1 hu, by rw [div_eq_mul_inv, inv_div, div_mul_div_comm]⟩

theorem pow (hf : RationalOn s f) (n : ℕ) : RationalOn s (fun x ↦ f x ^ n) := by
  obtain ⟨A, B, h⟩ := hf
  refine ⟨A ^ n, B ^ n, fun x hx ↦ ?_⟩
  simp only [map_pow, (h x hx).2, div_pow]
  exact ⟨pow_ne_zero _ (h x hx).1, trivial⟩

variable {ι : Type*} {u : ι → ℝ → ℝ}

theorem sum (t : Finset ι) (hu : ∀ i ∈ t, RationalOn s (u i)) :
    RationalOn s (fun x ↦ ∑ i ∈ t, u i x) := by
  classical
  induction t using Finset.induction_on with
  | empty => simpa using (poly (s := s) 0)
  | insert i t hi ih =>
    simp only [Finset.sum_insert hi]
    exact (hu i (Finset.mem_insert_self i t)).add (ih fun j hj ↦ hu j (Finset.mem_insert_of_mem hj))

theorem prod (t : Finset ι) (hu : ∀ i ∈ t, RationalOn s (u i)) :
    RationalOn s (fun x ↦ ∏ i ∈ t, u i x) := by
  classical
  induction t using Finset.induction_on with
  | empty => simpa using (poly (s := s) 1)
  | insert i t hi ih =>
    simp only [Finset.prod_insert hi]
    exact (hu i (Finset.mem_insert_self i t)).mul (ih fun j hj ↦ hu j (Finset.mem_insert_of_mem hj))

theorem algebraic (hf : RationalOn s f) {x : ℝ} (hs : x ∈ s) (hx : IsAlgebraic ℚ x) :
    IsAlgebraic ℚ (f x) := by
  obtain ⟨A, B, h⟩ := hf
  rw [(h x hs).2]
  exact mem_algebraicClosure_iff.mp (Alg.div_mem
    (mem_algebraicClosure_iff.mpr (algebraic_aeval A hx))
    (mem_algebraicClosure_iff.mpr (algebraic_aeval B hx)))

/-- Clear denominators without changing the solution set on the domain. -/
theorem clear_denominators (hf : RationalOn s f) (hg : RationalOn s g)
    (hne : ¬ Set.EqOn f g s) :
    ∃ P : Polynomial Alg, P ≠ 0 ∧ ∀ x ∈ s, f x = g x ↔ aeval x P = 0 := by
  obtain ⟨A, B, h⟩ := hf
  obtain ⟨U, V, k⟩ := hg
  let P := A * V - U * B
  have he (x : ℝ) (hx : x ∈ s) : f x = g x ↔ aeval x P = 0 := by
    rw [(h x hx).2, (k x hx).2, div_eq_div_iff (h x hx).1 (k x hx).1]
    simp only [P, map_sub, map_mul, sub_eq_zero]
  exact ⟨P, fun hp ↦ hne fun x hx ↦ (he x hx).mpr (by simp [hp]), he⟩

theorem algebraic_of_eq (hf : RationalOn s f) (hg : RationalOn s g)
    (hne : ¬ Set.EqOn f g s) {x : ℝ} (hs : x ∈ s) (he : f x = g x) :
    IsAlgebraic ℚ x := by
  obtain ⟨P, hP, h⟩ := hf.clear_denominators hg hne
  exact algebraic_of_root hP ((h x hs).mp he)

end RationalOn

end

end UnivariateML.AlgebraicSamples
