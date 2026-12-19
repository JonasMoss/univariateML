module

public import Asymptotics.Basic.SmoothScalar
public import Asymptotics.Basic.PositiveTest
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Dimension-free expansion for products of bounded scalar tests

Inserting one coordinate at a time gives simultaneous Taylor error
bounds through third order in the sum norm. The constants for the
individual factors suffice regardless of the number of coordinates.

## Deviations

The scalar bounds must hold globally with a common constant. The
quadratic coefficients are ordered, with each cross term assigned
to just one orientation of its coordinate pair.
-/

@[expose] public section
namespace Asymptotics.LindebergReplace

private structure Estimate (x X a c r : ℝ) : Prop where
  first : |X - x| ≤ r
  second : |X - (x + a)| ≤ r ^ 2
  third : |X - (x + a + c)| ≤ r ^ 3

private theorem product_le {x y a b : ℝ} (hx : |x| ≤ a) (hy : |y| ≤ b) :
    |x * y| ≤ a * b := by
  rw [abs_mul]
  exact mul_le_mul hx hy (abs_nonneg _) ((abs_nonneg _).trans hx)

private theorem combine {x y X Y a b c d r t : ℝ}
    (hf : Estimate x X a c r) (hg : Estimate y Y b d t)
    (hx : |x| ≤ 1) (hy : |Y| ≤ 1) (ha : |a| ≤ r) (hc : |c| ≤ r ^ 2) :
    Estimate (x * y) (X * Y) (a * y + x * b) (c * y + a * b + x * d) (r + t) := by
  have hr := (abs_nonneg _).trans hf.first
  have ht := (abs_nonneg _).trans hg.first
  constructor
  · rw [show X * Y - x * y = (X - x) * Y + x * (Y - y) by ring]
    exact (abs_add_le _ _).trans ((add_le_add (product_le hf.first hy)
      (product_le hx hg.first)).trans_eq (by ring))
  · rw [show X * Y - (x * y + (a * y + x * b)) =
        (X - (x + a)) * Y + a * (Y - y) + x * (Y - (y + b)) by ring]
    refine (abs_add_le _ _).trans ((add_le_add
      ((abs_add_le _ _).trans (add_le_add (product_le hf.second hy) (product_le ha hg.first)))
      (product_le hx hg.second)).trans ?_)
    linarith only [mul_nonneg hr ht]
  · rw [show X * Y - (x * y + (a * y + x * b) + (c * y + a * b + x * d)) =
        ((X - (x + a + c)) * Y + c * (Y - y)) +
          (a * (Y - (y + b)) + x * (Y - (y + b + d))) by ring]
    refine (abs_add_le _ _).trans ((add_le_add
      ((abs_add_le _ _).trans (add_le_add (product_le hf.third hy) (product_le hc hg.first)))
      ((abs_add_le _ _).trans (add_le_add (product_le ha hg.second)
        (product_le hx hg.third)))).trans ?_)
    linarith only [mul_nonneg (sq_nonneg r) ht, mul_nonneg hr (sq_nonneg t)]

variable {J : Type*} {K : ℝ} {f : J → ℝ → ℝ}

private theorem prod_abs (h : ∀ j, ScalarTest (f j) K) (s : Finset J) (z : J → ℝ) :
    |∏ j ∈ s, f j (z j)| ≤ 1 := by
  classical
  induction s using Finset.induction_on with
  | empty => simp
  | @insert i s hi ih =>
    rw [Finset.prod_insert hi]
    simpa using product_le ((h i).bounded (z i)) ih

section Coefficients
variable [DecidableEq J] {i : J} {s : Finset J}

private def lin (i : J) (x y a : ℝ) (l : J → ℝ) (j : J) :=
  if j = i then a * y else x * l j

private def quad (i : J) (x y a c : ℝ) (l : J → ℝ) (q : J × J → ℝ) (p : J × J) :=
  if p.1 = i then if p.2 = i then c * y else a * l p.2
  else if p.2 = i then 0 else x * q p

private theorem lin_sum (hi : i ∉ s) (x y a : ℝ) (l u : J → ℝ) :
    ∑ j ∈ insert i s, lin i x y a l j * u j =
      a * u i * y + x * ∑ j ∈ s, l j * u j := by
  rw [Finset.sum_insert hi, Finset.mul_sum]
  congr 1
  · simp only [lin, ite_true]; ring
  apply Finset.sum_congr rfl
  intro j hj
  rw [lin, ite_eq_right (show j ≠ i from fun he ↦ hi (he ▸ hj))]
  ring

private theorem quad_sum (hi : i ∉ s) (x y a c : ℝ) (l u : J → ℝ) (q : J × J → ℝ) :
    ∑ j ∈ insert i s, ∑ k ∈ insert i s, quad i x y a c l q (j,k) * (u j * u k) =
      c * u i ^ 2 * y + a * u i * (∑ j ∈ s, l j * u j) +
        x * (∑ j ∈ s, ∑ k ∈ s, q (j,k) * (u j * u k)) := by
  rw [Finset.sum_insert hi, Finset.sum_insert hi, Finset.mul_sum, Finset.mul_sum]
  congr 1
  · congr 1
    · simp only [quad, ite_true]; ring
    apply Finset.sum_congr rfl
    intro j hj
    simp only [quad, ite_true, ite_eq_right (show j ≠ i from fun he ↦ hi (he ▸ hj))]
    ring
  apply Finset.sum_congr rfl
  intro j hj
  have hji : j ≠ i := fun he ↦ hi (he ▸ hj)
  rw [Finset.sum_insert hi, Finset.mul_sum]
  simp only [quad, ite_eq_right hji, ite_true, zero_mul, zero_add]
  apply Finset.sum_congr rfl
  intro k hk
  rw [ite_eq_right (show k ≠ i from fun he ↦ hi (he ▸ hk))]
  ring

end Coefficients

private theorem scalar_sign {g : ℝ → ℝ} {z a : ℝ} (hg : Antitone g)
    (he : ∀ u : ℝ, |g (z + u) - (g z + a * u)| ≤ K ^ 2 * |u| ^ 2) :
    a ≤ 0 := by
  by_contra! ha
  let u := a / (K ^ 2 + 1)
  have hu : 0 < u := by unfold u; positivity
  have hl := (abs_le.mp (he u)).1
  rw [sq_abs] at hl
  have hga : g (z + u) ≤ g z := hg (le_add_of_nonneg_right hu.le)
  have hk : a ≤ K ^ 2 * u := by
    apply le_of_mul_le_mul_right _ hu
    linarith only [hl, hga]
  have h : u * (K ^ 2 + 1) = a := div_mul_cancel₀ _ (by positivity)
  linarith

private theorem expansion (hk : 0 ≤ K) (h : ∀ j, ScalarTest (f j) K)
    (s : Finset J) (z : J → ℝ) :
    ∃ (l : J → ℝ) (q : J × J → ℝ), (∀ j, |l j| ≤ K) ∧ (∀ p, |q p| ≤ K ^ 2) ∧
      ((∀ j x, 0 ≤ f j x) → (∀ j, Antitone (f j)) →
        (∀ j, l j ≤ 0) ∧ (∀ p, p.1 ≠ p.2 → 0 ≤ q p)) ∧
      ∀ u : J → ℝ, Estimate (∏ j ∈ s, f j (z j)) (∏ j ∈ s, f j ((z + u) j))
        (∑ j ∈ s, l j * u j) (∑ j ∈ s, ∑ k ∈ s, q (j,k) * (u j * u k))
        (K * ∑ j ∈ s, |u j|) := by
  classical
  induction s using Finset.induction_on with
  | empty =>
    refine ⟨fun _ ↦ 0, fun _ ↦ 0, fun _ ↦ by simpa using hk,
      fun _ ↦ by simpa using sq_nonneg K, by simp, fun u ↦ ?_⟩
    constructor <;> simp
  | @insert i s hi ih =>
    obtain ⟨l,q,hl,hq,hsg,hh⟩ := ih
    obtain ⟨a,c,ha,hc,he⟩ := (h i).expansion (z i)
    let x := f i (z i)
    let y := ∏ j ∈ s, f j (z j)
    have hx : |x| ≤ 1 := (h i).bounded _
    have hy : |y| ≤ 1 := prod_abs h s z
    refine ⟨lin i x y a l, quad i x y a c l q, ?_, ?_, ?_, ?_⟩
    · intro j
      unfold lin
      split
      · simpa using product_le ha hy
      simpa using product_le hx (hl j)
    · intro p
      unfold quad
      split
      · split
        · simpa using product_le hc hy
        simpa only [sq] using product_le ha (hl p.2)
      split
      · simpa using sq_nonneg K
      simpa using product_le hx (hq p)
    · intro hp hanti
      have ha' : a ≤ 0 := scalar_sign (hanti i) fun u ↦ (he u).2.1
      have hx' : 0 ≤ x := hp i _
      have hy' : 0 ≤ y := Finset.prod_nonneg fun j _ ↦ hp j _
      obtain ⟨hl',hq'⟩ := hsg hp hanti
      constructor
      · intro j
        unfold lin
        split
        · exact mul_nonpos_of_nonpos_of_nonneg ha' hy'
        exact mul_nonpos_of_nonneg_of_nonpos hx' (hl' j)
      intro p hne
      unfold quad
      split
      · rename_i he₁
        rw [ite_eq_right (show p.2 ≠ i from fun he₂ ↦ hne (he₁.trans he₂.symm))]
        exact mul_nonneg_of_nonpos_of_nonpos ha' (hl' p.2)
      split
      · exact le_rfl
      exact mul_nonneg hx' (hq' p hne)
    intro u
    have hf : Estimate x (f i ((z + u) i)) (a * u i) (c * u i ^ 2) (K * |u i|) := by
      obtain ⟨h1,h2,h3⟩ := he (u i)
      exact ⟨h1, by rwa [mul_pow], by rwa [mul_pow]⟩
    rw [Finset.prod_insert hi, Finset.prod_insert hi, lin_sum hi, quad_sum hi,
      Finset.sum_insert hi, mul_add]
    exact combine hf (hh u) hx (prod_abs h s (z + u)) (product_le ha le_rfl)
      (by rw [mul_pow]; exact product_le hc (by rw [abs_pow]))

/-- The same Taylor constants work in every finite dimension when the
remainder is measured in the sum norm. -/
theorem smooth_product [Fintype J] (hk : 0 ≤ K) (h : ∀ j, ScalarTest (f j) K) :
    SmoothTest (fun x ↦ ∏ j, f j (x j)) (K ^ 2) (K ^ 3) := by
  refine ⟨?_, prod_abs h Finset.univ, sq_nonneg K, pow_nonneg hk _, ?_⟩
  · exact Finset.measurable_prod _ fun j _ ↦ (h j).measurable.comp (measurable_pi_apply j)
  intro z
  obtain ⟨l,q,_,hq,_,he⟩ := expansion hk h Finset.univ z
  refine ⟨l, q, hq, fun u ↦ ?_⟩
  rw [Fintype.sum_prod_type, ← mul_pow]
  exact (he u).third

/-- Decreasing nonnegative factors give nonnegative mixed quadratic
coefficients, as required for one-sided covariance comparison. -/
theorem positive_product [Fintype J] (hk : 0 ≤ K) (h : ∀ j, ScalarTest (f j) K)
    (hpos : ∀ j x, 0 ≤ f j x) (hanti : ∀ j, Antitone (f j)) :
    PositiveTest (fun x ↦ ∏ j, f j (x j)) (K ^ 2) (K ^ 3) := by
  refine ⟨smooth_product hk h, fun z ↦ ?_⟩
  obtain ⟨l,q,_,hq,hs,he⟩ := expansion hk h Finset.univ z
  refine ⟨l, q, hq, (hs hpos hanti).2, fun u ↦ ?_⟩
  rw [Fintype.sum_prod_type, ← mul_pow]
  exact (he u).third

end Asymptotics.LindebergReplace
end
