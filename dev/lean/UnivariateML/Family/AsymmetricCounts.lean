module

public import UnivariateML.Family.AsymmetricRank
public import UnivariateML.Family.AsymmetricSymmetry
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Matching multiplicities from the held-shape location identity

Subtract the limiting score and isolate the slowest decaying term.
A permutation between opposite log fibers gives constant paired products.

## Deviations
The analytic count argument is unconditional. The implication from algebraic
scale uses RealSchanuel explicitly and assumes both interior score equations.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Symmetry

open Filter Topology Real Finset

variable {n : ℕ}

private theorem tail_limit {a d : ℝ} (ha : 0 < a) (hd : d ≤ a) :
    Tendsto (fun u : ℝ ↦ exp (u*d) / (1 + exp (u*a))) atTop
      (𝓝 (if a = d then 1 else 0)) := by
  have neg (b : ℝ) (h : b < 0) : Tendsto (fun u : ℝ ↦ exp (u*b)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_id.atTop_mul_const_of_neg h)
  have num : Tendsto (fun u : ℝ ↦ exp (u*(d-a))) atTop
      (𝓝 (if a = d then 1 else 0)) := by
    split
    · subst d; simp
    · exact neg _ (by grind)
  have den : Tendsto (fun u : ℝ ↦ exp (u * -a) + 1) atTop (𝓝 1) := by
    simpa using (neg (-a) (by linarith)).add_const 1
  apply (show Tendsto (fun u : ℝ ↦ exp (u*(d-a)) / (exp (u * -a) + 1))
    atTop (𝓝 (if a = d then 1 else 0)) by simpa [Pi.div_def] using num.div den one_ne_zero).congr'
  filter_upwards with u
  rw [mul_sub, exp_sub, mul_neg, exp_neg]
  field_simp

private theorem independent {S : Finset ℝ} {b : ℝ → ℝ} {A : ℝ}
    (ha : 0 < A) (pos : ∀ a ∈ S, 0 < a)
    (zero : ∀ u : ℝ, ∑ a ∈ S, b a * psi A A (u*a) = 0) :
    ∀ a ∈ S, b a = 0 := by
  have lim : Tendsto (fun u : ℝ ↦ ∑ a ∈ S, b a * psi A A (u*a)) atTop
      (𝓝 (∑ a ∈ S, b a * A)) := by
    apply tendsto_finsetSum
    intro a h
    have t := tail_limit (pos a h) (pos a h).le
    simp [ne_of_gt (pos a h)] at t
    simpa [psi, div_eq_mul_inv] using
      ((tendsto_const_nhds (x := A)).sub (t.const_mul (A+A))).const_mul (b a)
  simp only [zero] at lim
  have h0 := tendsto_nhds_unique lim tendsto_const_nhds
  have eq (u : ℝ) : ∑ a ∈ S, b a / (1 + exp (u*a)) = 0 := by
    have h := zero u
    simp only [psi, mul_sub, sum_sub_distrib, h0, zero_sub, neg_eq_zero] at h
    apply mul_left_cancel₀ (show A+A ≠ 0 by positivity)
    rw [mul_zero, mul_sum]
    convert h using 1
    apply sum_congr rfl
    intros
    ring
  by_contra! bad
  let T := S.filter fun a ↦ b a ≠ 0
  obtain ⟨a, ha', hb⟩ := bad
  obtain ⟨d, hd, least⟩ := exists_min_image T id
    ⟨a, mem_filter.mpr ⟨ha', hb⟩⟩
  have t : Tendsto (fun u : ℝ ↦ ∑ a ∈ T, b a * (exp (u*d)/(1+exp (u*a))))
      atTop (𝓝 (∑ a ∈ T, b a * (if a = d then 1 else 0))) :=
    tendsto_finsetSum T fun i hi ↦
      (tail_limit (pos i (mem_filter.mp hi).1) (least i hi)).const_mul _
  have vanish (u : ℝ) : ∑ a ∈ T, b a * (exp (u*d)/(1+exp (u*a))) = 0 := by
    rw [← mul_zero (exp (u*d)), ← eq u, mul_sum]
    unfold T
    rw [sum_filter]
    apply sum_congr rfl
    intro i _
    by_cases hi : b i = 0
    · simp [hi]
    rw [ite_eq_left hi]
    ring
  simp only [vanish] at t
  have h := tendsto_nhds_unique t tendsto_const_nhds
  exact (mem_filter.mp hd).2 (by simpa [mul_ite, hd] using h)

private noncomputable def count (l : Fin n → ℝ) (a : ℝ) := #{i | l i = a}

private theorem grouped (l : Fin n → ℝ) (A u : ℝ) :
    let S := (univ.image fun i ↦ |l i|).filter (0 < ·)
    ∑ a ∈ S, ((count l a : ℝ) - count l (-a)) * psi A A (u*a) =
      ∑ i, psi A A (u * l i) := by
  intro S
  have term (a : ℝ) : ((count l a : ℝ) - count l (-a)) * psi A A (u*a) =
      ∑ i, ((if l i = a then psi A A (u*a) else 0) -
            (if l i = -a then psi A A (u*a) else 0)) := by
    rw [sum_sub_distrib, ← sum_filter, ← sum_filter, sum_const, sum_const,
      nsmul_eq_mul, nsmul_eq_mul, sub_mul]
    rfl
  simp_rw [term]
  rw [sum_comm]
  apply sum_congr rfl
  intro i _
  by_cases hi : l i = 0
  · simp [hi, psi_eq]
  have mem : |l i| ∈ S := mem_filter.mpr ⟨mem_image.mpr ⟨i, mem_univ i, rfl⟩, abs_pos.mpr hi⟩
  rw [sum_eq_single_of_mem |l i| mem]
  · rcases lt_or_gt_of_ne hi with h | h
    · rw [abs_of_neg h, mul_neg, Gap.reflect]
      simp [ne_of_lt (show l i < -l i by linarith)]
    · rw [abs_of_pos h]
      simp [ne_of_gt (show l i > -l i by linarith)]
  · intro a ha hn
    have hp := (mem_filter.mp ha).2
    have p : l i ≠ a := fun e ↦ hn (by rw [e, abs_of_pos hp])
    have q : l i ≠ -a := fun e ↦ hn (by rw [e, abs_neg, abs_of_pos hp])
    simp [p, q]

theorem matching_counts {l : Fin n → ℝ} {A : ℝ} (ha : 0 < A)
    (zero : ∀ u : ℝ, ∑ i, psi A A (u * l i) = 0) (a : ℝ) :
    #{i | l i = a} = #{i | l i = -a} := by
  let S := (univ.image fun i ↦ |l i|).filter (0 < ·)
  have eq := independent (S := S) (b := fun a ↦ (count l a : ℝ) - count l (-a)) ha
    (fun _ h ↦ (mem_filter.mp h).2) (fun u ↦ (grouped l A u).trans (zero u))
  have aux (d : ℝ) (hd : 0 < d) : count l d = count l (-d) := by
    by_cases mem : d ∈ S
    · exact_mod_cast sub_eq_zero.mp (eq d mem)
    have ne (i : Fin n) : |l i| ≠ d := fun e ↦ mem
      (mem_filter.mpr ⟨mem_image.mpr ⟨i, mem_univ i, e⟩, hd⟩)
    have p (i : Fin n) : l i ≠ d := fun e ↦ ne i (by rw [e, abs_of_pos hd])
    have q (i : Fin n) : l i ≠ -d := fun e ↦ ne i (by rw [e, abs_neg, abs_of_pos hd])
    simp [count, p, q]
  change count l a = count l (-a)
  rcases lt_trichotomy a 0 with h | h | h
  · simpa using (aux (-a) (neg_pos.mpr h)).symm
  · simp [h]
  · exact aux a h

theorem pairing {l : Fin n → ℝ} {A : ℝ} (ha : 0 < A)
    (zero : ∀ u : ℝ, ∑ i, psi A A (u * l i) = 0) :
    ∃ e : Equiv.Perm (Fin n), ∀ i, l (e i) = -l i := by
  let r := fun i ↦ -l i
  have sizes (a : ℝ) : Fintype.card {i // l i = a} = Fintype.card {i // r i = a} := by
    rw [Fintype.card_subtype, Fintype.card_subtype, matching_counts ha zero a]
    simp only [r, neg_eq_iff_eq_neg]
  let f := fun a ↦ Fintype.equivOfCardEq (sizes a)
  let e := (Equiv.sigmaFiberEquiv l).symm.trans
    ((Equiv.sigmaCongrRight f).trans (Equiv.sigmaFiberEquiv r))
  refine ⟨e, fun i ↦ ?_⟩
  exact neg_eq_iff_eq_neg.mp (f (l i) ⟨i, rfl⟩).property

/-- Necessity of equal shapes and constant opposite products at an algebraic scale. -/
theorem algebraic_scale_pairing (hSC : RealSchanuel) {y : Fin n → ℝ} {s A B k : ℝ}
    (hy : ∀ i, 0 < y i) (hay : ∀ i, IsAlgebraic ℚ (y i))
    (hs : 0 < s) (has : IsAlgebraic ℚ s) (ha : 0 < A)
    (hA : IsAlgebraic ℚ A) (hB : IsAlgebraic ℚ B) (hn : 0 < n)
    (hspread : k * (∑ i, log (y i / s) * psi A B (k * log (y i / s))) = n)
    (hloc : ∑ i, psi A B (k * log (y i / s)) = 0) :
    A = B ∧ ∃ e : Equiv.Perm (Fin n), ∀ i, y i * y (e i) = s ^ 2 := by
  simp_rw [psi_eq] at hspread hloc
  obtain ⟨rfl, all⟩ := algebraic_scale_identity hSC hy hay hs has hA hB hn hspread hloc
  obtain ⟨e, he⟩ := pairing (l := fun i ↦ log (y i / s)) ha (by simpa only [psi_eq] using all)
  refine ⟨rfl, e, fun i ↦ ?_⟩
  have h := he i
  simp only [log_div (hy _).ne' hs.ne'] at h
  apply log_injOn_pos (mul_pos (hy i) (hy (e i))) (pow_pos hs 2)
  rw [log_mul (hy i).ne' (hy (e i)).ne', log_pow, Nat.cast_ofNat]
  linarith

/-- At an interior score solution, the product test does not need the unknown
scale as input. The forward implication uses real Schanuel. -/
theorem algebraic_scale_iff (hSC : RealSchanuel) {y : Fin n → ℝ} {s A B k : ℝ}
    (hy : ∀ i, 0 < y i) (hay : ∀ i, IsAlgebraic ℚ (y i))
    (hs : 0 < s) (hk : 0 < k) (ha : 0 < A)
    (hA : IsAlgebraic ℚ A) (hB : IsAlgebraic ℚ B) (hn : 0 < n)
    (hspread : k * (∑ i, log (y i / s) * psi A B (k * log (y i / s))) = n)
    (hloc : ∑ i, psi A B (k * log (y i / s)) = 0) :
    IsAlgebraic ℚ s ↔ A = B ∧ ∃ (e : Equiv.Perm (Fin n)) (P : ℝ),
      ∀ i, y i * y (e i) = P := by
  constructor
  · intro has
    obtain ⟨eq, e, prod⟩ := algebraic_scale_pairing hSC hy hay hs has ha hA hB hn hspread hloc
    exact ⟨eq, e, _, prod⟩
  · rintro ⟨rfl, e, P, prod⟩
    let i : Fin n := ⟨0, hn⟩
    have pos : 0 < P := (prod i) ▸ mul_pos (hy i) (hy (e i))
    have alg : IsAlgebraic ℚ P := (prod i) ▸ (hay i).mul (hay (e i))
    have eq : s = √P := by
      apply scale_eq hn ha hy hk (sqrt_pos.mpr pos) hs _ e
      · intro j
        rw [sq_sqrt pos.le, prod]
      · simpa only [LocationScale.Score.loc, log_div (hy _).ne' hs.ne'] using hloc
    apply IsAlgebraic.of_pow (by decide : 0 < (2 : ℕ))
    rwa [eq, sq_sqrt pos.le]

end UnivariateML.AsymmetricLogistic.Symmetry
