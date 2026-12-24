module

public import Asymptotics.Intrinsic.Energy
public import Asymptotics.Intrinsic.Packing
public import Mathlib.Data.Fin.Tuple.Sort

set_option linter.style.header false

/-!
# Ordered maximizing selectors

## Deviations

We assume a maximizing selector with uniformly bounded interval counts
for its coordinate superlevel sets. This is the specific geometric
consequence of definable choice and uniform finiteness used here.
-/

@[expose] public section
open Finset MeasureTheory TopologicalSpace
namespace Asymptotics.Intrinsic

variable {X : Type*} [LinearOrder X] {K : ℕ}

/-- A selector coordinate has at most K pieces above any horizontal cut. -/
def FewLevels (z : X → ℝ) (K : ℕ) : Prop :=
  ∀ t : ℝ, ∃ I : Fin K → Set X, (∀ j, Set.OrdConnected (I j)) ∧
    ∀ x, t < z x ↔ ∃ j, x ∈ I j

theorem FewLevels.changes {z : X → ℝ} (h : FewLevels z K)
    {x : ℕ → X} (hx : Monotone x) (t : ℝ) (m : ℕ) :
    ((range m).filter fun i ↦ ¬ (t < z (x (i+1)) ↔ t < z (x i))).card ≤ 2 * K := by
  classical
  obtain ⟨I, hi, he⟩ := h t
  let S := (range m).filter fun i ↦ ¬ (t < z (x (i+1)) ↔ t < z (x i))
  have htag (i : ↥S) : ∃ a : Bool × Fin K,
      if a.1 then x (i.val+1) ∈ I a.2 ∧ x i.val ∉ I a.2
      else x i.val ∈ I a.2 ∧ x (i.val+1) ∉ I a.2 := by
    have hc := (mem_filter.mp i.property).2
    by_cases hp : t < z (x (i.val+1))
    · obtain ⟨j,hj⟩ := (he _).mp hp
      refine ⟨(true,j), ?_⟩
      simp only [↓reduceIte]
      exact ⟨hj, fun hh ↦ hc (iff_of_true hp ((he _).mpr ⟨j,hh⟩))⟩
    have hh : t < z (x i.val) := by by_contra hn; exact hc (iff_of_false hp hn)
    obtain ⟨j,hj⟩ := (he _).mp hh
    refine ⟨(false,j), ?_⟩
    simp only [Bool.false_eq_true, ↓reduceIte]
    exact ⟨hj, fun ha ↦ hp ((he _).mpr ⟨j,ha⟩)⟩
  choose a ha using htag
  have hne (i j : ↥S) (hij : i.val < j.val) : a i ≠ a j := by
    intro heq
    have hi' := ha i
    rw [heq] at hi'
    have hj' := ha j
    split at hi' <;> rename_i hb <;> simp only [hb, ↓reduceIte] at hj'
    · exact hj'.2 ((hi _).out hi'.1 hj'.1 ⟨hx hij, hx (Nat.le_succ _)⟩)
    · exact hi'.2 ((hi _).out hi'.1 hj'.1 ⟨hx (Nat.le_succ _), hx hij⟩)
  have hinj : Function.Injective a := by
    intro i j heq
    apply Subtype.ext
    exact le_antisymm (le_of_not_gt fun hji ↦ hne j i hji heq.symm)
      (le_of_not_gt fun hij ↦ hne i j hij heq)
  simpa [S] using Fintype.card_le_of_injective a hinj

theorem FewLevels.variation {z : X → ℝ} (h : FewLevels z K)
    {R : ℝ} (hr : 0 ≤ R) (hz : ∀ y, |z y| ≤ R)
    {x : ℕ → X} (hx : Monotone x) (m : ℕ) :
    (∑ i ∈ range m, |z (x (i+1)) - z (x i)|) ≤ 4 * K * R := by
  by_contra! hh
  obtain ⟨t, ht⟩ := threshold_cut (range m) (fun i ↦ z (x (i+1))) (fun i ↦ z (x i))
    hr (fun _ _ ↦ hz _) (fun _ _ ↦ hz _) (u := 2 * K) (by linarith)
  exact (not_le.mpr ht) (by exact_mod_cast h.changes hx t m)

variable {d : ℕ} [MeasurableSpace X] {μ : Measure X}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Sorting finitely many preimages gives a short traversal of the selected chords. -/
theorem selector_paths {b : X → V} {R A : ℝ} (hr : 0 ≤ R) (ha : 0 ≤ A)
    (hb : ∀ y, ‖b y‖ ≤ R) (hk : ∀ j, FewLevels (fun x ↦ b x j) K)
    {z : X → Lp ℝ 2 μ} (hl : ∀ x y, ‖z x - z y‖ ≤ A * ‖b x - b y‖)
    (y : ℕ → X) : ShortPaths (z ∘ y) (A * (d * (4 * K * R))) := by
  intro s
  let m := s.sup id
  let w := fun i : Fin (m+1) ↦ y i.val
  let e := Tuple.sort w
  let j (i : ℕ) : Fin (m+1) := ⟨min i m, by omega⟩
  let f (i : ℕ) := (e (j i)).val
  have hx : Monotone (y ∘ f) := (Tuple.monotone_sort w).comp
    (show Monotone j from fun _ _ hij ↦ min_le_min_right _ hij)
  refine ⟨f, m, ?_, ?_⟩
  · intro i hi
    have him : i ≤ m := le_sup (f := id) hi
    let k := e.symm ⟨i, by omega⟩
    have hkm : k.val ≤ m := Nat.le_of_lt_succ k.isLt
    have he : j k.val = k := Fin.ext (min_eq_left hkm)
    exact ⟨k.val, hkm, by unfold f; rw [he]; simp [k]⟩
  have hnorm (x y : X) : ‖b x - b y‖ ≤ ∑ j, |b x j - b y j| := by
    apply le_of_sq_le_sq _ (sum_nonneg fun _ _ ↦ abs_nonneg _)
    rw [EuclideanSpace.norm_sq_eq]
    simpa only [PiLp.sub_apply, Real.norm_eq_abs] using
      (sum_sq_le_sq_sum_of_nonneg (s := univ) (f := fun j ↦ |b x j - b y j|)
        fun _ _ ↦ abs_nonneg _)
  refine (sum_le_sum (s := range m) fun i _ ↦ (hl (y (f (i+1))) (y (f i))).trans
    (mul_le_mul_of_nonneg_left (hnorm _ _) ha)).trans ?_
  rw [← mul_sum, sum_comm]
  apply mul_le_mul_of_nonneg_left _ ha
  have hcoord (l : Fin d) (x) : |b x l| ≤ R := by
    simpa using (PiLp.norm_apply_le (b x) l).trans (hb x)
  simpa only [Function.comp_apply, sum_const, card_univ, Fintype.card_fin, nsmul_eq_mul] using
    (sum_le_sum (s := univ) fun l _ ↦ (hk l).variation hr (hcoord l) hx m)

variable {p : X → ℝ} {Q : Set (X → ℝ)} {v : (X → ℝ) → X → ℝ}

/-- Only a maximizing set needs to be covered by the parametrization.
On that image the chord must be Lipschitz in the coordinates. -/
def OrderedSelector (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (v : (X → ℝ) → X → ℝ) (d : ℕ) : Prop :=
  ∃ (K : ℕ) (A M δ : ℝ), 0 ≤ A ∧ 0 ≤ M ∧ 0 < δ ∧
    ∀ r : ℝ, 0 < r → r ≤ δ →
      ∃ (b : X → EuclideanSpace ℝ (Fin d)) (q : EuclideanSpace ℝ (Fin d) → X → ℝ),
        (∀ y, ‖b y‖ ≤ M * r) ∧ (∀ j, FewLevels (fun y ↦ b y j) K) ∧
        (∀ y, q (b y) ∈ Q ∧ hellingerSq μ p (q (b y)) ≤ r ^ 2) ∧
        (∀ x y, ‖chord μ p (q (b x)) - chord μ p (q (b y))‖ ≤ A * ‖b x - b y‖) ∧
        ∀ᵐ x ∂μ, ContinuousOn (fun h ↦ |residual p (q h) (v (q h)) x|) (Set.range b) ∧
          ∀ u ∈ Q, hellingerSq μ p u ≤ r ^ 2 →
            |residual p u (v u) x| ≤ |residual p (q (b x)) (v (q (b x))) x|

theorem OrderedSelector.short [Nonempty X] (h : OrderedSelector μ p Q v d) :
    ShortSelector μ p Q v := by
  obtain ⟨K,A,M,δ,hA,hM,hδ,hh⟩ := h
  refine ⟨A * (d * (4 * K * M)), δ, by positivity, hδ, fun r hr hr' ↦ ?_⟩
  obtain ⟨b,q,hb,hk,hq,hl,he⟩ := hh r hr hr'
  have : Nonempty ↥(Set.range b) := Set.range_nonempty b |>.to_subtype
  obtain ⟨u,hu⟩ := exists_dense_seq ↥(Set.range b)
  choose y hy using fun i ↦ (u i).property
  refine ⟨fun i ↦ q (b (y i)), fun i ↦ hq _, ?_, ?_⟩
  · rw [show A * (d * (4 * K * M)) * r = A * (d * (4 * K * (M*r))) by ring]
    exact selector_paths (z := fun x ↦ chord μ p (q (b x))) (by positivity) hA hb hk hl y
  filter_upwards [he] with x hx
  intro c hc t ht hd
  refine (hx.2 t ht hd).trans ?_
  let F := fun z : ↥(Set.range b) ↦ |residual p (q z.val) (v (q z.val)) x|
  have hF : Continuous F := continuousOn_iff_continuous_domRestrict.mp hx.1
  apply hu.induction_on (p := fun z ↦ F z ≤ c) ⟨b x, x, rfl⟩
    (isClosed_le hF continuous_const)
  intro i
  unfold F
  rw [← hy i]
  exact hc i

end Asymptotics.Intrinsic
end
