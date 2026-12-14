module

/-! # Complementary endpoint branches

The finite-dimensional deterministic problem in (2) and step 5 of
`dev/research/evaluations/2026-12-13-beta-edges.md`. On the exponential
coordinates `S` solve the principal equations. At every other coordinate
the residual determines the polynomial clearance. Positive definiteness
gives the principal solve even for the empty support. The tests are nonzero
linear functionals of the score. Away from their kernels the branches
exhaust the complementary solutions. Quadratic barriers strictly increase
between retained supports ordered by strict inclusion.

## Deviations

We work over a linearly ordered field using Lean's core classes. Matrices
are indexed by `Fin n` and symmetry is stated as symmetry of the associated
bilinear form. This treats the limiting linear loss with positive, possibly
different, coefficients. No profile approximation, root persistence,
Hessian inertia, likelihood convergence or probability statement is assumed
or proved.
-/

@[expose] public section

namespace Asymptotics.Endpoint.Complementarity

open Lean.Grind Std

variable {n : Nat} {K : Type} [Field K]

/-- Coordinate pairing, including the zero-dimensional case. -/
def pair (x y : Fin n → K) : K :=
  ((List.finRange n).map fun i ↦ x i * y i).sum

/-- Matrix action on a column. -/
def act (A : Fin n → Fin n → K) (x : Fin n → K) (i : Fin n) : K :=
  pair (A i) x

/-- Solve the equations on `S` with the remaining coordinates pinned to zero. -/
structure Principal (A : Fin n → Fin n → K) (Z : Fin n → K) (S : Fin n → Prop)
    (x : Fin n → K) : Prop where
  onSupport : ∀ i, S i → act A x i = Z i
  offSupport : ∀ i, ¬S i → x i = 0

private theorem pair_zero (x y : Fin n → K) (h : ∀ i, x i * y i = 0) :
    pair x y = 0 := by
  unfold pair
  induction List.finRange n with
  | nil => rfl
  | cons i L ih =>
    rw [List.map_cons, List.sum_cons, h i, ih]
    grind

private theorem pair_add_mul (x y z : Fin n → K) (t : K) :
    pair x (fun i ↦ y i + t * z i) = pair x y + t * pair x z := by
  unfold pair
  induction List.finRange n with
  | nil =>
    simp only [List.map_nil, List.sum_nil]
    grind
  | cons i L ih =>
    simp only [List.map_cons, List.sum_cons, ih]
    grind

private theorem pair_sub (x y z : Fin n → K) :
    pair x (fun i ↦ y i - z i) = pair x y - pair x z := by
  have he : (fun i ↦ y i - z i) = (fun i ↦ y i + (-1 : K) * z i) := by
    funext i
    grind
  rw [he, pair_add_mul]
  grind

private theorem pair_comm (x y : Fin n → K) : pair x y = pair y x := by
  unfold pair
  simp only [CommSemiring.mul_comm (x _) (y _)]

variable [LE K] [LT K] [LawfulOrderLT K]
  {A : Fin n → Fin n → K} {Z x y : Fin n → K} {S T : Fin n → Prop}

/-- Symmetry and strict positivity of the quadratic form away from zero. -/
structure PositiveDefinite (A : Fin n → Fin n → K) : Prop where
  symm : ∀ x y, pair x (act A y) = pair y (act A x)
  pos : ∀ x, x ≠ (fun _ ↦ 0) → 0 < pair x (act A x)

/-- Every nonzero vector has a nonzero image coordinate on its own support. -/
theorem PositiveDefinite.separates (hA : PositiveDefinite A)
    (h : ∀ i, x i * act A x i = 0) : x = (fun _ ↦ 0) := by
  apply Classical.byContradiction
  intro hx
  exact Preorder.ne_of_gt (hA.pos x hx) (pair_zero _ _ h)

/-- The principal solution is unique, before checking any signs. -/
theorem Principal.unique (hA : PositiveDefinite A)
    (hx : Principal A Z S x) (hy : Principal A Z S y) : x = y := by
  have hd : (fun i ↦ x i - y i) = (fun _ ↦ 0) := by
    apply hA.separates
    intro i
    change (x i - y i) * pair (A i) (fun j ↦ x j - y j) = 0
    rw [pair_sub]
    by_cases hi : S i
    · change (x i - y i) * (act A x i - act A y i) = 0
      rw [hx.onSupport i hi, hy.onSupport i hi]
      grind
    · rw [hx.offSupport i hi, hy.offSupport i hi]
      grind
  funext i
  have hi : x i - y i = 0 := congrFun hd i
  grind

/-- Add a coordinate by eliminating its effect on the old equations. The
resulting pivot cannot vanish, since the correction direction has value
one at the new coordinate and has zero image on the old support. -/
private theorem extend_principal (hA : PositiveDefinite A)
    (solve : ∀ b, ∃ u, Principal A b S u) (j : Fin n) (hj : ¬S j) :
    ∃ y, Principal A Z (fun i ↦ i = j ∨ S i) y := by
  let e : Fin n → K := fun i ↦ if i = j then 1 else 0
  obtain ⟨v, hv⟩ := solve (act A e)
  let d := fun i ↦ e i - v i
  have hd : ∀ i, S i → act A d i = 0 := by
    intro i hi
    unfold act d
    rw [pair_sub]
    change act A e i - act A v i = 0
    rw [hv.onSupport i hi]
    grind
  have hz : ∀ i, i ≠ j → ¬S i → d i = 0 := by
    intro i hij hi
    simp only [d, e, ite_eq_right hij, hv.offSupport i hi]
    grind
  have pivot : act A d j ≠ 0 := by
    intro h
    have hzero : d = (fun _ ↦ 0) := by
      apply hA.separates
      intro i
      by_cases hi : S i
      · rw [hd i hi, Semiring.mul_zero]
      by_cases hij : i = j
      · rw [hij, h, Semiring.mul_zero]
      rw [hz i hij hi, Semiring.zero_mul]
    have h1 : 1 - (0 : K) = 0 := by
      simpa [d, e, hv.offSupport j hj] using congrFun hzero j
    exact Field.zero_ne_one (α := K) (by grind)
  obtain ⟨u, hu⟩ := solve Z
  let t := (Z j - act A u j) / act A d j
  refine ⟨fun i ↦ u i + t * d i, ⟨?_, ?_⟩⟩
  · intro i hi
    unfold act
    rw [pair_add_mul]
    change act A u i + t * act A d i = Z i
    rcases hi with rfl | hi
    · unfold t
      rw [Field.div_eq_mul_inv, Semiring.mul_assoc, Field.inv_mul_cancel pivot]
      grind
    rw [hu.onSupport i hi, hd i hi]
    grind
  · intro i hi
    have hij : i ≠ j := fun he ↦ hi (.inl he)
    have hni : ¬S i := fun hs ↦ hi (.inr hs)
    rw [hu.offSupport i hni, hz i hij hni]
    grind

/-- Every principal system has a solution. The induction solves all
right-hand sides, so the correction direction can use the same solver. -/
theorem PositiveDefinite.exists_principal (hA : PositiveDefinite A)
    (S : Fin n → Prop) (Z : Fin n → K) : ∃ x, Principal A Z S x := by
  classical
  let l := (List.finRange n).filter fun i ↦ decide (S i)
  have hS : S = (fun i ↦ i ∈ l) := by
    funext i
    simp [l, List.mem_finRange]
  rw [hS]
  clear hS
  induction l generalizing Z with
  | nil => exact ⟨fun _ ↦ 0, ⟨by simp, fun _ _ ↦ rfl⟩⟩
  | cons j l ih =>
    by_cases hj : j ∈ l
    · have he : (fun i ↦ i ∈ j :: l) = (fun i ↦ i ∈ l) := by
        funext i
        simp only [List.mem_cons]
        grind
      rw [he]
      exact ih Z
    · simp only [List.mem_cons]
      exact extend_principal hA ih j hj

/-- Zero extension of the principal inverse applied to `Z`. -/
noncomputable def solve (hA : PositiveDefinite A) (Z : Fin n → K) (S : Fin n → Prop) :
    Fin n → K :=
  Classical.choose (hA.exists_principal S Z)

theorem solve_spec (hA : PositiveDefinite A) (Z : Fin n → K) (S : Fin n → Prop) :
    Principal A Z S (solve hA Z S) :=
  Classical.choose_spec (hA.exists_principal S Z)

/-- Each sign test is a linear functional of the score. Its kernel is an
exceptional hyperplane for the classification. -/
noncomputable def test (hA : PositiveDefinite A) (S : Fin n → Prop) (i : Fin n)
    (Z : Fin n → K) : K := by
  classical
  exact if S i then solve hA Z S i else Z i - act A (solve hA Z S) i

theorem test_linear (hA : PositiveDefinite A) (S : Fin n → Prop) (i : Fin n)
    (Z Y : Fin n → K) (t : K) :
    test hA S i (fun j ↦ Z j + t * Y j) = test hA S i Z + t * test hA S i Y := by
  have he : solve hA (fun j ↦ Z j + t * Y j) S =
      (fun j ↦ solve hA Z S j + t * solve hA Y S j) := by
    apply Principal.unique hA (solve_spec hA _ _)
    constructor
    · intro j hj
      unfold act
      rw [pair_add_mul]
      change act A (solve hA Z S) j + t * act A (solve hA Y S) j = Z j + t * Y j
      rw [(solve_spec hA Z S).onSupport j hj, (solve_spec hA Y S).onSupport j hj]
    · intro j hj
      rw [(solve_spec hA Z S).offSupport j hj, (solve_spec hA Y S).offSupport j hj]
      grind
  by_cases hi : S i
  · simp [test, hi, he]
  simp only [test, ite_eq_right hi, he, act, pair_add_mul]
  grind

/-- No sign test vanishes identically, even on an empty or full support. -/
theorem test_attains_one (hA : PositiveDefinite A) (S : Fin n → Prop) (i : Fin n) :
    ∃ Z, test hA S i Z = 1 := by
  let e : Fin n → K := fun j ↦ if j = i then 1 else 0
  by_cases hi : S i
  · have hp : Principal A (act A e) S e := by
      refine ⟨fun _ _ ↦ rfl, ?_⟩
      intro j hj
      have hji : j ≠ i := fun he ↦ hj (he.symm ▸ hi)
      simp [e, hji]
    have he := Principal.unique hA (solve_spec hA _ _) hp
    exact ⟨act A e, by simp [test, hi, he, e]⟩
  · have hz : ∀ j, act A (fun _ ↦ 0) j = 0 :=
      fun j ↦ pair_zero (A j) _ (fun k ↦ Semiring.mul_zero _)
    have hp : Principal A e S (fun _ ↦ 0) := by
      refine ⟨?_, fun _ _ ↦ rfl⟩
      intro j hj
      have hji : j ≠ i := fun he ↦ hi (he ▸ hj)
      simp [hz, e, hji]
    have he := Principal.unique hA (solve_spec hA _ _) hp
    refine ⟨e, ?_⟩
    simp only [test, ite_eq_right hi, he, hz]
    have h1 : e i = 1 := by simp [e]
    grind

/-- The polynomial clearance vanishes on `S` by the principal equations. -/
def clearance (A : Fin n → Fin n → K) (C Z x : Fin n → K) (i : Fin n) : K :=
  (Z i - act A x i) / C i

/-- The strict tests in (2). They do not depend on the positive coefficients. -/
def Retained (hA : PositiveDefinite A) (Z : Fin n → K) (S : Fin n → Prop) : Prop :=
  (∀ i, S i → 0 < solve hA Z S i) ∧ (∀ i, ¬S i → act A (solve hA Z S) i < Z i)

/-- A strictly complementary solution of the limiting score equation. -/
structure Branch (A : Fin n → Fin n → K) (C Z : Fin n → K) (S : Fin n → Prop)
    (x w : Fin n → K) : Prop where
  score : ∀ i, act A x i + C i * w i = Z i
  exponential : ∀ i, S i → 0 < x i ∧ w i = 0
  polynomial : ∀ i, ¬S i → x i = 0 ∧ 0 < w i

variable {C w : Fin n → K}

omit [LE K] [LawfulOrderLT K] in
theorem Branch.principal (h : Branch A C Z S x w) : Principal A Z S x := by
  refine ⟨?_, fun i hi ↦ (h.polynomial i hi).1⟩
  intro i hi
  have he := h.score i
  rw [(h.exponential i hi).2] at he
  grind

variable [IsLinearOrder K] [OrderedRing K]

/-- The candidate inequalities are strict positivity of all the linear tests. -/
theorem retained_iff (hA : PositiveDefinite A) :
    Retained hA Z S ↔ ∀ i, 0 < test hA S i Z := by
  constructor
  · intro h i
    by_cases hi : S i
    · simpa [test, hi] using h.1 i hi
    simpa [test, hi] using OrderedAdd.sub_pos_iff.mpr (h.2 i hi)
  · intro h
    constructor
    · intro i hi
      simpa [test, hi] using h i
    · intro i hi
      apply OrderedAdd.sub_pos_iff.mp
      simpa [test, hi] using h i

/-- Complete solution of the limiting score on a fixed support. Each retained
support gives precisely one pair, and every other support gives none. -/
theorem branch_iff (hA : PositiveDefinite A) (hC : ∀ i, 0 < C i) :
    Branch A C Z S x w ↔
      Retained hA Z S ∧ x = solve hA Z S ∧ w = clearance A C Z x := by
  constructor
  · intro h
    have hx := Principal.unique hA h.principal (solve_spec hA Z S)
    refine ⟨?_, hx, ?_⟩
    · unfold Retained
      rw [← hx]
      refine ⟨fun i hi ↦ (h.exponential i hi).1, ?_⟩
      intro i hi
      have hp := OrderedRing.mul_pos (hC i) (h.polynomial i hi).2
      have he := h.score i
      grind
    · funext i
      unfold clearance
      rw [← h.score i, Field.div_eq_mul_inv]
      have hc := Field.mul_inv_cancel (Preorder.ne_of_gt (hC i))
      grind
  · rintro ⟨ht, rfl, rfl⟩
    have hs := solve_spec hA Z S
    constructor
    · intro i
      unfold clearance
      rw [Field.div_eq_mul_inv]
      have hc := Field.mul_inv_cancel (Preorder.ne_of_gt (hC i))
      grind
    · intro i hi
      refine ⟨ht.1 i hi, ?_⟩
      unfold clearance
      rw [hs.onSupport i hi, Field.div_eq_mul_inv]
      grind
    · intro i hi
      refine ⟨hs.offSupport i hi, ?_⟩
      unfold clearance
      rw [Field.div_eq_mul_inv]
      exact OrderedRing.mul_pos (OrderedAdd.sub_pos_iff.mpr (ht.2 i hi))
        (Field.IsOrdered.inv_pos_iff.mpr (hC i))

/-- Existence is independent of the choice of positive clearance coefficients. -/
theorem exists_branch_iff (hA : PositiveDefinite A) (hC : ∀ i, 0 < C i) :
    (∃ x w, Branch A C Z S x w) ↔ Retained hA Z S := by
  constructor
  · rintro ⟨x, w, h⟩
    exact ((branch_iff hA hC).mp h).1
  · intro h
    exact ⟨_, _, (branch_iff hA hC).mpr ⟨h, rfl, rfl⟩⟩

/-- The peak candidate exists exactly in the open positive orthant. -/
theorem exists_peak_iff (hA : PositiveDefinite A) (hC : ∀ i, 0 < C i) :
    (∃ x w, Branch A C Z (fun _ ↦ False) x w) ↔ ∀ i, 0 < Z i := by
  have he : solve hA Z (fun _ ↦ False) = (fun _ ↦ 0) :=
    funext fun i ↦ (solve_spec hA Z _).offSupport i id
  have hz : ∀ i, act A (fun _ ↦ 0) i = 0 :=
    fun i ↦ pair_zero (A i) _ (fun j ↦ Semiring.mul_zero _)
  rw [exists_branch_iff hA hC]
  simp [Retained, he, hz]

/-- Limiting quadratic barrier of a principal solution, in the normalization
of twice the log likelihood difference. -/
def barrier (A : Fin n → Fin n → K) (x : Fin n → K) : K :=
  pair x (act A x)

omit [LE K] [LT K] [LawfulOrderLT K] [IsLinearOrder K] [OrderedRing K] in
theorem Principal.pair_eq (hx : Principal A Z S x) (hy : Principal A Z T y)
    (hST : ∀ i, S i → T i) : pair x (act A y) = pair x Z := by
  have hz : pair x (fun i ↦ act A y i - Z i) = 0 := by
    apply pair_zero
    intro i
    by_cases hi : S i
    · rw [hy.onSupport i (hST i hi)]
      grind
    rw [hx.offSupport i hi, Semiring.zero_mul]
  rw [pair_sub] at hz
  grind

omit [LE K] [LT K] [LawfulOrderLT K] [IsLinearOrder K] [OrderedRing K] in
theorem Principal.barrier_eq (hx : Principal A Z S x) :
    barrier A x = pair x Z :=
  hx.pair_eq hx (fun _ ↦ id)

omit [LE K] [LawfulOrderLT K] [IsLinearOrder K] [OrderedRing K] in
/-- Nested principal solves satisfy a Pythagorean identity even when the
corresponding supports fail the strict sign tests. -/
theorem Principal.barrier_sub (hA : PositiveDefinite A) (hx : Principal A Z S x)
    (hy : Principal A Z T y) (hST : ∀ i, S i → T i) :
    barrier A y - barrier A x = barrier A (fun i ↦ y i - x i) := by
  have hd : act A (fun i ↦ y i - x i) = (fun i ↦ act A y i - act A x i) :=
    funext fun i ↦ pair_sub (A i) y x
  have he : pair x (act A y) = pair x (act A x) :=
    (hx.pair_eq hy hST).trans hx.barrier_eq.symm
  unfold barrier
  rw [hd, pair_sub, pair_comm (fun i ↦ y i - x i) (act A y),
    pair_comm (fun i ↦ y i - x i) (act A x), pair_sub,
    pair_sub, pair_comm (act A y) y, pair_comm (act A y) x, pair_comm (act A x) y,
    pair_comm (act A x) x, hA.symm y x, he]
  grind

/-- Coexisting branches on strictly nested supports have strictly increasing
barriers. In particular a nonempty branch has positive cost above the peak. -/
theorem Branch.barrier_lt (hA : PositiveDefinite A) {v : Fin n → K}
    (hx : Branch A C Z S x w) (hy : Branch A C Z T y v)
    (hST : ∀ i, S i → T i) (hproper : ∃ i, T i ∧ ¬S i) :
    barrier A x < barrier A y := by
  rw [← OrderedAdd.sub_pos_iff, hx.principal.barrier_sub hA hy.principal hST]
  apply hA.pos
  intro he
  obtain ⟨i, hi, his⟩ := hproper
  have hz : y i - x i = 0 := congrFun he i
  rw [(hx.polynomial i his).1] at hz
  exact Preorder.ne_of_gt (hy.exponential i hi).1 (by grind)

/-- The usual weak complementarity conditions for a limiting root. -/
structure Complementary (A : Fin n → Fin n → K) (C Z x w : Fin n → K) : Prop where
  score : ∀ i, act A x i + C i * w i = Z i
  nonneg : ∀ i, 0 ≤ x i ∧ 0 ≤ w i
  disjoint : ∀ i, x i * w i = 0

/-- Away from the sign-test hyperplanes every weak solution belongs to a
strict branch. Its support can be read directly from the positive entries. -/
theorem complementary_iff_branch (hA : PositiveDefinite A)
    (hZ : ∀ S i, test hA S i Z ≠ 0) :
    Complementary A C Z x w ↔ Branch A C Z (fun i ↦ 0 < x i) x w := by
  constructor
  · intro h
    have hx : ∀ i, 0 < x i → w i = 0 :=
      fun i hi ↦ (Field.of_mul_eq_zero (h.disjoint i)).resolve_left (Preorder.ne_of_gt hi)
    have hz : ∀ i, ¬0 < x i → x i = 0 := by
      intro i hi
      have hn := (h.nonneg i).1
      grind
    have hp : Principal A Z (fun i ↦ 0 < x i) x := by
      refine ⟨?_, hz⟩
      intro i hi
      have he := h.score i
      rw [hx i hi] at he
      grind
    have he := Principal.unique hA (solve_spec hA _ _) hp
    refine ⟨h.score, fun i hi ↦ ⟨hi, hx i hi⟩, ?_⟩
    intro i hi
    refine ⟨hz i hi, ?_⟩
    have hn := hZ (fun j ↦ 0 < x j) i
    simp only [test, ite_eq_right hi, he] at hn
    have hw := (h.nonneg i).2
    have hs := h.score i
    grind
  · intro h
    refine ⟨h.score, ?_, ?_⟩
    · intro i
      by_cases hi : 0 < x i
      · have he := h.exponential i hi
        grind
      have hp := h.polynomial i hi
      grind
    · intro i
      by_cases hi : 0 < x i
      · rw [(h.exponential i hi).2, Semiring.mul_zero]
      rw [(h.polynomial i hi).1, Semiring.zero_mul]

end Asymptotics.Endpoint.Complementarity
