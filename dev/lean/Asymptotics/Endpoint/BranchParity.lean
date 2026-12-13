module

public import Std

/-!
# Parity of the singleton blocks of a Boolean interval partition

A bit string represents a subset in coordinate order. In an interval pattern,
`some true` marks membership in the lower bound, `some false` marks exclusion
from the upper bound, and `none` allows either choice. Thus the pattern lists
the coordinates of the lower and upper bounds together.

## Deviations

This is a finite combinatorial result. The partition hypothesis requires that
expanding all the intervals lists the full cube up to permutation. Constructing
this partition from endpoint equations and identifying its singleton blocks
with stationary branches are separate obligations.
-/

public section

namespace Asymptotics.Endpoint.BranchParity

abbrev Vertex := List Bool
abbrev Pattern := List (Option Bool)

/-- Enumerate the interval by resolving every free coordinate both ways. -/
def vertices : Pattern → List Vertex
  | [] => [[]]
  | some b :: p => (vertices p).map (b :: ·)
  | none :: p => (vertices p).map (false :: ·) ++ (vertices p).map (true :: ·)

/-- A free coordinate doubles the number of vertices. -/
theorem vertices_length (p : Pattern) :
    (vertices p).length = 2 ^ p.count none := by
  induction p with
  | nil => simp [vertices]
  | cons b p ih =>
    cases b <;> simp [vertices, ih, Nat.pow_succ, Nat.mul_two]

theorem singleton_iff (p : Pattern) : (vertices p).length = 1 ↔ none ∉ p := by
  rw [vertices_length, ← List.count_eq_zero]
  cases p.count none with
  | zero => simp
  | succ n =>
    rw [Nat.pow_succ]
    omega

def evenSize (v : Vertex) : Bool := v.count true % 2 == 0

def oddSize (v : Vertex) : Bool := !evenSize v

/-- Number of even subsets minus number of odd subsets. -/
def balance (vs : List Vertex) : Int :=
  (vs.countP evenSize : Int) - vs.countP oddSize

theorem balance_append (vs ws : List Vertex) :
    balance (vs ++ ws) = balance vs + balance ws := by
  simp only [balance, List.countP_append]
  omega

theorem balance_prepend (b : Bool) (vs : List Vertex) :
    balance (vs.map (b :: ·)) = if b then -balance vs else balance vs := by
  have flip (v : Vertex) : evenSize (true :: v) = oddSize v := by
    apply Bool.eq_iff_iff.mpr
    simp [oddSize, evenSize]
    omega
  cases b
  · simp [balance, Function.comp_def, oddSize, evenSize]
    rfl
  · have swap (v : Vertex) : oddSize (true :: v) = evenSize v := by
      simp [oddSize, flip]
    simp only [balance, List.countP_map, Function.comp_def, swap, flip, ↓reduceIte]
    exact (Int.neg_sub _ _).symm

/-- Every nonsingleton interval cancels by flipping a free coordinate. -/
theorem balance_free (p : Pattern) (h : none ∈ p) : balance (vertices p) = 0 := by
  induction p with
  | nil => simp at h
  | cons b p ih =>
    cases b with
    | none => simp [vertices, balance_append, balance_prepend, Int.add_right_neg]
    | some b =>
      have hp : none ∈ p := by simpa using h
      simp [vertices, balance_prepend, ih hp]

/-- Keep exactly the vertices belonging to singleton blocks. -/
def singletons (blocks : List Pattern) : List Vertex :=
  (blocks.filter (fun p => !decide (none ∈ p))).flatMap vertices

theorem balance_singletons (blocks : List Pattern) :
    balance (singletons blocks) = balance (blocks.flatMap vertices) := by
  induction blocks with
  | nil => rfl
  | cons p ps ih =>
    unfold singletons at *
    by_cases h : none ∈ p
    · simp [h, balance_append, balance_free p h, ih]
    · simp [h, balance_append, ih]

/-- The partition includes every subset once, with arbitrary block order. -/
def Partitions (n : Nat) (blocks : List Pattern) : Prop :=
  (blocks.flatMap vertices).Perm (vertices (List.replicate n none))

/-- In positive dimension the singleton blocks split equally by parity. -/
theorem singleton_parity {n : Nat} {blocks : List Pattern}
    (hn : 0 < n) (h : Partitions n blocks) :
    (singletons blocks).countP evenSize = (singletons blocks).countP oddSize := by
  have hz : balance (singletons blocks) = 0 := by
    rw [balance_singletons]
    apply Eq.trans _ (balance_free (List.replicate n none) (by simp [Nat.ne_of_gt hn]))
    unfold Partitions at h
    unfold balance
    rw [h.countP_eq evenSize, h.countP_eq oddSize]
  unfold balance at hz
  omega

end Asymptotics.Endpoint.BranchParity
