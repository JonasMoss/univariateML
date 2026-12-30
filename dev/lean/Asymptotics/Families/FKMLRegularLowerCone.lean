module

public import Asymptotics.Families.FKMLRegularLowerSlope
public import Asymptotics.Face.ActiveSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML lower faces with arbitrary physical holds

Use the inward shape coordinate in the four-dimensional chart. The
second constraint matters only when the opposite shape is free and
its truth is minus one.

## Deviations
False denotes the left shape. The optimizer is the regular information
projection with both true shapes strictly below one half.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
open Asymptotics.Face
namespace Asymptotics.FKMLRegular.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {q z : Chart} {b : Holds} {w : Ω} {n : ℕ} {v : ScoreSpace}

variable {j : Bool}

def shape (j : Bool) (q : Chart) := if j then q.2.2 else q.2.1
def hold (j : Bool) (b : Holds) := if j then b.right else b.left
def Active (q : Chart) (b : Holds) (j : Bool) := shape j q = -1 ∧ hold j b = none
def index (j : Bool) : Fin 4 := if j then 3 else 2
def dir (j : Bool) : ScoreSpace := if j then !₂[0, 0, 0, 1] else !₂[0, 0, 1, 0]

def space (b : Holds) : Submodule ℝ ScoreSpace where
  carrier := {x | (∀ a, b.loc = some a → x 0 = 0) ∧ (∀ a, b.scale = some a → x 1 = 0) ∧
    (∀ a, b.left = some a → x 2 = 0) ∧ (∀ a, b.right = some a → x 3 = 0)}
  zero_mem' := by simp
  add_mem' := by
    rintro x y ⟨ha, hb, hc, hd⟩ ⟨he, hf, hg, hh⟩
    exact ⟨fun a h ↦ by simp [ha a h, he a h], fun a h ↦ by simp [hb a h, hf a h],
      fun a h ↦ by simp [hc a h, hg a h], fun a h ↦ by simp [hd a h, hh a h]⟩
  smul_mem' := by
    rintro c x ⟨ha, hb, hc, hd⟩
    exact ⟨fun a h ↦ by simp [ha a h], fun a h ↦ by simp [hb a h],
      fun a h ↦ by simp [hc a h], fun a h ↦ by simp [hd a h]⟩

def coord (j : Bool) : ScoreSpace →L[ℝ] ℝ := EuclideanSpace.proj (index j)

def other (q : Chart) (j : Bool) : ScoreSpace →L[ℝ] ℝ :=
  if shape (!j) q = -1 then coord (!j) else 0

theorem apply_coord (j : Bool) (x : ScoreSpace) : coord j x = x (index j) := rfl

def face (h : Active q b j) : TestedFace ScoreSpace where
  space := space b
  coord := coord j
  other := other q j
  dir := dir j
  tangent := by
    have he := h.2
    cases j <;> simp [hold] at he <;> simp [dir, space, he]
  unit := by cases j <;> simp [apply_coord, dir, index]
  fixed := by cases j <;> unfold other <;> split <;> simp [apply_coord, dir, index]

theorem feasible (h : Active q b j) : (face h).feasible = cone q b := by
  ext x
  have he := h.1
  cases j
  · change q.2.1 = -1 at he
    by_cases hh : q.2.2 = -1 <;>
      simp [TestedFace.feasible, face, space, other, cone, slot, shape, apply_coord,
        index, hh, he] <;> tauto
  change q.2.2 = -1 at he
  by_cases hh : q.2.1 = -1 <;>
    simp [TestedFace.feasible, face, space, other, cone, slot, shape, apply_coord,
      index, hh, he] <;> tauto

variable (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))

theorem optimal (h : Active q b j) (Z : ScoreSpace) :
    (face h).Optimal (fisherOperator q) Z (optimizer b ha hb Z) := by
  obtain ⟨hx, hm⟩ := argmax_spec (cone_closed q b) (cone_zero q b) (fisherInfo ha hb) Z
  rw [TestedFace.Optimal, feasible h]
  refine ⟨hx, fun y hy ↦ ?_⟩
  rw [← neg_sub, inner_neg_left, neg_nonpos]
  exact variational (cone_convex q b) (fisherInfo ha hb) hx hy hm

def mass (b : Holds) (j : Bool) :=
  multivariateGaussian 0 (information q.2.1 q.2.2) {Z | coord j (optimizer b ha hb Z) = 0}

theorem half (h : Active q b j) (ho : ¬Active q b (!j)) : mass ha hb b j = 1 / 2 := by
  apply (face h).half (information_posDef ha hb) _ (optimal ha hb h)
  intro y hy
  change other q j y = 0
  change y ∈ space b at hy
  unfold other
  split
  · rename_i he
    cases hh : hold (!j) b with
    | none => exact (ho ⟨he, hh⟩).elim
    | some a =>
        cases j
        · exact hy.2.2.2 a hh
        exact hy.2.2.1 a hh
  rfl


theorem displacement (hq : Active q b j) (z : Chart) (n : ℕ) :
    coord j (scaled q z n) = √(n : ℝ) * (shape j z + 1) := by
  have he := hq.1
  cases j <;> simp [shape] at he <;>
    simp [scaled, apply_coord, index, shape, offset, he]

theorem path (hq : Active q b j) (hz : z ∈ domain ∩ b.set)
    (hl : shape j z ≠ -1) (hu : shape j z < 1) :
    ∀ᶠ r : ℝ in 𝓝 0, move z (r • dir j) ∈ domain ∩ b.set := by
  have hs : -1 ≤ shape j z := by
    cases j
    · exact hz.1.2.1.1
    exact hz.1.2.2.1
  have hd : ∀ᶠ r : ℝ in 𝓝 0, shape j z + r ∈ Icc (-1 : ℝ) 1 := by
    have hh : Tendsto (fun r : ℝ ↦ shape j z + r) (𝓝 0) (𝓝 (shape j z)) := by
      simpa using (tendsto_id : Tendsto (fun x : ℝ ↦ x) (𝓝 0) (𝓝 0)).const_add (shape j z)
    exact hh.eventually (Icc_mem_nhds (lt_of_le_of_ne hs (Ne.symm hl)) hu)
  have hh := hq.2
  have hv : dir j ∈ cone z b := by
    cases j <;> simp [hold] at hh <;> simp [cone, slot, dir, hh]
  filter_upwards [hd] with r hr
  refine ⟨?_, move_held hz.2 hv r⟩
  cases j
  · simpa [move, dir, domain] using
      (show 0 < z.1.2 ∧ z.2.1 + r ∈ Icc (-1 : ℝ) 1 ∧ z.2.2 ∈ Icc (-1 : ℝ) 1 from
        ⟨hz.1.1, hr, hz.1.2.2⟩)
  simpa [move, dir, domain] using
    (show 0 < z.1.2 ∧ z.2.1 ∈ Icc (-1 : ℝ) 1 ∧ z.2.2 + r ∈ Icc (-1 : ℝ) 1 from
      ⟨hz.1.1, hz.1.2.1, hr⟩)

end Asymptotics.FKMLRegular.Lower
