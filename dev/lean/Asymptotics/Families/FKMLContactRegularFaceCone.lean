module

public import Asymptotics.Families.FKMLContactVectorLimit
public import Asymptotics.Face.ActiveSelection
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two shape constraints at a regular FKML contact

Location and scale holds define a linear space at a fixed contact. A
free contact shape moves scale as well when location is held.

## Deviations
The orientation is contact on the left. The Boolean index is false for
the contact and true for the opposite lower face. This module concerns
the Gaussian projection.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {b : Bool}

def Enabled (t : ℝ) (f : Free) (b : Bool) :=
  if b then f.slow = true ∧ t = -1 else f.fast = true ∧ (f.loc = true ∨ f.scale = true)

def space (f : Free) : Submodule ℝ V where
  carrier := {x | (f.scale = false → x 0 = 0) ∧ (f.loc = false → x 0 = x 1) ∧
    (f.slow = false → x 2 = 0) ∧ (f.fast = false → x 1 = 0)}
  zero_mem' := by simp
  add_mem' := by
    rintro x y ⟨ha, hb, hc, hd⟩ ⟨he, hf, hg, hh⟩
    exact ⟨fun h ↦ by simp [ha h, he h], fun h ↦ by simp [hb h, hf h],
      fun h ↦ by simp [hc h, hg h], fun h ↦ by simp [hd h, hh h]⟩
  smul_mem' := by
    rintro c x ⟨ha, hb, hc, hd⟩
    exact ⟨fun h ↦ by simp [ha h], fun h ↦ by simp [hb h],
      fun h ↦ by simp [hc h], fun h ↦ by simp [hd h]⟩

def inward (f : Free) (b : Bool) : V :=
  if b then !₂[0, 0, 1] else !₂[if f.loc then 0 else -1, -1, 0]

def coord (b : Bool) : V →L[ℝ] ℝ :=
  if b then EuclideanSpace.proj 2 else -(EuclideanSpace.proj 1)

def other (t : ℝ) (b : Bool) : V →L[ℝ] ℝ :=
  if b then coord false else if t = -1 then coord true else 0

theorem at_coord (x : V) : coord b x = if b then x 2 else -x 1 := by
  cases b <;> rfl

def face (h : Enabled t f b) : TestedFace V where
  space := space f
  coord := coord b
  other := other t b
  dir := inward f b
  tangent := by
    cases b
    · change f.fast = true ∧ (f.loc = true ∨ f.scale = true) at h
      rcases h with ⟨he, hl | hs⟩
      · simp [space, inward, he, hl]
      simp [space, inward, he, hs]
    · change f.slow = true ∧ t = -1 at h
      simp [space, inward, h.1]
  unit := by cases b <;> simp [at_coord, inward]
  fixed := by
    cases b
    · by_cases ht : t = -1 <;> simp [other, ht, inward, at_coord]
    simp [other, inward, at_coord]

theorem feasible (h : Enabled t f b) : (face h).feasible = Vector.cone t f := by
  ext x
  cases b
  · by_cases ht : t = -1 <;>
      simp [TestedFace.feasible, face, space, other, at_coord, Vector.cone, ht] <;> tauto
  · have ht : t = -1 := (show f.slow = true ∧ t = -1 from h).2
    simp [TestedFace.feasible, face, space, other, at_coord, Vector.cone, ht]
    tauto

theorem optimal (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (h : Enabled t f b) (z : V) :
    (face h).Optimal (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t)) z (optimum t f z) := by
  have hx := optimum_mem t f z
  have ho : IsMinOn (criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info t)) z)
      (Vector.cone t f) (optimum t f z) := by
    simpa only [funext (cost_eq (moments ht) z)] using optimum_min (moments ht) f z
  rw [TestedFace.Optimal, feasible h]
  refine ⟨hx, fun y hy ↦ ?_⟩
  have H := variational (cone_convex t f) (matrixInformation (moments ht).posDef) hx hy ho
  rw [← neg_sub, inner_neg_left, neg_nonpos]
  exact H

def law (t : ℝ) := multivariateGaussian 0 (info t)

def mass (t : ℝ) (f : Free) (b : Bool) :=
  law t {z | coord b (optimum t f z) = 0}

def joint (t : ℝ) (f : Free) :=
  law t {z | coord false (optimum t f z) = 0 ∧ coord true (optimum t f z) = 0}

theorem half (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) (h : Enabled t f b)
    (hs : ¬Enabled t f (!b)) : mass t f b = 1/2 := by
  apply (face h).half (moments ht).posDef _ (optimal ht h)
  intro x hx
  change other t b x = 0
  change x ∈ space f at hx
  cases b
  · by_cases he : t = -1
    · have hf : f.slow = false := by simpa [Enabled, he] using hs
      simpa [other, at_coord, he] using hx.2.2.1 hf
    simp [other, he]
  simp only [Enabled, Bool.not_true, Bool.false_eq_true, ↓reduceIte] at hs
  suffices he : x 1 = 0 by simp [other, at_coord, he]
  by_cases hf : f.fast = true
  · have ha : f.loc = false ∧ f.scale = false := by simpa [hf] using hs
    exact (hx.2.1 ha.1).symm.trans (hx.1 ha.2)
  exact hx.2.2.2 (by simpa using hf)

end RegularFace
end Asymptotics.FKMLContact
