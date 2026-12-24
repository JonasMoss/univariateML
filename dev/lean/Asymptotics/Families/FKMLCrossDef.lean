module

public import Asymptotics.Families.FKMLHeldWilks
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Holding one FKML shape and at least one physical parameter

The Boolean argument is true when the left shape is free.
A location or scale hold leaves both endpoints mobile. Holding both
physical coordinates immobilizes the endpoint of the fixed shape.

## Deviations
The null sets are expressed at normalized truth.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

def model (k : Hold) (left : Bool) (t r : ℝ) : Set Chart :=
  k.null t ∩ {q | if left then q.2.2 = r else q.2.1 = t}

theorem mem (k : Hold) (left : Bool) (t r : ℝ) : trueParam t r ∈ model k left t r := by
  refine ⟨k.mem t r, ?_⟩
  cases left <;> exact rfl

theorem closed (k : Hold) (left : Bool) (t r : ℝ) : IsClosed (model k left t r) := by
  apply (k.closed t).inter
  cases left
  · exact isClosed_eq continuous_snd.fst continuous_const
  · exact isClosed_eq continuous_snd.snd continuous_const

def mobile (k : Hold) (free : Bool) : Bool :=
  match k with
  | .joint => free
  | _ => true

def SideFit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (active : Bool)
    (t r : ℝ) (s : IIDSample P unitLaw) (Y : ℕ → Ω → ℝ) : Prop :=
  if active then LooseFits t r s Y else ∀ᶠ i in highProbability P, Y i.1 i.2 = 0

def Fits {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    (t r : ℝ) (Q : ℕ → Ω → Chart) (a b : Bool) :=
  SideFit a t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1) ∧
  SideFit b r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)

def keep (a : Bool) (x : ℝ) := if a then x else 0

end Asymptotics.FKMLCross
