module

public import UnivariateML.Family.GEDScaleCheck
public import UnivariateML.Family.PowerLocationZero
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint GED replay with the public scale

## Deviations

For shape above one use a signed location bracket or an exact center at
zero by reflection. Below one check one winning knot or a reflected pair.
The scale check requires strict cuts. Input decoding is external.
-/

@[expose] public section
namespace UnivariateML.GEDJointCheck
open Generic.ArbReplay Generic.RationalExp Generic.Binary64 Set Ged
open GEDKnotCheck (data)
open GEDScaleCheck (Witness Valid)

variable {n : ℕ} {x : Fin n → ℚ} {p u a b : ℚ} {m w : ℕ} {c : Witness n}
  {r : Fin n → Fin n} {e : GEDKnotCheck.Evidence n}

def Varies (x : Fin n → ℚ) := ∃ i j, x i ≠ x j

instance : Decidable (Varies x) := by unfold Varies; infer_instance

private theorem nc (h : Varies x) : LocationScale.Nonconstant (data x) := by
  obtain ⟨i,j,ne⟩ := h
  exact ⟨i,j,by simpa [data] using ne⟩

def Knots (x : Fin n → ℚ) (p u a b : ℚ) (r : Fin n → Fin n)
    (e : GEDKnotCheck.Evidence n) (w : ℕ) (c : Witness n) :=
  Varies x ∧ GEDKnotCheck.Accept x p 1 a b u r e ∧ Valid x p u ⟨a,a⟩ w c

instance : Decidable (Knots x p u a b r e w c) := by unfold Knots; infer_instance

theorem Knots.correct (ok : Knots x p u a b r e w c) :
    rounds (bestScale p (data x) a) w ∧
    ∀ q, q ∈ jointMaximizers p (data x) ↔
      (q.1 = a ∨ q.1 = b) ∧ q.2 = bestScale p (data x) a := by
  obtain ⟨hx,knots,sc⟩ := ok
  refine ⟨sc.sound ⟨le_rfl,le_rfl⟩,?_⟩
  intro q
  rw [knots.joint (nc hx) q]
  apply and_congr_right
  rintro (ha|hb)
  · rw [ha]
  · have h := GEDKnotCheck.Reflection.eq_loss knots.2.2.2.2.2.2.2.1 p
    rw [hb]
    simp only [bestScale,h]

inductive Location (n : ℕ) where
  | bracket (interval : Box) (low high : Fin n → PowerBall)
  | center (perm : Fin n → Fin n)

def Location.box : Location n → Box
  | .bracket v _ _ => v
  | .center _ => ⟨0,0⟩

def Location.OK (x : Fin n → ℚ) (p u : ℚ) (m : ℕ) : Location n → Prop
  | .bracket v l h => GEDLocationCheck.Bracket x p m u v l h
  | .center perm => PowerLocationZero.Symmetric x p 1 m perm

variable {loc : Location n}

instance : Decidable (Location.OK x p u m loc) := by
  cases loc <;> unfold Location.OK <;> infer_instance

def Joint (x : Fin n → ℚ) (p u : ℚ) (m : ℕ) (loc : Location n) (w : ℕ) (c : Witness n) :=
  Varies x ∧ Location.OK x p u m loc ∧ Valid x p u loc.box w c

instance : Decidable (Joint x p u m loc w c) := by unfold Joint; infer_instance

private theorem location (h : Location.OK x p u m loc) (hp : (0 : ℝ) < p) :
    ∃ t : ℝ, IsMinOn (residualSum p (data x)) univ t ∧
      (∀ v, IsMinOn (residualSum p (data x)) univ v → v = t) ∧ loc.box.Has t ∧ rounds t m := by
  cases loc with
  | bracket v l hi => exact GEDLocationCheck.Bracket.correct h
  | center perm =>
    obtain ⟨hw,best⟩ := PowerLocationZero.Symmetric.correct h
    have eq (v : ℝ) : IsMinOn (residualSum p (data x)) univ v ↔ v = 0 :=
      (heldScale _ _ hp (Rat.cast_pos.mpr (by decide : (0 : ℚ) < 1))).symm.trans (best v)
    exact ⟨0,(eq 0).mpr rfl,fun v ↦ (eq v).mp,by simp [Location.box,Box.Has],hw⟩

theorem Joint.correct (ok : Joint x p u m loc w c) :
    ∃ t, jointMaximizers p (data x) = {(t,bestScale p (data x) t)} ∧
      rounds t m ∧ rounds (bestScale p (data x) t) w := by
  obtain ⟨hx,hl,sc⟩ := ok
  have hp : (0 : ℝ) < p := Rat.cast_pos.mpr sc.2.2.2.2.2.1.1
  obtain ⟨t,best,uniq,inside,word⟩ := location hl hp
  refine ⟨t,?_,word,sc.sound inside⟩
  rw [joint_graph hp sc.1 (nc hx)]
  ext ⟨v,s⟩
  simp only [Set.mem_ofPred_eq,Set.mem_singleton_iff,Prod.mk.injEq]
  constructor
  · rintro ⟨hv,rfl⟩
    rw [uniq v hv]
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨best,rfl⟩

end UnivariateML.GEDJointCheck
