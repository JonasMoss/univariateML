module

public import Asymptotics.Families.TukeyJointUnique
public import Asymptotics.Families.TukeyShapeCritical
public import Asymptotics.Convex.MovingPeak
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyFixedEndpointShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical Tukey coordinates and Gaussian maximization

The first two coordinates measure outward movement of the endpoints
in the inverse affine chart. Holding location identifies them. Holding
scale ties shape to their sum, so its root-n coordinate vanishes.

## Deviations

Shape is free. The likelihood result uses a separate change of variables
to convert these coordinates to physical distances.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Critical

variable {k n : ℕ} {e : Fin k ↪ Fin 3} {q z : E}

def space (e : Fin k ↪ Fin 3) : Set E :=
  {z | (0 ∉ range e → z.1 = z.2.1) ∧ (1 ∉ range e → z.2.2 = 0)}

theorem closed (e : Fin k ↪ Fin 3) : IsClosed (space e) := by
  have h : IsClosed {z : E | z.1 = z.2.1} := isClosed_eq (by fun_prop) (by fun_prop)
  have h' : IsClosed {z : E | z.2.2 = 0} := isClosed_eq (by fun_prop) (by fun_prop)
  by_cases h0 : 0 ∈ range e <;> by_cases h1 : 1 ∈ range e <;>
    simp only [space,h0,h1,not_true_eq_false,not_false_eq_true,false_implies,true_implies,
      true_and,and_true] <;> first | exact isClosed_univ | exact h | exact h' | exact h.inter h'

theorem convex (e : Fin k ↪ Fin 3) : Convex ℝ (space e) := by
  intro x hx y hy a b _ _ _
  constructor
  · intro h
    simp [hx.1 h,hy.1 h]
  · intro h
    simp [hx.2 h,hy.2 h]

def slope (n : ℕ) (z : E) := 1 - (z.1 + z.2.1)/(2*criticalRate n)

def trial (e : Fin k ↪ Fin 3) (n : ℕ) (z : E) : E :=
  (if 1 ∈ range e then 1/2 + z.2.2/√(n : ℝ) else 1/2*slope n z,
    slope n z,z.1/criticalRate n)

def coords (e : Fin k ↪ Fin 3) (n : ℕ) (q : E) : E :=
  (criticalRate n*q.2.2,criticalRate n*(2-2*q.2.1-q.2.2),
    if 1 ∈ range e then √(n : ℝ)*(q.1-1/2) else 0)

theorem coords_mem (hq : q ∈ holds e (1 / 2)) : coords e n q ∈ space e := by
  constructor
  · intro h
    exact congrArg (criticalRate n * ·) (show q.2.2 = 2-2*q.2.1-q.2.2 by linarith [hq.1 h])
  · intro h
    simp [coords,h]

theorem trial_coords (hn : 0 < n) (hr : 0 < criticalRate n) (hq : q ∈ holds e (1 / 2)) :
    trial e n (coords e n q) = q := by
  have ha : slope n (coords e n q) = q.2.1 := by
    simp only [slope,coords]
    field_simp
    ring
  refine Prod.ext ?_ (Prod.ext ha ?_)
  · by_cases h : 1 ∈ range e
    · simp only [trial,coords,ite_eq_left h]
      field_simp
      ring
    · simpa only [trial,ite_eq_right h,ha] using (hq.2.1 h).symm
  · simp [trial,coords,hr.ne']

theorem trial_holds (he : 2 ∈ range e) (hz : z ∈ space e) : trial e n z ∈ holds e (1/2) := by
  refine ⟨fun h ↦ ?_,fun h ↦ ?_,fun h ↦ (h he).elim⟩
  · simp only [trial,slope,hz.1 h]
    ring
  · simp [trial,h]

theorem mix (e : Fin k ↪ Fin 3) (n : ℕ) (x y : E) {a b : ℝ} (hab : a + b = 1) :
    trial e n (a • x + b • y) = a • trial e n x + b • trial e n y := by
  have ha : a = 1-b := by linarith
  subst a
  by_cases h : 1 ∈ range e <;> ext <;> simp [trial,slope,h] <;> ring

def J := MovingShape.info (1/2) (by norm_num)

theorem Jpos : 0 < J :=
  physicalFixedEndpointShapeScore_variance_pos (by norm_num) (by norm_num)

def quad (g z : E) := z.1*g.1 + z.2.1*g.2.1 - (z.1^2+z.2.1^2)/2 +
  (z.2.2*g.2.2-J*z.2.2^2/2)

def peak (e : Fin k ↪ Fin 3) (g : E) : E :=
  (if 0 ∈ range e then g.1 else (g.1+g.2.1)/2,
   if 0 ∈ range e then g.2.1 else (g.1+g.2.1)/2,
   if 1 ∈ range e then g.2.2/J else 0)

theorem peak_cont (e : Fin k ↪ Fin 3) : Continuous (peak e) := by
  unfold peak
  by_cases h : 0 ∈ range e <;> by_cases h' : 1 ∈ range e <;>
    simp only [h,h',↓reduceIte] <;> fun_prop

theorem peak_mem (e : Fin k ↪ Fin 3) (g : E) : peak e g ∈ space e :=
  ⟨fun h ↦ by simp [peak,h],fun h ↦ by simp [peak,h]⟩

theorem peak_gap (g : E) (hz : z ∈ space e) :
    quad g (peak e g) - quad g z =
      ((z.1-(peak e g).1)^2 + (z.2.1-(peak e g).2.1)^2 + J*(z.2.2-(peak e g).2.2)^2)/2 := by
  have hj := Jpos
  by_cases h : 0 ∈ range e <;> by_cases h' : 1 ∈ range e <;>
    simp only [quad,peak,h,h',↓reduceIte] <;>
    try rw [hz.1 h]
  all_goals try rw [hz.2 h']
  all_goals field_simp ; ring

theorem peak_strict (e : Fin k ↪ Fin 3) (g : E) (z : E) (hz : z ∈ space e)
    (hne : z ≠ peak e g) : quad g z < quad g (peak e g) := by
  rw [← sub_pos,peak_gap g hz]
  have hj := Jpos
  by_contra! h
  have hu := mul_nonneg hj.le (sq_nonneg (z.2.2-(peak e g).2.2))
  have hl := sq_nonneg (z.1-(peak e g).1)
  have hr := sq_nonneg (z.2.1-(peak e g).2.1)
  apply hne
  refine Prod.ext (sub_eq_zero.mp (sq_eq_zero_iff.mp (by linarith)))
    (Prod.ext (sub_eq_zero.mp (sq_eq_zero_iff.mp (by linarith))) ?_)
  exact sub_eq_zero.mp (sq_eq_zero_iff.mp ((mul_eq_zero.mp
    (show J*(z.2.2-(peak e g).2.2)^2 = 0 by linarith)).resolve_left hj.ne'))

end Asymptotics.TukeyLambdaRegular.Joint.Critical
