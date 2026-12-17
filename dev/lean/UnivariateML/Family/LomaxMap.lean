module

public import UnivariateML.Family.LomaxChart
public import UnivariateML.Family.LomaxScaleSmooth
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Solving the enlarged Lomax system

Use the old targets and two new real coordinates as unknowns. The height
shift and tilt make the map to all residuals locally the identity when the
three scale parameters vanish. This gives a local section jointly in the
parameters and the desired residuals.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open Real Lomax Filter Topology

noncomputable section

variable {n k : ℕ}

/-- Targets of the pre-existing rates, dropping the new leading coordinate. -/
def rest (y : Target (k + 1)) : Target k := fun i ↦ y i.succ

/-- Center the new height by the old logarithmic and arithmetic means. -/
def Chart.height (a : Chart n k) (y : Target (k + 1)) : ℝ :=
  (y 0).1 + avg (fun i ↦ log (a.x (rest y) i)) - log (avg (a.x (rest y)))

def tilt (y : Target (k + 1)) : ℝ := (y 0).2 + 1

/-- Combined system with the new rate first. -/
def Chart.system (a : Chart n k) (z : Params × Target (k + 1)) : Target (k + 1) :=
  Fin.cons (fresh z.1 (a.x (rest z.2)) (a.height z.2) (tilt z.2))
    (fun i ↦ old z.1 (a.x (rest z.2)) (a.height z.2) (a.r (rest z.2) i))

@[simp] theorem rest_zero : rest (0 : Target (k + 1)) = 0 := rfl

@[simp] theorem tilt_zero : tilt (0 : Target (k + 1)) = 1 := by simp [tilt]

private theorem eval_smooth (i : Fin k) :
    ContDiffAt ℝ 1 (fun y : Target k ↦ y i) 0 :=
  contDiffAt_pi.mp (contDiffAt_id (x := (0 : Target k))) i

theorem rest_smooth : ContDiffAt ℝ 1 (@rest k) 0 :=
  contDiffAt_pi.mpr fun i ↦ eval_smooth i.succ

theorem tilt_smooth : ContDiffAt ℝ 1 (@tilt k) 0 :=
  (eval_smooth 0).snd.add contDiffAt_const

theorem Chart.height_smooth (a : Chart n k) : ContDiffAt ℝ 1 a.height 0 := by
  have hx : ContDiffAt ℝ 1 (fun y : Target (k + 1) ↦ a.x (rest y)) 0 :=
    a.xs.comp 0 rest_smooth
  have hm : ContDiffAt ℝ 1 (fun y : Target (k + 1) ↦ avg (a.x (rest y))) 0 := by
    unfold avg
    apply ContDiffAt.div_const
    exact ContDiffAt.sum fun i _ ↦ contDiffAt_pi.mp hx i
  have hg : ContDiffAt ℝ 1 (fun y : Target (k + 1) ↦ avg (fun i ↦ log (a.x (rest y) i))) 0 := by
    unfold avg
    apply ContDiffAt.div_const
    exact ContDiffAt.sum fun i _ ↦ (contDiffAt_pi.mp hx i).log (a.pos i).ne'
  exact ((eval_smooth 0).fst.add hg).sub (hm.log (Lomax.avg_pos a.hn a.pos).ne')

private theorem Chart.system_smooth (a : Chart n k) : ContDiffAt ℝ 1 a.system (0, 0) := by
  have hp : ContDiffAt ℝ 1 (@Prod.fst Params (Target (k + 1))) (0, 0) := contDiffAt_fst
  have hs : ContDiffAt ℝ 1 (@Prod.snd Params (Target (k + 1))) (0, 0) := contDiffAt_snd
  have hrest : ContDiffAt ℝ 1 (fun z : Params × Target (k + 1) ↦ rest z.2) (0, 0) :=
    ContDiffAt.comp (0, 0) (g := @rest k) (f := Prod.snd) rest_smooth hs
  have hx : ContDiffAt ℝ 1 (fun z : Params × Target (k + 1) ↦ a.x (rest z.2)) (0, 0) :=
    a.xs.comp (f := fun z : Params × Target (k + 1) ↦ rest z.2) _ hrest
  have hr : ContDiffAt ℝ 1 (fun z : Params × Target (k + 1) ↦ a.r (rest z.2)) (0, 0) :=
    a.rs.comp (f := fun z : Params × Target (k + 1) ↦ rest z.2) _ hrest
  have hh := a.height_smooth.comp (f := Prod.snd) _ hs
  have ht := ContDiffAt.comp (0, 0) (g := @tilt k) (f := Prod.snd) tilt_smooth hs
  apply contDiffAt_pi.mpr
  intro i
  cases i using Fin.cases with
  | zero =>
    simp only [system, Fin.cons_zero]
    exact fresh_smooth a.hn hp hx hh ht rfl a.pos
      (by simp)
  | succ i =>
    simp only [system, Fin.cons_succ]
    exact old_smooth a.hn hp hx hh (contDiffAt_pi.mp hr i) rfl a.pos (a.rpos i)

private theorem Chart.system_zero (a : Chart n k) :
    ∀ᶠ y in 𝓝 (0 : Target (k + 1)), a.system (0, y) = y := by
  have ht : Tendsto (@rest k) (𝓝 0) (𝓝 0) := rest_smooth.continuousAt
  filter_upwards [ht.eventually a.valid] with y hy
  funext i
  cases i using Fin.cases with
  | zero =>
    simp [system, fresh, height, tilt, mean, D, G, Y, c, w]
  | succ i =>
    simp only [system, Fin.cons_succ, old_zero]
    exact hy.2.2 i

/-- Prescribe all heights and scores simultaneously for nearby parameters. -/
theorem Chart.solve (a : Chart n k) :
    ∃ g : Params × Target (k + 1) → Target (k + 1), g (0, 0) = 0 ∧
      ContDiffAt ℝ 1 g (0, 0) ∧
      ∀ᶠ z in 𝓝 (0 : Params × Target (k + 1)), a.system (z.1, g z) = z.2 :=
  LocalSection.solve a.system a.system_smooth a.system_zero

end

end UnivariateML.LomaxScale
