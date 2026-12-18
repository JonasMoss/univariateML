module

public import Asymptotics.Families.TukeyAliasForce
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyCriticalLocation
import all Asymptotics.Families.TukeyFractionalResidual
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Differentiating an admissible Tukey endpoint motion

## Deviations

The path fixes shape. It moves one endpoint for free location and
both endpoints symmetrically for held location. Reflection is chosen
per observation and is constant along the path.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {s x a r d t K : ℝ} {held right : Bool}

variable {m u : ℝ}

def direction (held right : Bool) : ℝ :=
  if held then 0 else if right then 1/2 else -(1/2)

def offset (held right : Bool) (m r : ℝ) :=
  r - 1 + (if held then 0 else if right then m else -m)

def clearanceAt (held right : Bool) (m r d : ℝ) :=
  width held * d + offset held right m r

def position (held right : Bool) (m r u : ℝ) :=
  clearanceAt held right m r (distance held right u) / r

theorem position_eq (hm : held = true → m = 0) (hr : 0 < r) :
    position held right m r u = moved m r (2*u-1) ∨
      position held right m r u = 2 - moved m r (2*u-1) := by
  unfold position clearanceAt offset width distance moved
  cases held
  · cases right
    · left; simp; field_simp; ring
    · right; simp; field_simp; ring
  rw [hm rfl]
  rcases le_total (2*u-1) 0 with h|h
  · left; simp [abs_of_nonpos h]; field_simp; ring
  · right; simp [abs_of_nonneg h]; field_simp; ring

theorem position_mem (hm : held = true → m = 0) (hi : |2 * u - 1 - m| < r) :
    position held right m r u ∈ Ioo (0:ℝ) 2 := by
  have hx := moved_mem hi
  rcases position_eq (right := right) (u := u) hm ((abs_nonneg _).trans_lt hi) with he|he
  · rwa [he]
  rw [he]
  exact ⟨by linarith [hx.2], by linarith [hx.1]⟩

theorem position_folded (hr : 0 < r) : position true right m r u ≤ 1 := by
  rw [position, div_le_iff₀ hr]
  simp only [clearanceAt, width, distance, offset, ite_true]
  linarith [abs_nonneg (2*u-1)]

theorem gain_reflect (hm : held = true → m = 0) (hi : |2 * u - 1 - m| < r)
    (hs : s ∈ Ico (1 / 2 : ℝ) 1) (right : Bool) :
    gain (moved m r (2*u-1)/2) s =
      log (density (position held right m r u) (subuniformParam s)) + log 2 := by
  have hx := moved_mem hi
  have hx' : moved m r (2*u-1)/2 ∈ Ioo (0:ℝ) 1 :=
    ⟨by linarith [hx.1], by linarith [hx.2]⟩
  rw [gain_eq hx' ⟨hs.1,hs.2.le⟩, mul_div_cancel₀ _ two_ne_zero]
  rcases position_eq (right := right) (u := u) hm ((abs_nonneg _).trans_lt hi) with he|he
  · rw [he]
  rw [he, subuniform_density_reflect (by linarith [hs.1]) hs.2]

theorem motion_eq (held right : Bool) (m r u t : ℝ) :
    position held right (m+direction held right*t) (r+rate held*t) u =
      (clearanceAt held right m r (distance held right u)+t)/(r+rate held*t) := by
  unfold position clearanceAt offset
  congr 1
  cases held <;> cases right <;> norm_num [rate, size, direction] <;> ring

def pathTerm (held right : Bool) (s m r u t : ℝ) :=
  log (density (position held right (m+direction held right*t) (r+rate held*t) u)
    (subuniformParam s)) + log 2

theorem path_deriv (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hr : 0 < r)
    (hx : position held right m r u ∈ Ioo (0 : ℝ) 2) :
    HasDerivAt (pathTerm held right s m r u)
      (force held s (position held right m r u) / r) 0 := by
  let y := position held right m r u
  let g := fun t ↦ position held right (m+direction held right*t) (r+rate held*t) u
  have hg : HasDerivAt g ((1-rate held*y)/r) 0 := by
    let C := clearanceAt held right m r (distance held right u)
    have he : g = fun t ↦ (C+t)/(r+rate held*t) := funext fun t ↦ motion_eq _ _ _ _ _ _
    rw [he]
    convert ((hasDerivAt_id' (0:ℝ)).const_add C).div
      (((hasDerivAt_id' (0:ℝ)).const_mul (rate held)).const_add r) (by simpa using hr.ne') using 1
    change (1-rate held*(C/r))/r = _
    simp only [mul_zero, add_zero]
    field_simp
  have hp : 0 < s := by linarith [hs.1]
  obtain ⟨hu, he⟩ := subuniform_quantile_inverse hp hx
  have hd := subuniformObsScore_deriv hp hs.2 hu
  rw [he] at hd
  have hz : g 0 = y := by simp [g, y]
  have hf : HasDerivAt (fun x ↦ log (density x (subuniformParam s))) (slope s y) (g 0) := by
    rw [hz]
    exact hd.differentiableAt.hasDerivAt
  convert (hf.comp 0 hg).add_const (log 2) using 1
  · rfl
  change (1-rate held*y)*slope s y/r = slope s y*((1-rate held*y)/r)
  ring

end Asymptotics.TukeyLambdaRegular.Alias
end
end
