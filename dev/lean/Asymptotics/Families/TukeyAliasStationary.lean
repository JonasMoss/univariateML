module

public import Asymptotics.Families.TukeyAliasMotion
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyLambdaBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact endpoint score equations at inward Tukey maxima

## Deviations

These equations use only interior observations at a global fit.
The path stays in the fitting slice and holds shape fixed.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {s x a r d t K : ℝ} {held right : Bool}

variable {k : ℕ} {e : Fin k ↪ Fin 3} {μ b m : ℝ} {X U : ℕ → ℝ}

open Classical in
def tied (e : Fin k ↪ Fin 3) : Bool := decide (0 ∉ range e)

theorem tied_iff : tied e = true ↔ 0 ∉ range e := by simp [tied]

def axisLog (held right : Bool) (s m r : ℝ) (U : ℕ → ℝ) (n : ℕ) (t : ℝ) :=
  (∑ i : Fin n, pathTerm held right s m r (U i) t) - cost n 1 (r+rate held*t)

theorem axis_value (hb : 0 < b) (hU : ∀ i, 2 * U i - 1 = (X i - μ) / b)
    (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hm : held = true → m = 0)
    (hr : 0 < r + rate held * t)
    (hi : ∀ i : Fin n, |2 * U i - 1 - (m + direction held right * t)| < r + rate held * t) :
    value X n (candidate μ b (m+direction held right*t) (r+rate held*t) s) =
      ((base n b 1 + axisLog held right s m r U n t : ℝ) : EReal) := by
  rw [candidate_value hb one_pos hr ⟨hs.1,hs.2.le⟩ hU
    (fun i h ↦ hi ⟨i,h⟩), axisLog, part, ← Fin.sum_univ_eq_sum_range]
  have hm' : held = true → m+direction held right*t = 0 := by
    intro h
    simp [hm h, h, direction]
  congr 3
  exact Finset.sum_congr rfl fun i _ ↦ gain_reflect hm' (hi i) hs right

theorem axis_local (he : 1 ∈ range e) (he' : 2 ∈ range e)
    (hb : 0 < b) (hU : ∀ i, 2 * U i - 1 = (X i - μ) / b)
    (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hm : tied e = true → m = 0)
    (hr : 0 < r) (hi : ∀ i : Fin n, |2 * U i - 1 - m| < r)
    (hw : wins e μ b X n (candidate μ b m r s)) (right : Bool) :
    IsLocalMax (axisLog (tied e) right s m r U n) 0 := by
  let k := rate (tied e)
  let v := direction (tied e) right
  have hg : ∀ᶠ t : ℝ in 𝓝 0, ∀ i : Fin n, |2*U i-1-(m+v*t)| < r+k*t := by
    apply eventually_all.mpr
    intro i
    exact (isOpen_lt (f := fun t : ℝ ↦ |2*U i-1-(m+v*t)|) (g := fun t ↦ r+k*t)
      (by fun_prop) (by fun_prop)).mem_nhds (by simpa using hi i)
  have hp : ∀ᶠ t : ℝ in 𝓝 0, 0 < r+k*t :=
    (isOpen_lt continuous_const (show Continuous fun t : ℝ ↦ r+k*t by fun_prop)).mem_nhds
      (by simpa using hr)
  have hz := axis_value (right := right) (t := 0) hb hU hs hm (by simpa using hr)
    (n := n) (fun i ↦ by simpa using hi i)
  simp only [mul_zero, add_zero] at hz
  filter_upwards [hg, hp] with t ht h
  have hc : 0 ∉ range e → m+v*t = 0 := by
    intro h'
    have hu := tied_iff.mpr h'
    simp [hm hu, v, hu, direction]
  have hl : value X n (candidate μ b (m+v*t) (r+k*t) s) ≤ value X n (candidate μ b m r s) :=
    hw.2 (candidate_mem hb h ⟨hs.1,hs.2.le⟩ he he' hc)
  rw [axis_value hb hU hs hm h ht, hz, EReal.coe_le_coe_iff, add_le_add_iff_left] at hl
  exact hl

theorem axis_equation (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hr : 0 < r)
    (hx : ∀ i : Fin n, position held right m r (U i) ∈ Ioo (0 : ℝ) 2)
    (h : IsLocalMax (axisLog held right s m r U n) 0) :
    (∑ i : Fin n, force held s (position held right m r (U i))) = n * rate held := by
  have hd := HasDerivAt.fun_sum (u := Finset.univ)
    (A := fun i : Fin n ↦ pathTerm held right s m r (U i))
    (fun i _ ↦ path_deriv hs hr (hx i))
  have hc : HasDerivAt (fun t ↦ cost n 1 (r+rate held*t)) (n*(rate held/r)) 0 := by
    simp only [cost, div_one]
    simpa using ((((hasDerivAt_id' (0:ℝ)).const_mul (rate held)).const_add r).log
      (by simpa using hr.ne')).const_mul (n:ℝ)
  have he := h.hasDerivAt_eq_zero (hd.sub hc)
  rw [← Finset.sum_div, ← mul_div_assoc, ← sub_div, div_eq_zero_iff] at he
  exact sub_eq_zero.mp (he.resolve_right hr.ne')

end Asymptotics.TukeyLambdaRegular.Alias
end
end
