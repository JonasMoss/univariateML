module

public import Asymptotics.Families.FKMLMultiScore
public import Asymptotics.Families.FKMLMultiChart
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Score of the mixed endpoint chart

## Deviations
Issue #114. This is the directional derivative at the truth for a
fixed interior probability and unchanged fractional endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {p t : ℝ}

theorem multi_step_deriv (k : Bool) (ht : 0 < t) (v : V) (hk : k = true → t * v 0 = v 1) :
    HasDerivAt (fun z : ℝ ↦ multiStep k t 0 ((z • v) 0) ((z • v) 1) ((z • v) 2))
      (multiAxis t v) 0 := by
  have H (i : Fin 3) : HasDerivAt (fun z : ℝ ↦ z * v i) (v i) 0 :=
    ((hasDerivAt_id' _).mul_const _).congr_deriv (by simp)
  have ha : HasDerivAt
      (fun z : ℝ ↦ if k then 0 else exp (z * v 0) / (t + z * v 1) - 1 / t)
      (v 0 / t - v 1 / t ^ 2) 0 := by
    cases k
    · apply (((H 0).exp.div ((H 1).const_add t) (by simpa using ht.ne')).sub_const (1/t)).congr_deriv
      simp
      field_simp
    simp only [↓reduceIte]
    apply (hasDerivAt_const (0 : ℝ) (0 : ℝ)).congr_deriv
    rw [← hk rfl]
    field_simp
    ring
  have hb : HasDerivAt
      (fun z : ℝ ↦ if k then log ((t + z * v 1) / t) else z * v 0) (v 0) 0 := by
    cases k
    · exact H 0
    simp only [↓reduceIte]
    apply ((((H 1).const_add t).div_const t).log (by simp [ht.ne'])).congr_deriv
    simp [← hk rfl, ht.ne']
  let e : Fin 4 → ScoreSpace := fun i ↦ EuclideanSpace.single i 1
  apply ((((ha.smul_const (e 0)).add (hb.smul_const (e 1))).add
    ((H 1).smul_const (e 2))).add ((H 2).smul_const (e 3))).congr_of_eventuallyEq
  filter_upwards with z
  ext i
  cases k <;> fin_cases i <;> simp [multiStep, e]

theorem multi_log_deriv (k : Bool) (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (v : V) (hk : k = true → q.2.1 * v 0 = v 1) :
    HasDerivAt (fun z : ℝ ↦ logAt q p
      (multiStep k q.2.1 0 ((z • v) 0) ((z • v) 1) ((z • v) 2)))
      ⟪score q.2.1 q.2.2 p, v⟫ 0 := by
  have hz : multiStep k q.2.1 0 (((0 : ℝ) • v) 0) (((0 : ℝ) • v) 1) (((0 : ℝ) • v) 2) = 0 := by
    ext i
    fin_cases i <;> simp [multiStep, ht.ne']
  rw [← multi_inner, ← logAt_fderiv hs hp]
  exact (logAt_analytic hs hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 (multi_step_deriv k ht v hk) hz.symm

end Asymptotics.FKMLMixed
