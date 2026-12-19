module

public import Asymptotics.ExpFamily.Families.Held
import all Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Families.Held

import Mathlib.Tactic.FinCases
import Mathlib.Tactic.NormNum

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Matrix RealInnerProductSpace

namespace Asymptotics.Beta.HeldTransfer

open Asymptotics.ExpFamily.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "B" => Asymptotics.ExpFamily.Beta.model
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem first_law (c : ℝ) {q : U} (hc : 0 < c) (hq : 0 < q 0) :
    (firstSlice B c).law q = betaMeasure (q 0) c := by
  rw [firstSlice, Asymptotics.ExpFamily.Beta.model.affineSlice_law, firstSlice_chart,
    ExpFamily.Beta.law_eq (show 0 < (WithLp.toLp 2 ![q 0,c] : V) 0 ∧
      0 < (WithLp.toLp 2 ![q 0,c] : V) 1 from ⟨hq,hc⟩)]
  rfl

theorem second_law (c : ℝ) {q : U} (hc : 0 < c) (hq : 0 < q 0) :
    (secondSlice B c).law q = betaMeasure c (q 0) := by
  rw [secondSlice, Asymptotics.ExpFamily.Beta.model.affineSlice_law, secondSlice_chart,
    ExpFamily.Beta.law_eq (show 0 < (WithLp.toLp 2 ![c,q 0] : V) 0 ∧
      0 < (WithLp.toLp 2 ![c,q 0] : V) 1 from ⟨hc,hq⟩)]
  rfl

theorem first_information (c : ℝ) {q : U} (hc : 0 < c) (hq : 0 < q 0) :
    (firstSlice B c).information q =
      (Beta.information (WithLp.toLp 2 ![q 0,c])).submatrix
        (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0) := by
  have hp : (WithLp.toLp 2 ![0,c] : V) + direction (WithLp.toLp 2 ![1,0]) q ∈ Asymptotics.ExpFamily.Beta.model.domain := by
    rw [firstSlice_chart]
    exact ⟨hq,hc⟩
  have h := Asymptotics.ExpFamily.Beta.model.affineSlice_information (WithLp.toLp 2 ![0,c]) (direction (WithLp.toLp 2 ![1,0]))
    hp (WithLp.toLp 2 ![1] : U)
  rw [firstSlice_chart, ExpFamily.Beta.information_eq (show
    0 < (WithLp.toLp 2 ![q 0,c] : V) 0 ∧ 0 < (WithLp.toLp 2 ![q 0,c] : V) 1 from ⟨hq,hc⟩)] at h
  have hdir : direction (WithLp.toLp 2 ![1,0] : V) (WithLp.toLp 2 ![1] : U) =
      WithLp.toLp 2 ![1,0] := by
    ext i
    fin_cases i <;> simp [direction]
  rw [hdir] at h
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM] at h
  rw [real_inner_comm _ (op (Beta.information _) _), Matrix.inner_toEuclideanCLM] at h
  ext i j
  fin_cases i
  fin_cases j
  simpa [firstSlice, Matrix.mulVec, dotProduct, Fin.sum_univ_two] using h

theorem second_information (c : ℝ) {q : U} (hc : 0 < c) (hq : 0 < q 0) :
    (secondSlice B c).information q =
      (Beta.information (WithLp.toLp 2 ![c,q 0])).submatrix
        (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1) := by
  have hp : (WithLp.toLp 2 ![c,0] : V) + direction (WithLp.toLp 2 ![0,1]) q ∈ Asymptotics.ExpFamily.Beta.model.domain := by
    rw [secondSlice_chart]
    exact ⟨hc,hq⟩
  have h := Asymptotics.ExpFamily.Beta.model.affineSlice_information (WithLp.toLp 2 ![c,0]) (direction (WithLp.toLp 2 ![0,1]))
    hp (WithLp.toLp 2 ![1] : U)
  rw [secondSlice_chart, ExpFamily.Beta.information_eq (show
    0 < (WithLp.toLp 2 ![c,q 0] : V) 0 ∧ 0 < (WithLp.toLp 2 ![c,q 0] : V) 1 from ⟨hc,hq⟩)] at h
  have hdir : direction (WithLp.toLp 2 ![0,1] : V) (WithLp.toLp 2 ![1] : U) =
      WithLp.toLp 2 ![0,1] := by
    ext i
    fin_cases i <;> simp [direction]
  rw [hdir] at h
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM] at h
  rw [real_inner_comm _ (op (Beta.information _) _), Matrix.inner_toEuclideanCLM] at h
  ext i j
  fin_cases i
  fin_cases j
  simpa [secondSlice, Matrix.mulVec, dotProduct, Fin.sum_univ_two] using h

end Asymptotics.Beta.HeldTransfer

end
