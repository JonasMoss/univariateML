module

public import Asymptotics.Families.GenBetaSinh
public import Asymptotics.Families.GenBetaGammaScore

set_option linter.style.header false

/-! # Centered likelihood changes in squared power

Work in displacements of adjusted rate, upper shape and squared power.
The likelihood ratio is the normalized exponential of this change.
Subtracting its mean leaves the normalized density unchanged.

## Deviations

The upper shape and rate are positive. The last coordinate is squared power.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

def space : Set V := {h | 0 ≤ h 2}

def rem (q y : ℝ) (h : V) : ℝ :=
  (q + h 1 - 1) * correction (√(h 2) * |y|) - (q - 1) / 24 * y ^ 2 * h 2

def changeRaw (q y : ℝ) (h : V) : ℝ :=
  -y * h 0 + log y * h 1 + (q + h 1 - 1) * correction (√(h 2) * |y|)

def centered (q r y : ℝ) (h : V) : ℝ :=
  changeRaw q y h - ∫ x, changeRaw q x h ∂gammaMeasure q r

def partition (q r : ℝ) (h : V) : ℝ :=
  log (∫ x, exp (centered q r x h) ∂gammaMeasure q r)

def ell (q r y : ℝ) (h : V) : ℝ := centered q r y h - partition q r h

theorem coord (h : V) (j : Fin 3) : |h j| ≤ ‖h‖ := by
  simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h j

theorem change_split (q y : ℝ) (h : V) :
    changeRaw q y h = ⟪raw q y, h⟫ + rem q y h := by
  rw [GenBetaGammaScore.inner_raw, changeRaw, rem]
  ring

theorem centered_zero (q r y : ℝ) : centered q r y 0 = 0 := by
  simp [centered, changeRaw, correction]

theorem ell_zero (hq : 0 < q) (hr : 0 < r) (y : ℝ) : ell q r y 0 = 0 := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  simp [ell, partition, centered_zero]

theorem correction_meas : Measurable correction := by
  unfold correction
  exact Measurable.ite (measurableSet_singleton _) measurable_const (by fun_prop)

theorem change_meas (q : ℝ) : Measurable (fun p : ℝ × V ↦ changeRaw q p.1 p.2) := by
  unfold changeRaw
  have := correction_meas
  fun_prop

theorem rem_meas (q : ℝ) (h : V) : Measurable (fun y ↦ rem q y h) := by
  unfold rem
  have := correction_meas
  fun_prop

end
end Asymptotics.GenBetaGamma
end
