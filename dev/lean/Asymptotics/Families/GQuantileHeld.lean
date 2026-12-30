module

public import Asymptotics.Families.GQuantileNormal
public import Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Normal

/-!
# Normal sections with one additional hold

Apply the affine normal slice argument from `Asymptotics.ExpFamily.Families.Held`
directly to each quantile family's log density. The held-scale section reports
the median and the held-median section reports the standard deviation.

## Deviations

This treats the zero-shape sections only. The limit statements apply to any
measurable sequence maximizing with probability tending to one.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Asymptotics.ExpFamily Asymptotics.ExpFamily.Held
open scoped Matrix

namespace Asymptotics.GQuantileHeld

open UnivariateML.GQuantileNormal

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω]
local notation "V₂" => EuclideanSpace ℝ (Fin 2)
local notation "V₁" => EuclideanSpace ℝ (Fin 1)

private theorem centered_minimal (c v : ℝ) (hv : 0 < v) :
    (Normal.model c).MinimalAt (!₂[0, 1 / (2 * v)]) := by
  change ((Normal.model c).information (Normal.centered v)).PosDef
  rw [Normal.centered_information c v hv]
  exact Normal.natural_posDef hv

private theorem centered_law (c v : ℝ) (hv : 0 < v) :
    (Normal.model c).law !₂[0, 1 / (2 * v)] = gaussianReal c (Real.toNNReal v) := by
  have hp : (!₂[0, 1 / (2 * v)] : V₂) ∈ (Normal.model c).domain := by
    change 0 < 1 / (2 * v)
    positivity
  have he : Normal.toReported c !₂[0, 1 / (2 * v)] = !₂[c, v] := by
    ext i
    fin_cases i
    · change c + 0 / (2 * (1 / (2 * v))) = c
      simp
    · change 1 / (2 * (1 / (2 * v))) = v
      field_simp
  rw [Normal.law_eq c hp, he]
  rfl

/-- Fix the scale, and estimate the median. -/
theorem held_scale (F : Family) (c sd : ℝ) (hs : 0 < sd)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (gaussianReal c (Real.toNNReal (sd ^ 2))))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ logDensity F x (u 0) sd) univ m) :
    Consistent P m.estimate (scalarMap (fun z ↦ c + sd ^ 2 * z) 0) ∧
      Efficient P m.estimate (scalarMap (fun z ↦ c + sd ^ 2 * z) 0)
        (Reparam.targetInformation (Matrix.diagonal (fun _ : Fin 1 ↦ sd ^ 2))
          ((firstSlice (Normal.model c) (1 / (2 * sd ^ 2))).information 0)) := by
  have hl : (firstSlice (Normal.model c) (1 / (2 * sd ^ 2))).law 0 =
      gaussianReal c (Real.toNNReal (sd ^ 2)) := by
    unfold firstSlice
    rw [Model.affineSlice_law, map_zero, add_zero]
    exact centered_law c _ (by positivity)
  revert hmax sample
  rw [← hl]
  intro sample hmax
  let b : V₂ := !₂[0, 1 / (2 * sd ^ 2)]
  let v : V₂ := !₂[1, 0]
  have hp : b + direction v 0 ∈ (Normal.model c).domain := by
    change 0 < (b + direction v 0) 1
    rw [map_zero, add_zero]
    change 0 < 1 / (2 * sd ^ 2)
    positivity
  have hm : (Normal.model c).MinimalAt (b + direction v 0) := by
    rw [map_zero, add_zero]
    exact centered_minimal c (sd ^ 2) (by positivity)
  have hd : HasDerivAt (fun z : ℝ ↦ c + sd ^ 2 * z) (sd ^ 2) ((0 : V₁) 0) := by
    simpa using ((hasDerivAt_id ((0 : V₁) 0)).const_mul (sd ^ 2)).const_add c
  apply (Normal.model c).affineSlice_mle_limit_reparam b (direction v) hp hm _ sample
    (φ := scalarMap (fun z ↦ c + sd ^ 2 * z)) (ψ := scalarMap (fun z ↦ (z-c)/sd ^ 2))
    _ _ _ (scalarMap_measurable (by fun_prop)) (scalarMap_measurable (by fun_prop))
    (scalarJacobian_isUnit (pow_ne_zero 2 hs.ne')) (scalarMap_derivative hd)
    (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 0) he
    norm_num [v] at hz
  · intro u _
    exact mem_univ _
  · intro u _
    change b + direction v (scalarMap (fun z ↦ (z-c)/sd ^ 2) u) ∈ (Normal.model c).domain
    dsimp [b, v]
    rw [firstSlice_chart]
    change 0 < 1 / (2 * sd ^ 2)
    positivity
  · intro u _
    ext i
    fin_cases i
    change c + sd ^ 2 * ((u 0 - c) / sd ^ 2) = u 0
    field_simp
    ring
  · intro x u hu
    rw [add_zero]
    have he : Normal.toReported c (b + direction v u) =
        !₂[c + sd ^ 2 * u 0, sd ^ 2] := by
      dsimp [b, v]
      rw [firstSlice_chart]
      ext i
      fin_cases i
      · change c + u 0 / (2 * (1 / (2 * sd ^ 2))) = c + sd ^ 2 * u 0
        field_simp
      · change 1 / (2 * (1 / (2 * sd ^ 2))) = sd ^ 2
        field_simp
    refine (GQuantileNormal.chart F x !₂[c + sd ^ 2 * u 0, sd] hs).trans ?_
    change Normal.logDensity x !₂[c + sd ^ 2 * u 0, sd ^ 2] =
      (Normal.model c).logDensity x (b + direction v u)
    rw [← he]
    exact (Normal.density_eq c x hu).symm

/-- Fix mean, estimate standard deviation. -/
theorem held_median_natural (F : Family) (c : ℝ) {q : V₁} (hq : 0 < q 0)
    {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (gaussianReal c (Real.toNNReal (1 / (2 * q 0)))))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ logDensity F x c (u 0)) {u | 0 < u 0} m) :
    Consistent P m.estimate (scalarMap normalSd q) ∧
      Efficient P m.estimate (scalarMap normalSd q)
        (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * Real.sqrt (1 / (2 * q 0))) *
            (-((2 * q 0) ^ 2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information q)) := by
  have hl : (secondSlice (Normal.model c) 0).law q =
      gaussianReal c (Real.toNNReal (1 / (2 * q 0))) := by
    unfold secondSlice
    rw [Model.affineSlice_law, secondSlice_chart]
    have he := centered_law c (1 / (2 * q 0)) (by positivity)
    rwa [show (1 : ℝ) / (2 * (1 / (2 * q 0))) = q 0 by field_simp] at he
  revert hmax sample
  rw [← hl]
  intro sample hmax
  let b : V₂ := !₂[0, 0]
  let v : V₂ := !₂[0, 1]
  have hp : b + direction v q ∈ (Normal.model c).domain := by
    dsimp [b, v]
    rw [secondSlice_chart]
    exact hq
  have hm : (Normal.model c).MinimalAt (b + direction v q) := by
    dsimp [b, v]
    rw [secondSlice_chart]
    have h := centered_minimal c (1 / (2 * q 0)) (by positivity)
    have he : (1 : ℝ) / (2 * (1 / (2 * q 0))) = q 0 := by field_simp
    simpa only [he] using h
  have hnon : (1 / (2 * Real.sqrt (1 / (2 * q 0))) *
      (-((2 * q 0) ^ 2)⁻¹ * 2)) ≠ 0 := by
    apply mul_ne_zero
    · positivity
    · apply mul_ne_zero
      · exact neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero 2 (by positivity)))
      · norm_num
  have hm₁ : Measurable normalSd := by unfold normalSd; fun_prop
  have hm₂ : Measurable normalPrecision := by unfold normalPrecision; fun_prop
  apply (Normal.model c).affineSlice_mle_limit_reparam b (direction v) hp hm _ sample
    (φ := scalarMap normalSd) (ψ := scalarMap normalPrecision)
    _ _ _ (scalarMap_measurable hm₁) (scalarMap_measurable hm₂)
    (scalarJacobian_isUnit hnon) (scalarMap_derivative (normalSd_derivative hq))
    (c := fun _ ↦ 0) _ m hmax
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : V₂ ↦ v 1) he
    norm_num [v] at hz
  · intro u hu
    change b + direction v u ∈ (Normal.model c).domain at hu
    dsimp [b, v] at hu
    rw [secondSlice_chart] at hu
    have h : 0 < u 0 := hu
    change 0 < normalSd (u 0)
    unfold normalSd
    positivity
  · intro u hu
    change b + direction v (scalarMap normalPrecision u) ∈ (Normal.model c).domain
    dsimp [b, v]
    rw [secondSlice_chart]
    change 0 < normalPrecision (u 0)
    have h : 0 < u 0 := hu
    unfold normalPrecision
    positivity
  · intro u hu
    ext i
    fin_cases i
    change normalSd (normalPrecision (u 0)) = u 0
    unfold normalSd normalPrecision
    have h : 0 < u 0 := hu
    rw [show 1 / (2 * (1 / (2 * (u 0) ^ 2))) = (u 0) ^ 2 by field_simp,
      Real.sqrt_sq h.le]
  · intro x u hu
    rw [add_zero]
    have h : 0 < u 0 := by
      change b + direction v u ∈ (Normal.model c).domain at hu
      dsimp [b, v] at hu
      rw [secondSlice_chart] at hu
      exact hu
    have he : Normal.toReported c (b + direction v u) = !₂[c, (normalSd (u 0)) ^ 2] := by
      dsimp [b, v]
      rw [secondSlice_chart]
      ext i
      fin_cases i
      · change c + 0 / (2 * u 0) = c
        simp
      · change 1 / (2 * u 0) = (Real.sqrt (1 / (2 * u 0))) ^ 2
        rw [Real.sq_sqrt (by positivity)]
    have hsd : 0 < normalSd (u 0) := by unfold normalSd; positivity
    refine (GQuantileNormal.chart F x !₂[c, normalSd (u 0)] hsd).trans ?_
    change Normal.logDensity x !₂[c, (normalSd (u 0)) ^ 2] =
      (Normal.model c).logDensity x (b + direction v u)
    rw [← he]
    exact (Normal.density_eq c x hu).symm

variable {P : Measure Ω} [IsProbabilityMeasure P]

/-- Held median with the true standard deviation specified directly. -/
theorem held_median (F : Family) (c σ : ℝ) (hs : 0 < σ)
    (sample : IIDSample P (gaussianReal c (Real.toNNReal (σ ^ 2))))
    (m : EstimatorSequence Ω V₁)
    (hmax : MaximizesInProbability sample
      (fun x u ↦ logDensity F x c (u 0)) {u | 0 < u 0} m) :
    Consistent P m.estimate (!₂[σ] : V₁) ∧
      Efficient P m.estimate (!₂[σ] : V₁)
        (Reparam.targetInformation
          (Matrix.diagonal (fun _ : Fin 1 ↦ 1 / (2 * σ) *
            (-((2 * normalPrecision σ) ^ 2)⁻¹ * 2)))
          ((secondSlice (Normal.model c) 0).information !₂[normalPrecision σ])) := by
  let q : V₁ := !₂[normalPrecision σ]
  have hq : 0 < q 0 := by change 0 < 1 / (2 * σ ^ 2); positivity
  have hv : 1 / (2 * q 0) = σ ^ 2 := by
    change 1 / (2 * (1 / (2 * σ ^ 2))) = σ ^ 2
    field_simp
  have he : scalarMap normalSd q = (!₂[σ] : V₁) := by
    ext i
    fin_cases i
    change Real.sqrt (1 / (2 * q 0)) = σ
    rw [hv, Real.sqrt_sq hs.le]
  have hh := held_median_natural (Ω := Ω) (P := P) F c hq
  rw [hv, he, Real.sqrt_sq hs.le] at hh
  exact hh sample m hmax

end
end Asymptotics.GQuantileHeld
end
