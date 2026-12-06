module

public import Asymptotics.Families.NIGBoundaryConfinement
public import Asymptotics.Face.StudentT

set_option linter.style.header false

@[expose] public section

open Real Set MeasureTheory ProbabilityTheory
open scoped ENNReal
open Asymptotics.NIGDistinctEscape Asymptotics.NIGBoundaryConfinement
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGContinuationNormalConfine

noncomputable def d : ℝ → ℝ := gaussianPDFReal 0 1
noncomputable def ν : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (d x))

theorem law_eq : ν = gaussianReal 0 1 := by
  rw [gaussianReal_of_var_ne_zero 0 (by norm_num)]
  rfl

theorem d_pos (x : ℝ) : 0<d x := gaussianPDFReal_pos _ _ _ (by norm_num)

theorem d_continuous : Continuous d := by
  unfold d gaussianPDFReal
  fun_prop

theorem d_mass : (∫⁻ x, ENNReal.ofReal (d x))=1 :=
  lintegral_gaussianPDFReal_eq_one _ (by norm_num)

theorem d_bound (x : ℝ) : d x≤1/sqrt (2*π) := by
  unfold d gaussianPDFReal
  norm_num
  apply mul_le_of_le_one_right (by positivity)
  apply exp_le_one_iff.mpr
  exact div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg x)) (by norm_num)

theorem d_log (x : ℝ) : log (d x) = -log (2*π)/2-x^2/2 := by
  unfold d gaussianPDFReal
  norm_num
  rw [log_mul (by positivity) (exp_pos _).ne',log_exp,log_mul (by positivity) (by positivity),log_inv,log_inv,log_sqrt pi_pos.le,
    log_sqrt (by norm_num : 0≤(2:ℝ)),log_mul (by norm_num) pi_ne_zero]
  ring

theorem d_log_integrable : Integrable (fun x ↦ log (d x)) ν := by
  rw [law_eq]
  simp_rw [d_log]
  exact (integrable_const _).sub ((Asymptotics.Face.StudentT.gaussian_power_integrable 2).div_const 2)

/-- Uniform exclusion under the actual standardized normal truth in the
rational-density compactification. This does not assume finite NIG truth. -/
theorem normal_boundary_exclusion {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (sample : IIDSample P ν)
    {A : Set TraceSpace} (hA : IsCompact A)
    (hsep : ∀ z∈A, ∃ r : ℚ, z.2 r ≠ (d r : EReal)) :
    ∃ δ>0, Excludes P (meanGap sample (boundaryLog d) none)
      {q : Option Param | ∃ p∈feasible, q=some p ∧ traceEmbed p∈A} δ :=
  compact_boundary_exclusion d_continuous d_pos d_mass d_bound d_log_integrable sample hA hsep

#print axioms normal_boundary_exclusion
end Asymptotics.NIGContinuationNormalConfine
end
