module

public import Asymptotics.Local.OneBound
public import Asymptotics.Reparam.Delta

set_option linter.style.header false

/-!
# Reporting an estimate and an exact boundary decision

A differentiable reporting map transports the projected limit. Agreement
of the boundary events on sets with probability tending to one transports
the decision even if the derivative alone loses that information.

## Deviations

Pointwise at a fixed truth. The high probability agreement is a hypothesis
on both the reported estimate and the exact boundary event.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics

variable {Ω F : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  [SecondCountableTopology F] {d : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Joint law of a reported fit and an exact selection event. -/
def ReportedBoundLimit (P : Measure Ω) [IsProbabilityMeasure P]
    (estimate : ℕ → Ω → F) (t : F) (depth : F → ℝ) (D : E →L[ℝ] F) (v : E)
    (J : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  let π := Face.project v (op J⁻¹ v)
  Consistent P estimate t ∧
    TendstoInDistribution
      (fun n ω ↦ (rootNError estimate t n ω, if depth (estimate n ω) = 0 then (1 : ℝ) else 0))
      atTop (fun z ↦ (D (π z), if ⟪v, z⟫ ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P)
      (multivariateGaussian 0 J⁻¹) ∧
    Tendsto (fun n ↦ P {ω | depth (estimate n ω) = 0}) atTop (𝓝 (1 / 2))

theorem OneBoundLimit.report {m : EstimatorSequence Ω E} {x v : E}
    {J : Matrix (Fin d) (Fin d) ℝ} (h : OneBoundLimit P m.estimate x v J)
    (r : EstimatorSequence Ω F) {φ : E → F} {D : E →L[ℝ] F}
    (hd : HasFDerivAt φ D x) (depth : F → ℝ) (hm : Measurable depth)
    {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (he : ∀ n ω, ω ∈ G n → r.estimate n ω = φ (m.estimate n ω) ∧
      (depth (r.estimate n ω) = 0 ↔ ⟪v, m.estimate n ω - x⟫ = 0)) :
    ReportedBoundLimit P r.estimate (φ x) depth D v J := by
  have hr := Reparam.delta_remainder (m := m) hd h.2.1
  let f (u : E × ℝ) := (D u.1, u.2)
  have hf : Continuous f := D.continuous.comp continuous_fst |>.prodMk continuous_snd
  let Z (n : ℕ) (ω : Ω) :=
    (rootNError r.estimate (φ x) n ω, if depth (r.estimate n ω) = 0 then (1 : ℝ) else 0)
  have hZ : ∀ n, AEMeasurable (Z n) P := by
    intro n
    exact ((((r.measurable_estimate n).sub_const (φ x)).const_smul
      (Real.sqrt (n : ℝ))).prodMk (Measurable.ite
        (measurableSet_eq_fun (hm.comp (r.measurable_estimate n)) measurable_const)
        measurable_const measurable_const)).aemeasurable
  let π := Face.project v (op J⁻¹ v)
  have hlim : TendstoInDistribution Z atTop
      (fun z ↦ (D (π z), if ⟪v, z⟫ ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P)
      (multivariateGaussian 0 J⁻¹) := by
    apply limit_of_sub_tendstoInMeasure (h.2.2.1.continuous_comp hf) hZ
    rw [tendstoInMeasure_iff_norm] at hr ⊢
    intro ε hε
    have hl := (hr ε hε).add hG
    rw [zero_add] at hl
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hω
    by_cases hw : ω ∈ G n
    · left
      obtain ⟨heq, hi⟩ := he n ω hw
      have hs : Real.sqrt (n : ℝ) ≠ 0 := by positivity
      have hi' : depth (r.estimate n ω) = 0 ↔ ⟪v, rootNError m.estimate x n ω⟫ = 0 := by
        simp only [rootNError, real_inner_smul_right, mul_eq_zero, hs, false_or, hi]
      simp only [mem_ofPred_eq, Z, f, Function.comp_apply, Prod.mk_sub_mk, sub_zero,
        hi', sub_self, Prod.norm_def, norm_zero, max_eq_left (norm_nonneg _)] at hω
      simpa only [mem_ofPred_eq, rootNError, heq, sub_zero] using hω
    · exact Or.inr hw
  refine ⟨consistent_of_rootN_limit (hlim.continuous_comp continuous_fst), hlim, ?_⟩
  let A (n : ℕ) := {ω | ⟪v, m.estimate n ω - x⟫ = 0}
  let B (n : ℕ) := {ω | depth (r.estimate n ω) = 0}
  have hlo (n : ℕ) : P (A n) - P (G n)ᶜ ≤ P (B n) := by
    apply tsub_le_iff_right.mpr
    refine (measure_mono (t := B n ∪ (G n)ᶜ) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn hg ↦ hn ((he n ω hg).2.mpr hw)
  have hhi (n : ℕ) : P (B n) ≤ P (A n) + P (G n)ᶜ := by
    refine (measure_mono (t := A n ∪ (G n)ᶜ) ?_).trans (measure_union_le _ _)
    exact fun ω hw ↦ or_iff_not_imp_left.mpr fun hn hg ↦ hn ((he n ω hg).2.mp hw)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa using ENNReal.Tendsto.sub h.2.2.2 hG (Or.inr (by simp)))
    (by simpa using h.2.2.2.add hG)
    (Eventually.of_forall hlo) (Eventually.of_forall hhi)

end Asymptotics

end
