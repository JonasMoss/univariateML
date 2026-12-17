module

public import Asymptotics.Families.ParetoIVDecision
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false

/-! # Physical Pareto IV coordinates at a sharp truth

The estimate has coordinates (tail rate, log relative scale, width).
The relative scale is the exponential of the log relative scale. The
two ordinary shapes are the product of rate and width, and the reciprocal
of width. The sharp decision and the width gap allow us to recover
the latter continuously after rescaling.

## Deviations

The data are log excesses relative to the true scale. Both ordinary
shapes are recorded as zero on the sharp branch. These zeros are
placeholders for the separate sharp model.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.ParetoIVPhysical
open Disc2BurrGlobalRate (fitEvent)
open Disc2BurrGlobalLimit (globalRel global_unique_ae)
open Disc2BurrCompactJoint (jointLaw)
open Disc2BurrWindowLimit (rate_consistent)

abbrev Report := (((ℝ × ℝ) × ℝ) × ℝ) × ℝ × ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a : ℝ}

/-- Append the relative scale error multiplied by n times the true
tail rate, the first shape multiplied by n and the second divided by n. -/
noncomputable def output (a : ℝ) (e : EstimatorSequence Ω Burr.Chart) (n : ℕ) (ω : Ω) : Report :=
  let p := e.estimate n ω
  (ParetoIVDecision.output a e n ω, n * a * (exp p.2.1 - 1), n * p.1 * p.2.2,
    ((n : ℝ) * p.2.2)⁻¹)

noncomputable def result (a : ℝ) (z : (ℕ → ℝ) × ℝ) : Report :=
  let p := globalRel z.1
  (ParetoIVDecision.result a z, p.1 + z.1 0, p.2, a / p.2)

private abbrev Input := (((((ℝ × ℝ) × ℝ) × ℝ) × ℝ) × ℝ)

private noncomputable def transfer (a : ℝ) (v : Input) : Report :=
  let t := v.1.1.1.1.1
  let x := v.1.1.1.1.2
  (v.1.1, x * dslope exp 0 (x * v.2), v.1.2 / a * t,
    (1 - v.1.1.2) * a / max (1 / 2) t)

private theorem transfer_cont (a : ℝ) : Continuous (transfer a) := by
  have h : Continuous (dslope exp 0) :=
    continuousOn_univ.mp ((continuousOn_dslope univ_mem).mpr
      ⟨continuous_exp.continuousOn, differentiableAt_exp⟩)
  unfold transfer
  dsimp only
  fun_prop (disch := intros; positivity)

private theorem transfer_sample (ha : 0 < a) (e : EstimatorSequence Ω Burr.Chart)
    {n : ℕ} (hn : 0 < n) (ω : Ω)
    (hg : (e.estimate n ω).2.2 = 0 ∨ 1 / 2 < (n : ℝ) * a * (e.estimate n ω).2.2) :
    transfer a ((ParetoIVDecision.output a e n ω, (e.estimate n ω).1), (n * a)⁻¹) =
      output a e n ω := by
  let p := e.estimate n ω
  have he : n * a * p.2.1 * dslope exp 0 (n * a * p.2.1 * (n * a)⁻¹) =
      n * a * (exp p.2.1 - 1) := by
    have hs := sub_smul_dslope exp 0 p.2.1
    rw [sub_zero, smul_eq_mul, exp_zero] at hs
    rw [show n * a * p.2.1 * (n * a)⁻¹ = p.2.1 by field_simp, mul_assoc, hs]
  refine Prod.ext rfl (Prod.ext he (Prod.ext ?_ ?_))
  · change p.1 / a * (n * a * p.2.2) = n * p.1 * p.2.2
    field_simp
  · change (1 - (if p.2.2 = 0 then (1 : ℝ) else 0)) * a / max (1 / 2) (n * a * p.2.2) =
      ((n : ℝ) * p.2.2)⁻¹
    change p.2.2 = 0 ∨ 1 / 2 < (n : ℝ) * a * p.2.2 at hg
    rcases hg with h | h
    · simp [h]
    have hw : p.2.2 ≠ 0 := by
      intro hz
      rw [hz, mul_zero] at h
      norm_num at h
    rw [ite_eq_right hw, max_eq_right h.le, sub_zero]
    field_simp

private theorem transfer_result (ha : 0 < a) (z : (ℕ → ℝ) × ℝ)
    (hz : globalRel z.1 ∈ Disc2BurrGlobalLimit.fullDomain) :
    transfer a ((ParetoIVDecision.result a z, a), 0) = result a z := by
  simp only [transfer, result, ParetoIVDecision.result, mul_zero, dslope_same, Real.deriv_exp,
    exp_zero, mul_one, div_self ha.ne', one_mul]
  rcases hz with hz | hz
  · have he : globalRel z.1 = 0 := hz
    simp [he]
  have hw : (1 : ℝ) / 2 ≤ (globalRel z.1).2 := hz.2
  have hn : globalRel z.1 ≠ 0 := by
    intro he
    rw [he] at hw
    norm_num at hw
  rw [max_eq_right hw, ite_eq_right hn, sub_zero, one_mul]

variable [IsProbabilityMeasure P]

theorem joint (ha : 0 < a) (s : IIDSample P (expMeasure a)) (e : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬ fitEvent s e n ω}) atTop (𝓝 0)) :
    TendstoInDistribution (output a e) atTop (result a) (fun _ ↦ P) jointLaw := by
  have h := ParetoIVDecision.joint ha s e hf
  have hr := h.prodMk_of_tendstoInMeasure_const _ _ _ (rate_consistent ha s e hf)
    (fun n ↦ (e.measurable_estimate n).fst.aemeasurable)
  have ht : TendstoInMeasure P (fun (n : ℕ) _ ↦ ((n : ℝ) * a)⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ (tendsto_natCast_atTop_atTop.atTop_mul_const ha).inv_tendsto_atTop)
  have hh := hr.continuous_comp_prodMk_of_tendstoInMeasure_const
    (transfer_cont a) ht (fun _ ↦ aemeasurable_const)
  have he : ∀ᵐ z ∂jointLaw, transfer a ((ParetoIVDecision.result a z, a), 0) = result a z := by
    filter_upwards [measurePreserving_fst.quasiMeasurePreserving.ae
      (global_unique_ae ha s e hf)] with z hz
    exact transfer_result ha z hz.1
  apply limit_of_sub_tendstoInMeasure (hh.congr (fun _ ↦ EventuallyEq.rfl) he)
  · intro n
    refine (h.forall_aemeasurable n).prodMk ?_
    have hm := e.measurable_estimate n
    fun_prop
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨G,hG,hgap⟩ := ParetoIVDecision.gap ha s
  have hF := GenGammaFreePowerConfine.failure_inter (G := G) (H := fun n ↦
    {ω | fitEvent s e n ω}) hG hf
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hF
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  apply measure_mono
  intro ω hω hg
  have heq := transfer_sample ha e hn ω (hgap n ω hn hg.1 _ hg.2.1 hg.2.2)
  simp only [mem_ofPred_eq, heq, sub_self, norm_zero, not_le.mpr hε] at hω

end Asymptotics.ParetoIVPhysical
end
