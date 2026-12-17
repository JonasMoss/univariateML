module

public import Asymptotics.Families.SkewTHalfApprox
public import Asymptotics.Families.SkewTHalfGlobal

set_option linter.style.header false

/-! # Joint skew-t half-law for the fitted nuisance coordinates

The edge report contains the minimum, fitted join, transition width,
gain over the optimized hard fit and exact hard-slant decision. The
root-n log-scale and inverse-degree displacements converge jointly with
that report and the score. Their limit is a projection of the same
Gaussian score, independent of the limiting edge report.

## Deviations

The inverse degrees of freedom range over [0, 1]. At either endpoint
the projected displacement law alone does not give the probability of
selecting that exact inverse degree of freedom. The hard decision in
the report concerns the slant.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfProjected
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open SkewTHalfAgreement (Report)
open SkewTHalfApprox (scaled approx)
open SkewTHalfAttainment (globalFit)
open SkewTHalfCone (proj continuous_proj)
open SkewTHalfHard (hardFit exists_hard)
open SkewTHalfLaw (Vec limitLaw)
open SkewTHalfReported
open SkewTHalfUnique (winner)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def output (s : IIDSample P (Q b t)) (m r : EstimatorSequence Ω V)
    (n : ℕ) (ω : Ω) : (Report × Vec) × ℝ × ℝ :=
  (SkewTHalfGlobal.output s m r n ω, scaled b t n (m.estimate n ω))

noncomputable def result (ht : t ∈ Icc (0 : ℝ) 1) (z : (ℕ → ℝ) × Vec) :
    (Report × Vec) × ℝ × ℝ :=
  (SkewTHalfGlobal.result ht z, proj t z.2)

/-- The Gaussian score and both fitted nuisance coordinates together
are independent of the entire edge report in the limit. -/
theorem edge_independent (b : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
    IndepFun (fun z ↦ (result ht z).1.1)
      (fun z ↦ ((result ht z).1.2, (result ht z).2)) (limitLaw b t) := by
  let f (x : Report) : Report := (x.1, (x.1 + x.2.1.1, x.2.1.2), x.2.2)
  have hf : Measurable f := by unfold f; fun_prop
  exact indepFun_prod (hf.comp (SkewTHalfAgreement.measurable_target ht))
    (measurable_id.prodMk (continuous_proj t).measurable)

variable [IsProbabilityMeasure P]

theorem global_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V)
    (hr : ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (r.estimate n ω)) :
    TendstoInDistribution (output s m r) atTop (result ht) (fun _ ↦ P) (limitLaw b t) := by
  have h := SkewTHalfGlobal.global_law hb ht s m hf r hr
  let F (z : (Report × Vec) × ℝ × ℝ) := (z.1, z.2 + proj t z.1.2)
  have hF : Continuous F :=
    continuous_fst.prodMk (continuous_snd.add ((continuous_proj t).comp continuous_fst.snd))
  have hm (n : ℕ) : Measurable (scaled b t n) := by unfold scaled; fun_prop
  have h' := h.continuous_comp_prodMk_of_tendstoInMeasure_const hF (approx hb ht s m hf)
    (fun n ↦ ((hm n).comp (m.measurable_estimate n)).aemeasurable.sub
      ((continuous_proj t).measurable.comp_aemeasurable (h.forall_aemeasurable n).snd))
  refine h'.congr ?_ ?_
  · exact fun n ↦ ae_of_all P fun ω ↦ Prod.ext rfl
      (sub_add_cancel (scaled b t n (m.estimate n ω)) (proj t (SkewTHalfProxy.raw s n ω)))
  · exact ae_of_all _ fun z ↦ Prod.ext rfl (zero_add (proj t z.2))

/-- An arbitrary translated edge on either side, with the edge coordinates
oriented toward the sample. Reflection preserves both nuisance coordinates. -/
theorem translated_law (right : Bool) (e : ℝ) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    let u := inwardSample right e s
    ∃ r : EstimatorSequence Ω V, (∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit u n ω (r.estimate n ω)) ∧
      TendstoInDistribution (output u (inwardEstimator right e m) r) atTop
        (result ht) (fun _ ↦ P) (limitLaw b t) ∧
      Tendsto (fun n ↦ P {ω | inwardParam right e (m.estimate n ω) 2 = 1}) atTop
        (𝓝 (stdExpSpace {x | winner ht x = 0})) := by
  intro u
  obtain ⟨r,hr⟩ := exists_hard hb ht u
  refine ⟨r,hr,global_law hb ht u (inwardEstimator right e m) ?_ r hr,
    (SkewTHalfLaw.translated right e hb ht s m hf).2⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono
    (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))

end Asymptotics.SkewTHalfProjected
end
