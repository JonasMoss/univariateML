module

public import Asymptotics.Families.SkewTHalfDecision
public import Asymptotics.Families.SkewTHalfProjected
public import Asymptotics.Families.SkewTHalfSign
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Exact inverse-df selection in the skew-t half-law

At the half-normal and half-Cauchy truths the efficient score has no
atom at zero. Its sign therefore gives a continuous decision almost
surely in the limiting experiment. Agreement with the actual endpoint
decision transfers this joint law to the global fit.

## Deviations

The extra indicator records exact selection of the true inverse degrees
of freedom at either endpoint of [0, 1]. In the interior the joint law
without this indicator is in `SkewTHalfProjected`.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfSelected
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open SkewTHalfAgreement (Report)
open SkewTHalfAttainment (globalFit)
open SkewTHalfDecisionBound (eff contact)
open SkewTHalfHard (hardFit exists_hard)
open SkewTHalfLaw (Vec limitLaw)
open SkewTHalfMoments (info)
open SkewTHalfReported
open SkewTHalfSign (continuous_eff contact_measurable no_atom half)
open SkewTHalfUnique (winner)

local notation "E" => (Report × Vec) × ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def output (s : IIDSample P (Q b t)) (m r : EstimatorSequence Ω V)
    (n : ℕ) (ω : Ω) : E × ℝ :=
  (SkewTHalfProjected.output s m r n ω, if m.estimate n ω 3 = t then 1 else 0)

noncomputable def result (ht : t ∈ Icc (0 : ℝ) 1) (z : (ℕ → ℝ) × Vec) : E × ℝ := by
  classical
  exact (SkewTHalfProjected.result ht z, if contact t z.2 then 1 else 0)

/-- The exact inverse-df decision stays in the Gaussian part of the
limit, independently of the full edge report. -/
theorem edge_independent (b : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
    IndepFun (fun z ↦ (result ht z).1.1.1)
      (fun z ↦ (((result ht z).1.1.2, (result ht z).1.2), (result ht z).2)) (limitLaw b t) := by
  classical
  have hm : Measurable (fun v : Vec × ℝ × ℝ ↦ if contact t v.1 then (1 : ℝ) else 0) :=
    Measurable.ite ((contact_measurable t).preimage measurable_fst)
      measurable_const measurable_const
  exact (SkewTHalfProjected.edge_independent b ht).comp measurable_id (measurable_id.prodMk hm)

private noncomputable def mark (t : ℝ) (x : E) : E × ℝ := by
  classical
  exact (x, if contact t x.1.2 then 1 else 0)

private theorem measurable_mark (t : ℝ) : Measurable (mark t) :=
  measurable_id.prodMk (Measurable.ite ((contact_measurable t).preimage measurable_fst.snd)
    measurable_const measurable_const)

private theorem continuousAt_mark {x : E} (hx : eff t x.1.2 ≠ 0) :
    ContinuousAt (mark t) x := by
  classical
  have hc : ContinuousAt (fun y : E ↦ eff t y.1.2) x :=
    ((continuous_eff t).comp continuous_fst.snd).continuousAt
  apply (continuous_id.prodMk
    (continuous_const (y := if contact t x.1.2 then (1 : ℝ) else 0))).continuousAt.congr
  rcases lt_or_gt_of_ne hx with h | h
  · filter_upwards [hc.eventually (gt_mem_nhds h)] with y hy
    change eff t y.1.2 < 0 at hy
    simp [mark, contact, h.le, hy.le, not_le.mpr h, not_le.mpr hy]
  · filter_upwards [hc.eventually (lt_mem_nhds h)] with y hy
    change 0 < eff t y.1.2 at hy
    simp [mark, contact, h.le, hy.le, not_le.mpr h, not_le.mpr hy]

variable [IsProbabilityMeasure P]

theorem global_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hface : t ∈ ({0,1} : Set ℝ))
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V)
    (hr : ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (r.estimate n ω)) :
    TendstoInDistribution (output s m r) atTop (result ht) (fun _ ↦ P) (limitLaw b t) := by
  classical
  have h := SkewTHalfProjected.global_law hb ht s m hf r hr
  have hc : ∀ᵐ z ∂limitLaw b t, ContinuousAt (mark t) (SkewTHalfProjected.result ht z) := by
    have ha : ∀ᵐ z ∂multivariateGaussian 0 (info b t), eff t z ≠ 0 := by
      simpa only [ae_iff, ne_eq, not_not] using no_atom hb ht
    have hs : MeasurePreserving Prod.snd (limitLaw b t)
        (multivariateGaussian 0 (info b t)) := measurePreserving_snd
    filter_upwards [hs.quasiMeasurePreserving.ae ha] with z hz
    exact continuousAt_mark hz
  refine limit_of_sub_tendstoInMeasure
    (h.comp_of_ae_continuousAt_eval (measurable_mark t) hc) ?_ ?_
  · intro n
    have hm : Measurable (fun ω ↦ m.estimate n ω 3) := by
      have := m.measurable_estimate n
      fun_prop
    exact (h.forall_aemeasurable n).prodMk
      (Measurable.ite (measurableSet_eq_fun hm measurable_const) measurable_const
        measurable_const).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have ha := Face.highProbability_iff.mp (SkewTHalfDecision.agree hb ht hface s m hf)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ha
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hw
  have he : output s m r n ω = mark t (SkewTHalfProjected.output s m r n ω) := by
    refine Prod.ext rfl ?_
    change (if m.estimate n ω 3 = t then (1 : ℝ) else 0) =
      if contact t (SkewTHalfProxy.raw s n ω) then 1 else 0
    exact if_congr hw rfl rfl
  change ε ≤ ‖output s m r n ω - mark t (SkewTHalfProjected.output s m r n ω) - 0‖ at hω
  simp only [he, sub_self, norm_zero, not_le.mpr hε] at hω

theorem selection (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (hface : t ∈ ({0,1} : Set ℝ))
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 3 = t}) atTop (𝓝 (1 / 2)) := by
  classical
  obtain ⟨r,hr⟩ := exists_hard hb ht s
  have h := global_law hb ht hface s m hf r hr
  have hs := SkewTHalfIndependence.indicator_tendsto
    (fun n ω ↦ m.estimate n ω 3 = t) (fun z : (ℕ → ℝ) × Vec ↦ contact t z.2)
    (h.continuous_comp continuous_snd)
  have he : limitLaw b t {z | contact t z.2} = 1 / 2 := by
    change limitLaw b t (Prod.snd ⁻¹' {z | contact t z}) = _
    rw [← Measure.map_apply measurable_snd (contact_measurable t),
      measurePreserving_snd.map_eq]
    exact half hb ht
  rwa [he] at hs

theorem translated_law (right : Bool) (e : ℝ) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hface : t ∈ ({0,1} : Set ℝ))
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    let u := inwardSample right e s
    ∃ r : EstimatorSequence Ω V, (∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit u n ω (r.estimate n ω)) ∧
      TendstoInDistribution (output u (inwardEstimator right e m) r) atTop
        (result ht) (fun _ ↦ P) (limitLaw b t) ∧
      Tendsto (fun n ↦ P {ω | inwardParam right e (m.estimate n ω) 2 = 1}) atTop
        (𝓝 (stdExpSpace {x | winner ht x = 0})) ∧
      Tendsto (fun n ↦ P {ω | m.estimate n ω 3 = t}) atTop (𝓝 (1 / 2)) := by
  intro u
  let a := inwardEstimator right e m
  have ha : Tendsto (fun n ↦ P {ω | ¬ globalFit u n ω (a.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono
      (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))
  obtain ⟨r,hr⟩ := exists_hard hb ht u
  exact ⟨r,hr,global_law hb ht hface u a ha r hr,
    (SkewTHalfLaw.translated right e hb ht s m hf).2, selection hb ht hface u a ha⟩

end Asymptotics.SkewTHalfSelected
end
