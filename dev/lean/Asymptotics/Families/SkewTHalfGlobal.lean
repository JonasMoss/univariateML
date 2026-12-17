module

public import Asymptotics.Families.SkewTHalfGain
public import Asymptotics.Families.SkewTHalfLaw
public import Asymptotics.Families.SkewTHalfRegretLaw

set_option linter.style.header false

/-! # Global skew-t likelihood gain and smoothing law on both halves

The location is measured inward from the true edge. The gain compares
two separately maximized likelihoods. The hard fit optimizes the join,
scale and inverse degrees of freedom on the correct hard face. The
limiting smoothing decision is independent of the first exponential
arrival and the limiting Gaussian score vector.

## Deviations

The fitted degrees of freedom range from one to infinity. Both slant
endpoints allow observations at the join. The score vector does not
give the fitted nuisance coordinates or their exact boundary decisions.
The conclusion concerns exact likelihood maximization.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfGlobal
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open HalfSkewStudentConfine (density)
open SkewTHalfAgreement SkewTHalfAttainment SkewTHalfHard SkewTHalfLaw
open SkewTHalfQuantile SkewTHalfRegret SkewTHalfReported SkewTHalfWin
open SkewTHalfLocalization (low win)
open SkewTHalfProfile (width)
open SkewTHalfUnique (winner value)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def adjust (z : (Report × Vec) × ℝ) : Report × Vec :=
  let x := z.1.1
  ((x.1, (x.1 + x.2.1.1, x.2.1.2), x.2.2.1 - z.2, x.2.2.2), z.1.2)

/-- Minimum, join, transition width, gain, hard decision and normalized score. -/
noncomputable def output (s : IIDSample P (Q b t)) (m r : EstimatorSequence Ω V)
    (n : ℕ) (ω : Ω) : Report × Vec :=
  let y := data s n ω
  let q := m.estimate n ω
  adjust (statistic b t n y q, regret n y q (r.estimate n ω))

/-- Exact interpretation whenever the two fits attain their respective optima
and the winning slant points into the sample. -/
theorem output_eq (hb : 0 < b) (s : IIDSample P (Q b t)) (m r : EstimatorSequence Ω V)
    {n : ℕ} (hn : 0 < n) (ω : Ω) (hm : win (data s n ω) (m.estimate n ω))
    (hr : hardFit s n ω (r.estimate n ω)) :
    let C := (n : ℝ) * c b t
    let q := m.estimate n ω
    let y := data s n ω
    output s m r n ω =
      ((C * low n y, (C * q 0, C * width q),
        log (∏ i, density (y i) q) - log (∏ i, density (y i) (r.estimate n ω)),
        if q 2 = 1 then 1 else 0), finNormalizedScore (SkewTHalfMoments.score b t) y) := by
  intro C q y
  rw [SkewTHalfGain.gain_eq (c_pos hb t) s hn ω hm hr]
  have hl : C * low n y + C * (q 0 - low n y) = C * q 0 := by ring
  exact Prod.ext (Prod.ext rfl (Prod.ext (Prod.ext hl rfl) rfl)) rfl

noncomputable def result (ht : t ∈ Icc (0 : ℝ) 1) (z : (ℕ → ℝ) × Vec) : Report × Vec :=
  let p := winner ht z.1
  ((z.1 0, (z.1 0 + p.1, p.2), value ht z.1, if p = 0 then 1 else 0), z.2)

variable [IsProbabilityMeasure P]

theorem adjust_law (ht : t ∈ Icc (0 : ℝ) 1)
    {X : ℕ → Ω → Report × Vec} {Y : ℕ → Ω → ℝ}
    (hx : TendstoInDistribution X atTop (fun z ↦ (target ht z.1, z.2))
      (fun _ ↦ P) (limitLaw b t))
    (hy : TendstoInMeasure P Y atTop (fun _ ↦ 0)) (hm : ∀ n, AEMeasurable (Y n) P) :
    TendstoInDistribution (fun n ω ↦ adjust (X n ω, Y n ω)) atTop (result ht)
      (fun _ ↦ P) (limitLaw b t) := by
  have ha : Continuous adjust := by unfold adjust; fun_prop
  have h := hx.continuous_comp_prodMk_of_tendstoInMeasure_const ha hy hm
  refine h.congr (fun _ ↦ Filter.EventuallyEq.rfl) (ae_of_all _ fun z ↦ ?_)
  simp only [adjust, target, result, sub_zero]

theorem global_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V)
    (hr : ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (r.estimate n ω)) :
    TendstoInDistribution (output s m r) atTop (result ht) (fun _ ↦ P) (limitLaw b t) := by
  have hl := joint hb ht s m hf
  have hv := SkewTHalfRegretLaw.vanishes hb ht s m hf r hr
  unfold output
  dsimp only
  refine adjust_law (X := fun n ω ↦ statistic b t n (data s n ω) (m.estimate n ω))
    (Y := fun n ω ↦ regret n (data s n ω) (m.estimate n ω) (r.estimate n ω))
    ht hl hv ?_
  intro n
  have h := (measurable_regret n).comp_aemeasurable ((aemeasurable_data s n).prodMk
    ((m.measurable_estimate n).prodMk (r.measurable_estimate n)).aemeasurable)
  exact h


/-- Both orientations, with arbitrary translated edge and any measurable
global maximizer. A measurable hard comparator is supplied by the theorem. -/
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
    (translated right e hb ht s m hf).2⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono
    (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))

end Asymptotics.SkewTHalfGlobal
end
