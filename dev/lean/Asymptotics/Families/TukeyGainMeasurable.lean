module

public import Asymptotics.Families.TukeyValueExpansion
public import Asymptotics.Families.TukeyWideRule
public import Asymptotics.Families.TukeySliceMaximizer

set_option linter.style.header false

/-!
# Measurable real log likelihood gain for a reported Tukey fit

Joint upper semicontinuity gives a measurable density on the wide domain,
including its uniform face. Assigning zero gain to estimates outside that
domain agrees with the original gain whenever maximization succeeds.

## Deviations

The real logarithm uses its Lean value at zero. Interpreting the result as
a finite likelihood ratio requires positivity of the observed densities.
-/

@[expose] public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V} {k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin k)

noncomputable def reportedGain (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (n : ℕ) (ω : Ω) : ℝ := by
  classical
  exact if slice e p (m.estimate n ω) ∈ wideDomain then
    logGain s n ω (slice e p (m.estimate n ω)) else 0

private theorem wide_total_measurable (s : IIDSample P (law p)) (n : ℕ)
    {q : Ω → V} (hm : Measurable q) (hq : ∀ ω, q ω ∈ wideDomain) :
    AEMeasurable (fun ω ↦
      sampleLogLikelihood s (fun x z ↦ Real.log (density x z)) n ω (q ω)) P := by
  have h : UpperSemicontinuous (fun z : ℝ × ↥wideDomain ↦ density z.1 z.2) := by
    apply upperSemicontinuousOn_univ_iff.mp
    exact wide_density_usc.comp
      (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)).continuousOn
      (fun z _ ↦ ⟨trivial, z.2.property⟩)
  have hm' : Measurable (fun ω ↦ (⟨q ω, hq ω⟩ : ↥wideDomain)) := hm.subtype_mk
  exact Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
    (Real.measurable_log.comp h.measurable).comp_aemeasurable
      ((s.law i).aemeasurable.prodMk hm'.aemeasurable)

theorem reportedGain_measurable (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω E) (hp : p ∈ wideDomain) (n : ℕ) :
    AEMeasurable (reportedGain e s m n) P := by
  classical
  let z (ω : Ω) := slice e p (m.estimate n ω)
  let q (ω : Ω) := if z ω ∈ wideDomain then z ω else p
  have hs : Continuous (slice e p) :=
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).continuous
  have hz : Measurable z := hs.measurable.comp (m.measurable_estimate n)
  have hD : MeasurableSet wideDomain :=
    (measurableSet_lt measurable_const (PiLp.continuous_apply 2 _ 1).measurable).inter
      (measurableSet_le (PiLp.continuous_apply 2 _ 2).measurable measurable_const)
  have hm : Measurable q := Measurable.ite (hz hD) hz measurable_const
  have hq (ω : Ω) : q ω ∈ wideDomain := by
    unfold q
    split <;> assumption
  have he : reportedGain e s m n = fun ω ↦ logGain s n ω (q ω) := by
    funext ω
    change (if z ω ∈ wideDomain then logGain s n ω (z ω) else 0) = _
    unfold q
    split
    · rfl
    · simp [logGain]
  rw [he]
  exact (wide_total_measurable s n hm hq).sub
    (wide_total_measurable s n measurable_const fun _ ↦ hp)

theorem reportedGain_eq (e : Fin k ↪ Fin 3) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω E)
    (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) :
    Tendsto (fun n ↦ P {ω | reportedGain e s m n ω ≠
      logGain s n ω (slice e p (m.estimate n ω))}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (slice_maximizes e s m hm) (fun _ ↦ bot_le) ?_
  intro n
  apply measure_mono
  intro ω hfail hmax
  exact hfail (ite_eq_left (trialDomain_wide e hmax.1.1))

end Asymptotics.TukeyLambdaRegular.Seam

end
