module

public import Asymptotics.Families.SgedFixedShapeConsistency

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedKernel

/-- The kernel domain lies in the positive-shape domain, where
identification, continuity and the strict entropy gap are proved. -/
theorem subunit_domain {p : Parameter} (hp : p ∈ domain) : p ∈ SgedSubunit.domain :=
  ⟨by linarith [hp.1], hp.2.1, hp.2.2⟩

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w :=
  SgedSubunit.logDensity_identifiable (subunit_domain hp) (subunit_domain hw) h

theorem continuous_logDensity_obs {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) :=
  SgedSubunit.continuous_logDensity_obs (subunit_domain hp)

theorem continuousOn_logDensity_param (x : ℝ) : ContinuousOn (logDensity x) domain :=
  (SgedSubunit.continuousOn_logDensity_param x).mono fun _ ↦ subunit_domain

theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p :=
  SgedSubunit.joint_integral_logDensity_lt (subunit_domain hp) (subunit_domain hw) hne

theorem consistent_near_maximizers {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  letI := probability hp
  obtain ⟨K,hK,hKD,hE⟩ := confines_at_truth hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  intro ε hε
  let A := K ∩ {θ : Parameter | ε ≤ dist θ p}
  have hA : IsCompact A := hK.inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro hh
    have he : ε ≤ dist p p := hh.2
    simp at he
    linarith
  apply compact_excludes_of_continuous sample hA inter_subset_left hpA
    (logDensity_measurable p) (integrable_logDensity hp hp)
    (fun q _ ↦ logDensity_measurable q) (fun q hq ↦ integrable_logDensity hp (hKD hq))
    (fun x ↦ (continuousOn_logDensity_param x).mono hKD) _ 
    (fun q hq hn ↦ integral_logDensity_lt hp (hKD hq) hn)
  intro q hq
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  let a := width q/2
  have ha : 0 < a := half_pos (width_pos (hKD hq))
  let W : Set Parameter := {u | a < width u}
  have hW : IsOpen W := isOpen_lt continuous_const
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).add
      (continuous_snd.comp (continuous_snd.comp continuous_snd)))
  refine ⟨W,fun _ ↦ -log (2*c*a)+log 2,hW,?_,integrable_const _,?_⟩
  · change a < width q
    dsimp [a]
    linarith [width_pos (hKD hq)]
  · filter_upwards [] with x
    intro u hu
    have h := Ged.logDensity_le hc hG (totalChart_mem (hKD hu.1)) x
    have h' := logDensity_le_ged (hKD hu.1) x
    have hl := log_le_log (show 0 < 2*c*a by positivity)
      (mul_le_mul_of_nonneg_left (show a ≤ width u from hu.2.le) (by positivity : 0 ≤ 2*c))
    change Ged.logDensity x (totalChart u) ≤ -log (2*c*width u) at h
    linarith

theorem consistent {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p := by
  apply consistent_near_maximizers hp sample m (slack := fun _ _ ↦ 0) (by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε, tendsto_const_nhds])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω hfit
  apply hω
  refine ⟨hfit.1,?_⟩
  have h := hfit.2 hp
  change sampleLogLikelihood sample logDensity n ω p ≤
    sampleLogLikelihood sample logDensity n ω (m.estimate n ω) at h
  apply sub_nonpos.mpr
  exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)


end Asymptotics.SgedKernel
end
