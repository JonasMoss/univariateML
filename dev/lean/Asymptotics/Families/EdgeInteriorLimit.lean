module

public import Asymptotics.Families.EdgeInteriorField
public import Asymptotics.Families.EdgeInteriorResult
public import Asymptotics.Families.EdgeInteriorMeas
public import Asymptotics.Families.EdgeInteriorSample
public import Asymptotics.Basic.InverseInformationLaw
import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false

/-! # From global maximization to the free-shape estimator law

The sample and the limit each have a high probability of being
represented on one deterministic window. A closed-set bound transfers
the joint report, without choosing a maximizer on the window.

## Deviations

The fit must maximize with probability tending to one. The true
shape is strictly above its lower bound, leaving the Gaussian part
unconstrained. The two moments are free.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set
open scoped ENNReal

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem FreeFit.tight (fit : FreeFit s L N φ v c m D A r) (h : Family L c v)
    (hv : m ≤ v) (hc : FreeConsistent s L N φ v c m)
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) :
    FreeTight P D A r := by
  apply h.free_rate s hc hb hs fit.meas
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds fit.exact
    (fun _ ↦ bot_le) ?_
  intro n
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx
  intro hbad hf
  refine hbad ⟨hf.1, hf.2.1, ?_⟩
  have had : Admissible (depths s c n ω) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg _)) (hx i).le⟩
  have hz (i : Fin n) : max (s.obs i ω) 0 = s.obs i ω := max_eq_left (hx i).le
  have hu : m ≤ jointTrial v n 0 1 := by simpa [jointTrial_one] using hv
  simpa [freeGain, sampleGain, jointGain, jointTrial_one, jointTrial_zero, hz,
    h.zero _ h.shape] using hf.2.2 0 0 0 had hu

theorem FreeFit.full_limit (fit : FreeFit s L N φ v c m D A r) (h : Family L c v)
    (hv : m < v) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : FreeSelection s L φ v c)
    (ha : Measurable a)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) :
    TendstoInDistribution (freeSample s L N φ v c D A r) atTop
      (freeResult (L v) a J) (fun _ ↦ P) (freeLaw J) := by
  have ht := fit.tight h hv.le hc hb hs
  have hm : Measurable (φ v) := hmeas.2.2.comp (measurable_const.prodMk measurable_id)
  apply winner_of_windows (fit.sample_meas hmeas.1 hmeas.2.1 hmeas.2.2)
    (h.freeResult_meas ha).aemeasurable
  intro ε he F hF
  obtain ⟨e, _, hp, hle⟩ := ENNReal.lt_iff_exists_real_btwn.mp he
  obtain ⟨b, h₀, d, hd, hsam⟩ := fit.capture_data h hN hφ hv ht hsel (ENNReal.ofReal_pos.mp hp)
  obtain ⟨M, hM, hlim⟩ := h.free_result_window hs.posDef ha hw he
  let B := max b M
  let δ := min d M⁻¹
  have hB : 0 < B := h₀.trans_le (le_max_left ..)
  have hδ : 0 < δ := lt_min hd (inv_pos.mpr hM)
  have hx := hsam B (le_max_left ..) δ hδ (min_le_left ..) hB
  have hz := hlim (le_max_right ..) hδ (min_le_right ..) hB
  let _ : MetricSpace (SoftBox B δ ⊕ RegBox B) := Metric.metricSpaceSum
  have hw' := (h.free_arrival_limit s hN hφ hm hb hs hB hδ).continuous_comp
    (continuous_id.prodMk continuous_snd)
  exact compact_winner_bound freeReport_cont hw'
    (hx.mono fun _ hh ↦ hh.trans hle.le) hz F hF

theorem regular_limit_of_free_report
    (hs : ScoreMoments (halfLaw (L v) c) f J)
    (ht : TendstoInDistribution (freeSample s L N φ v c D A r) atTop
      (freeResult (L v) a J) (fun _ ↦ P) (freeLaw J)) :
    TendstoInDistribution r atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) := by
  have hq := ht.continuous_comp (show Continuous (fun x : FreeReport ↦ x.1.2.2.1) by fun_prop)
  have hm := (hs.inverse_information_law s).comp
    (show HasLaw Prod.snd (multivariateGaussian 0 J) (freeLaw J) from
      ⟨measurable_snd.aemeasurable, by
        rw [freeLaw, Measure.map_snd_prod, measure_univ, one_smul]⟩)
  refine ⟨hq.forall_aemeasurable, aemeasurable_id, ?_⟩
  convert! hq.tendsto using 2
  apply congrArg
  apply Subtype.ext
  change (multivariateGaussian 0 J⁻¹).map id = (freeLaw J).map (freeOpt J ∘ Prod.snd)
  rw [Measure.map_id]
  exact hm.map_eq.symm

end Asymptotics.ThinEdge
