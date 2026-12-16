module

public import Asymptotics.Families.EdgeLineLimit
public import Asymptotics.Families.EdgeLineLift

set_option linter.style.header false

/-! # Joint global law for a free shape with one moment held

A single measurable Poisson winner serves every asymptotically exact global
fit. The probability of selecting the lower shape bound tends to one half
at the bound and zero at any fixed interior truth.

## Deviations

The chart uses positive broad width and includes exact thin-side contact.
This is a pointwise result in oriented units.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

def LineFitLaw {ν : Measure ℝ} (s : IIDSample P ν) (L : ℝ → ℝ → ℝ)
    (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop)
    (q : JointParam) (J : Matrix (Fin 2) (Fin 2) ℝ) : Prop :=
  (∃ D A r, LineFit s L N φ v c m S D A r) ∧ J.PosDef ∧ q 1 = 1 ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) ∧
    ∀ D A r, LineFit s L N φ v c m S D A r →
      TendstoInDistribution (lineSample s L N φ v c m D A r) atTop
        (lineResult (L v) v m q a J) (fun _ ↦ P) (freeLaw J) ∧
      Tendsto (fun n ↦ P {ω | jointTrial v n (r n ω) 1 = m}) atTop
        (𝓝 (if v = m then 1 / 2 else 0))

omit [IsProbabilityMeasure P] in
private theorem no_contact {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    (ht : FreeTight P D A r) (hv : m < v) :
    Tendsto (fun n ↦ P {ω | jointTrial v n (r n ω) 1 = m}) atTop (𝓝 0) := by
  refine tendsto_order.mpr ⟨fun _ h ↦ (not_lt_of_ge bot_le h).elim, ?_⟩
  intro b hb
  obtain ⟨ε, _, he, hε⟩ := ENNReal.lt_iff_exists_real_btwn.mp hb
  obtain ⟨B, hB, hh⟩ := ht ε (ENNReal.ofReal_pos.mp he)
  have hp : ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint v).truth),
      m < p.2 1 :=
    (show Continuous (fun p : (ℝ × ℝ) × JointParam ↦ p.2 1) by fun_prop).continuousAt
      (lt_mem_nhds hv)
  filter_upwards [hh, line_window one_pos B hp] with n hn hw
  apply lt_of_le_of_lt _ hε
  refine le_trans (measure_mono ?_) hn
  intro ω hω hgood
  exact (hw 0 0 (by simpa using hB.le) le_rfl hB.le (r n ω) hgood.2.2).ne' hω

theorem Family.line_fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hv : m ≤ v) (hg : LineChart v S G) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : LineSelection s L N φ v c m S)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w))
    (hcurve : LineCurve s L N φ v c m S)
    (hex : ∃ D A r, LineFit s L N φ v c m S D A r) :
    LineFitLaw s L N φ v c m S (lineTangent v G) J := by
  obtain ⟨a, ha, hwin⟩ := h.choice hw
  have hu : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w := by
    filter_upwards [hw, hwin] with w hn hi
    exact ⟨hi, fun _ hj ↦ hn.unique hj hi⟩
  refine ⟨hex, hs.posDef, lineTangent_one _ _, a, ha, hu, ?_⟩
  intro D A r fit
  obtain ⟨e, he, hlift⟩ := hg.lifts h.peak
  have ht := fit.full_limit h hv hg.truth hc hN hφ hmeas hb hs hsel
    (lineTangent_one v G) hlift he hcurve ha hu
  refine ⟨ht, ?_⟩
  split
  next heq =>
    subst m
    have hi := ht.continuous_comp continuous_snd
    simp only [Function.comp_def, lineSample, lineResult, true_and] at hi
    have hfreq := line_frequency (t := fun n ω ↦ r n ω 1) hs.posDef (lineTangent_one v G) hi
    apply hfreq.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : sqrt n ≠ 0 := by positivity
    simp [jointTrial_one, div_eq_zero_iff, hn']
  next heq =>
    exact no_contact (fit.tight h hv hg.truth hc hb hs) (lt_of_le_of_ne hv (Ne.symm heq))

end Asymptotics.ThinEdge
