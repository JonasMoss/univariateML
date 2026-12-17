module

public import Asymptotics.Families.EdgeBothReport
public import Asymptotics.Families.EdgeBothDelta
public import Asymptotics.Families.EdgeContactProbability
public import Asymptotics.Families.EdgeLineCells
import all Asymptotics.Families.EdgeLineLaw

set_option linter.style.header false

/-! # Interior global fits with both moments held

The moment equations leave a zero-dimensional regular tangent. The
Poisson displacement then determines the two remaining coordinates at
rate n. Exact selection retains the same limiting probability.

## Deviations

The shape is interior. The existence and local graph hypotheses below
are discharged separately for each family.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {ν : Measure ℝ} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}
    {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

def BothFitLaw (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop) : Prop :=
  (∃ D A r, LineFit s L N φ v c m S D A r) ∧
  ∃ G a, BothChart v S G ∧ Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) ∧
    (0 < spacingLaw {w | edgeWidth (a w) = 0} ∧ spacingLaw {w | edgeWidth (a w) = 0} < 1) ∧
    ∀ D A r, LineFit s L N φ v c m S D A r →
      TendstoInDistribution (bothSample s L N φ v c D A r) atTop
        (bothResult (L v) c G a) (fun _ ↦ P) spacingLaw ∧
      EdgeMarginal s c D A a ∧
      Tendsto (fun n ↦ P {ω | jointTrial v n (r n ω) 1 = m}) atTop (𝓝 0)

theorem Family.both_fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hv : m < v) (hg : BothChart v S G) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : LineSelection s L N φ v c m S)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w))
    (hex : ∃ D A r, LineFit s L N φ v c m S D A r) :
    BothFitLaw s L N φ v c m S := by
  obtain ⟨a, ha, hwin⟩ := h.choice hw
  have hu : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w := by
    filter_upwards [hw, hwin] with w hn hi
    exact ⟨hi, fun _ hj ↦ hn.unique hj hi⟩
  refine ⟨hex, G, a, hg, ha, hu, h.contact_probability ha (hu.mono fun _ hh ↦ hh.1), ?_⟩
  intro D A r fit
  obtain ⟨e, he, hlift⟩ := hg.window h.peak hv
  have ht := fit.window_limit h hv.le hg.truth hc hN hφ hmeas hb hs hsel
    (Or.inr ⟨rfl, hv.ne'⟩) hlift he (fun hvm ↦ (hv.ne' hvm).elim) ha hu
  have htight := fit.tight h hv.le hg.truth hc hb hs
  exact ⟨both_transfer h ha fit ht (hg.delta h.peak fit htight), line_edge ha ht,
    no_contact htight hv⟩

end Asymptotics.ThinEdge
