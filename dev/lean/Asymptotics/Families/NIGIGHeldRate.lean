module

public import Asymptotics.Families.NIGIGHeldConfine
public import Asymptotics.Families.NIGLevyFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A common root-n window for held-location inverse Gaussian fits

A relative quadratic upper error absorbs at most half of the negative
quadratic term in the log likelihood. Every trial beating the truth
therefore lies in a window controlled by the full score norm. The same
bound applies to the ordinary family and its supported positive-rate
inverse Gaussian face.

## Deviations

The law is right-oriented with true location fixed to zero. The bound
uses a deterministic score radius and a high-probability localization
event. The relative expansion holds eventually almost surely.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGIGExpansion NIGIGApprox NIGSecondIGTrace Face
open NIGDistinctEscape (nigLog)
open NIGLevyFit (trials)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

def Localized (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (δ : ℝ) : Prop :=
  (∀ p ∈ trials true 0, base s n ω ≤ sampleLogLikelihood s nigLog n ω p →
    0 ≤ p.2.1 ∧ ‖shift h t (chart p)‖ ≤ δ) ∧
  (∀ H T : ℝ, 0 < H → 0 < T →
    base s n ω ≤ (∑ j ∈ Finset.range n, log (igDensity H T (s.obs j ω))) →
    ‖shift h t (H,T,0,0)‖ ≤ δ)

def Bounded (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (R : ℝ) : Prop :=
  (∀ p ∈ trials true 0, base s n ω ≤ sampleLogLikelihood s nigLog n ω p →
    0 ≤ p.2.1 ∧ ‖√(n : ℝ) • shift h t (chart p)‖ ≤ R) ∧
  (∀ H T : ℝ, 0 < H → 0 < T →
    base s n ω ≤ (∑ j ∈ Finset.range n, log (igDensity H T (s.obs j ω))) →
    ‖√(n : ℝ) • shift h t (H,T,0,0)‖ ≤ R)

theorem Bounded.mono {s : IIDSample P (law h t)} {n : ℕ} {ω : Ω} {R R' : ℝ}
    (h : Bounded s n ω R) (hr : R ≤ R') : Bounded s n ω R' := by
  constructor
  · intro p hp hf
    obtain ⟨hβ, hu⟩ := h.1 p hp hf
    exact ⟨hβ, hu.trans hr⟩
  · intro H T hH hT hf
    exact (h.2 H T hH hT hf).trans hr

theorem localized [IsProbabilityMeasure P] (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {δ : ℝ} (hd : 0 < δ) : ∀ᶠ i in highProbability P, Localized s i.1 i.2 δ := by
  filter_upwards [localize hh ht s hd, localize_right hh ht s hd] with i hf hg
  exact ⟨fun p hp hq ↦ hf p hp.1 (hq.trans (le_add_of_nonneg_right zero_le_one)),
    fun H T hH hT hq ↦ hg H T hH hT (hq.trans (le_add_of_nonneg_right zero_le_one))⟩

private theorem radius_bound {J : V →L[ℝ] V} (H : Information J)
    {z x : V} {M : ℝ} (hM : 0 < M) (hz : ‖z‖ ≤ M)
    (hu : criterion J z x ≤ H.curvature / 4 * ‖x‖ ^ 2) :
    ‖x‖ ≤ 4 * M / H.curvature := by
  by_contra! h
  have hc := H.positive
  have hx : 0 < ‖x‖ := lt_trans (by positivity) h
  have hh := mul_lt_mul_of_pos_right ((div_lt_iff₀ hc).mp h) hx
  unfold criterion at hu
  linarith only [H.lower x,hu,hh,(real_inner_le_norm z x).trans
    (mul_le_mul_of_nonneg_right hz hx.le)]

theorem rate [IsProbabilityMeasure P] (hh : 0 < h) (ht : 0 < t)
    (s : IIDSample P (law h t)) {M : ℝ} (hM : 0 < M) :
    ∃ R > 0, ∃ D : ℕ × Ω → Prop, (∀ᶠ i in highProbability P, D i) ∧
      ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, D (n,ω) →
        ‖normalizedScore s (score h t) n ω‖ ≤ M → Bounded s n ω R := by
  let I := matrixInformation (scoreMoments hh ht).posDef
  have hc := I.positive
  obtain ⟨δ,hδ,hu⟩ := upper hh ht s (show 0 < I.curvature / 4 by positivity)
  refine ⟨4 * M / I.curvature,by positivity,fun i ↦ Localized s i.1 i.2 δ,
    localized hh ht s hδ,?_⟩
  filter_upwards [hu] with ω hw
  filter_upwards [hw] with n hn hloc hz
  have hb (u : V) (hnorm : ‖u‖ ≤ δ) (hnoise : 0 ≤ u 3) (hf : base s n ω ≤ ll s n ω u) :
      ‖√(n : ℝ) • u‖ ≤ 4 * M / I.curvature := by
    apply radius_bound I hM hz
    exact (le_add_of_nonneg_left (sub_nonneg.mpr hf)).trans (hn u hnorm hnoise)
  constructor
  · intro p hp hf
    obtain ⟨hβ,hp'⟩ := hloc.1 p hp hf
    exact ⟨hβ,hb _ hp' (inv_nonneg.mpr ((abs_nonneg _).trans hp.1.2.le))
      (by rwa [reexpress s hp.1 hβ])⟩
  · intro H T hH hT hf
    apply hb _ (hloc.2 H T hH hT hf) le_rfl
    simpa [ll, shift, logModel] using hf

end Asymptotics.NIGIGHeld
