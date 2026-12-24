module

public import Asymptotics.Basic.Model

set_option linter.style.header false

/-! # Parameter-independent transformations of observations -/

public section

open Set MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.IIDSample

variable {Ω X Y Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [MeasurableSpace Y] {P : Measure Ω} {ν : Measure X}

/-- Apply a measurable map to every observation of an IID sample. -/
@[expose] noncomputable def mapObservations (sample : IIDSample P ν) {e : X → Y}
    (he : Measurable e) : IIDSample P (ν.map e) where
  obs i := e ∘ sample.obs i
  independent := sample.independent.comp (fun _ ↦ e) (fun _ ↦ he)
  law i := (show HasLaw e (ν.map e) ν from ⟨he.aemeasurable, rfl⟩).comp (sample.law i)

/-- The transported density against the transported base measure is composition
with the inverse data map. -/
theorem map_withDensity_equiv (e : X ≃ᵐ Y) {f : X → ℝ≥0∞} (hf : Measurable f) :
    (ν.withDensity f).map e = (ν.map e).withDensity (f ∘ e.symm) := by
  apply Measure.ext
  intro s hs
  rw [Measure.map_apply e.measurable hs, withDensity_apply _ (e.measurable hs),
    withDensity_apply _ hs, setLIntegral_map hs (hf.comp e.symm.measurable) e.measurable]
  simp

section
variable {Φ : Type*} {μ : Measure Y} {s : IIDSample P ν} {t : IIDSample P μ}
  {L : X → Θ → ℝ} {K : Y → Φ → ℝ} {E : Set Φ} {c : ℕ → Ω → ℝ}

/-- On coupled samples a parameter-independent shift preserves all comparisons.
The target fit must be covered by the parameter map, which may have many fibers. -/
theorem isMaxOn_pullback_iff (f : Θ → Φ) (hE : E ⊆ range f)
    (h : ∀ i w z, f z ∈ E → K (t.obs i w) (f z) = L (s.obs i w) z + c i w)
    (n : ℕ) (w : Ω) {z : Θ} (hz : f z ∈ E) :
    IsMaxOn (sampleLogLikelihood t K n w) E (f z) ↔
      IsMaxOn (sampleLogLikelihood s L n w) (f ⁻¹' E) z := by
  have hs (u : Θ) (hu : f u ∈ E) :
      sampleLogLikelihood t K n w (f u) =
        sampleLogLikelihood s L n w u + ∑ i ∈ Finset.range n, c i w := by
    simp only [sampleLogLikelihood,h _ _ _ hu,Finset.sum_add_distrib]
  rw [isMaxOn_iff,isMaxOn_iff]
  constructor
  · intro hm u hu
    simpa only [hs u hu,hs z hz,add_le_add_iff_right] using hm (f u) hu
  · intro hm y hy
    obtain ⟨u,rfl⟩ := hE hy
    rw [hs u hy,hs z hz,add_le_add_iff_right]
    exact hm u hy

/-- Transfer the exact fit event through a parameter map and a change of data.
Use the restricted target domain whenever the image is a proper slice. -/
theorem maximizes_pullback_iff [MeasurableSpace Θ] [MeasurableSpace Φ]
    (f : Θ → Φ) (hE : E ⊆ range f)
    (h : ∀ i w z, f z ∈ E → K (t.obs i w) (f z) = L (s.obs i w) z + c i w)
    {m : EstimatorSequence Ω Θ} {r : EstimatorSequence Ω Φ}
    (hr : ∀ n w, r.estimate n w = f (m.estimate n w)) :
    MaximizesInProbability t K E r ↔ MaximizesInProbability s L (f ⁻¹' E) m := by
  have he (n : ℕ) (w : Ω) : (r.estimate n w ∈ E ∧
      IsMaxOn (sampleLogLikelihood t K n w) E (r.estimate n w)) ↔
      (m.estimate n w ∈ f ⁻¹' E ∧
      IsMaxOn (sampleLogLikelihood s L n w) (f ⁻¹' E) (m.estimate n w)) := by
    rw [hr]
    exact and_congr_right fun hz ↦ isMaxOn_pullback_iff f hE h n w hz
  unfold MaximizesInProbability
  simp only [he]

/-- In common free coordinates, only the observation-wise shift remains. -/
theorem maximizes_shift_iff [MeasurableSpace Θ] {K : Y → Θ → ℝ} {D : Set Θ}
    (h : ∀ i w z, z ∈ D → K (t.obs i w) z = L (s.obs i w) z + c i w)
    (m : EstimatorSequence Ω Θ) :
    MaximizesInProbability t K D m ↔ MaximizesInProbability s L D m :=
  maximizes_pullback_iff (s := s) (t := t) (K := K) (L := L) (E := D) (c := c) id
    (fun z _ ↦ ⟨z,rfl⟩) h (m := m) (r := m) (fun _ _ ↦ rfl)

end

/-- A measurable bijection of observations preserves the argmax set. The
additional term is the log of a parameter-independent density factor. -/
theorem isMaxOn_mapObservations_iff (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (n : ℕ) (ω : Ω) {θ : Θ} (hθ : θ ∈ D) :
    IsMaxOn (sampleLogLikelihood (sample.mapObservations e.measurable) K n ω) D θ ↔
      IsMaxOn (sampleLogLikelihood sample L n ω) D θ := by
  exact isMaxOn_pullback_iff (s := sample) (t := sample.mapObservations e.measurable)
    (K := K) (L := L) (E := D) (c := fun i w ↦ c (e (sample.obs i w))) id
    (fun z _ ↦ ⟨z,rfl⟩) (fun i w z hz ↦ hK _ z hz) n ω (z := θ) hθ

/-- Maximization with probability tending to one is invariant under a
parameter-independent measurable change of observations. -/
theorem maximizesInProbability_mapObservations_iff [MeasurableSpace Θ]
    (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (m : EstimatorSequence Ω Θ) :
    MaximizesInProbability (sample.mapObservations e.measurable) K D m ↔
      MaximizesInProbability sample L D m := by
  exact maximizes_shift_iff (c := fun i w ↦ c (e (sample.obs i w)))
    (fun i w z hz ↦ hK _ z hz) m

end Asymptotics.IIDSample

end
