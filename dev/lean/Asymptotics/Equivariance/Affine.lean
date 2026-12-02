module

public import Asymptotics.Basic.Model
import Mathlib.Algebra.Order.BigOperators.Group.Finset

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped BigOperators ENNReal

namespace Asymptotics.Equivariance

/-- Location-scale data transform and its inverse. -/
@[expose] def affine (μ σ x : ℝ) : ℝ := μ + σ*x
@[expose] noncomputable def normalize (μ σ x : ℝ) : ℝ := (x-μ)/σ

theorem normalize_affine (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) :
    normalize μ σ (affine μ σ x) = x := by
  unfold normalize affine
  field_simp
  ring

theorem affine_normalize (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) :
    affine μ σ (normalize μ σ x) = x := by
  unfold normalize affine
  field_simp
  ring

/-- Pushforward of the standardized observation law. -/
@[expose] noncomputable def affineLaw (Q : Measure ℝ) (μ σ : ℝ) : Measure ℝ :=
  Q.map (affine μ σ)

/-- Normalization preserves independent sampling and recovers the base law. -/
noncomputable def normalizeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {Q : Measure ℝ} {μ σ : ℝ} (hσ : 0 < σ)
    (s : IIDSample P (affineLaw Q μ σ)) : IIDSample P Q where
  obs i := normalize μ σ ∘ s.obs i
  independent := s.independent.comp (fun _ ↦ normalize μ σ) (fun _ ↦ by unfold normalize; fun_prop)
  law i := (show HasLaw (normalize μ σ) Q (affineLaw Q μ σ) from
    ⟨by unfold normalize; fun_prop, by
      unfold affineLaw
      rw [Measure.map_map (by unfold normalize; fun_prop) (by unfold affine; fun_prop)]
      have he : normalize μ σ ∘ affine μ σ = id := funext (normalize_affine μ hσ)
      rw [he, Measure.map_id]⟩).comp (s.law i)

/-- The argmax transfer needs only an equivariant domain and a strictly
increasing transform of the criterion (addition or positive rescaling). -/
theorem maxOn_equiv {Θ : Type*} (e : Θ ≃ Θ) {D : Set Θ}
    (hD : ∀ p, e p ∈ D ↔ p ∈ D)
    (f g : Θ → ℝ) (H : ℝ → ℝ) (hH : StrictMono H)
    (he : ∀ p ∈ D, g (e p) = H (f p)) {p : Θ} (hp : p ∈ D) :
    IsMaxOn g D (e p) ↔ IsMaxOn f D p := by
  constructor
  · intro hg q hq
    have h := hg ((hD q).mpr hq)
    change g (e q) ≤ g (e p) at h
    rw [he q hq, he p hp] at h
    exact hH.le_iff_le.mp h
  · intro hf q hq
    have hq' : e.symm q ∈ D := (hD _).mp (by simpa using hq)
    have h := hH.monotone (hf hq')
    rw [← he _ hq', ← he _ hp, e.apply_symm_apply] at h
    exact h

/-- Pull back a measurable estimator along the parameter equivalence.
No choice of maximizer needs to be canonical when the maximum is nonunique. -/
noncomputable def normalizeEstimator {Ω Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace Θ]
    (e : Θ ≃ Θ) (he : Measurable e.symm) (m : EstimatorSequence Ω Θ) :
    EstimatorSequence Ω Θ where
  estimate n w := e.symm (m.estimate n w)
  measurable_estimate n := he.comp (m.measurable_estimate n)

/-- Transfer probability of global maximization, for arbitrary random
criteria. A positive likelihood multiplier and a log likelihood shift
are both instances of the increasing map H. -/
theorem normalize_maximizes {Ω Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace Θ]
    {P : Measure Ω} (e : Θ ≃ Θ) (he : Measurable e.symm) (D : Set Θ)
    (hD : ∀ p, e p ∈ D ↔ p ∈ D)
    (m : EstimatorSequence Ω Θ) (f g : ℕ → Ω → Θ → ℝ)
    (H : ℕ → Ω → ℝ → ℝ) (hH : ∀ n w, StrictMono (H n w))
    (h : ∀ n w p, p ∈ D → g n w (e p) = H n w (f n w p))
    (hmax : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ D ∧
      IsMaxOn (g n w) D (m.estimate n w))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬ ((normalizeEstimator e he m).estimate n w ∈ D ∧
      IsMaxOn (f n w) D ((normalizeEstimator e he m).estimate n w))}) atTop (𝓝 0) := by
  apply hmax.congr
  intro n
  apply congrArg (fun S : Set Ω ↦ P S)
  ext w
  change (¬ (m.estimate n w ∈ D ∧ IsMaxOn (g n w) D (m.estimate n w))) ↔
    ¬ (e.symm (m.estimate n w) ∈ D ∧ IsMaxOn (f n w) D (e.symm (m.estimate n w)))
  have hm := hD (e.symm (m.estimate n w))
  rw [e.apply_symm_apply] at hm
  apply not_congr
  constructor
  · rintro ⟨hp,hpmax⟩
    refine ⟨hm.mp hp, (maxOn_equiv e hD (f n w) (g n w) (H n w) (hH n w)
      (h n w) (hm.mp hp)).mp ?_⟩
    rwa [e.apply_symm_apply]
  · rintro ⟨hp,hpmax⟩
    refine ⟨hm.mpr hp,?_⟩
    have h' := (maxOn_equiv e hD (f n w) (g n w) (H n w) (hH n w)
      (h n w) hp).mpr hpmax
    rwa [e.apply_symm_apply] at h'

/-- Generic transport of a summed log likelihood under a constant
single-observation shift. The shift is immaterial to global maxima. -/
theorem finLogLikelihood_affine {Θ : Type*} {n : ℕ} (e : Θ → Θ)
    (logDensity : ℝ → Θ → ℝ) (x : Fin n → ℝ) (μ σ : ℝ)
    (h : ∀ y p, logDensity (affine μ σ y) (e p) = logDensity y p - Real.log σ)
    (p : Θ) :
    finLogLikelihood logDensity (fun i ↦ affine μ σ (x i)) (e p) =
      finLogLikelihood logDensity x p - (n : ℝ)*Real.log σ := by
  simp [finLogLikelihood,h,Finset.sum_sub_distrib]

/-- Consistency in the standardized endpoint coordinate transfers back
to the original positive endpoint. -/
theorem endpoint_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (b : ℕ → Ω → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (h : Consistent P (fun n w ↦ b n w/σ) 1) :
    Consistent P b σ := by
  rw [Consistent, tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  refine (h (ε/σ) (div_pos hε hσ)).congr fun n ↦ ?_
  apply congrArg (fun S : Set Ω ↦ P S)
  ext w
  change ε/σ ≤ ‖b n w/σ-1‖ ↔ ε ≤ ‖b n w-σ‖
  rw [Real.norm_eq_abs, Real.norm_eq_abs, show b n w/σ-1 = (b n w-σ)/σ by field_simp,
    abs_div, abs_of_pos hσ, div_le_div_iff_of_pos_right hσ]

/-- Any limit law of normalized endpoint errors transports by multiplication
by the true scale. The limit random variable need not be Gaussian. -/
theorem endpoint_limit {Ω Λ : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (b : ℕ → Ω → ℝ) (r : ℕ → ℝ) {σ : ℝ} (hσ : 0 < σ) (U : Λ → ℝ)
    (h : TendstoInDistribution (fun n w ↦ r n * (b n w / σ - 1))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n * (b n w - σ))
      atTop (fun w ↦ σ*U w) (fun _ ↦ P) Q := by
  have hm := h.continuous_comp (g := fun x : ℝ ↦ σ*x) (by fun_prop)
  refine hm.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  dsimp
  field_simp

/-- Mixed-rate endpoint and invariant nuisance transport, with the
second coordinate already scaled at its own rate. -/
theorem endpoint_joint_limit {Ω Λ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [TopologicalSpace E] [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (b : ℕ → Ω → ℝ) (z : ℕ → Ω → E) (r : ℕ → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (U : Λ → ℝ × E)
    (h : TendstoInDistribution (fun n w ↦ (r n * (b n w / σ - 1), z n w))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ (r n * (b n w - σ), z n w))
      atTop (fun w ↦ (σ*(U w).1, (U w).2)) (fun _ ↦ P) Q := by
  have hm := h.continuous_comp (g := fun x : ℝ × E ↦ (σ*x.1,x.2)) (by fun_prop)
  refine hm.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  apply Prod.ext
  · change σ*(r n * (b n w/σ-1)) = r n*(b n w-σ)
    field_simp
  · rfl

end Asymptotics.Equivariance

end
