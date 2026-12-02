module

public import Asymptotics.Equivariance.Affine
import Mathlib.Analysis.Normed.Operator.Basic

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped BigOperators ENNReal

namespace Asymptotics.Equivariance

/-- Parameter equivariance with any invariant shape parameter. The domain
may impose arbitrary additional restrictions invariant under this map. -/
noncomputable def locationScaleEquiv (K : Type*) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    (ℝ × ℝ × K) ≃ (ℝ × ℝ × K) where
  toFun p := (affine μ σ p.1, σ*p.2.1, p.2.2)
  invFun p := (normalize μ σ p.1, p.2.1/σ, p.2.2)
  left_inv p := by
    apply Prod.ext (normalize_affine μ hσ p.1)
    apply Prod.ext
    · field_simp
    · rfl
  right_inv p := by
    apply Prod.ext (affine_normalize μ hσ p.1)
    apply Prod.ext
    · field_simp
    · rfl

/-- Actual density, not its totalized real log, so support zeros are
retained. The scale is restricted by the parameter domain. -/
@[expose] noncomputable def locationScaleDensity {K : Type*}
    (g : K → ℝ → ℝ) (x : ℝ) (p : ℝ × ℝ × K) : ℝ :=
  g p.2.2 ((x-p.1)/p.2.1) / p.2.1

theorem locationScaleDensity_affine {K : Type*} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : ℝ) (p : ℝ × ℝ × K)
    (hp : 0 < p.2.1) :
    locationScaleDensity g (affine μ σ x) (locationScaleEquiv K μ hσ p) =
      locationScaleDensity g x p / σ := by
  change g p.2.2 ((μ+σ*x-(μ+σ*p.1))/(σ*p.2.1)) / (σ*p.2.1) =
    g p.2.2 ((x-p.1)/p.2.1) / p.2.1 / σ
  have he : (μ+σ*x-(μ+σ*p.1))/(σ*p.2.1) = (x-p.1)/p.2.1 := by
    field_simp
    ring
  rw [he]
  ring

/-- Product likelihood for finite independent observations. -/
@[expose] noncomputable def locationScaleLikelihood {K : Type*} {n : ℕ}
    (g : K → ℝ → ℝ) (x : Fin n → ℝ) (p : ℝ × ℝ × K) : ℝ :=
  ∏ i, locationScaleDensity g (x i) p

theorem locationScaleLikelihood_affine {K : Type*} {n : ℕ} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : Fin n → ℝ) (p : ℝ × ℝ × K)
    (hp : 0 < p.2.1) :
    locationScaleLikelihood g (fun i ↦ affine μ σ (x i)) (locationScaleEquiv K μ hσ p) =
      locationScaleLikelihood g x p / σ^n := by
  unfold locationScaleLikelihood
  simp_rw [locationScaleDensity_affine g μ hσ _ p hp, div_eq_mul_inv,
    Finset.prod_mul_distrib, Finset.prod_const, Finset.card_univ, Fintype.card_fin, inv_pow]

/-- Every global maximizer transfers in both directions; no uniqueness
or existence assumption is hidden in the equivariance statement. -/
theorem locationScale_maxOn {K : Type*} {n : ℕ} (g : K → ℝ → ℝ)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (x : Fin n → ℝ) (D : Set (ℝ × ℝ × K))
    (hD : ∀ p, locationScaleEquiv K μ hσ p ∈ D ↔ p ∈ D)
    (hpos : ∀ p ∈ D, 0 < p.2.1) {p : ℝ × ℝ × K} (hp : p ∈ D) :
    IsMaxOn (locationScaleLikelihood g (fun i ↦ affine μ σ (x i))) D
      (locationScaleEquiv K μ hσ p) ↔ IsMaxOn (locationScaleLikelihood g x) D p :=
  maxOn_equiv (locationScaleEquiv K μ hσ) hD
    (locationScaleLikelihood g x) (locationScaleLikelihood g (fun i ↦ affine μ σ (x i)))
    (fun z ↦ z/σ^n) (fun _ _ h ↦ div_lt_div_of_pos_right h (pow_pos hσ _))
    (fun p hp ↦ locationScaleLikelihood_affine g μ hσ x p (hpos p hp)) hp

/-- Affine transformation of a consistent estimator. The continuous linear
map can scale the location and scale coordinates and leave all others fixed. -/
theorem consistent_affine {Ω E F : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F]
    {P : Measure Ω} {u : ℕ → Ω → E} {p : E}
    (A : E →L[ℝ] F) (b : F) (h : Consistent P u p) :
    Consistent P (fun n w ↦ b+A (u n w)) (b+A p) := by
  rw [Consistent, tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  have hC : 0 < ‖A‖+1 := by positivity
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (h (ε/(‖A‖+1)) (div_pos hε hC)) (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw
  change ε ≤ ‖b+A (u n w)-(b+A p)‖ at hw
  rw [add_sub_add_left_eq_sub, ← map_sub] at hw
  have he := A.le_opNorm (u n w-p)
  change ε/(‖A‖+1) ≤ ‖u n w-p‖
  rw [div_le_iff₀ hC]
  nlinarith [norm_nonneg (u n w-p)]

/-- Arbitrary-rate limit transport under an affine chart. A scalar rate
is sufficient here; for mixed rates apply this to the already scaled
coordinate errors, using the same continuous linear map. -/
theorem affine_limit {Ω Λ E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → E) (p : E) (r : ℕ → ℝ) (A : E →L[ℝ] F) (b : F) (U : Λ → E)
    (h : TendstoInDistribution (fun n w ↦ r n • (u n w-p)) atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n • ((b+A (u n w))-(b+A p)))
      atTop (fun w ↦ A (U w)) (fun _ ↦ P) Q := by
  have hm := h.continuous_comp A.continuous
  refine hm.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  change A (r n • (u n w-p)) = r n • ((b+A (u n w))-(b+A p))
  rw [map_smul, add_sub_add_left_eq_sub, map_sub]

/-- The linear part of the location-scale parameter transformation.
Shape errors are unchanged. -/
noncomputable def locationScaleDelta (E : Type*) [NormedAddCommGroup E]
    [NormedSpace ℝ E] (σ : ℝ) : (ℝ × ℝ × E) →L[ℝ] (ℝ × ℝ × E) where
  toFun p := (σ*p.1, σ*p.2.1, p.2.2)
  map_add' p q := by
    apply Prod.ext
    · change σ*(p.1+q.1) = σ*p.1+σ*q.1
      ring
    · apply Prod.ext
      · change σ*(p.2.1+q.2.1) = σ*p.2.1+σ*q.2.1
        ring
      · rfl
  map_smul' a p := by
    apply Prod.ext
    · change σ*(a*p.1) = a*(σ*p.1)
      ring
    · apply Prod.ext
      · change σ*(a*p.2.1) = a*(σ*p.2.1)
        ring
      · rfl
  cont := by fun_prop

theorem locationScaleEquiv_eq_affine {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) (p : ℝ × ℝ × E) :
    locationScaleEquiv E μ hσ p = (μ,0,0) + locationScaleDelta E σ p := by
  apply Prod.ext
  · rfl
  · apply Prod.ext
    · change σ*p.2.1 = 0+σ*p.2.1
      simp
    · change p.2.2 = 0+p.2.2
      simp

/-- Consistency transfers from the standardized truth (0,1,k). -/
theorem locationScale_consistent {Ω E : Type*} [MeasurableSpace Ω]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E]
    {P : Measure Ω} (u : ℕ → Ω → ℝ × ℝ × E) (k : E)
    (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    (h : Consistent P u (0,1,k)) :
    Consistent P (fun n w ↦ locationScaleEquiv E μ hσ (u n w)) (μ,σ,k) := by
  have hh := consistent_affine (locationScaleDelta E σ) (μ,0,0) h
  refine hh.congr (fun n ↦ ae_of_all _ fun w ↦ (locationScaleEquiv_eq_affine μ hσ _).symm)
    (ae_of_all _ fun w ↦ ?_)
  change (μ+σ*0,0+σ*1,0+k) = (μ,σ,k)
  simp

/-- Any standardized common-rate limit transfers to general truth; the
two location-scale components of the limit are multiplied by σ. -/
theorem locationScale_limit {Ω Λ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Λ]
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Λ} [IsProbabilityMeasure Q]
    (u : ℕ → Ω → ℝ × ℝ × E) (k : E) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ)
    (r : ℕ → ℝ) (U : Λ → ℝ × ℝ × E)
    (h : TendstoInDistribution (fun n w ↦ r n • (u n w-(0,1,k)))
      atTop U (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n • (locationScaleEquiv E μ hσ (u n w)-(μ,σ,k)))
      atTop (fun w ↦ (σ*(U w).1, σ*(U w).2.1, (U w).2.2)) (fun _ ↦ P) Q := by
  have hh := affine_limit u (0,1,k) r (locationScaleDelta E σ) (μ,0,0) U h
  refine hh.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [← locationScaleEquiv_eq_affine μ hσ, ← locationScaleEquiv_eq_affine μ hσ]
  have he : locationScaleEquiv E μ hσ (0,1,k) = (μ,σ,k) := by
    change (μ+σ*0,σ*1,k) = (μ,σ,k)
    simp
  rw [he]

end Asymptotics.Equivariance

end
