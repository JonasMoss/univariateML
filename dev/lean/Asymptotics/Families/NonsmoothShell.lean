module

public import Asymptotics.Chaining.Shell

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {d : ℕ} {X : Type*} [MeasurableSpace X] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)

open Matrix

/-- A nonsmooth likelihood with a quadratic expected criterion and an
almost-everywhere vanishing sixth-moment residual Lipschitz envelope has
the same local comparison theorem as a smooth score field.
Consistency is separate; no sample Hessian is assumed. -/
theorem nonsmooth_mle_limit_of_envelope_six
    {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (p : InteriorPoint V) (ℓ : X → V → ℝ) (score : X → V)
    (I : Matrix (Fin d) (Fin d) ℝ) (moments : ScoreMoments ν score I)
    (hscoreLp : MemLp score 2 ν)
    {ρ : ℝ} (hρ : 0<ρ) (hball : Metric.closedBall p.truth ρ ⊆ p.domain)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hcont : ∀ x, ContinuousOn (ℓ x) (Metric.closedBall p.truth ρ))
    (B : X → ℝ) (hB : MemLp B 6 ν)
    (Br : ℝ → X → ℝ)
    (hm : ∀ r, 0<r → r≤ρ → Measurable (Br r))
    (hnon : ∀ r x, 0≤Br r x)
    (hbound : ∀ r, 0<r → r≤ρ → ∀ x, Br r x≤|B x|)
    (hlim : ∀ᵐ x ∂ν, Tendsto (fun r ↦ Br r x) (𝓝[>] 0) (𝓝 0))
    (hlip : ∀ r, 0<r → r≤ρ → ∀ x q q',
      q∈Metric.closedBall p.truth r → q'∈Metric.closedBall p.truth r →
      |ℓ x q-ℓ x q'-⟪score x,q-q'⟫|≤Br r x*‖q-q'‖)
    (hmean : ∀ ε>0, ∃ δ>0, ∀ h : V, ‖h‖≤ρ → ‖h‖<δ →
      |(∫ x, shellResidual ℓ score p.truth h x ∂ν) +
        ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I h,h⟫/2|≤ε*‖h‖^2)
    (hd : 0<d) (hd6 : d<6) (sample : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p.truth)
    (hmax : NearLocal.NearMaximizes sample ℓ p.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate p.truth n w -
      Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ (normalizedScore sample score n w))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p.truth ∧ Efficient P m.estimate p.truth I := by
  let op := Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp moments.posDef.isUnit
  have hmid (x : V) : op I (op I⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op I⁻¹ (op I x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  obtain ⟨L,hL,hLlim,hfields⟩ := shell_fields_of_residual_envelope 6 (by decide) hρ ℓ score
    hℓ moments.measurable_score hcont B hB Br hm hnon hbound hlim hlip
  have hsym (x y : V) : ⟪J x,y⟫ = ⟪J y,x⟫ :=
    (information_inner_comm moments.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪J x,x⟫ := by
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := moments.posDef.dotProduct_mulVec_pos hne
    change 0<⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh
  let H : ShellLocalLikelihood 6 ν p ℓ score J :=
    ⟨⟨ρ,hρ,hball,moments.measurable_score,hscoreLp,moments.centered,hmean,hsym,hpos⟩,L,hL,hLlim,
      fun r hr hrρ ↦ (hfields r hr hrρ).1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.2.1,
      fun r hr hrρ ↦ (hfields r hr hrρ).2.2.2,by decide⟩
  exact H.efficient_near_mle_limit sample (H.peelingBound hd hd6 sample) m I moments rfl hc hmax

end Asymptotics.Chaining
end
