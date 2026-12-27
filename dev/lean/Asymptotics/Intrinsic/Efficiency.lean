module

public import Asymptotics.Intrinsic.SquareModulus
public import Asymptotics.Held.ProjectionCLT

import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-! # Reported root limits as inverse-information efficiency

## Deviations

The reported space is Euclidean. The target matrix is identified through
its bilinear form. The limit is for a fixed truth and finite dimension.
-/
@[expose] public section
open MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace Matrix
namespace Asymptotics.Intrinsic
variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
variable {m : ℕ → Ω → EuclideanSpace ℝ (Fin d)} {p : EuclideanSpace ℝ (Fin d)}
    {I : Matrix (Fin d) (Fin d) ℝ}

/-- The existing score projection becomes the inverse factor when the
ambient information is identity and the factor is onto. -/
theorem efficient_of_factor {k : ℕ} (B : V ≃L[ℝ] (EuclideanSpace ℝ (Fin k)))
    (hg : ∀ u v : V, ⟪op I u,v⟫ = ⟪B u,B v⟫)
    (ht : TendstoInDistribution (rootNError m p) atTop B.symm (fun _ ↦ P)
      (multivariateGaussian (0 : (EuclideanSpace ℝ (Fin k))) 1)) :
    Efficient P m p I := by
  let A := B.toContinuousLinearMap
  have hi : Function.Injective A := B.injective
  have he : I = Held.information A 1 := by
    apply (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)).injective
    change op I = op (Held.information A 1)
    rw [Held.information_operator,map_one]
    apply ContinuousLinearMap.ext
    intro u
    apply ext_inner_right ℝ
    intro v
    rw [hg,ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    rfl
  rw [he]
  have hpos := Held.information_posDef hi
    (show (1 : Matrix (Fin k) (Fin k) ℝ).PosDef from Matrix.PosDef.one)
  have hb : (⇑B.symm) = ⇑(Held.scoreLimitMap A 1) := by
    funext z
    obtain ⟨v,rfl⟩ := B.surjective z
    rw [B.symm_apply_apply]
    have h := Held.op_inv_left hpos v
    rw [Held.information_operator] at h
    exact h.symm
  have hl := Held.map_scoreLimitGaussian A hi
    (show (1 : Matrix (Fin k) (Fin k) ℝ).PosDef from Matrix.PosDef.one)
  rw [inv_one] at hl
  refine ⟨hpos, ht.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert ht.tendsto using 2
  simp only [hb,hl,Measure.map_id]

section
variable {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
    {θ : EuclideanSpace ℝ (Fin d)} {q : X → ℝ} {Q : Set (X → ℝ)}
    {f : EuclideanSpace ℝ (Fin d) → X → ℝ}

private theorem RootPatch.efficient_of_limit [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    (H : RootPatch μ q Q f) (hz : f 0 = q)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(q x))) 0)
    (hgram : ∀ u v : V, ⟪op I u,v⟫ =
      ∫ x, pointDerivative q f x u * pointDerivative q f x v ∂μ)
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    {k : ℕ} (B : V ≃L[ℝ] EuclideanSpace ℝ (Fin k))
    (J : EuclideanSpace ℝ (Fin k) →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hd : HasFDerivAt (fun h ↦ chord μ q (f h))
      (J.toContinuousLinearMap.comp B.toContinuousLinearMap) 0)
    (ht : TendstoInDistribution (rootNError m θ) atTop B.symm (fun _ ↦ P)
      (multivariateGaussian (0 : EuclideanSpace ℝ (Fin k)) 1)) :
    Efficient P m θ I := by
  refine efficient_of_factor B ?_ ht
  obtain ⟨A,hv,hder⟩ := H.linearize hz hdiff (fun q h ↦ (hq q h).1)
  have hA := FirstChart.dqm_of_patch hz hv hder H
    (fun q h ↦ ⟨(hq q h).2.1,(hq q h).2.2.1⟩)
  have he := hA.unique hd
  intro u v
  rw [hgram, ← J.inner_map_map]
  change _ = ⟪(J.toContinuousLinearMap.comp B.toContinuousLinearMap) u,
    (J.toContinuousLinearMap.comp B.toContinuousLinearMap) v⟫
  rw [← he,L2.inner_def]
  apply integral_congr_ae
  filter_upwards [hv u,hv v] with x hu hw
  rw [Real.inner_apply,hu,hw,mul_comm]

/-- A pointwise root calculation gives the usual inverse-information limit
for the reported MLE. The chart takes increments about the truth. -/
theorem RootPatch.efficient [SecondCountableTopology (Lp ℝ 2 μ)]
    (H : RootPatch μ q Q f) (hz : f 0 = q)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(q x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative q f x v = 0) → v = 0)
    (hgram : ∀ u v : V, ⟪op I u,v⟫ =
      ∫ x, pointDerivative q f x u * pointDerivative q f x v ∂μ)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (q x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (hvc : ∃ a : ℝ, 0 < a ∧ ∃ d : ℕ,
      VCSubgraph (fun y : Metric.closedBall (0:V) a ↦ fun x ↦ √(f y.val x)) d)
    (hcons : Consistent P m θ)
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S q Q n ω (f (m n ω - θ)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    Efficient P m θ I := by
  borelize (↥(Lp ℝ 2 μ))
  have hc : TendstoInMeasure P (fun n ω ↦ m n ω - θ) atTop (fun _ ↦ 0) := by
    unfold Consistent at hcons
    rw [tendstoInMeasure_iff_norm] at hcons ⊢
    simpa only [sub_zero] using hcons
  obtain ⟨B,J,hd,ht⟩ := H.parameterLimit hz hdiff hrank hl hq S hvc hc hf
    (fun n ↦ (hm n).sub_const θ)
  exact H.efficient_of_limit hz hdiff hgram hq B J hd ht

/-- The two-point condition gives the same reported efficiency conclusion. -/
theorem SquareModulus.efficient [SecondCountableTopology (Lp ℝ 2 μ)]
    (H : SquareModulus μ f) (hz : f 0 = q)
    (hin : ∃ b : ℝ, 0 < b ∧ ∀ y, ‖y‖ ≤ b → f y ∈ Q)
    (hdiff : ∀ᵐ x ∂μ, DifferentiableAt ℝ (fun h ↦ 2 * (√(f h x) - √(q x))) 0)
    (hrank : ∀ v, (∀ᵐ x ∂μ, pointDerivative q f x v = 0) → v = 0)
    (hgram : ∀ u v : V, ⟪op I u,v⟫ =
      ∫ x, pointDerivative q f x u * pointDerivative q f x v ∂μ)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (q x))
    (hq : ∀ q ∈ Q, Measurable q ∧ Integrable q μ ∧ (∀ x, 0 ≤ q x) ∧ (∫ x, q x ∂μ) = 1)
    (S : IIDSample P ν)
    (hcons : Consistent P m θ)
    (hf : ∀ a η : ℝ, 0 < a → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S q Q n ω (f (m n ω - θ)) a} < η)
    (hm : ∀ n, AEMeasurable (m n) P) :
    Efficient P m θ I := by
  borelize (↥(Lp ℝ 2 μ))
  have hc : TendstoInMeasure P (fun n ω ↦ m n ω - θ) atTop (fun _ ↦ 0) := by
    unfold Consistent at hcons
    rw [tendstoInMeasure_iff_norm] at hcons ⊢
    simpa only [sub_zero] using hcons
  obtain ⟨B,J,hd,ht⟩ := H.parameterLimit hz hin hdiff hrank hl hq S hc hf
    (fun n ↦ (hm n).sub_const θ)
  exact (H.patch hz hin (fun q h ↦ (hq q h).2.2.1)).efficient_of_limit hz hdiff hgram hq B J hd ht
end
end Asymptotics.Intrinsic
