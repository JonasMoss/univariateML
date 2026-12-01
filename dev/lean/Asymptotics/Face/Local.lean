module

public import Asymptotics.Face.Likelihood

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # The consistent, possibly nonconcave route -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

/-- The second-order remainder also controls feasible displacements in an
ordinary neighborhood of the truth, on a scale relative to their square. -/
@[expose] def RelativeExpansion (P : Measure Ω) (D : ℕ → Set E) (A : ℕ → Ω → E → ℝ)
    (J : E →L[ℝ] E) (U : ℕ → Ω → E) (k : ℝ) : Prop :=
  ∃ r > 0, Tendsto (fun n ↦ P {ω | ∃ h ∈ D n, 0 < ‖h‖ ∧ ‖h‖ ≤ scale n * r ∧
    k / 4 * ‖h‖ ^ 2 ≤ |A n ω h - criterion J (U n ω) h|}) atTop (𝓝 0)

theorem bounded_of_consistent {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hp : p ∈ D) {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} (hU : BoundedInProbability P U)
    (hexp : RelativeExpansion P (localDomain D p) (contrast sample ℓ p) J U H.curvature)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hcons : Consistent P m.estimate p) :
    BoundedInProbability P (rootNError m.estimate p) := by
  intro η hη
  have hquarter : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨S, hS, hu⟩ := hU (η / 4) hquarter
  obtain ⟨r, hr, he⟩ := hexp
  let R := 4 * S / H.curvature
  let A := contrast sample ℓ p
  let B := localDomain D p
  let M := rootNError m.estimate p
  refine ⟨R, div_nonneg (by positivity) H.positive.le, ?_⟩
  have hc := (tendstoInMeasure_iff_norm.mp hcons) r hr
  filter_upwards [hu, he.eventually (Iio_mem_nhds hquarter),
    hc.eventually (Iio_mem_nhds hquarter),
    (minimizes_local hmax).eventually (Iio_mem_nhds hquarter),
    eventually_gt_atTop (0 : ℕ)] with n hnU hnE hnC hnM hn
  let S₁ := {ω | S < ‖U n ω‖}
  let S₂ := {ω | ∃ h ∈ B n, 0 < ‖h‖ ∧ ‖h‖ ≤ scale n * r ∧
    H.curvature / 4 * ‖h‖ ^ 2 ≤ |A n ω h - criterion J (U n ω) h|}
  let S₃ := {ω | r ≤ ‖m.estimate n ω - p‖}
  let S₄ := {ω | ¬ (M n ω ∈ B n ∧ IsMinOn (A n ω) (B n) (M n ω))}
  have hs : {ω | R < ‖M n ω‖} ⊆ S₁ ∪ S₂ ∪ S₃ ∪ S₄ := by
    intro ω hw
    by_contra hh
    simp only [mem_union, not_or] at hh
    let x := M n ω
    have hx : R < ‖x‖ := hw
    have hxpos : 0 < ‖x‖ := (div_nonneg (by positivity) H.positive.le).trans_lt hx
    have hxsmall : ‖x‖ ≤ scale n * r := by
      change ‖Real.sqrt (n : ℝ) • (m.estimate n ω - p)‖ ≤ _
      rw [norm_smul, ← scale_eq hn, Real.norm_of_nonneg (scale_pos n).le]
      exact mul_le_mul_of_nonneg_left (le_of_lt (not_le.mp hh.1.2)) (scale_pos n).le
    have hmin := not_not.mp hh.2
    have hAx : A n ω x ≤ 0 :=
      (hmin.2 (zero_mem_local D p hp n)).trans (by simp [A, contrast])
    have herror := (abs_lt.mp (lt_of_not_ge
      (fun h ↦ hh.1.1.2 ⟨x, hmin.1, hxpos, hxsmall, h⟩))).1
    have hlin := (real_inner_le_norm (U n ω) x).trans
      (mul_le_mul_of_nonneg_right (le_of_not_gt hh.1.1.1) (norm_nonneg _))
    have hq := H.lower x
    have hhx := mul_lt_mul_of_pos_right ((div_lt_iff₀ H.positive).mp hx) hxpos
    have hhx' : 4 * (S * ‖x‖) < H.curvature * ‖x‖ ^ 2 := by nlinarith only [hhx]
    unfold criterion at herror
    linarith
  calc
    _ ≤ P (S₁ ∪ S₂ ∪ S₃ ∪ S₄) := measure_mono hs
    _ ≤ P S₁ + P S₂ + P S₃ + P S₄ :=
      (measure_union_le _ _).trans (add_le_add_left
        ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)) _)
    _ < η := by
      have ht := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hnU hnE) hnC) hnM
      have eq : η / 4 + η / 4 + η / 4 + η / 4 = η := by
        calc
          _ = (η / 4) * 4 := by ring
          _ = η := ENNReal.div_mul_cancel (by norm_num) (by norm_num)
      exact eq ▸ ht

/-- The local, possibly nonconcave route uses consistency to enter the
neighborhood where the relative one-sided quadratic estimate applies. -/
theorem local_mle_limit {sample : IIDSample P ν} {ℓ : X → E → ℝ}
    {D : Set E} {p : E} (hd : Convex ℝ D) (hp : p ∈ D)
    {J : E →L[ℝ] E} (H : Information J)
    {U : ℕ → Ω → E} {Z : Ω' → E}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain D p) (contrast sample ℓ p) J U)
    (hrel : RelativeExpansion P (localDomain D p) (contrast sample ℓ p) J U H.curvature)
    (m : EstimatorSequence Ω E) (hmax : MaximizesInProbability sample ℓ D m)
    (hcons : Consistent P m.estimate p)
    (hℓm : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p) P) :
    let b := argmax (C := tangent D p) isClosed_closure (zero_mem_tangent D p hp) H
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInDistribution
      (fun n ω ↦ 2 * (sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω p))
      atTop (fun ω ↦ -2 * criterion J (Z ω) (b (Z ω))) (fun _ ↦ P) Q :=
  (mle_limit hd hp H hCLT hexp m hmax
    (bounded_of_consistent hp H (boundedInProbability_of_limit hCLT) hrel m hmax hcons) hℓm).2

end Asymptotics.Face

end
