module

public import Asymptotics.Families.EdgeJoint

set_option linter.style.header false

/-! # Compact limit of the empirical edge and quadratic bulk field

We add the linear join and width terms and a quadratic score contrast
to the process of crossing penalties. The result is a weak limit in
the uniform topology on a compact trial space.

## Deviations

This is the approximating field. The uniform error against the actual
likelihood needs a separate bulk expansion. Widths and shapes are
positive throughout the compact parameter space.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Filter RealInnerProductSpace
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

variable {m : ℕ} {T : Type*} [MetricSpace T] [CompactSpace T]
  {D A u : T → ℝ}
local notation "E" => EuclideanSpace ℝ (Fin m)
local notation "op" => Matrix.toEuclideanCLM (n := Fin m) (𝕜 := ℝ)

noncomputable def field (J : Matrix (Fin m) (Fin m) ℝ) (η : C(T, E))
    (hD : Continuous D) (hA : Continuous A) (z : C(T, ℝ) × E) : C(T, ℝ) where
  toFun t := D t - A t - z.1 t + ⟪z.2, η t⟫ - ⟪op J (η t), η t⟫ / 2
  continuous_toFun := by fun_prop

theorem field_cont (J : Matrix (Fin m) (Fin m) ℝ) (η : C(T, E))
    (hD : Continuous D) (hA : Continuous A) :
    Continuous (field J η hD hA) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : (C(T, ℝ) × E) × T ↦
    D z.2 - A z.2 - z.1.1 z.2 + ⟪z.1.2, η z.2⟫ - ⟪op J (η z.2), η z.2⟫ / 2)
  fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {c v R : ℝ} {S : ℝ → EuclideanSpace ℝ (Fin m)} {J : Matrix (Fin m) (Fin m) ℝ}

omit [IsProbabilityMeasure P] [CompactSpace T] in
theorem field_apply (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (η : C(T, E)) (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t) (n : ℕ) (ω : Ω) (t : T) :
    field J η hD hA (markPath s (crossingMark c h.joint hD hA hu ha hv) n ω,
      normalizedScore s S n ω) t =
    empirical (L (u t)) (depths s c n ω) (D t) (A t) + ⟪normalizedScore s S n ω, η t⟫ -
      ⟪op J (η t), η t⟫ / 2 := by
  simp only [field, markPath, ContinuousMap.coe_mk, ContinuousMap.sum_apply, crossingMark,
    empirical, depths, mul_assoc]
  rfl

theorem Family.field_limit (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hs : ScoreMoments (halfLaw (L v) c) S J) (hR : 0 < R)
    (η : C(T, E)) (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t) (hcap : ∀ t, D t ≤ c * R) :
    let g := crossingMark c h.joint hD hA hu ha hv
    let _ := compound_probability (c := c) hR
      (crossingMark_cont c h.joint hD hA hu ha hv).measurable
    TendstoInDistribution
      (fun n ω ↦ field J η hD hA (markPath s g n ω, normalizedScore s S n ω)) atTop
      (field J η hD hA) (fun _ ↦ P) ((compound c R g).prod (multivariateGaussian 0 J)) := by
  let _ := compound_probability (c := c) hR
    (crossingMark_cont c h.joint hD hA hu ha hv).measurable
  exact (h.crossing_joint s hs hR hD hA hu ha hv hcap).continuous_comp (field_cont J η hD hA)

end Asymptotics.ThinEdge
