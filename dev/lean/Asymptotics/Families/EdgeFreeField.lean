module

public import Asymptotics.Families.EdgeContactField
public import Asymptotics.Families.EdgeHardPath

set_option linter.style.header false

/-! # A common limit for two likelihood branches with a vector score

Augment the crossing marks by the hinge sum to recover the capped first
depth. The two branches can have different compact parameter spaces.
Both use the same Gaussian vector and the same configuration of points.

## Deviations

Only the approximating score fields occur here. The two remainders can
be controlled separately in probability without any independence.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem paired_error {X Y : Type*} [NormedAddCommGroup X] [NormedAddCommGroup Y]
    {x : ℕ → Ω → X} {y : ℕ → Ω → Y} (hx : TendstoInMeasure P x atTop 0)
    (hy : TendstoInMeasure P y atTop 0) :
    TendstoInMeasure P (fun n ω ↦ ((0 : ℝ), x n ω, y n ω)) atTop 0 := by
  rw [tendstoInMeasure_iff_norm] at hx hy ⊢
  intro ε he
  have h := (hx ε he).add (hy ε he)
  simp only [Pi.zero_apply, sub_zero, zero_add] at h ⊢
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  simp only [Prod.norm_def, norm_zero, le_max_iff, not_le.mpr he, false_or, Set.ofPred_or]
  exact measure_union_le _ _

variable {m : ℕ} {T U : Type*} [MetricSpace T] [MetricSpace U]
  [CompactSpace T] [CompactSpace U] {D A : T → ℝ}

local notation "E" => EuclideanSpace ℝ (Fin m)
local notation "op" => Matrix.toEuclideanCLM (n := Fin m) (𝕜 := ℝ)

noncomputable def freeField (B : ℝ) (J : Matrix (Fin m) (Fin m) ℝ)
    (η : C(T, E)) (κ : C(U, E)) (hD : Continuous D) (hA : Continuous A)
    (z : C(T ⊕ unitInterval, ℝ) × E) : ℝ × C(T, ℝ) × C(U, ℝ) :=
  let y := firstRead B (hingePart z.1)
  (y, field J η hD hA (markPart z.1, z.2),
    field J κ (continuous_const (y := y)) (continuous_const (y := 0)) (0, z.2))

omit [CompactSpace U] in
theorem freeField_cont (B : ℝ) (J : Matrix (Fin m) (Fin m) ℝ)
    (η : C(T, E)) (κ : C(U, E)) (hD : Continuous D) (hA : Continuous A) :
    Continuous (freeField B J η κ hD hA) := by
  have hy := (firstRead_cont B).comp ((hingePart_cont T).comp
    (continuous_fst (Y := E)))
  refine hy.prodMk (Continuous.prodMk
    ((field_cont J η hD hA).comp
      (((markPart_cont T).comp continuous_fst).prodMk continuous_snd)) ?_)
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun p : (C(T ⊕ unitInterval, ℝ) × E) × U ↦
    firstRead B (hingePart p.1.1) - 0 - (0 : ℝ) + ⟪p.1.2, κ p.2⟫ -
      ⟪op J (κ p.2), κ p.2⟫ / 2)
  have hz : Continuous (fun p : (C(T ⊕ unitInterval, ℝ) × E) × U ↦
      firstRead B (hingePart p.1.1)) := hy.comp continuous_fst
  fun_prop

variable {L : ℝ → ℝ → ℝ} {c v R : ℝ} {f : ℝ → EuclideanSpace ℝ (Fin m)}
  {J : Matrix (Fin m) (Fin m) ℝ}

theorem Family.free_field_limit [IsProbabilityMeasure P] (h : Family L c v)
    (s : IIDSample P (halfLaw (L v) c)) (hs : ScoreMoments (halfLaw (L v) c) f J)
    (hR : 0 < R) (η : C(T, E)) (κ : C(U, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ c * R) :
    let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
    let _ := compound_probability (c := c) hR
      (augment_cont c R (crossingMark_cont c h.joint hD hA continuous_const ha
        (fun _ ↦ h.shape))).measurable
    TendstoInDistribution
      (fun n ω ↦ (capDepth s c R n ω,
        field J η hD hA (markPath s g n ω, normalizedScore s f n ω),
        field J κ (continuous_const (y := capDepth s c R n ω)) (continuous_const (y := 0))
          (0, normalizedScore s f n ω))) atTop
      (freeField (c * R) J η κ hD hA) (fun _ ↦ P)
      ((compound c R (augment c R g)).prod (multivariateGaussian 0 J)) := by
  have hg := crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
  have hz (x : ℝ) (hx : R < x) :=
    crossingMark_zero h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
      h.peak h.zero hcap hx
  let _ := compound_probability (c := c) hR (augment_cont c R hg).measurable
  have hw := (h.marked_joint s hs hR (augment_cont c R hg)
    (augment_zero h.peak hR hz)).continuous_comp (freeField_cont (c * R) J η κ hD hA)
  simp only [Function.comp_def, freeField, markPart_markPath, capDepth_eq] at hw
  exact hw

end Asymptotics.ThinEdge
