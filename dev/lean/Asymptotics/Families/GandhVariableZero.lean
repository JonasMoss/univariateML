module

public import Asymptotics.Families.GandhVariableProjection

/-!
# Tukey skew and shape estimates at zero tail

Lift observations to the standard normal sample. A fitted tail gives
the one-sided Gaussian projection, with half of its tail mass at zero.
Holding the tail at zero leaves a genuine Gaussian skew limit even
when the endpoint of support moves with the fitted coefficients.

## Deviations

Median and scale are held. Freeing either together with skew at a
fixed zero tail leads to an unbounded likelihood, so those cases
provide no global maximum-likelihood estimator.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable.Boundary

noncomputable section

variable {p q u v : E} {x z : ℝ}

open RealInnerProductSpace Asymptotics.Held
open GandhBoundary (N obs)

variable {d : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {r : P4} {A : Set P4}

omit [IsProbabilityMeasure P] in
theorem lifted_max (e : Fin d ↪ Fin 4) (hs : Slice r A e) (ha : A ⊆ domain)
    (s : IIDSample P (ν r)) (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood A m)
    (t : IIDSample P N) (h : ∀ᵐ ω ∂P, ∀ i, quantile r (t.obs i ω) = s.obs i ω) :
    Maximizes (unpack r) e t (extract e r) (projected e m) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [h] with ω hω
  intro hb hx
  apply hb
  have he : unpack r + includeCoordinates e
      ((projected e m).estimate n ω - extract e r) = unpack (m.estimate n ω) :=
    hs.recover _ hx.1
  have ho : quantile (pack (unpack r)) ∘ obs t n ω = fun i : Fin n ↦ s.obs i ω :=
    funext fun i ↦ hω i
  rw [Best, he, ho, pack_unpack]
  refine ⟨ha hx.1, fun b hq ↦ hx.2 ?_⟩
  have hz := hs.held (b + extract e r)
  simp only [liftBlock, chart, add_sub_cancel_right] at hz
  exact hz hq

def BoundaryFit (_s : IIDSample P (ν r)) (e : Fin d ↪ Fin 4)
    (m : EstimatorSequence Ω P4) : Prop :=
  Consistent P m.estimate r ∧
    ProjectedLimit P (unpack r) e (extract e r) (projected e m)

def NormalFit (_s : IIDSample P (ν r)) (e : Fin d ↪ Fin 4)
    (m : EstimatorSequence Ω P4) : Prop :=
  Consistent P m.estimate r ∧
    Efficient P (projected e m).estimate (extract e r) (matrix (unpack r) e)

theorem limit (hp : r ∈ domain) (ht : r.1.2 = 0) (e : Fin d ↪ Fin 4)
    (hs : Slice r A e) (ha : A ⊆ domain)
    (s : IIDSample P (ν r)) (m : EstimatorSequence Ω P4)
    (hc : Consistent P m.estimate r)
    (hm : StrongCriterion.Maximizes s likelihood A m) : BoundaryFit s e m := by
  obtain ⟨t, hl⟩ := GandhBoundary.lift (r := r.1) (g := r.2) hp ht s
  exact ⟨hc, asymptotic (p := unpack r) hp ht e t _ _ (projected_consistent e m hc)
    (lifted_max e hs ha s m hm t hl)⟩

theorem normal_zero (e : Fin d ↪ Fin 4) (he : ∀ j, e j ≠ 2) : normal e = 0 := by
  ext j
  rw [normal, includeCoordinates_adjoint_apply]
  simp [he j]

theorem normal_fit (e : Fin d ↪ Fin 4) (he : ∀ j, e j ≠ 2) (s : IIDSample P (ν r))
    (m : EstimatorSequence Ω P4) (h : BoundaryFit s e m) : NormalFit s e m := by
  obtain ⟨hc, hd, hl⟩ := h
  rw [project_id _ (normal_zero e he)] at hl
  exact ⟨hc, hd, hl⟩

/-- Skew alone free, tail fixed at its origin. -/
theorem skew_only_limit (hp : r ∈ domain) (ht : r.1.2 = 0) (s : IIDSample P (ν r))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (allowed r {r.1.2}) m) :
    NormalFit s skewOnly m := by
  have hc := GandhSkew.consistent hp s isClosed_singleton rfl m hm
  exact normal_fit _ (by intro j; fin_cases j; decide) s m
    (limit hp ht skewOnly (slice_skew r) (fun _ h ↦ h.1.1) s m hc hm)

/-- Both shapes free, with the tail constrained to be nonnegative. -/
theorem shapes_limit (hp : r ∈ domain) (ht : r.1.2 = 0) (s : IIDSample P (ν r))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (allowed r univ) m) :
    BoundaryFit s tailSkew m := by
  have hc := GandhSkew.consistent hp s isClosed_univ trivial m hm
  exact limit hp ht tailSkew (slice_shapes r) (fun _ h ↦ h.1.1) s m hc hm

theorem tail_coordinate (a : Block 2) : ⟪normal tailSkew, a⟫ = a 0 := by
  rw [normal_inner]
  exact includeCoordinates_free tailSkew a 0

/-- The limiting mass at the boundary is one half. -/
theorem tail_atom (hp : pack p ∈ domain) :
    ((multivariateGaussian 0 (matrix p tailSkew)⁻¹).map
      (fun a : Block 2 ↦ project p tailSkew a 0)) {0} = 1 / 2 := by
  have hn : normal tailSkew ≠ 0 := by
    intro h
    have he := tail_coordinate (EuclideanSpace.single 0 1)
    simp [h] at he
  have h := Face.gaussian_information_coordinate
    (Matrix.posDef_inv_iff.mpr (block hp tailSkew).posDef).posSemidef (normal tailSkew)
  have he : (fun a : Block 2 ↦ project p tailSkew a 0) =
      (fun x : ℝ ↦ max 0 x) ∘ (fun a : Block 2 ↦ ⟪normal tailSkew, a⟫) := by
    funext a
    rw [← tail_coordinate, tail_projection hp, Function.comp_apply]
  rw [he, ← Measure.map_map (by fun_prop) (by fun_prop), h.map_eq]
  exact Face.gaussian_censored_atom _ (Real.toNNReal_pos.mpr (normal_pos hp hn)).ne'
end
end Asymptotics.GandhVariable.Boundary
end
