module

public import Asymptotics.Families.GandhZeroLimit

/-!
# One-sided Tukey limits with median or scale held

The estimators use the actual two coordinates subject to the prescribed
holds. Information for the fitted coordinates is the principal submatrix
of the joint score covariance and the Gaussian limit uses its inverse.

## Deviations

Nonzero fixed g and h held at zero. The likelihood is the continuous
product with zero assigned to unsupported observations.
-/

@[expose] public section

open scoped InnerProductSpace
open Set Real MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.GQuantileWald Asymptotics.GandhZeroScore Asymptotics.GandhZeroLaw
open Asymptotics.GandhZeroConsistency Asymptotics.GandhZeroLimit Asymptotics.Held

namespace Asymptotics.GandhZeroCoordinates

noncomputable section

variable {d : ℕ} {g : ℝ} {p : V}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "E" => EuclideanSpace ℝ (Fin d)

abbrev IdV := ContinuousLinearMap.id ℝ V

def jointInfo (g : ℝ) (p : V) := information g p IdV

theorem joint (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω V) (hm : Fits s g D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (jointInfo g p) := by
  refine efficient hg hp (show Isometry IdV from isometry_id) s p m ?_
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hb h
  apply hb
  rw [show p + IdV (m.estimate n ω - p) = m.estimate n ω by simp]
  exact ⟨h.1,fun c hc ↦ h.2 hc⟩

def slice (e : Fin d ↪ Fin 2) (p : V) := D ∩ {q | ∀ i ∉ range e, q i = p i}

def select (e : Fin d ↪ Fin 2) (m : EstimatorSequence Ω V) : EstimatorSequence Ω E :=
  ⟨fun n ω ↦ (includeCoordinates e).adjoint (m.estimate n ω),fun n ↦
    (includeCoordinates e).adjoint.continuous.measurable.comp (m.measurable_estimate n)⟩

private theorem info_eq (g : ℝ) (p : V) (e : Fin d ↪ Fin 2) :
    information g p (includeCoordinates e) = (jointInfo g p).submatrix e e := by
  have he (x : ℝ) : score g p (includeCoordinates e) x =
      (includeCoordinates e).adjoint (score g p IdV x) := by
    simp [score,U,V₁,IdV,ContinuousLinearMap.adjoint_id]
  ext i j
  simp only [GandhZeroScore.information,scoreCovariance,he,includeCoordinates_adjoint_apply,
    jointInfo,Matrix.submatrix_apply]

theorem coordinates (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (μ g p))
    (e : Fin d ↪ Fin 2) (m : EstimatorSequence Ω V) (hm : Fits s g (slice e p) m) :
    Consistent P (select e m).estimate (freeTruth e p) ∧
      Efficient P (select e m).estimate (freeTruth e p) ((jointInfo g p).submatrix e e) := by
  rw [← info_eq]
  refine efficient hg hp (includeCoordinates_isometry e) s _ _ ?_
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hb h
  apply hb
  have hw : p + includeCoordinates e ((select e m).estimate n ω - freeTruth e p) =
      m.estimate n ω := by
    ext i
    by_cases hi : i ∈ range e
    · obtain ⟨j,rfl⟩ := hi
      exact (chart_free e p _ j).trans (includeCoordinates_adjoint_apply e _ j)
    · exact (chart_held e p _ hi).trans (h.1.2 i hi).symm
  rw [hw]
  refine ⟨h.1.1,fun c hc ↦ h.2 ⟨hc,?_⟩⟩
  intro i hi
  change p i + includeCoordinates e c i = _
  rw [includeCoordinates_held e c hi,add_zero]

def single (i : Fin 2) : Fin 1 ↪ Fin 2 := ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

private theorem median_slice (p : V) :
    slice (single 0) p = D ∩ {q | q 1 = p 1} := by
  have hr : range (single 0) = {0} := by
    ext x
    constructor
    · rintro ⟨i,rfl⟩
      rfl
    · intro hx
      exact ⟨0,(Set.mem_singleton_iff.mp hx).symm⟩
  rw [slice,hr]
  ext q
  simp [Fin.forall_fin_two]

private theorem scale_slice (p : V) :
    slice (single 1) p = D ∩ {q | q 0 = p 0} := by
  have hr : range (single 1) = {1} := by
    ext x
    constructor
    · rintro ⟨i,rfl⟩
      rfl
    · intro hx
      exact ⟨0,(Set.mem_singleton_iff.mp hx).symm⟩
  rw [slice,hr]
  ext q
  simp [Fin.forall_fin_two]

theorem median (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω V) (hm : Fits s g (D ∩ {q | q 1 = p 1}) m) :
    Consistent P (select (single 0) m).estimate (freeTruth (single 0) p) ∧
      Efficient P (select (single 0) m).estimate (freeTruth (single 0) p)
        ((jointInfo g p).submatrix (single 0) (single 0)) :=
  coordinates hg hp s _ m (by rwa [median_slice])

theorem scale (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (μ g p))
    (m : EstimatorSequence Ω V) (hm : Fits s g (D ∩ {q | q 0 = p 0}) m) :
    Consistent P (select (single 1) m).estimate (freeTruth (single 1) p) ∧
      Efficient P (select (single 1) m).estimate (freeTruth (single 1) p)
        ((jointInfo g p).submatrix (single 1) (single 1)) :=
  coordinates hg hp s _ m (by rwa [scale_slice])

/-- Explicit information quadratic form in the original coordinates. -/
theorem joint_form (hg : g ≠ 0) (hp : p ∈ D) (v : V) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (jointInfo g p) v, v⟫_ℝ =
      ((1 + g^2) * exp (2*g^2) * (v 1 - g*v 0)^2 -
        2 * exp (g^2/2) * (v 1 - g*v 0) * v 1 + (v 1)^2) / (g*p 1)^2 := by
  have hs : 0 < p 1 := hp
  rw [jointInfo,quad hg hp (show Isometry IdV from isometry_id),dir₁,dir₂]
  simp only [GandhZeroMoments.info,GandhZeroMoments.mg,IdV,
    ContinuousLinearMap.id_apply,neg_sq]
  rw [show (-2*g)^2/2 = 2*g^2 by ring]
  field_simp
  ring

/-- Each of the three problems has a measurable maximizing sequence
with the efficient pointwise limit. -/
theorem attainable (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (μ g p)) :
    (∃ m : EstimatorSequence Ω V, Fits s g D m ∧
      Efficient P m.estimate p (jointInfo g p)) ∧
    ∀ i : Fin 2, ∃ m : EstimatorSequence Ω V, Fits s g (slice (single i) p) m ∧
      Efficient P (select (single i) m).estimate (freeTruth (single i) p)
        ((jointInfo g p).submatrix (single i) (single i)) := by
  constructor
  · obtain ⟨m,hm,_⟩ := GandhZeroConsistency.joint hg hp s
    exact ⟨m,hm,(joint hg hp s m hm).2⟩
  intro i
  fin_cases i
  · obtain ⟨m,hm,_⟩ := GandhZeroConsistency.median hg hp s
    exact ⟨m,by change Fits s g (slice (single 0) p) m; rwa [median_slice],
      (median hg hp s m hm).2⟩
  · obtain ⟨m,hm,_⟩ := GandhZeroConsistency.scale hg hp s
    exact ⟨m,by change Fits s g (slice (single 1) p) m; rwa [scale_slice],
      (scale hg hp s m hm).2⟩

end
end Asymptotics.GandhZeroCoordinates
end
