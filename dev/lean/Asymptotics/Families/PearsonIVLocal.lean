module

public import Asymptotics.Families.PearsonIVRank
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.InnerProductSpace.LinearMap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Efficient local Pearson IV likelihood limits in all coordinate slices

The normalized density, score and Hessian share an integrable local
envelope. The score covariance is positive definite. Thus the pointwise
covariance is inverse information on precisely the free coordinates.

## Deviations

The assertions assume consistency and maximization with probability
tending to one. The fitting set must contain a neighborhood of the
truth in the free coordinates. The one-sided power constraint at
m = 1 with m free is outside this interior argument.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p : V}

theorem identities (hp : p ∈ proper) :
    ScoreIdentities (law p) (fun x ↦ score x p) (fun x ↦ hessian x p) := by
  obtain ⟨a, ha, hap⟩ := exists_between hp.2
  obtain ⟨b, hab, hbp⟩ := exists_between hap
  obtain ⟨K, hK, hk⟩ := local_bounds hp
  obtain ⟨W, hw, he⟩ := tail_envelope ha hab K hK
  let S := {q : V | q ∈ proper ∧ b < q 2 ∧ ∀ x, L x q ≤ K - tailLog (std p x) * q 2 ∧
    ‖score x q‖ ≤ K + tailLog (std p x) ∧ ‖hessian x q‖ ≤ K}
  have hs : S ∈ 𝓝 p := inter_mem (open_proper.mem_nhds hp)
    (inter_mem (((EuclideanSpace.proj 2 : V →L[ℝ] ℝ).continuous.continuousAt).preimage_mem_nhds
       (Ioi_mem_nhds hbp)) hk)
  have hi : Integrable (fun x ↦ W (std p x)) volume :=
    (hw.comp_div hp.1.ne').comp_sub_right _
  refine dominatedScore (fun x q ↦ exp (L x q)) score hessian hs rfl
    (fun q _ ↦ (cont_L q).measurable.exp) (fun q hq ↦ (score_cont hq.1).measurable)
    (hessian_cont hp).measurable ?_ (fun _ _ _ ↦ (exp_pos _).le)
    (fun x q hq ↦ (has_score hq.1 x).exp) (fun x q hq ↦ has_hessian hq.1 x) hi ?_
  · intro q hq
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      (Real.continuous_exp.comp (cont_L q)).aestronglyMeasurable]
    unfold L
    rw [normalized (q 0) hq.1.1 hq.1.2 (q 3), ENNReal.toReal_one]
  intro x q hq
  obtain ⟨h1,h2,h3⟩ := hq.2.2 x
  refine le_trans ?_ (he (std p x))
  apply mul_le_mul _ _ (by positivity) (exp_pos _).le
  · apply Real.exp_le_exp.mpr
    linarith [mul_le_mul_of_nonneg_left hq.2.1.le (tailLog_nonneg (std p x))]
  exact add_le_add (add_le_add_right (pow_le_pow_left₀ (norm_nonneg _) h2 2) _) h3

private theorem coord_mem (hp : p ∈ proper) (i : Fin 4) :
    MemLp (fun x ↦ score x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq
    (((EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous.comp
      (score_cont hp)).aestronglyMeasurable)).mpr ((identities hp).coord_sq i)

theorem moments (hp : p ∈ proper) :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) := by
  let _ := probability hp
  refine ScoreMoments.of_projections (score_cont hp).measurable ?_ ?_ ?_
  · intro v
    simp only [PiLp.inner_apply, Real.inner_apply]
    exact memLp_finsetSum _ fun i _ ↦ (coord_mem hp i).mul_const (v i)
  · intro v
    have h := (innerSL ℝ v).integral_comp_comm (identities hp).integrable
    rw [(identities hp).centered, map_zero] at h
    change (∫ x, ⟪v, score x p⟫_ℝ ∂law p) = 0 at h
    simpa only [real_inner_comm v] using h
  · intro v hv
    have he : (fun x ↦ ⟪score x p, v⟫_ℝ) =ᵐ[law p] fun _ ↦ 0 := hv
    exact score_rank hp v (congrFun (Measure.eq_of_ae_eq ((full p).ae_eq he)
      ((score_cont hp).inner continuous_const) continuous_const))

theorem mean_hessian (hp : p ∈ proper) :
    (∫ x, hessian x p ∂law p) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) := by
  let _ := probability hp
  have h (i : Fin 4) : (∫ x, score x p i ∂law p) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using
      (moments hp).centered (EuclideanSpace.single i 1)
  rw [(identities hp).mean]
  congr 1
  apply (identities hp).matrix
  intro i j
  unfold information scoreCovariance
  rw [covariance_eq_sub (coord_mem hp i) (coord_mem hp j), h, h, zero_mul, sub_zero]
  rfl

def interiorPoint (p : V) (hp : p ∈ proper) (D : Set V) (hd : D ∈ 𝓝 p) :
    InteriorPoint V :=
  ⟨proper ∩ interior D, open_proper.inter isOpen_interior, p, hp, mem_interior_iff_mem_nhds.mpr hd⟩

theorem local_likelihood (hp : p ∈ proper) {D : Set V} (hd : D ∈ 𝓝 p) :
    Nonempty (LocalLikelihood (ν := law p) (interiorPoint p hp D hd) L score hessian) := by
  let _ := probability hp
  obtain ⟨K, _, hk⟩ := local_bounds hp
  let z := interiorPoint p hp D hd
  obtain ⟨r, hr, hb⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (inter_mem (z.isOpen_domain.mem_nhds z.truth_mem) hk)
  have hs {q : V} (hq : q ∈ Metric.closedBall p r) : q ∈ proper := (hb hq).1.1
  exact ⟨⟨r,hr,fun _ h ↦ (hb h).1, fun x _ h ↦ has_score (hs h) x,
    fun x _ h ↦ has_hessian (hs h) x,
    fun x _ h ↦ ((score_smooth (hs h) x).continuousAt_fderiv (by norm_num)).continuousWithinAt,
    fun _ h ↦ (hessian_cont (hs h)).measurable, fun _ ↦ K, integrable_const K,
    fun x _ h ↦ ((hb h).2 x).2.2⟩⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mle_limit (hp : p ∈ proper) {D : Set V} (hd : D ∈ 𝓝 p)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hc : Consistent P m.estimate p) (hm : MaximizesInProbability sample L D m) :
    Efficient P m.estimate p (information p) := by
  let _ := probability hp
  let z := interiorPoint p hp D hd
  obtain ⟨h⟩ := local_likelihood hp hd
  have hs := moments hp
  have hmax := hm.restrict z.isOpen_domain z.truth_mem (fun _ hq ↦ interior_subset hq.2) hc
  exact (h.efficient m hs.posDef (mean_hessian hp) hs.measurable_score hs.square_integrable
    hs.centered hs.variance hc hmax.tendsto_failure_isMaxOn).2

/-- Only the domain in the free coordinates must contain a neighborhood.
In particular the held power can equal one. -/
theorem held_mle_limit {k : ℕ} (hp : p ∈ proper) (sample : IIDSample P (law p))
    (e : Fin k ↪ Fin 4) {D : Set (EuclideanSpace ℝ (Fin k))}
    (hd : D ∈ 𝓝 (Held.freeTruth e p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hc : Consistent P m.estimate (Held.freeTruth e p))
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z)) D m) :
    Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) := by
  let _ := probability hp
  let U := Held.freeTruth e ⁻¹' D
  have ht : Continuous (Held.freeTruth e) := by
    have he : Held.freeTruth e = (Held.includeCoordinates e).adjoint := by
      ext z i
      exact (Held.includeCoordinates_adjoint_apply e z i).symm
    rw [he]
    exact ContinuousLinearMap.continuous _
  have hu : U ∈ 𝓝 p := ht.continuousAt.preimage_mem_nhds hd
  obtain ⟨h⟩ := local_likelihood hp hu
  have he : Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) ⁻¹' U = D := by
    ext z
    change Held.freeTruth e (Held.chart (Held.includeCoordinates e) p
      (Held.freeTruth e p) z) ∈ D ↔ z ∈ D
    have hv : Held.freeTruth e (Held.chart (Held.includeCoordinates e) p
        (Held.freeTruth e p) z) = z := by
      ext j
      exact Held.chart_free e p z j
    rw [hv]
  exact (Held.coordinate_mle_limit_of_consistent h (mean_hessian hp) (moments hp)
    (D := U) (fun _ hq ↦ interior_subset hq.2) e hc (by
      change MaximizesInProbability sample _ (Held.chart (Held.includeCoordinates e)
        p (Held.freeTruth e p) ⁻¹' U) m
      rw [he]
      exact hm)).2

end
end Asymptotics.PearsonIV.Mixed
end
