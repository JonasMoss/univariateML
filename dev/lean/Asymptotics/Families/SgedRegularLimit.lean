module

public import Asymptotics.Local.Root
public import Asymptotics.Families.SgedLocalMoments
public import Asymptotics.Held.ProjectionCLT

set_option linter.style.header false

/-! # Smooth SGED limits in reported coordinates

## Deviations

Shape exceeds two at the truth. Competitors may reach shape one.
Consistency on each held slice uses the full-model comparison with the truth.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
open Real

namespace Asymptotics.SgedRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Consistency on the full reported fit domain by the kernel compact
exclusion theorem and the continuous inverse chart at the truth. -/
theorem consistent_gap {p : V} (hp : p ∈ fullDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fullDomain ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  let u : EstimatorSequence Ω SgedKernel.Parameter :=
    ⟨fun n w ↦ chart (m.estimate n w),fun n ↦ chart_measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate (chart p) := by
    apply SgedKernel.consistent_near_maximizers (chart_mem hp) sample u hs
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw h
    exact hw ⟨chart_mem h.1,h.2⟩
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδe⟩ := Metric.continuousAt_iff.mp
    ((report_contDiffAt (chart_mem hp)).continuousAt) ε hε
  let B (n : ℕ) : Set Ω := {w | ¬(m.estimate n w ∈ fullDomain ∧
    meanGap sample logDensity p n w (m.estimate n w) ≤ slack n w)}
  have ht : Tendsto (fun n ↦ P ({w | δ ≤ dist (u.estimate n w) (chart p)} ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa [B] using (hc δ hδ).add hfit) (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun _ ↦ measure_union_le _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω
  by_contra h
  simp only [mem_union,mem_ofPred_eq,not_or,not_le] at h
  have hm : m.estimate n ω ∈ fullDomain := (not_not.mp h.2).1
  have h' := hδe h.1
  change dist (report (chart (m.estimate n ω))) (report (chart p)) < ε at h'
  rw [report_chart hm,report_chart hp] at h'
  exact not_lt_of_ge hω h'

theorem near_consistent {p : V} (hp : p ∈ fullDomain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p := by
  exact consistent_gap hp sample m NearLocal.inv_natCast_slack
    (hfit.meanGap_le_inv hp (Subset.refl _))

/-- Regular all-free efficiency in the actual reported coordinates:
mean, standard deviation, shape. The feasible fit includes shape one. -/
theorem near_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : NearLocal.NearMaximizes sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hcons := near_consistent (toFull (smooth_to_domain hp)) sample m hfit
  have hmax := NearLocal.near_restrict smoothDomain_open hp (fun _ h ↦ toFull (smooth_to_domain h)) sample m hcons hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact ⟨hcons,(NearLocal.efficient_near hl m (information_posDef hp)
    (mean_hessian hp) (score_measurable hp) (score_projection_memLp hp)
    (score_projection_mean hp) (score_variance hp) hcons hmax).2⟩

theorem mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hfit : MaximizesInProbability sample logDensity fullDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  near_mle_limit_smooth hp sample m (LocalRoot.near_of_exact sample m hfit)

/-- The open interior Wald/local witness, with global consistency proved
against the original full-domain truth. -/
theorem wald_local_witness {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) :
    ∃ J : V ≃L[ℝ] V,
      (J : V →L[ℝ] V) = op (information p) ∧
      Nonempty (WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
        sample (parameter p hp) logDensity (fun x ↦ score x p) J id) := by
  have hJ := information_posDef hp
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse
    (op (information p)) (op (information p)⁻¹) (Held.op_inv_left hJ) (Held.op_inv_right hJ)
  obtain ⟨hl⟩ := localLikelihood hp
  refine ⟨J,rfl,⟨⟨?_,score,hessian,rfl,hl,mean_hessian hp,?_⟩⟩⟩
  · intro m hm
    exact consistent_gap (toFull (smooth_to_domain hp)) sample m NearLocal.inv_natCast_slack
      (hm.near.meanGap_le_inv hp (fun _ h ↦ toFull (smooth_to_domain h)))
  · exact (scoreMoments hp).inverse_information_clt sample

open Asymptotics.Held

/-- Every reported-coordinate held slice inherits consistency from the
same whole-domain truth comparison. -/
theorem held_consistent {p : V} (hp : p ∈ fullDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) := by
  exact Held.consistent_near_isometry
    (chart_isometry _ (includeCoordinates_isometry e) p (freeTruth e p))
    (by simp [Held.chart]) hp
    (fun u ↦ consistent_gap hp sample u NearLocal.inv_natCast_slack) hfit.near

/-- All coordinate subsets in the smooth truth stratum, with the remaining
reported coefficients held at truth. Competitors may reach shape one. -/
theorem held_mle_limit_smooth {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) {k : ℕ} (e : Fin k ↪ Fin 4)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hfit : MaximizesInProbability sample
      (fun x t ↦ logDensity x (Held.chart (includeCoordinates e) p (freeTruth e p) t))
      (Held.chart (includeCoordinates e) p (freeTruth e p) ⁻¹' fullDomain) m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  have hc := held_consistent (toFull (smooth_to_domain hp)) sample e m hfit
  obtain ⟨hl⟩ := localLikelihood hp
  exact Held.coordinate_mle_limit_of_consistent hl (mean_hessian hp) (scoreMoments hp)
    (fun _ h ↦ toFull (smooth_to_domain h)) e hc hfit

end Asymptotics.SgedRegular
end
