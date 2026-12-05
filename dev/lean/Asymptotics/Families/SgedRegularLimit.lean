module

public import Asymptotics.Families.SgedLocalMoments
public import Asymptotics.Families.NearLocalAnyDim
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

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
  apply consistent_gap hp sample m (slack := fun n _ ↦ (n:ℝ)⁻¹)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
    refine (tendsto_congr' (f₂ := fun _ ↦ (0:ℝ≥0∞)) ?_).mpr tendsto_const_nhds
    filter_upwards [Metric.tendsto_nhds.mp ht ε hε] with n hn
    have he : {x : Ω | ε ≤ dist ((n:ℝ)⁻¹) (0:ℝ)} = ∅ := by ext w; simpa using hn
    rw [he,measure_empty]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hfit 1 one_pos)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨h.1,?_⟩
    have hh := h.2 p hp
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n w (m.estimate n w) ≤ (n:ℝ)⁻¹
    have hmul := mul_le_mul_of_nonneg_left hh (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    linarith only [hmul]

theorem exact_to_near {E X : Type*} [MeasurableSpace E] [MeasurableSpace X]
    {ν : Measure X} {D : Set E} {L : X → E → ℝ} (sample : IIDSample P ν)
    (m : EstimatorSequence Ω E)
    (hfit : MaximizesInProbability sample L D m)
    (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ D ∧ ∀ q ∈ D,
      sampleLogLikelihood sample L n w q ≤
      sampleLogLikelihood sample L n w (m.estimate n w)+ε)}) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw h
  exact hw ⟨h.1,fun q hq ↦ (h.2 hq).trans (le_add_of_nonneg_right hε.le)⟩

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
  near_mle_limit_smooth hp sample m (exact_to_near sample m hfit)

/-- The open interior Wald/local witness, with global consistency proved
against the original full-domain truth. -/
theorem wald_local_witness {p : V} (hp : p ∈ smoothDomain)
    (sample : IIDSample P (law p)) :
    ∃ J : V ≃L[ℝ] V,
      (J : V →L[ℝ] V) = op (information p) ∧
      Nonempty (WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
        sample (parameter p hp) logDensity (fun x ↦ score x p) J id) := by
  have hJ := information_posDef hp
  have hunit := (Matrix.isUnit_iff_isUnit_det (information p)).mp hJ.isUnit
  have hmid (x : V) : op (information p) (op (information p)⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op (information p)⁻¹ (op (information p) x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V :=
    ContinuousLinearEquiv.equivOfInverse (op (information p)) (op (information p)⁻¹) hleft hmid
  obtain ⟨hl⟩ := localLikelihood hp
  refine ⟨J,rfl,⟨⟨?_,score,hessian,rfl,hl,mean_hessian hp,?_⟩⟩⟩
  · intro m hm
    apply consistent_gap (toFull (smooth_to_domain hp)) sample m (slack := fun _ _ ↦ 0) (by
      rw [tendstoInMeasure_iff_dist]
      intro ε hε
      simp [not_le.mpr hε,tendsto_const_nhds])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw h
    apply hw
    refine ⟨toFull (smooth_to_domain h.1),?_⟩
    have hh := h.2 hp
    change sampleLogLikelihood sample logDensity n w p ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at hh
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ (n:ℝ)⁻¹)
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
  let t := freeTruth e p
  let f := Held.chart (includeCoordinates e) p t
  have hf : Isometry f := chart_isometry _ (includeCoordinates_isometry e) _ _
  have hfp : f t = p := by simp [f,Held.chart]
  let u : EstimatorSequence Ω V :=
    ⟨fun n w ↦ f (m.estimate n w),fun n ↦ hf.continuous.measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate p := by
    apply consistent_gap hp sample u (slack := fun _ _ ↦ 0) (by
      rw [tendstoInMeasure_iff_dist]
      intro ε hε
      simp [not_le.mpr hε,tendsto_const_nhds])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hω h
    apply hω
    refine ⟨h.1,?_⟩
    have hh := h.2 (show t ∈ f ⁻¹' fullDomain by
      change f t ∈ fullDomain
      rw [hfp]
      exact hp)
    change sampleLogLikelihood sample logDensity n ω (f t) ≤
      sampleLogLikelihood sample logDensity n ω (u.estimate n ω) at hh
    rw [hfp] at hh
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample logDensity n ω (u.estimate n ω) ≤ 0
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hh (by positivity))
  rw [Consistent,tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  have he (n : ℕ) : {w | ε ≤ dist (u.estimate n w) p} =
      {w | ε ≤ dist (m.estimate n w) t} := by
    ext w
    change (ε ≤ dist (f (m.estimate n w)) p) ↔ _
    rw [← hfp,hf.dist_eq]
    rfl
  simpa only [he] using hc ε hε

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
  let A := includeCoordinates e
  let t := freeTruth e p
  let f := Held.chart A p t
  have hf : Isometry f := chart_isometry A (includeCoordinates_isometry e) p t
  have hfp : f t = p := by simp [f,Held.chart]
  have hmax := GedRegular.restrict_exact (smoothDomain_open.preimage hf.continuous)
    (show t ∈ f ⁻¹' smoothDomain by change f t ∈ smoothDomain; rw [hfp]; exact hp)
    (show f ⁻¹' smoothDomain ⊆ f ⁻¹' fullDomain from preimage_mono (fun _ h ↦ toFull (smooth_to_domain h)))
    sample m hc hfit
  obtain ⟨hl⟩ := localLikelihood hp
  have h := Held.mle_limit_of_consistent hl (mean_hessian hp) (scoreMoments hp)
    A (includeCoordinates_isometry e) t m hc hmax
  rwa [includeCoordinates_information] at h


end Asymptotics.SgedRegular
end
