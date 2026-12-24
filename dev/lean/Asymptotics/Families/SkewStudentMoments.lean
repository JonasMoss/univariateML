module

public import Asymptotics.Families.SkewStudentRank
public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Skew Student score moments and information identity

## Deviations
The common dominated score argument uses only the local physical domain.
The fit restrictions enter later in the limit theorems.
-/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewStudentCDF

open StudentSmallDf (weight weight_one weighted_kernel_integrable)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

def parameter (p : V) (hp : p ∈ physicalDomain) : InteriorPoint V :=
  ⟨physicalDomain,physicalDomain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ physicalDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ physicalDomain ∧
      ∃ a b C B : ℝ, 0 < b ∧ 1/2 < a-b ∧ 0 < C ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*(1+x^2)^(-a)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*weight b x ∧ ‖gradient x q‖^2 ≤ B*weight b x) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (physicalDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ physicalDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hsub
  let b := (a-1/2)/2
  have hb : 0<b := by dsimp [b]; linarith
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub hb
  exact ⟨r/2,half_pos hr,hsub,a,b,C,B,hb,by dsimp [b]; linarith,hC,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ physicalDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q hq ↦ hessian_measurable (hball hq),
    fun x ↦ B*weight b x,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  letI := probability hp
  exact (weight_integrable_of_compact hp (Metric.mem_closedBall_self hr.le) hC.le hab hD).const_mul B

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [logDensity, exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [physicalDomain_open.mem_nhds hp] with q hq
  rw [logDensity,exp_log (density_pos x hq)]

/-- The polynomial derivative weight costs b powers of the density envelope.
The remaining exponent a-b exceeds the one-dimensional integrability threshold. -/
theorem scoreIdentities {p : V} (hp : p ∈ physicalDomain) :
    ScoreIdentities (law p) (fun x ↦ gradient x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  let W (x : ℝ) := C*(1+B+B)*(weight b x*(1+x^2)^(-a))
  have hw : Integrable W := (weighted_kernel_integrable hab).const_mul _
  refine dominatedScore density gradient hessian (Metric.closedBall_mem_nhds p hr)
    rfl (fun _ hq ↦ density_measurable (hball hq)) (fun _ hq ↦ gradient_measurable (hball hq))
    (hessian_measurable hp) (fun _ hq ↦ density_integral (hball hq))
    (fun x _ hq ↦ (density_pos x (hball hq)).le)
    (fun x _ hq ↦ density_deriv x (hball hq)) (fun x _ hq ↦ gradient_deriv x (hball hq)) hw ?_
  intro x q hq
  obtain ⟨hh,hs⟩ := hE x q hq
  calc
    _ ≤ (C*(1+x^2)^(-a))*((1+B+B)*weight b x) :=
      mul_le_mul (hD x q hq) (by linarith only [hh,hs,weight_one hb.le x])
        (by positivity) (by positivity)
    _ = _ := by unfold W; ring

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem centered_score {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, gradient x p ∂law p) = 0 :=
  (scoreIdentities hp).centered

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

theorem rankOne_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp).outer

theorem hessian_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp).hessian

theorem gradient_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ gradient x p) (law p) :=
  (scoreIdentities hp).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp).mean

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ physicalDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ physicalDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ physicalDomain) (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ physicalDomain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  exact scoreCovariance_variance (score_projection_memLp hp) v


theorem information_posDef {p : V} (hp : p ∈ physicalDomain) :
    (information p).PosDef := by
  let := probability hp
  refine (ScoreMoments.of_projections (gradient_measurable hp) (score_projection_memLp hp)
    (score_projection_mean hp) fun v h0 ↦ ?_).posDef
  have hae : (fun y ↦ ⟪gradient y p,v⟫_ℝ) =ᵐ[law p] fun _ ↦ ∫ y, ⟪gradient y p,v⟫_ℝ ∂law p := by
    rw [score_projection_mean hp v]; exact h0
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact gradient_independent hp (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ physicalDomain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ physicalDomain) (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp).matrix (information_entry hp)

theorem mean_hessian {p : V} (hp : p ∈ physicalDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]


end Asymptotics.SkewStudentCDF
