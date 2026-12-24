module

public import Asymptotics.Families.SgedScoreRank
public import Asymptotics.Local.Gaussian
public import Asymptotics.Basic.ScoreCovariance
public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Score identities for smooth SGED

## Deviations

Shape exceeds two. The exponential tail and polynomial derivative bounds
give one integrable envelope for the score and Hessian identities.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SgedRegular
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 4) : ℝ := score x p i
theorem scoreCoord_eq (x : ℝ) (p : V) (i : Fin 4) : scoreCoord x p i = score x p i := rfl

theorem scoreCoord_continuous_obs {p : V} (hp : p ∈ smoothDomain) (i : Fin 4) :
    Continuous (fun x ↦ scoreCoord x p i) :=
  (PiLp.continuous_apply 2 _ i).comp (score_continuous_obs hp)

theorem score_measurable {p : V} (hp : p ∈ smoothDomain) : Measurable (fun x ↦ score x p) :=
  (score_continuous_obs hp).measurable

theorem hessian_measurable {p : V} (hp : p ∈ smoothDomain) : Measurable (fun x ↦ hessian x p) :=
  (hessian_continuous_obs hp).measurable

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ smoothDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (score x p)) p :=
  (log_deriv x hp).exp

theorem scoreIdentities {p : V} (hp : p ∈ smoothDomain) :
    ScoreIdentities (law p) (fun x ↦ score x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  let W (x : ℝ) := C*(1+B+B)*((1+|x|)^N*exp (-c*|x|))
  have hw : Integrable W := (GedRegular.weighted_exp_integrable c hc N).const_mul _
  refine dominatedScore density score hessian (Metric.closedBall_mem_nhds p hr)
    (law_eq p) (fun q _ ↦ density_measurable q) (fun _ hq ↦ score_measurable (hball hq))
    (hessian_measurable hp) (fun _ hq ↦ density_integral (toFull (smooth_to_domain (hball hq))))
    (fun x q _ ↦ (density_pos x q).le) (fun x _ hq ↦ density_deriv x (hball hq))
    (fun x _ hq ↦ score_deriv x (hball hq)) hw ?_
  intro x q hq
  obtain ⟨hh,hs⟩ := hE x q hq
  have h1 : 1 ≤ (1+|x|)^N := one_le_pow₀ (by linarith [abs_nonneg x])
  calc
    _ ≤ (C*exp (-c*|x|))*((1+B+B)*(1+|x|)^N) :=
      mul_le_mul (hD x q hq) (by linarith only [hh,hs,h1]) (by positivity) (by positivity)
    _ = _ := by unfold W; ring

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ smoothDomain)  (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ smoothDomain)  (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous_obs hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem centered_score {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, score x p ∂law p) = 0 :=
  (scoreIdentities hp).centered

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (score x p)).smulRight (score x p)

theorem rankOne_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp).outer

theorem hessian_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp).hessian

theorem score_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ score x p) (law p) :=
  (scoreIdentities hp).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp).mean

noncomputable def information (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ smoothDomain)  (v : V) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply,← scoreCoord_eq]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ smoothDomain)  (v : V) :
    (∫ x, ⟪score x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (score_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,score x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ smoothDomain)  (i : Fin 4) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).integral_comp_comm (score_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [scoreCoord] using h

theorem score_variance {p : V} (hp : p ∈ smoothDomain)  (v : V) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability (toFull (smooth_to_domain hp))
  exact scoreCovariance_variance (score_projection_memLp hp) v



theorem information_posDef {p : V} (hp : p ∈ smoothDomain)  :
    (information p).PosDef := by
  let := probability (toFull (smooth_to_domain hp))
  refine (ScoreMoments.of_projections (score_measurable hp) (score_projection_memLp hp)
    (score_projection_mean hp) fun v h0 ↦ ?_).posDef
  have hae : (fun y ↦ ⟪score y p,v⟫_ℝ) =ᵐ[law p] fun _ ↦ ∫ y, ⟪score y p,v⟫_ℝ ∂law p := by
    rw [score_projection_mean hp v]; exact h0
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ score x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact score_independent hp (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ smoothDomain)  :
    ScoreMoments (law p) (fun x ↦ score x p) (information p) :=
  ⟨information_posDef hp,score_measurable hp,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ smoothDomain)  (i j : Fin 4) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability (toFull (smooth_to_domain hp))
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp).matrix (information_entry hp)

theorem mean_hessian {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]



end Asymptotics.SgedRegular
end
