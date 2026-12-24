module

public import Asymptotics.Families.SkewNormalInteriorLocal
public import Asymptotics.Basic.DominatedScore
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Families.StudentRegular
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable
  directLogDensity_continuousOn logConstant millsRatio millsRatio_hasDerivAt
  millsRatio_linear_bound logCDF_abs_bound)
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot cdf_atTop mills)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def parameter (p : V) (hp : p ∈ directDomain) : InteriorPoint V :=
  ⟨directDomain,directDomain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ directDomain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ directDomain ∧
      ∃ C c B : ℝ, 0 < C ∧ 0 < c ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*exp (-c*x^2)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B*(1+x^32) ∧ ‖gradient x q‖^2 ≤ B*(1+x^32)) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (directDomain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ directDomain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK hsub
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,C,c,B,hC,hc,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ directDomain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) directLogDensity gradient hessian) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q _ ↦ hessian_measurable q,
    fun x ↦ B*(1+x^32),?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  exact (power_integrable hp 16).const_mul B

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [show exp (directLogDensity x p) = density x p from exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [directDomain_open.mem_nhds hp] with q hq
  exact (exp_log (density_pos x hq)).symm

/-- One envelope for both derivatives of the normalizer, before rank is checked. -/
theorem scoreIdentities {p : V} (hp : p ∈ directDomain) :
    ScoreIdentities (law p) (fun x ↦ gradient x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,C,c,B,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  let W (x : ℝ) := C*(1+B+B)*((1+x^32)*exp (-c*x^2))
  have hw : Integrable W := (weighted_gaussian_integrable c hc 16).const_mul _
  refine dominatedScore density gradient hessian (Metric.closedBall_mem_nhds p hr)
    rfl (fun q _ ↦ density_measurable q) (fun q _ ↦ gradient_measurable q) (hessian_measurable p)
    (fun _ hq ↦ density_integral (hball hq)) (fun x _ hq ↦ (density_pos x (hball hq)).le)
    (fun x _ hq ↦ density_deriv x (hball hq)) (fun x _ hq ↦ gradient_deriv x (hball hq)) hw ?_
  intro x q hq
  obtain ⟨hh,hs⟩ := hE x q hq
  unfold W
  rw [show C*(1+B+B)*((1+x^32)*exp (-c*x^2)) =
    C*exp (-c*x^2)*((1+B+B)*(1+x^32)) by ring]
  exact mul_le_mul (hD x q hq) (by linarith only [hh,hs,show 0 ≤ x^32 by positivity])
    (by positivity) (by positivity)

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem centered_score {p : V} (hp : p ∈ directDomain) :
    (∫ x, gradient x p ∂law p) = 0 :=
  (scoreIdentities hp).centered

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

theorem rankOne_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp).outer

theorem hessian_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp).hessian

theorem gradient_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ gradient x p) (law p) :=
  (scoreIdentities hp).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ directDomain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp).mean

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ directDomain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ directDomain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ directDomain) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ directDomain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  exact scoreCovariance_variance (score_projection_memLp hp) v


/-- The favorable tail separates the quadratic scale score and the
linear location score; the remaining shape score is not constant. -/
theorem gradient_independent {p v : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let a := p 2
  let w := p 1
  let M := v 0/w
  let S := v 1/w
  let C := v 2
  have hw : 0 < w := hp
  let s : ℝ := if 0 ≤ a then 1 else -1
  have hs2 : s^2 = 1 := by dsimp [s]; split <;> norm_num
  have hs : s ≠ 0 := by intro h; rw [h] at hs2; norm_num at hs2
  have has : 0 < a*s := by
    by_cases h : 0 ≤ a
    · simp [s,h]
      exact lt_of_le_of_ne h (Ne.symm ha)
    · simp [s,h]
      exact lt_of_not_ge h
  have hEq (y : ℝ) : M*(y-a*millsRatio (a*y)) +
      S*(-1+y^2-a*y*millsRatio (a*y)) + C*y*millsRatio (a*y) = k := by
    have hh := h (p 0+w*y)
    have hz : z (p 0+w*y) p = y := by
      unfold z
      change (p 0+w*y-p 0)/w = y
      field_simp [hw.ne']
      ring
    have hu : u (p 0+w*y) p = a*y := by unfold u; rw [hz]
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,gradient,
      scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
      Matrix.head_cons,Matrix.tail_cons,hz,hu] at hh
    dsimp [M,S,C,a,w] at *
    nlinarith only [hh,show (y-p 2*millsRatio (p 2*y))/p 1*v 0 =
      v 0/p 1*(y-p 2*millsRatio (p 2*y)) by ring,
      show (-1+y^2-p 2*y*millsRatio (p 2*y))/p 1*v 1 =
      v 1/p 1*(-1+y^2-p 2*y*millsRatio (p 2*y)) by ring]
  let m (t : ℝ) := millsRatio (a*s*t)
  have hm : Tendsto m atTop (𝓝 0) := by
    simpa [m,Function.comp_def] using mills_atTop.comp (affine_atTop has 0)
  have hpair : Tendsto (fun t : ℝ ↦ (t⁻¹,m t)) atTop (𝓝 ((0:ℝ),(0:ℝ))) :=
    tendsto_inv_atTop_zero.prodMk_nhds hm
  let F (z : ℝ × ℝ) := M*(s*z.1-a*z.2*z.1^2) +
    S*(-z.1^2+1-a*s*z.2*z.1)+C*s*z.2*z.1
  have hF : Continuous F := by unfold F; fun_prop
  have ht : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 S) := by
    simpa [F,Function.comp_def] using hF.continuousAt.tendsto.comp hpair
  have hK : Tendsto (fun t : ℝ ↦ k*t⁻¹^2) atTop (𝓝 0) := by simpa using (tendsto_inv_atTop_zero.pow 2).const_mul k
  have hK' : Tendsto (fun t : ℝ ↦ F (t⁻¹,m t)) atTop (𝓝 0) := by
    apply hK.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have hh := hEq (s*t)
    rw [← mul_assoc a s t] at hh
    change M*(s*t-a*m t)+S*(-1+(s*t)^2-a*s*t*m t)+C*(s*t)*m t = k at hh
    rw [← hh]
    dsimp [F]
    rw [mul_pow,hs2,one_mul]
    field_simp [ht.ne'] <;> ring
  have hS : S = 0 := tendsto_nhds_unique ht hK'
  have hv1 : v 1 = 0 := (div_eq_zero_iff.mp hS).resolve_right hw.ne'
  let F₂ (z : ℝ × ℝ) := M*(s-a*z.2*z.1)+C*s*z.2
  have hF₂ : Continuous F₂ := by unfold F₂; fun_prop
  have ht₂ : Tendsto (fun t : ℝ ↦ F₂ (t⁻¹,m t)) atTop (𝓝 (M*s)) := by
    simpa [F₂,Function.comp_def] using hF₂.continuousAt.tendsto.comp hpair
  have hK₂ : Tendsto (fun t : ℝ ↦ k*t⁻¹) atTop (𝓝 0) := by simpa using tendsto_inv_atTop_zero.const_mul k
  have hK₂' : Tendsto (fun t : ℝ ↦ F₂ (t⁻¹,m t)) atTop (𝓝 0) := by
    apply hK₂.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    have hh := hEq (s*t)
    rw [hS,zero_mul,add_zero,← mul_assoc a s t] at hh
    change M*(s*t-a*m t)+C*(s*t)*m t = k at hh
    rw [← hh]
    dsimp [F₂]
    field_simp [ht.ne'] <;> ring
  have hM : M = 0 := (mul_eq_zero.mp (tendsto_nhds_unique ht₂ hK₂')).resolve_right hs
  have hv0 : v 0 = 0 := (div_eq_zero_iff.mp hM).resolve_right hw.ne'
  have hk := hEq 0
  simp [hM,hS] at hk
  have h1 := hEq 1
  simp [hM,hS,← hk] at h1
  have hmpos : 0 < millsRatio a := div_pos (phi_pos _) (cdf_pos _)
  have hv2 : v 2 = 0 := h1.resolve_right hmpos.ne'
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
    (information p).PosDef := by
  let := probability hp
  refine (ScoreMoments.of_projections (gradient_measurable p) (score_projection_memLp hp)
    (score_projection_mean hp) fun v h0 ↦ ?_).posDef
  have hae : (fun y ↦ ⟪gradient y p,v⟫_ℝ) =ᵐ[law p] fun _ ↦ ∫ y, ⟪gradient y p,v⟫_ℝ ∂law p := by
    rw [score_projection_mean hp v]; exact h0
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact gradient_independent hp ha (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ directDomain) (ha : p 2 ≠ 0) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp ha,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ directDomain) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ directDomain) :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp).matrix (information_entry hp)

theorem mean_hessian {p : V} (hp : p ∈ directDomain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

end Asymptotics.SkewNormalInterior
