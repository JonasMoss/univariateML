module

public import Asymptotics.Families.SlashLocal
public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Slash score moments and information identity -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SlashRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

def parameter (p : V) (hp : p ∈ domain) : InteriorPoint V :=
  ⟨domain,domain_open,p,hp⟩

theorem local_envelopes {p : V} (hp : p ∈ domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ a > (1/2:ℝ), ∃ C B : ℝ, 0 < C ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*(1+x^2)^(-a)) ∧
      (∀ x q, q ∈ Metric.closedBall p r →
        ‖hessian x q‖ ≤ B ∧ ‖gradient x q‖^2 ≤ B) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ domain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨a,ha,C,hC,hD⟩ := compact_density_envelope hK hsub
  obtain ⟨B,hB,hE⟩ := compact_derivative_envelopes hK hsub
  exact ⟨r/2,half_pos hr,hsub,a,ha,C,B,hC,hB,hD,hE⟩

theorem localLikelihood {p : V} (hp : p ∈ domain) :
    Nonempty (LocalLikelihood (ν := law p) (parameter p hp) logDensity gradient hessian) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  refine ⟨⟨r,hr,hball,fun x q hq ↦ log_deriv x (hball hq),
    fun x q hq ↦ gradient_deriv x (hball hq),
    fun x q hq ↦ (hessian_continuousAt x (hball hq)).continuousWithinAt,
    fun q _ ↦ hessian_measurable q,
    fun x ↦ B,?_,fun x q hq ↦ (hE x q hq).1⟩⟩
  letI := probability hp
  exact integrable_const B

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p := by
  have h := (log_deriv x hp).exp
  rw [logDensity_eq x hp, exp_log (density_pos x hp)] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [domain_open.mem_nhds hp] with q hq
  rw [logDensity_eq x hq,exp_log (density_pos x hq)]

/-- One envelope for both derivatives of the normalizer, before rank is checked. -/
theorem scoreIdentities {p : V} (hp : p ∈ domain) :
    ScoreIdentities (law p) (fun x ↦ gradient x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,a,ha,C,B,hC,hB,hD,hE⟩ := local_envelopes hp
  let W (x : ℝ) := C*(1+B+B)*(1+x^2)^(-a)
  have hw : Integrable W := by
    simpa [W,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul (C*(1+B+B))
  refine dominatedScore density gradient hessian (Metric.closedBall_mem_nhds p hr)
    rfl (fun q _ ↦ density_measurable q) (fun q _ ↦ gradient_measurable q) (hessian_measurable p)
    (fun _ hq ↦ density_integral (hball hq)) (fun x _ hq ↦ (density_pos x (hball hq)).le)
    (fun x _ hq ↦ density_deriv x (hball hq)) (fun x _ hq ↦ gradient_deriv x (hball hq)) hw ?_
  intro x q hq
  obtain ⟨hh,hs⟩ := hE x q hq
  unfold W
  rw [mul_right_comm C]
  exact mul_le_mul (hD x q hq) (by linarith only [hh,hs]) (by positivity) (by positivity)

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ domain) (i : Fin 2) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous p i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 :=
  (scoreIdentities hp).centered

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp).outer

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp).hessian

theorem gradient_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ gradient x p) (law p) :=
  (scoreIdentities hp).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp).mean

noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (i : Fin 2) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp)
  rw [centered_score hp,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability hp
  exact scoreCovariance_variance (score_projection_memLp hp) v


theorem g_deriv_odd (z : ℝ) : deriv g (-z) = -deriv g z := by
  have h := ((g_analytic (-z)).differentiableAt.hasDerivAt).comp z ((hasDerivAt_id z).neg)
  have he : (fun y : ℝ ↦ g (-y)) = g := funext g_even
  change HasDerivAt (fun y : ℝ ↦ g (-y)) (deriv g (-z)*(-1)) z at h
  rw [he] at h
  have h' := h.deriv
  linarith

theorem g_deriv_one_ne : deriv g 1 ≠ 0 := by
  rw [g_deriv_off (by norm_num : (1:ℝ) ≠ 0)]
  have h := Real.add_one_lt_exp (show (1/2:ℝ) ≠ 0 by norm_num)
  have he : tailExp 1 < 2/3 := by
    unfold tailExp
    norm_num only [one_pow]
    rw [exp_neg]
    apply (inv_lt_iff_one_lt_mul₀ (exp_pos _)).mpr
    linarith
  intro hz
  have hpos := sub_pos.mpr (tailExp_lt_one (by norm_num : (1:ℝ) ≠ 0))
  norm_num only [one_mul,div_one] at hz
  field_simp [hpos.ne'] at hz
  linarith

theorem gradient_independent {p v : V} (hp : p ∈ domain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v=0 := by
  have hs : 0 < p 1 := hp
  have hEq (t : ℝ) : (-deriv g t/p 1)*v 0 + ((-1-t*deriv g t)/p 1)*v 1 = k := by
    have hz : z (p 0+p 1*t) p=t := by unfold z; field_simp [hs.ne']; ring
    have hh := h (p 0+p 1*t)
    simp [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two,gradient,scoreCoord,hz] at hh
    linarith only [hh]
  have h1 := hEq 1
  have h2 := hEq (-1)
  rw [g_deriv_odd 1] at h2
  norm_num at h1 h2
  have hv0 : v 0=0 := by
    have hh : deriv g 1*v 0=0 := by
      field_simp [hs.ne'] at h1 h2
      nlinarith only [h1,h2]
    exact (mul_eq_zero.mp hh).resolve_left g_deriv_one_ne
  have h0 := hEq 0
  rw [hv0] at h0 h1
  simp only [mul_zero,zero_add,zero_mul,sub_zero] at h0 h1
  have hv1 : v 1=0 := by
    have hh : deriv g 1*v 1=0 := by
      field_simp [hs.ne'] at h0 h1
      nlinarith only [h0,h1]
    exact (mul_eq_zero.mp hh).resolve_left g_deriv_one_ne
  ext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability hp
  refine (ScoreMoments.of_projections (gradient_measurable p) (score_projection_memLp hp)
    (score_projection_mean hp) fun v h0 ↦ ?_).posDef
  have hae : (fun y ↦ ⟪gradient y p,v⟫_ℝ) =ᵐ[law p] fun _ ↦ ∫ y, ⟪gradient y p,v⟫_ℝ ∂law p := by
    rw [score_projection_mean hp v]; exact h0
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact gradient_independent hp (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp,gradient_measurable p,score_projection_memLp hp,
    score_projection_mean hp,score_variance hp⟩

theorem information_entry {p : V} (hp : p ∈ domain) (i j : Fin 2) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability hp
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp i) (scoreCoord_memLp hp j),
    scoreCoord_mean hp i,scoreCoord_mean hp j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp).matrix (information_entry hp)

theorem mean_hessian {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]


end Asymptotics.SlashRegular
