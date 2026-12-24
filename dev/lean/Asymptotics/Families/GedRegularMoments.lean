module

public import Asymptotics.Families.GedRegularLaw
public import Asymptotics.Local.Gaussian
public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

/-! # Score moments for the smooth generalized error distribution

## Deviations
The common score argument retains the existing shape restriction above 2.
The shell and cusp regimes have separate proofs.
-/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.GedRegular
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (gradient x p)) p :=
  (log_deriv x hp).exp

/-- The exponential density bound absorbs the common polynomial growth
of the Hessian and squared score. -/
theorem scoreIdentities {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    ScoreIdentities (law p) (fun x ↦ gradient x p) (fun x ↦ hessian x p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp hv
  have hsub : Metric.closedBall p r ⊆ domain :=
    fun q hq ↦ ⟨(hball hq).1,by linarith [(hball hq).2]⟩
  let W (x : ℝ) := C*(1+B+B)*((1+|x|)^N*exp (-c*|x|))
  have hw : Integrable W := (weighted_exp_integrable c hc N).const_mul _
  refine dominatedScore density gradient hessian (Metric.closedBall_mem_nhds p hr)
    (law_eq p) (fun q _ ↦ density_measurable q) (fun _ hq ↦ gradient_measurable (hsub hq))
    (hessian_measurable hp hv) (fun _ hq ↦ density_integral (toFull (hsub hq)))
    (fun x q _ ↦ (density_pos x q).le) (fun x _ hq ↦ density_deriv x (hsub hq))
    (fun x _ hq ↦ gradient_deriv x (hsub hq) (hball hq).2) hw ?_
  intro x q hq
  obtain ⟨hh,hs⟩ := hE x q hq
  have h1 : 1 ≤ (1+|x|)^N := one_le_pow₀ (by linarith [abs_nonneg x])
  calc
    _ ≤ (C*exp (-c*|x|))*((1+B+B)*(1+|x|)^N) :=
      mul_le_mul (hD x q hq) (by linarith only [hh,hs,h1]) (by positivity) (by positivity)
    _ = _ := by unfold W; ring

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) :=
  (scoreIdentities hp hv).coord_sq i

theorem scoreCoord_memLp {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous_obs hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp hv i)

theorem centered_score {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    (∫ x, gradient x p ∂law p) = 0 :=
  (scoreIdentities hp hv).centered

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

theorem rankOne_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ rankOne x p) (law p) :=
  (scoreIdentities hp hv).outer

theorem hessian_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ hessian x p) (law p) :=
  (scoreIdentities hp hv).hessian

theorem gradient_integrable {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    Integrable (fun x ↦ gradient x p) (law p) :=
  (scoreIdentities hp hv).integrable

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) (hv : 2 < p 2) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) :=
  (scoreIdentities hp hv).mean

noncomputable def information (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun x ↦ scoreCoord x p i) (fun x ↦ scoreCoord x p j) (law p)

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (scoreCoord_memLp hp hv i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (gradient_integrable hp hv)
  rw [centered_score hp hv,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem scoreCoord_mean {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (i : Fin 3) :
    (∫ x, scoreCoord x p i ∂law p) = 0 := by
  have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).integral_comp_comm (gradient_integrable hp hv)
  rw [centered_score hp hv,map_zero] at h
  simpa [gradient] using h

theorem score_variance {p : V} (hp : p ∈ domain) (hv : 2 < p 2) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability (toFull hp)
  exact scoreCovariance_variance (score_projection_memLp hp hv) v



/-- Linear independence in reported coordinates. The shape coefficient
has an additional scale-factor derivative, but the triangular change
of score shapes has strictly positive diagonal scale factors. -/
theorem gradient_independent {p v : V} (hp : p ∈ domain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫ = k) : v = 0 := by
  let a := C (p 2)*p 2*v 0/p 1
  let b := C (p 2)*p 2*v 1/p 1-deriv C (p 2)*v 2
  let c := -C (p 2)*v 2
  have hv : 0 < p 2 := by linarith [hp.2]
  have hc : 0 < C (p 2) := C_pos _
  have hEq (y : ℝ) : a*((if y < 0 then (-1:ℝ) else 1)*|y|^(p 2-1))+
      b*|y|^(p 2)+c*(|y|^(p 2)*log |y|) = k+v 1/p 1+deriv A (p 2)*v 2 := by
    have hh := h (p 0+p 1*y)
    have hz : z (p 0+p 1*y) p = y := by
      unfold z
      field_simp [hp.1.ne']
      ring
    simp only [PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three,gradient,
      scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
      Matrix.head_cons,Matrix.tail_cons,K,GedKernel.term,GedKernel.sign,hz,
      Bool.true_eq,if_true,Bool.false_eq_true,if_false,pow_zero,pow_one,mul_one,one_mul,sub_zero] at hh
    dsimp [a,b,c]
    linear_combination hh
  have hzero := Ged.score_shapes_independent hp.2 hEq
  have hv2 : v 2 = 0 := by
    have hh : -C (p 2)*v 2 = 0 := hzero.2.2
    exact (mul_eq_zero.mp hh).resolve_left (neg_ne_zero.mpr hc.ne')
  have hv0 : v 0 = 0 := by
    have hh : C (p 2)*p 2*v 0/p 1 = 0 := hzero.1
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hh).resolve_right hp.1.ne')).resolve_left
      (mul_ne_zero hc.ne' hv.ne')
  have hv1 : v 1 = 0 := by
    have hh : C (p 2)*p 2*v 1/p 1-deriv C (p 2)*v 2 = 0 := hzero.2.1
    rw [hv2,mul_zero,sub_zero] at hh
    exact (mul_eq_zero.mp ((div_eq_zero_iff.mp hh).resolve_right hp.1.ne')).resolve_left
      (mul_ne_zero hc.ne' hv.ne')
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

theorem information_posDef {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (information p).PosDef := by
  let := probability (toFull hp)
  refine (ScoreMoments.of_projections (gradient_measurable hp) (score_projection_memLp hp hv2)
    (score_projection_mean hp hv2) fun v hae ↦ ?_).posDef
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact gradient_independent hp (congrFun he)

theorem scoreMoments {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨information_posDef hp hv2,gradient_measurable hp,score_projection_memLp hp hv2,
    score_projection_mean hp hv2,score_variance hp hv2⟩

theorem information_entry {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) (i j : Fin 3) :
    information p i j = ∫ x, scoreCoord x p i*scoreCoord x p j ∂law p := by
  let := probability (toFull hp)
  unfold information
  rw [covariance_eq_sub (scoreCoord_memLp hp hv2 i) (scoreCoord_memLp hp hv2 j),
    scoreCoord_mean hp hv2 i,scoreCoord_mean hp hv2 j,zero_mul,sub_zero]
  rfl

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (∫ x, rankOne x p ∂law p) = op (information p) :=
  (scoreIdentities hp hv2).matrix (information_entry hp hv2)

theorem mean_hessian {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp hv2,integral_rankOne_eq hp hv2]


end Asymptotics.GedRegular
end
