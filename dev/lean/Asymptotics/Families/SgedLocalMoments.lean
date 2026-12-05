module

public import Asymptotics.Families.SgedScoreRank
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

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

theorem scoreCoord_square_integrable {p : V} (hp : p ∈ smoothDomain)  (i : Fin 4) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull (smooth_to_domain hp)) N).const_mul B).mono'
    ((scoreCoord_continuous_obs hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B*(1+|x|)^N
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  have hi := PiLp.norm_apply_le (score x p) i
  change ‖scoreCoord x p i‖ ≤ ‖score x p‖ at hi
  exact (by simpa [Real.norm_eq_abs,sq_abs] using pow_le_pow_left₀ (norm_nonneg _) hi 2 :
    (scoreCoord x p i)^2 ≤ ‖score x p‖^2).trans (hE x p hpk).2

theorem scoreCoord_memLp {p : V} (hp : p ∈ smoothDomain)  (i : Fin 4) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous_obs hp i).aestronglyMeasurable).2
    (scoreCoord_square_integrable hp i)

theorem density_deriv (x : ℝ) {p : V} (hp : p ∈ smoothDomain) :
    HasFDerivAt (density x) (density x p • innerSL ℝ (score x p)) p :=
  (log_deriv x hp).exp

private noncomputable def scoreDensity (q : V) (x : ℝ) : V :=
  density x q • score x q

private noncomputable def scoreDensityDeriv (q : V) (x : ℝ) : V →L[ℝ] V :=
  density x q • (hessian x q + (innerSL ℝ (score x q)).smulRight (score x q))

private theorem scoreDensity_deriv (x : ℝ) {p : V} (hp : p ∈ smoothDomain)  :
    HasFDerivAt (fun q ↦ scoreDensity q x) (scoreDensityDeriv p x) p := by
  have h := (density_deriv x hp).smul (score_deriv x hp)
  refine h.congr_fderiv ?_
  ext v
  simp [scoreDensityDeriv,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul,add_comm]

private theorem scoreDensity_measurable {q : V} (hq : q ∈ smoothDomain) :
    Measurable (scoreDensity q) :=
  (density_measurable q).smul (score_measurable hq)

private theorem scoreDensityDeriv_measurable {q : V} (hq : q ∈ smoothDomain)  :
    Measurable (scoreDensityDeriv q) := by
  have hg := score_measurable hq
  have hh := hessian_measurable hq
  have hinner : Measurable (fun x ↦ innerSL ℝ (score x q)) :=
    (innerSL ℝ).continuous.measurable.comp hg
  have hrank : Measurable (fun x ↦ (innerSL ℝ (score x q)).smulRight (score x q)) := by
    have hc : Continuous (fun x ↦ score x q) :=
      (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
        (continuous_pi fun i ↦ scoreCoord_continuous_obs hq i)
    apply Continuous.measurable
    exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
      ((innerSL ℝ).continuous.comp hc)).clm_apply hc
  exact (density_measurable q).smul (hh.add hrank)

theorem centered_score {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, score x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (score x q)
  have hfm (q : V) : Measurable (fun x ↦ density x q) := density_measurable q
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable p).smul ((innerSL ℝ).continuous.measurable.comp
      (score_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*(1+B)*((1+|x|)^N*exp (-c*|x|))
  have hEi : Integrable E := (GedRegular.weighted_exp_integrable c hc N).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    have hnorm : ‖score x q‖ ≤ (1+B)*((1+|x|)^N) := by
      have hh := (hE x q hq).2
      have h := sq_nonneg (‖score x q‖-1)
      nlinarith only [hh,h,(show 1 ≤ (1+|x|)^N by exact one_le_pow₀ (by linarith [abs_nonneg x])),norm_nonneg (score x q)]
    have hinner : ‖innerSL ℝ (score x q)‖ = ‖score x q‖ := innerSL_apply_norm ℝ _
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ q).le),hinner]
    calc
      _ ≤ (C*exp (-c*|x|))*((1+B)*((1+|x|)^N)) :=
        mul_le_mul (hD x q hq) hnorm (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hF'i : Integrable (F' p) := hEi.mono' hfmi (ae_of_all _ fun x ↦ hbound x p hpK)
  have hpD : p ∈ smoothDomain := hp
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (hfm q).aestronglyMeasurable) (density_integrable (toFull (smooth_to_domain hpD)))
    hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hsub hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (toFull (smooth_to_domain (hsub hq)))
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (scoreDensity p) := by
    apply hEi.mono' (scoreDensity_measurable hp).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • score x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hE' (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos _ p).le
  simp only [hE']
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [scoreDensity,map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • score x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (score x p)).smulRight (score x p)

private theorem rankOne_measurable {p : V} (hp : p ∈ smoothDomain) : Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ score x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖score x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull (smooth_to_domain hp)) N).const_mul B).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  exact (hE x p hpk).2

theorem hessian_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull (smooth_to_domain hp)) N).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  exact (hE x p hpk).1

theorem score_integrable {p : V} (hp : p ∈ smoothDomain)  :
    Integrable (fun x ↦ score x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull (smooth_to_domain hp)) N).const_mul (1+B)).mono'
    (score_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  have hh := (hE x p hpk).2
  change ‖score x p‖ ≤ (1+B)*(1+|x|)^N
  nlinarith only [hh,sq_nonneg (‖score x p‖-1),(show 1 ≤ (1+|x|)^N by exact one_le_pow₀ (by linarith [abs_nonneg x]))]

/-- The information identity from the derivative of the centered score.
Both derivatives under the Lebesgue integral have a common integrable
polynomially weighted Student kernel envelope. -/
theorem mean_hessian_rankOne {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_envelopes hp
  have hsub := hball
  let K := Metric.closedBall p r
  have hK : IsCompact K := isCompact_closedBall _ _
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B)*(((1+|x|)^N)*exp (-c*|x|))
  have hEi : Integrable E := (GedRegular.weighted_exp_integrable c hc N).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖scoreDensityDeriv q x‖ ≤ E x := by
    unfold scoreDensityDeriv E
    rw [norm_smul,Real.norm_of_nonneg (show 0 ≤ density x q from (density_pos _ q).le)]
    change density x q * ‖hessian x q+rankOne x q‖ ≤ _
    have hsum : ‖hessian x q+rankOne x q‖ ≤ (B+B)*((1+|x|)^N) := by
      refine (norm_add_le _ _).trans ?_
      rw [norm_rankOne]
      linarith only [(hE x q hq).1,(hE x q hq).2]
    calc
      _ ≤ (C*exp (-c*|x|))*((B+B)*((1+|x|)^N)) :=
        mul_le_mul (hD x q hq) hsum (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hFint : Integrable (scoreDensity p) := by
    have hh := score_integrable hp
    rw [law_eq,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ p).le
    change Integrable (fun x ↦ density x p • score x p)
    simpa only [he] using hh
  have hFmeas : ∀ᶠ q in 𝓝 p, AEStronglyMeasurable (scoreDensity q) volume := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact (scoreDensity_measurable (hsub hq)).aestronglyMeasurable
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := scoreDensity) (F' := scoreDensityDeriv) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr) hFmeas hFint
    (scoreDensityDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ scoreDensity_deriv x (hsub hq))
  have hEq : (fun q ↦ ∫ x, scoreDensity q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    have hh := centered_score (hsub hq)
    rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
    have he (x : ℝ) : (ENNReal.ofReal (density x q)).toReal = density x q :=
      ENNReal.toReal_ofReal (density_pos _ q).le
    simpa only [he,scoreDensity] using hh
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x, hessian x p+rankOne x p ∂law p) = 0 := by
    rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
      ENNReal.toReal_ofReal (density_pos _ p).le
    simpa only [he,scoreDensityDeriv,rankOne] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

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
  have h := scoreCoord_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,← scoreCoord_eq]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring



theorem information_posDef {p : V} (hp : p ∈ smoothDomain)  :
    (information p).PosDef := by
  let := probability (toFull (smooth_to_domain hp))
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score y p,v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ score x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_independent hp (congrFun he)))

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
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 4, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 4, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,← scoreCoord_eq,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl (fun j _ ↦ by ring)
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _

theorem mean_hessian {p : V} (hp : p ∈ smoothDomain)  :
    (∫ x, hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]



end Asymptotics.SgedRegular
end
