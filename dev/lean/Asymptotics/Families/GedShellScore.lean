module

public import Asymptotics.Families.GedRegularLimit
import Mathlib.Analysis.Calculus.ParametricIntegral

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.GedRegular

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

theorem logDensity_measurable (q : V) : Measurable (fun x ↦ logDensity x q) :=
  Ged.measurable_logDensity (Ged.chart (tuple q))

theorem local_score_envelopes {p : V} (hp : p ∈ domain) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ domain ∧
      ∃ C c B : ℝ, ∃ N : ℕ, 0 < C ∧ 0 < c ∧ 0 < B ∧
      (∀ x q, q ∈ Metric.closedBall p r → density x q ≤ C*exp (-c*|x|)) ∧
      (∀ x q, q ∈ Metric.closedBall p r → ‖gradient x q‖ ≤ B*(1+|x|)^N) := by
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (domain_open.mem_nhds hp)
  have hsub : Metric.closedBall p (r/2) ⊆ domain :=
    (Metric.closedBall_subset_ball (by linarith)).trans hball
  have hK : IsCompact (Metric.closedBall p (r/2)) := isCompact_closedBall _ _
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope hK (fun q hq ↦ toFull (hsub hq))
  obtain ⟨B,hB,N,hE⟩ := compact_score_envelope hK hsub
  exact ⟨r/2,half_pos hr,hsub,C,c,B,N,hC,hc,hB,hD,hE⟩

theorem shell_scoreCoord_square_integrable {p : V} (hp : p ∈ domain) (i : Fin 3) :
    Integrable (fun x ↦ (scoreCoord x p i)^2) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_score_envelopes hp
  have hpk : p ∈ Metric.closedBall p r := Metric.mem_closedBall_self hr.le
  apply ((power_integrable (toFull hp) (2*N)).const_mul (B^2)).mono'
    ((scoreCoord_continuous_obs hp i).pow 2).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(scoreCoord x p i)^2‖ ≤ B^2*(1+|x|)^(2*N)
  rw [Real.norm_of_nonneg (sq_nonneg _),Nat.mul_comm 2 N,pow_mul]
  have hi := (PiLp.norm_apply_le (gradient x p) i).trans (hE x p hpk)
  change ‖scoreCoord x p i‖ ≤ _ at hi
  simpa only [Real.norm_eq_abs,sq_abs,mul_pow] using
    pow_le_pow_left₀ (norm_nonneg (scoreCoord x p i)) hi 2

theorem shell_scoreCoord_memLp {p : V} (hp : p ∈ domain) (i : Fin 3) :
    MemLp (fun x ↦ scoreCoord x p i) 2 (law p) :=
  (memLp_two_iff_integrable_sq (scoreCoord_continuous_obs hp i).aestronglyMeasurable).2
    (shell_scoreCoord_square_integrable hp i)

theorem shell_gradient_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ gradient x p) (law p) := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_score_envelopes hp
  apply ((power_integrable (toFull hp) N).const_mul B).mono'
    (gradient_measurable hp).aestronglyMeasurable
  exact ae_of_all _ fun x ↦ hE x p (Metric.mem_closedBall_self hr.le)

theorem shell_gradient_memLp {p : V} (hp : p ∈ domain) :
    MemLp (fun x ↦ gradient x p) 2 (law p) :=
  memLp_piLp_iff.mpr (shell_scoreCoord_memLp hp)

theorem shell_centered_score {p : V} (hp : p ∈ domain) :
    (∫ x, gradient x p ∂law p) = 0 := by
  obtain ⟨r,hr,hball,C,c,B,N,hC,hc,hB,hD,hE⟩ := local_score_envelopes hp
  let K := Metric.closedBall p r
  have hpK : p ∈ K := Metric.mem_closedBall_self hr.le
  let F' (q : V) (x : ℝ) : V →L[ℝ] ℝ := density x q • innerSL ℝ (gradient x q)
  have hfmi : AEStronglyMeasurable (F' p) volume :=
    ((density_measurable p).smul ((innerSL ℝ).continuous.measurable.comp
      (gradient_measurable hp))).aestronglyMeasurable
  let E (x : ℝ) := C*B*((1+|x|)^N*exp (-c*|x|))
  have hEi : Integrable E := (weighted_exp_integrable c hc N).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q ∈ K) : ‖F' q x‖ ≤ E x := by
    unfold F' E
    rw [norm_smul,Real.norm_of_nonneg (density_pos x q).le,innerSL_apply_norm]
    calc
      _ ≤ (C*exp (-c*|x|))*(B*((1+|x|)^N)) :=
        mul_le_mul (hD x q hq) (hE x q hq) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun q x ↦ density x q) (F' := F') (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (Eventually.of_forall fun q ↦ (density_measurable q).aestronglyMeasurable)
    (density_integrable (toFull hp)) hfmi (ae_of_all _ hbound) hEi
    (ae_of_all _ fun x q hq ↦ density_deriv x (hball hq))
  have heq : (fun q ↦ ∫ x, density x q) =ᶠ[𝓝 p] fun _ ↦ (1:ℝ) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact density_integral (toFull (hball hq))
  have hz := (hder.congr_of_eventuallyEq heq.symm).unique (hasFDerivAt_const 1 p)
  have hweighted : Integrable (fun x ↦ density x p • gradient x p) := by
    apply hEi.mono' ((density_measurable p).smul (gradient_measurable hp)).aestronglyMeasurable
    filter_upwards [] with x
    have hh := hbound x p hpK
    change ‖density x p • gradient x p‖ ≤ E x
    rw [norm_smul]
    simpa only [F',norm_smul,innerSL_apply_norm] using hh
  rw [law_eq,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ p).le]
  have hh := (innerSL ℝ).integral_comp_comm hweighted
  simp only [map_smul] at hh
  change (∫ x,F' p x) = innerSL ℝ (∫ x,density x p • gradient x p) at hh
  rw [hz] at hh
  have hn := congrArg norm hh.symm
  rw [innerSL_apply_norm,norm_zero] at hn
  exact norm_eq_zero.mp hn

theorem shell_score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪gradient x p,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply, Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (shell_scoreCoord_memLp hp i).mul_const (v i)

theorem shell_score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫_ℝ ∂law p) = 0 := by
  have h := (innerSL ℝ v).integral_comp_comm (shell_gradient_integrable hp)
  rw [shell_centered_score hp,map_zero] at h
  change (∫ x, ⟪v,gradient x p⟫_ℝ ∂law p) = 0 at h
  simpa only [real_inner_comm v] using h

theorem shell_score_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪gradient x p,v⟫_ℝ; law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := probability (toFull hp)
  have h := shell_scoreCoord_memLp hp
  rw [← covariance_self (shell_score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply,gradient]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem shell_information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := probability (toFull hp)
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪gradient y p,v⟫_ℝ; law p] by
    rw [shell_score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (shell_score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (hc.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (gradient_independent hp (congrFun he)))

theorem shell_scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ gradient x p) (information p) :=
  ⟨shell_information_posDef hp,gradient_measurable hp,shell_score_projection_memLp hp,
    shell_score_projection_mean hp,shell_score_variance hp⟩

theorem shell_score_second {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x, ⟪gradient x p,v⟫^2 ∂law p) = ⟪op (information p) v,v⟫ := by
  let := probability (toFull hp)
  have h := shell_score_projection_memLp hp v
  have hv := shell_score_variance hp v
  rw [variance_eq_sub h,shell_score_projection_mean hp,zero_pow (by decide : 2 ≠ 0),sub_zero] at hv
  exact hv

end Asymptotics.GedRegular
end
