module

public import Asymptotics.Uniform.ExpMoments
import Mathlib.Probability.ProductMeasure
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # Regular MLE limits along drifting natural parameters -/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.ExpFamily.Model

variable {X : Type*} [MeasurableSpace X] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

private theorem map_inverse_information {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : V) J).map (op J⁻¹) = multivariateGaussian 0 J⁻¹ := by
  have hinv := Matrix.posDef_inv_iff.mpr hJ
  have hmid (x : V) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
    rfl
  apply IsGaussian.ext
  · change (∫ x : V, x ∂(multivariateGaussian (0 : V) J).map (op J⁻¹)) = _
    rw [ContinuousLinearMap.integral_id_map, integral_id_multivariateGaussian',
      integral_id_multivariateGaussian, map_zero]
    exact IsGaussian.integrable_id
  · ext x y
    rw [covarianceBilin_map (by exact IsGaussian.memLp_two_id),
      covarianceBilin_multivariateGaussian hJ.posSemidef,
      covarianceBilin_multivariateGaussian hinv.posSemidef,
      ← Matrix.inner_toEuclideanCLM, ← Matrix.inner_toEuclideanCLM]
    have he : (op J⁻¹).adjoint = op J⁻¹ := by
      rw [← ContinuousLinearMap.star_eq_adjoint, ← map_star]
      exact congrArg op hinv.isHermitian.eq
    rw [he, hmid]
    exact information_inner_comm hinv.isHermitian _ _

variable (F : Model X d)
variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- A maximizing estimator along a convergent sequence of interior natural
parameters has the centered Gaussian limit with inverse information at the limit.
Rows may have distinct probability spaces and need no cross-row independence. -/
theorem mle_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) x ↦ Real.sqrt (n : ℝ) • (m n x - q n))
      atTop id P (multivariateGaussian 0 (F.information p)⁻¹) := by
  let J := F.information p
  let T := op J⁻¹
  let Q := multivariateGaussian (0 : V) J⁻¹
  let Q₀ := multivariateGaussian (0 : V) J
  let R := Measure.infinitePi P
  let eval (n : ℕ) (x : ∀ n, Ω n) := x n
  have hEval (n : ℕ) : MeasurePreserving (eval n) R (P n) :=
    measurePreserving_eval_infinitePi P n
  let S (n : ℕ) := normalizedScore (sample n) (F.score (q n)) n
  have hS : TendstoInDistribution S atTop id P Q₀ :=
    F.normalized_score_limit hp hq hqD hmin sample
  have hMap {g : ∀ n, Ω n → V} (hg : ∀ n, AEMeasurable (g n) (P n)) (n : ℕ) :
      R.map (g n ∘ eval n) = (P n).map (g n) := by
    have hg' : AEMeasurable (g n) (R.map (eval n)) := (hEval n).map_eq.symm ▸ hg n
    rw [← AEMeasurable.map_map_of_aemeasurable hg' (hEval n).aemeasurable, (hEval n).map_eq]
  have hLift : TendstoInDistribution (fun n ↦ S n ∘ eval n) atTop id (fun _ ↦ R) Q₀ := by
    refine ⟨fun n ↦ (hS.forall_aemeasurable n).comp_quasiMeasurePreserving
      (hEval n).quasiMeasurePreserving, aemeasurable_id, ?_⟩
    exact hS.tendsto.congr fun n ↦ Subtype.ext (hMap hS.forall_aemeasurable n).symm
  let b (n : ℕ) := T ∘ (S n ∘ eval n)
  have hb : TendstoInDistribution b atTop id (fun _ ↦ R) Q := by
    have hh := hLift.continuous_comp T.continuous
    refine ⟨hh.forall_aemeasurable, aemeasurable_id, ?_⟩
    have ht := hh.tendsto
    have hmap : Q₀.map T = Q := map_inverse_information (show J.PosDef from hmin)
    simpa only [Function.comp_id, Measure.map_id, hmap] using ht
  let a (n : ℕ) (u : V) := q n + Uniform.scale n • u
  let D (n : ℕ) := a n ⁻¹' F.domain
  let L (n : ℕ) (x : ∀ n, Ω n) : V →ₗ[ℝ] ℝ :=
    (innerSL ℝ (-S n (eval n x))).toLinearMap
  let A (n : ℕ) (x : ∀ n, Ω n) (u : V) :=
    (n : ℝ) * (F.partition (a n u) - F.partition (q n) -
      Uniform.scale n * ⟪∫ y, F.statistic y ∂F.law (q n), u⟫) + L n x u
  have hD (K : Set V) (hK : IsCompact K) : ∀ᶠ n in atTop, K ⊆ D n := by
    obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (F.isOpen_domain.mem_nhds hp)
    obtain ⟨B, hB⟩ := isBounded_iff_forall_norm_le.mp hK.isBounded
    have hscale : Tendsto Uniform.scale atTop (𝓝 0) :=
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    filter_upwards [Metric.tendsto_nhds.mp hq (r / 2) (half_pos hr),
      (hscale.mul_const B).eventually_lt_const (by simpa only [zero_mul] using half_pos hr)]
      with n hn hs
    intro u hu
    apply hball
    change q n + Uniform.scale n • u ∈ Metric.ball p r
    rw [Metric.mem_ball, dist_eq_norm, add_comm, add_sub_assoc]
    apply (norm_add_le _ _).trans_lt
    rw [norm_smul, Real.norm_of_nonneg (by unfold Uniform.scale; positivity)]
    have hmul := (mul_le_mul_of_nonneg_left (hB u hu)
      (show 0 ≤ Uniform.scale n by unfold Uniform.scale; positivity)).trans_lt hs
    rw [dist_eq_norm] at hn
    linarith only [hn, hmul]
  have hA (n : ℕ) (x : ∀ n, Ω n) : ConvexOn ℝ (D n) (A n x) := by
    let a' : V →ᵃ[ℝ] V :=
      { toFun := a n
        linear := Uniform.scale n • LinearMap.id
        map_vadd' := fun u v ↦ by dsimp [a]; simp only [smul_add]; abel }
    have hc := (F.partition_convex.comp_affineMap a').add_const (-F.partition (q n))
    have hlin : ConvexOn ℝ (D n)
        (fun u : V ↦ (n : ℝ) * (-Uniform.scale n * ⟪∫ y, F.statistic y ∂F.law (q n), u⟫) +
          L n x u) := by
      refine ⟨hc.1, ?_⟩
      intro u hu v hv c e hc' he' hce
      simp only [inner_add_right, real_inner_smul_right, map_add, map_smul, smul_eq_mul]
      ring_nf
      exact le_rfl
    convert (ConvexOn.smul (Nat.cast_nonneg n : 0 ≤ (n : ℝ)) hc).add hlin using 1
    funext u
    change _ = (n : ℝ) * (F.partition (a n u) + -F.partition (q n)) + _
    ring
  have hpos (u : V) (hu : u ≠ 0) : 0 < ⟪op J u, u⟫ := by
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    exact hmin.dotProduct_mulVec_pos (fun h ↦ hu (WithLp.ofLp_injective 2 h))
  have hsym (u v : V) : ⟪op J u, v⟫ = ⟪op J v, u⟫ :=
    (information_inner_comm hmin.isHermitian u v).trans (real_inner_comm _ _)
  have hnonneg (u : V) : 0 ≤ ⟪op J u, u⟫ := by
    by_cases hu : u = 0
    · simp [hu]
    · exact (hpos u hu).le
  have hmid (u : V) : op J (T u) = u := by
    rw [show T = op J⁻¹ from rfl, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hmin.isUnit), map_one]
    rfl
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (op J) hpos
  let e (n : ℕ) (x : Ω n) := Real.sqrt (n : ℝ) • (m n x - q n)
  let e' (n : ℕ) := e n ∘ eval n
  have hOpt :
      Tendsto (fun n ↦ R {x | ¬ (e' n x ∈ D n ∧ IsMinOn (A n x) (D n) (e' n x))})
        atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine (measure_mono ?_).trans ((hEval n).measure_preimage_le _)
    intro x hx
    change ¬ (m n (eval n x) ∈ F.domain ∧ IsMaxOn
      (sampleLogLikelihood (sample n) F.logDensity n (eval n x)) F.domain (m n (eval n x)))
    intro hg
    apply hx
    have hr : 0 < (n : ℝ) := by exact_mod_cast hn
    have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 hr
    have hscale : Uniform.scale n * Real.sqrt (n : ℝ) = 1 := inv_mul_cancel₀ hs.ne'
    have he : a n (e' n x) = m n (eval n x) := by
      simp [a, e', e, smul_smul, hscale]
    have hc (u : V) : A n x u =
        sampleLogLikelihood (sample n) F.logDensity n (eval n x) (q n) -
          sampleLogLikelihood (sample n) F.logDensity n (eval n x) (a n u) := by
      simp only [A, L, ContinuousLinearMap.coe_coe, innerSL_apply_apply, inner_neg_left,
        S, normalizedScore, real_inner_smul_left, sum_inner, score, inner_sub_left,
        a, sampleLogLikelihood, logDensity, Finset.sum_sub_distrib, inner_add_right,
        real_inner_smul_right, Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_const,
        Finset.card_range, Uniform.scale, ← Nat.cast_smul_eq_nsmul ℝ]
      ring
    refine ⟨show a n (e' n x) ∈ F.domain from he ▸ hg.1, fun u hu ↦ ?_⟩
    change A n x (e' n x) ≤ A n x u
    rw [hc, hc, he]
    exact sub_le_sub_left (hg.2 (show a n u ∈ F.domain from hu)) _
  have hlin : TendstoInMeasure R (fun n x ↦ e' n x - b n x) atTop (fun _ ↦ 0) := by
    refine convex_argmin_in_probability hD hA (convex_quadratic (op J) hsym hnonneg) L
      ?_ (boundedInProbability_of_limit hb) (half_pos hk) ?_ hOpt
    · intro u
      have H := tendstoInMeasure_of_tendsto_ae (μ := R)
        (fun n ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
          F.partition_rootN_expansion_drifting hp hq u)
      refine H.congr (fun n ↦ ae_of_all _ fun x ↦ ?_) EventuallyEq.rfl
      dsimp [A, a]
      ring
    · intro n x u
      have H := quadratic_growth (op J) hsym hbound (hmid (S n (eval n x))) u
      simpa only [L, b, Function.comp_apply, ContinuousLinearMap.coe_coe, innerSL_apply_apply,
        inner_neg_left, sub_eq_add_neg] using H
  have hem (n : ℕ) : AEMeasurable (e n) (P n) :=
    ((hm n).sub_const (q n)).const_smul (Real.sqrt (n : ℝ)) |>.aemeasurable
  have heLift := tendstoInDistribution_of_tendstoInMeasure_sub e' id hb hlin
    (fun n ↦ (hem n).comp_quasiMeasurePreserving (hEval n).quasiMeasurePreserving)
  refine ⟨hem, aemeasurable_id, ?_⟩
  exact heLift.tendsto.congr fun n ↦ Subtype.ext (hMap hem n)

end Asymptotics.ExpFamily.Model

end
