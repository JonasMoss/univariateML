module

public import Asymptotics.Uniform.ExpFamily
public import Asymptotics.Uniform.Coverage
public import Asymptotics.ExpFamily.Poisson
import all Asymptotics.ExpFamily.Poisson
public import Asymptotics.ExpFamily.Families.Binom
import all Asymptotics.ExpFamily.Families.Binom
public import Asymptotics.ExpFamily.Normal
import all Asymptotics.ExpFamily.Normal
public import Asymptotics.Uniform.PoissonLR
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Probability.ProductMeasure
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # Likelihood-ratio limits along drifting natural parameters -/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology RealInnerProductSpace InnerProductSpace
open scoped ENNReal NNReal Matrix MatrixOrder Matrix.Norms.L2Operator

namespace Asymptotics.Uniform

/-- Chi-square with d degrees of freedom, defined as the squared norm of a
standard Gaussian vector (equivalently the sum of d independent squared
standard normal variables). -/
@[expose] noncomputable def chiSquare (d : ℕ) : Measure ℝ :=
  (stdGaussian (EuclideanSpace ℝ (Fin d))).map (fun x ↦ ‖x‖ ^ 2)

instance (d : ℕ) : IsProbabilityMeasure (chiSquare d) :=
  by
    unfold chiSquare
    exact (Measure.isProbabilityMeasure_map_iff (by fun_prop)).mpr inferInstance

/-- Positive-dimensional chi-square laws have no atoms. -/
theorem chiSquare_singleton (d : ℕ) (hd : 0 < d) (c : ℝ) :
    chiSquare d {c} = 0 := by
  obtain ⟨k, rfl⟩ := Nat.exists_eq_succ_of_ne_zero hd.ne'
  let G := gaussianReal 0 1
  let I := Fin (k + 1)
  let μ := Measure.pi (fun _ : I ↦ G)
  let e := MeasurableEquiv.piFinSuccAbove (fun _ : I ↦ ℝ) (0 : I)
  have hE := measurePreserving_piFinSuccAbove (fun _ : I ↦ G) (0 : I)
  let A : Set (ℝ × (Fin k → ℝ)) := {y | y.1 ^ 2 + ∑ i, (y.2 i)^2 = c}
  have hA : MeasurableSet A := measurableSet_eq_fun (by fun_prop) measurable_const
  have hnull : (G.prod (Measure.pi (fun _ : Fin k ↦ G))) A = 0 := by
    rw [Measure.prod_apply_symm hA]
    rw [← lintegral_zero]
    apply lintegral_congr_ae
    apply ae_of_all _
    intro y
    let := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
    apply measure_mono_null (t := {Real.sqrt (c - ∑ i, (y i)^2),
      -Real.sqrt (c - ∑ i, (y i)^2)}) _ (Set.Countable.measure_zero (by simp) _)
    intro x hx
    change x ^ 2 + ∑ i, (y i)^2 = c at hx
    have heq : x^2 = c - ∑ i, (y i)^2 := by linarith
    have hs : Real.sqrt (c - ∑ i, (y i)^2) = |x| := by rw [← heq, Real.sqrt_sq_eq_abs]
    rw [hs]
    by_cases hx' : 0 ≤ x <;> simp [abs_of_nonneg, abs_of_neg, hx', lt_of_not_ge]
  have hpre : {x : I → ℝ | ‖WithLp.toLp 2 x‖ ^ 2 = c} = e ⁻¹' A := by
    ext x
    change ‖(WithLp.toLp 2 x : EuclideanSpace ℝ I)‖ ^ 2 = c ↔
      (e x).1 ^ 2 + ∑ i, ((e x).2 i)^2 = c
    rw [PiLp.norm_sq_eq_of_L2, Fin.sum_univ_succ]
    simp [e, I, Real.norm_eq_abs, sq_abs, MeasurableEquiv.piFinSuccAbove, Fin.tail]
  rw [chiSquare, ← map_pi_eq_stdGaussian, Measure.map_map (by fun_prop) (by fun_prop),
    Measure.map_apply (by fun_prop) (measurableSet_singleton c)]
  change μ {x : I → ℝ | ‖WithLp.toLp 2 x‖ ^ 2 = c} = 0
  rw [hpre, ← Measure.map_apply e.measurable hA, hE.map_eq]
  exact hnull

theorem chiSquare_frontier_Iic (d : ℕ) (hd : 0 < d) (c : ℝ) :
    chiSquare d (frontier (Iic c)) = 0 := by
  rw [frontier_Iic]
  exact chiSquare_singleton d hd c

/-- The one-degree-of-freedom cutoff agrees with the two-sided normal cutoff
used by the direct Poisson LR theorem. -/
theorem chiSquare_one_cdf {z : ℝ} (hz : 0 ≤ z) :
    (chiSquare 1).real (Iic (z^2)) = (gaussianReal 0 1).real (Icc (-z) z) := by
  have hmap : (stdGaussian (EuclideanSpace ℝ (Fin 1))).map
      (fun x : EuclideanSpace ℝ (Fin 1) ↦ x 0) = gaussianReal 0 1 := by
    rw [← multivariateGaussian_zero_one]
    simpa using (measurePreserving_eval_multivariateGaussian
      (μ := (0 : EuclideanSpace ℝ (Fin 1))) (S := (1 : Matrix (Fin 1) (Fin 1) ℝ))
      Matrix.PosSemidef.one (i := (0 : Fin 1))).map_eq
  unfold Measure.real chiSquare
  rw [Measure.map_apply (by fun_prop) measurableSet_Iic, ← hmap,
    Measure.map_apply (by fun_prop) measurableSet_Icc]
  apply congrArg ENNReal.toReal
  apply congrArg (fun s : Set (EuclideanSpace ℝ (Fin 1)) ↦ stdGaussian _ s)
  ext x
  change ‖x‖ ^ 2 ≤ z^2 ↔ -z ≤ x 0 ∧ x 0 ≤ z
  rw [PiLp.norm_sq_eq_of_L2, Fin.sum_univ_one, Real.norm_eq_abs, sq_abs]
  rw [← abs_le, ← sq_abs (x 0), sq_le_sq₀ (abs_nonneg _) hz]


end Asymptotics.Uniform

namespace Asymptotics.Uniform.Poisson

/-- The direct Poisson LR theorem, including the boundary estimate zero,
has the same chi-square calibration as the generic Wilks theorem. -/
theorem lr_coverage_uniform_chiSquare {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    (laws : ℝ≥0 → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (poissonMeasure r))
    {K : Set ℝ≥0} (hK : IsCompact K) (hpos : K ⊆ Ioi 0)
    {z : ℝ} (hz : 0 ≤ z) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real
        {x | likelihoodRatio (r := fun _ ↦ r) (samples r) n x ≤ z^2})
      (fun _ ↦ (chiSquare 1).real (Iic (z^2))) atTop K := by
  rw [chiSquare_one_cdf hz]
  exact lr_coverage_uniform laws samples hK hpos hz

end Asymptotics.Uniform.Poisson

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

/-- A totalized likelihood ratio, set to zero when the estimator is outside
the natural domain. -/
@[expose] noncomputable def lrStatistic {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) (F.law (q n))) (m : ∀ n, Ω n → V)
    (n : ℕ) (x : Ω n) : ℝ := by
  classical
  exact if m n x ∈ F.domain then
    2 * (sampleLogLikelihood (sample n) F.logDensity n x (m n x) -
      sampleLogLikelihood (sample n) F.logDensity n x (q n)) else 0

/-- Limit of the likelihood ratio as a Gaussian information quadratic. -/
theorem lr_quadratic_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (F.lrStatistic sample m) atTop
      (fun x : V ↦ ⟪op (F.information p) x, x⟫) P
      (multivariateGaussian 0 (F.information p)⁻¹) := by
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
  have hc (n : ℕ) (x : ∀ n, Ω n) (u : V) : A n x u =
      sampleLogLikelihood (sample n) F.logDensity n (eval n x) (q n) -
        sampleLogLikelihood (sample n) F.logDensity n (eval n x) (a n u) := by
    simp only [A, L, ContinuousLinearMap.coe_coe, innerSL_apply_apply, inner_neg_left,
      S, normalizedScore, real_inner_smul_left, sum_inner, score, inner_sub_left,
      a, sampleLogLikelihood, logDensity, Finset.sum_sub_distrib, inner_add_right,
      real_inner_smul_right, Finset.sum_add_distrib, ← Finset.mul_sum, Finset.sum_const,
      Finset.card_range, Uniform.scale, ← Nat.cast_smul_eq_nsmul ℝ]
    ring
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
  let Z (n : ℕ) (x : ∀ n, Ω n) := F.lrStatistic sample m n (eval n x)
  let W (n : ℕ) (x : ∀ n, Ω n) := ⟪op J (b n x), b n x⟫
  have hW : TendstoInDistribution W atTop (fun x : V ↦ ⟪op J x, x⟫)
      (fun _ ↦ R) Q := TendstoInDistribution.continuous_comp
        (g := fun x : V ↦ ⟪op J x, x⟫) (show Continuous (fun x : V ↦ ⟪op J x, x⟫) from
        (op J).continuous.inner continuous_id) hb
  have hmeas (n : ℕ) : AEMeasurable (F.lrStatistic sample m n) (P n) := by
    classical
    let f := F.domain.piecewise F.partition (fun _ ↦ 0)
    have hf : Measurable f := ContinuousOn.measurable_piecewise
      (F.partition_convex.continuousOn F.isOpen_domain) continuousOn_const
      F.isOpen_domain.measurableSet
    let obs (i : ℕ) := ((sample n).law i).aemeasurable.mk ((sample n).obs i)
    have hobs (i : ℕ) : Measurable (obs i) := ((sample n).law i).aemeasurable.measurable_mk
    have heq : ∀ᵐ x ∂P n, ∀ i, (sample n).obs i x = obs i x :=
      ae_all_iff.mpr fun i ↦ ((sample n).law i).aemeasurable.ae_eq_mk
    have hL (r : Ω n → V) (hr : Measurable r) :
        Measurable (fun x ↦ ∑ i ∈ Finset.range n,
          (⟪F.statistic (obs i x), r x⟫ - f (r x))) := by
      exact Finset.measurable_sum _ fun i _ ↦
        ((F.measurable_statistic.comp (hobs i)).inner hr).sub (hf.comp hr)
    have h := (hL (m n) (hm n)).sub (hL (fun _ ↦ q n) measurable_const)
    have hh := (measurable_const.mul h : Measurable (fun x ↦ (2 : ℝ) *
      ((∑ i ∈ Finset.range n, (⟪F.statistic (obs i x), m n x⟫ - f (m n x))) -
       ∑ i ∈ Finset.range n, (⟪F.statistic (obs i x), q n⟫ - f (q n)))))
    let : DecidablePred (fun x : Ω n ↦ m n x ∈ F.domain) := Classical.decPred _
    let g (x : Ω n) := if m n x ∈ F.domain then
      2 * ((∑ i ∈ Finset.range n, (⟪F.statistic (obs i x), m n x⟫ - f (m n x))) -
        ∑ i ∈ Finset.range n, (⟪F.statistic (obs i x), q n⟫ - f (q n))) else 0
    have hg : Measurable g := hh.ite ((hm n) F.isOpen_domain.measurableSet) measurable_const
    apply hg.aemeasurable.congr
    filter_upwards [heq] with x hx
    by_cases hd : m n x ∈ F.domain <;>
      simp [g, lrStatistic, hd, sampleLogLikelihood, logDensity, f, hqD n, hx]
  have hdiff : TendstoInMeasure R (fun n x ↦ Z n x - W n x) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    simp only [sub_zero, Real.norm_eq_abs]
    intro δ hδ
    apply tendsto_order.2
    refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
    intro η hη
    have hthird : 0 < η / 4 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
    obtain ⟨Rb, _, hbTail⟩ := boundedInProbability_of_limit hb (η / 4) hthird
    obtain ⟨Re, _, heTail⟩ := boundedInProbability_of_limit heLift (η / 4) hthird
    let K := Metric.closedBall (0 : V) (max Rb Re)
    let ε := δ / 4
    have hε : 0 < ε := by dsimp [ε]; positivity
    have hquad := convex_quadratic (op J) hsym hnonneg
    have hlinC (n : ℕ) (x : ∀ n, Ω n) : ConcaveOn ℝ (D n) (L n x : V → ℝ) := by
      refine ⟨(hA n x).1, ?_⟩
      intro u hu v hv a c ha hc hac
      simp only [map_add, map_smul, le_refl]
    have huni := convex_uniform_in_probability (D := univ) isOpen_univ
      (fun u _ ↦ (hD {u} isCompact_singleton).mono fun _ h ↦ h (mem_singleton u))
      hquad (fun n x ↦ (hA n x).sub (hlinC n x)) (fun u _ ↦ by
        have H := tendstoInMeasure_of_tendsto_ae (μ := R)
          (fun n ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
            F.partition_rootN_expansion_drifting hp hq u)
        refine H.congr (fun n ↦ ae_of_all _ fun x ↦ ?_) EventuallyEq.rfl
        dsimp [A, a]
        ring) (K := K) (isCompact_closedBall _ _) (subset_univ _) hε
    filter_upwards [hbTail, heTail, huni.eventually (Iio_mem_nhds hthird),
      hOpt.eventually (Iio_mem_nhds hthird), hD K (isCompact_closedBall _ _),
      eventually_gt_atTop (0 : ℕ)] with n hbT heT hu ho hcover hn
    let B₁ := {x | Rb < ‖b n x‖}
    let B₂ := {x | Re < ‖e' n x‖}
    let B₃ := {x | ∃ u ∈ K, ε ≤ |A n x u - L n x u - ⟪op J u, u⟫ / 2|}
    let B₄ := {x | ¬ (e' n x ∈ D n ∧ IsMinOn (A n x) (D n) (e' n x))}
    have hsub : {x | δ ≤ |Z n x - W n x|} ⊆ B₁ ∪ B₂ ∪ B₃ ∪ B₄ := by
      intro x hx
      by_contra hout
      have hout' : ((x ∉ B₁ ∧ x ∉ B₂) ∧ x ∉ B₃) ∧ x ∉ B₄ := by
        simpa only [mem_union, not_or] using hout
      have hbK : b n x ∈ K := by
        rw [Metric.mem_closedBall, dist_zero_right]
        exact (le_of_not_gt hout'.1.1.1).trans (le_max_left _ _)
      have heK : e' n x ∈ K := by
        rw [Metric.mem_closedBall, dist_zero_right]
        exact (le_of_not_gt hout'.1.1.2).trans (le_max_right _ _)
      have hopt := not_not.mp hout'.2
      have herr (u : V) (hu : u ∈ K) :
          |A n x u - L n x u - ⟪op J u, u⟫ / 2| < ε :=
        lt_of_not_ge (fun h ↦ hout'.1.2 ⟨u, hu, h⟩)
      have hupper : A n x (e' n x) ≤ A n x (b n x) := hopt.2 (hcover hbK)
      have hg := quadratic_growth (op J) hsym hbound (hmid (S n (eval n x))) (e' n x)
      have hg' : ⟪op J (b n x), b n x⟫ / 2 + L n x (b n x) ≤
          ⟪op J (e' n x), e' n x⟫ / 2 + L n x (e' n x) := by
        have hg₀ := (mul_nonneg (half_pos hk).le (sq_nonneg _)).trans hg
        simp only [L, b, Function.comp_apply, ContinuousLinearMap.coe_coe,
          innerSL_apply_apply, inner_neg_left]
        linarith only [hg₀]
      have hLb : L n x (b n x) = - W n x := by
        simp only [L, W, ContinuousLinearMap.coe_coe, innerSL_apply_apply, inner_neg_left]
        rw [show op J (b n x) = S n (eval n x) from hmid _]
      have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 (by exact_mod_cast hn)
      have he : a n (e' n x) = m n (eval n x) := by
        simp [a, e', e, smul_smul, Uniform.scale, inv_mul_cancel₀ hs.ne']
      have hd : m n (eval n x) ∈ F.domain := he ▸ hopt.1
      have hZ : Z n x = -2 * A n x (e' n x) := by
        rw [hc, he]
        simp [Z, lrStatistic, hd]
        ring
      have h₁ := abs_lt.mp (herr _ hbK)
      have h₂ := abs_lt.mp (herr _ heK)
      rw [hLb] at hg' h₁
      change W n x / 2 + -W n x ≤ _ at hg'
      change -(ε) < A n x (b n x) - -W n x - W n x / 2 ∧ _ at h₁
      have h₁b := h₁.2
      change A n x (b n x) - -W n x - W n x / 2 < ε at h₁b
      have h₂a := h₂.1
      dsimp [ε] at h₁b h₂a
      change δ ≤ |Z n x - W n x| at hx
      rw [hZ] at hx
      have : |-2 * A n x (e' n x) - W n x| < δ := by
        apply abs_lt.mpr
        dsimp [ε] at h₁ h₂
        constructor <;> linarith only [h₁b, h₂a, hg', hupper]
      exact (not_lt_of_ge hx) this
    calc
      _ ≤ R (B₁ ∪ B₂ ∪ B₃ ∪ B₄) := measure_mono hsub
      _ ≤ R B₁ + R B₂ + R B₃ + R B₄ :=
        (measure_union_le _ _).trans (add_le_add
          ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)) le_rfl)
      _ < η := by
        have hh := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hbT heT) hu) ho
        have heq : η / 4 + η / 4 + η / 4 + η / 4 = η := by
          calc
            _ = (η / 4) * (1 + 1 + 1 + 1) := by simp [mul_add]
            _ = η := by norm_num; simp [ENNReal.div_mul_cancel]
        exact hh.trans_le heq.le
  have hZ := tendstoInDistribution_of_tendstoInMeasure_sub Z _ hW hdiff
    (fun n ↦ (hmeas n).comp_quasiMeasurePreserving (hEval n).quasiMeasurePreserving)
  refine ⟨hmeas, hZ.aemeasurable_limit, ?_⟩
  apply hZ.tendsto.congr
  intro n
  apply Subtype.ext
  change R.map (Z n) = (P n).map (F.lrStatistic sample m n)
  change R.map (F.lrStatistic sample m n ∘ eval n) = _
  have ha : AEMeasurable (F.lrStatistic sample m n) (R.map (eval n)) :=
    (hEval n).map_eq.symm ▸ hmeas n
  rw [← AEMeasurable.map_map_of_aemeasurable ha (hEval n).aemeasurable, (hEval n).map_eq]

/-- The information quadratic under the inverse-information Gaussian law
has the parameter-free chi-square distribution. -/
theorem information_quadratic_map {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : V) J⁻¹).map (fun x ↦ ⟪op J x, x⟫) =
      Uniform.chiSquare d := by
  let B := CFC.sqrt J⁻¹
  have hB : B * B = J⁻¹ :=
    CFC.sqrt_mul_sqrt_self _ (Matrix.posDef_inv_iff.mpr hJ).posSemidef.nonneg
  have hJB : (J * B) * B = 1 := by
    rw [Matrix.mul_assoc, hB, Matrix.mul_nonsing_inv _
      ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit)]
  have hBJ : B * (J * B) = 1 := mul_eq_one_comm.mp hJB
  have hself : (op B).adjoint = op B := by
    rw [← ContinuousLinearMap.star_eq_adjoint, ← map_star]
    exact congrArg op (CFC.sqrt_nonneg J⁻¹).isSelfAdjoint.star_eq
  have he (x : V) : ⟪op J (op B x), op B x⟫ = ‖x‖ ^ 2 := by
    rw [← ContinuousLinearMap.adjoint_inner_left, hself]
    have h : op B (op J (op B x)) = x := by
      rw [← mul_apply_eq_comp, ← mul_apply_eq_comp, ← map_mul, ← map_mul,
        Matrix.mul_assoc, hBJ, map_one]
      rfl
    rw [h, real_inner_self_eq_norm_sq]
  rw [multivariateGaussian, Uniform.chiSquare, Measure.map_map (by fun_prop) (by
    exact continuous_const.add (op B).continuous |>.measurable)]
  congr 1
  funext x
  simpa only [Function.comp_apply, zero_add] using he x

/-- Drifting Wilks theorem. -/
theorem lr_limit_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) :
    TendstoInDistribution (F.lrStatistic sample m) atTop id P (Uniform.chiSquare d) := by
  have h := F.lr_quadratic_limit_drifting hp hq hqD hmin sample m hm hmax
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id, information_quadratic_map hmin] using h.tendsto

/-- Coverage along drifting truths at a chi-square continuity cutoff. -/
theorem lr_coverage_drifting {q : ℕ → V} {p : V}
    (hp : p ∈ F.domain) (hq : Tendsto q atTop (𝓝 p)) (hqD : ∀ n, q n ∈ F.domain)
    (hmin : F.MinimalAt p) (sample : ∀ n, IIDSample (P n) (F.law (q n)))
    (m : ∀ n, Ω n → V) (hm : ∀ n, Measurable (m n))
    (hmax : Tendsto (fun n ↦ P n {x | ¬ (m n x ∈ F.domain ∧
      IsMaxOn (sampleLogLikelihood (sample n) F.logDensity n x) F.domain (m n x))})
      atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    Tendsto (fun n ↦ (P n).real {x | F.lrStatistic sample m n x ≤ c}) atTop
      (𝓝 ((Uniform.chiSquare d).real (Iic c))) :=
  Uniform.coverage_tendsto (F.lr_limit_drifting hp hq hqD hmin sample m hm hmax)
    measurableSet_Iic hc

/-- Compact-uniform LR coverage. -/
theorem lr_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ (Uniform.chiSquare d).real (Iic c)) atTop K := by
  apply Uniform.uniformOn_of_drifting hK
  intro q p hqK hp hq
  exact F.lr_coverage_drifting (P := fun n ↦ laws (q n) n) (hKD hp) hq
    (fun n ↦ hKD (hqK n)) (hmin p hp) (fun n ↦ samples (q n) n) (fun n ↦ m (q n) n)
    (fun n ↦ hm (q n) n) (hmax q p hqK hp hq) c hc

/-- Nominal coverage for a positive-dimensional family, stated directly at a
cutoff with chi-square mass one minus alpha. -/
theorem lr_coverage_uniform_nominal (hd : 0 < d)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ F.domain) (hmin : ∀ p ∈ K, F.MinimalAt p)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c α : ℝ) (hc : (Uniform.chiSquare d).real (Iic c) = 1 - α) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ 1 - α) atTop K := by
  rw [← hc]
  exact F.lr_coverage_uniform laws samples m hm hK hKD hmin hmax c
    (Uniform.chiSquare_frontier_Iic d hd c)

/-- Uniform coverage indexed by reported coordinates. Only continuity of the
natural-coordinate map on the compact set is needed; the estimators select
maxima in the natural representation. -/
theorem lr_coverage_uniform_indexed {Θ : Type*} [TopologicalSpace Θ] [FirstCountableTopology Θ]
    (t : Θ → V) (laws : Θ → ∀ n, Measure (Ω n))
    [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (F.law (t r)))
    (m : Θ → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set Θ} (hK : IsCompact K) (ht : ContinuousOn t K)
    (hKD : ∀ r ∈ K, t r ∈ F.domain) (hmin : ∀ r ∈ K, F.MinimalAt (t r))
    (hmax : ∀ (q : ℕ → Θ) (p : Θ), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ F.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) F.logDensity n x) F.domain (m (q n) n x))})
        atTop (𝓝 0)) (c : ℝ) (hc : Uniform.chiSquare d (frontier (Iic c)) = 0) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | F.lrStatistic (samples r) (m r) n x ≤ c})
      (fun _ ↦ (Uniform.chiSquare d).real (Iic c)) atTop K := by
  apply Uniform.uniformOn_of_drifting hK
  intro q p hqK hp hq
  have hqt : Tendsto (fun n ↦ t (q n)) atTop (𝓝 (t p)) :=
    (ht p hp).tendsto.comp (tendsto_nhdsWithin_iff.mpr ⟨hq, Eventually.of_forall hqK⟩)
  exact F.lr_coverage_drifting (P := fun n ↦ laws (q n) n) (hKD p hp) hqt
    (fun n ↦ hKD _ (hqK n)) (hmin p hp) (fun n ↦ samples (q n) n) (fun n ↦ m (q n) n)
    (fun n ↦ hm (q n) n) (hmax q p hqK hp hq) c hc

end Asymptotics.ExpFamily.Model

namespace Asymptotics.ExpFamily.Poisson

theorem lr_minimal (p : EuclideanSpace ℝ (Fin 1)) : model.MinimalAt p := by
  change (model.information p).PosDef
  rw [information_eq]
  exact Matrix.posDef_diagonal_iff.mpr fun _ ↦ Real.exp_pos _


local notation "V" => EuclideanSpace ℝ (Fin 1)
variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- Uniform coverage in the natural coordinates of this family. -/
theorem lr_coverage_uniform
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (model.law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ model.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) model.logDensity n x)
          model.domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | model.lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K :=
  model.lr_coverage_uniform laws samples m hm hK (fun _ _ ↦ mem_univ _)
    (fun p _ ↦ lr_minimal p) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 1 (by decide) cutoff)

omit [∀ n, IsProbabilityMeasure (P n)] in
/-- Exact Poisson deviance at a positive sample mean. The boundary mean zero
is handled by the direct Poisson theorem, not by the natural-coordinate MLE. -/
theorem lr_eq_deviance {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) (model.law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n)
    (h : Real.exp (m n x 0) =
      (∑ i ∈ Finset.range n, ((sample n).obs i x : ℝ)) / n)
    (hn : 0 < n) :
    model.lrStatistic sample m n x =
      2 * n * (Real.exp (m n x 0) * Real.log (Real.exp (m n x 0) / Real.exp (q n 0)) -
        Real.exp (m n x 0) + Real.exp (q n 0)) := by
  classical
  have hsum : (∑ i ∈ Finset.range n, ((sample n).obs i x : ℝ)) =
      (n : ℝ) * Real.exp (m n x 0) := by
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    rw [eq_div_iff hn'] at h
    linarith
  simp only [Model.lrStatistic, model, mem_univ, ite_true, sampleLogLikelihood, Model.logDensity,
    statistic_inner, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul, hsum, Real.log_div (Real.exp_ne_zero _) (Real.exp_ne_zero _),
    Real.log_exp]
  ring


/-- Compact-uniform LR coverage indexed by the reported parameter. The fitted
values are represented in natural coordinates. -/
theorem lr_coverage_uniform_reported
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) (model.law (toNatural r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ rateDomain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ model.domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) model.logDensity n x)
          model.domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | model.lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K := by
  have ht : ContinuousOn toNatural K := by
    intro r hr
    apply ContinuousAt.continuousWithinAt
    have h : ContinuousAt (fun x : V ↦ x 0) r :=
      (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.continuousAt
    exact (PiLp.continuous_toLp 2 (fun _ : Fin 1 ↦ ℝ)).continuousAt.comp
      (continuousAt_pi.mpr fun _ ↦ h.log (ne_of_gt (hKD hr)))
  have hd (r : V) (hr : r ∈ K) : toNatural r ∈ model.domain := by
    exact mem_univ _
  exact model.lr_coverage_uniform_indexed toNatural laws samples m hm hK ht hd
    (fun r _ ↦ lr_minimal (toNatural r)) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 1 (by decide) cutoff)

end Asymptotics.ExpFamily.Poisson

namespace Asymptotics.ExpFamily.Binom

theorem lr_minimal {size : ℕ} (hs : 0 < size) (p : EuclideanSpace ℝ (Fin 1)) :
    (model size).MinimalAt p := by
  change ((model size).information p).PosDef
  rw [information_eq]
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  have hp : 0 < prob p := by unfold prob; positivity
  have hq : prob p < 1 := by
    unfold prob
    exact (div_lt_one (by positivity)).2 (by linarith)
  exact mul_pos (mul_pos (by exact_mod_cast hs) hp) (sub_pos.mpr hq)


local notation "V" => EuclideanSpace ℝ (Fin 1)
variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- Uniform coverage in the natural coordinates of this family. -/
theorem lr_coverage_uniform {size : ℕ} (hs : 0 < size)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model size).law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model size).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model size).logDensity n x)
          (model size).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model size).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K :=
  (model size).lr_coverage_uniform laws samples m hm hK (fun _ _ ↦ mem_univ _)
    (fun p _ ↦ lr_minimal hs p) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 1 (by decide) cutoff)

omit [∀ n, IsProbabilityMeasure (P n)] in
/-- On the natural domain the parameter-independent binomial carrier cancels
in the usual likelihood ratio at the reported success probabilities. -/
theorem lr_eq_reported (size : ℕ) {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) ((model size).law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n) :
    (model size).lrStatistic sample m n x =
      2 * (sampleLogLikelihood (sample n) (logDensity size) n x
          (WithLp.toLp 2 (fun _ ↦ prob (m n x))) -
        sampleLogLikelihood (sample n) (logDensity size) n x
          (WithLp.toLp 2 (fun _ ↦ prob (q n)))) := by
  classical
  have he (p : V) :
      sampleLogLikelihood (sample n) (logDensity size) n x (toProb p) =
      sampleLogLikelihood (sample n) (model size).logDensity n x p +
        ∑ i ∈ Finset.range n, Real.log (size.choose ((sample n).obs i x) : ℝ) := by
    unfold sampleLogLikelihood
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (size.choose ((sample n).obs i x) : ℝ) + _ * Real.log (prob p) +
      (_ - _) * Real.log (1 - prob p) =
      (⟪statistic ((sample n).obs i x), p⟫ - partition size p) + _
    rw [statistic_inner, failure_eq, Real.log_inv, prob,
      Real.log_div (Real.exp_pos _).ne' (by positivity), Real.log_exp, partition]
    ring
  change _ = 2 * (sampleLogLikelihood (sample n) (logDensity size) n x (toProb (m n x)) -
    sampleLogLikelihood (sample n) (logDensity size) n x (toProb (q n)))
  rw [he, he]
  simp only [Model.lrStatistic, model, mem_univ, ite_true]
  ring


/-- Compact-uniform LR coverage indexed by the reported parameter. The fitted
values are represented in natural coordinates. -/
theorem lr_coverage_uniform_reported {size : ℕ} (hs : 0 < size)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model size).law (toNatural r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model size).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model size).logDensity n x)
          (model size).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model size).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 1).real (Iic cutoff)) atTop K := by
  have ht : ContinuousOn toNatural K := by
    intro r hr
    apply ContinuousAt.continuousWithinAt
    have h : ContinuousAt (fun x : V ↦ x 0) r :=
      (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).continuous.continuousAt
    have hpos : 0 < r 0 := (hKD hr).1
    have hlt : r 0 < 1 := (hKD hr).2
    have hdiv := h.div (continuousAt_const.sub h) (sub_ne_zero.mpr hlt.ne')
    exact (PiLp.continuous_toLp 2 (fun _ : Fin 1 ↦ ℝ)).continuousAt.comp
      (continuousAt_pi.mpr fun _ ↦ hdiv.log (div_ne_zero hpos.ne' (sub_ne_zero.mpr hlt.ne')))
  have hd (r : V) (hr : r ∈ K) : toNatural r ∈ (model size).domain := by
    exact mem_univ _
  exact (model size).lr_coverage_uniform_indexed toNatural laws samples m hm hK ht hd
    (fun r _ ↦ lr_minimal hs (toNatural r)) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 1 (by decide) cutoff)

end Asymptotics.ExpFamily.Binom

namespace Asymptotics.ExpFamily.Normal

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

/-- Minimality at every interior natural parameter, not just at the centered
coordinate used by the pointwise normal proof. -/
theorem lr_minimal (c : ℝ) {p : V} (hp : p ∈ (model c).domain) :
    (model c).MinimalAt p := by
  let F := model c
  let J := F.information p
  have hsym (x y : V) : ⟪op J x, y⟫ = ⟪op J y, x⟫ := by
    simp only [J, Model.information, StarAlgEquiv.apply_symm_apply,
      continuousLinearMapOfBilin_apply]
    exact covarianceBilin_comm _ _
  have hHerm : J.IsHermitian := by
    change star J = J
    apply (Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)).injective
    change op (star J) = op J
    rw [map_star, ContinuousLinearMap.star_eq_adjoint]
    ext x : 1
    apply ext_inner_right ℝ
    intro y
    rw [ContinuousLinearMap.adjoint_inner_left]
    exact (real_inner_comm x (op J y)).symm.trans (hsym y x)
  change J.PosDef
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  refine ⟨hHerm, ?_⟩
  intro v hv
  let h : V := WithLp.toLp 2 v
  have hform := F.information_form hp h
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM] at hform
  change v ⬝ᵥ J *ᵥ v = _ at hform
  simp only [star_trivial]
  rw [hform]
  let _ := F.isProbabilityMeasure_law hp
  by_contra! hbad
  have hzero : Var[F.projection h; F.law p] = 0 :=
    le_antisymm hbad (variance_nonneg _ _)
  have hae := ae_eq_integral_of_variance_eq_zero
    (F.directional_partition_moments hp h).1 hzero
  have hpoly (x : ℝ) : F.projection h x = h 0 * (x - c) - h 1 * (x - c)^2 := by
    change ⟪(model c).statistic x, h⟫ = _
    simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
    change h 0 * (x - c) + h 1 * (-(x - c)^2) = _
    ring
  have habs : volume ≪ F.law p := by
    rw [show F = model c from rfl, law_eq c hp]
    apply gaussianReal_absolutelyContinuous'
    apply ne_of_gt
    change 0 < Real.toNNReal (1 / (2 * p 1))
    rw [Real.toNNReal_pos]
    have : 0 < p 1 := hp
    positivity
  have he : F.projection h = fun _ ↦ ∫ x, F.projection h x ∂F.law p :=
    Measure.eq_of_ae_eq (habs.ae_eq hae) (by
      rw [show F.projection h = fun x ↦ h 0 * (x - c) - h 1 * (x - c)^2 from funext hpoly]
      fun_prop) continuous_const
  have h0 := congrFun he c
  have h1 := congrFun he (c + 1)
  have h2 := congrFun he (c - 1)
  simp only [hpoly] at h0 h1 h2
  have hv0 : h 0 = 0 := by ring_nf at h0 h1 h2; linarith
  have hv1 : h 1 = 0 := by ring_nf at h0 h1 h2; linarith
  apply hv
  funext i
  fin_cases i
  · exact hv0
  · exact hv1


variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- Uniform coverage in the natural coordinates of this family. -/
theorem lr_coverage_uniform (c : ℝ)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model c).law r))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ (model c).domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model c).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model c).logDensity n x)
          (model c).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model c).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 2).real (Iic cutoff)) atTop K :=
  (model c).lr_coverage_uniform laws samples m hm hK hKD
    (fun _ hp ↦ lr_minimal c (hKD hp)) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 2 (by decide) cutoff)

omit [∀ n, IsProbabilityMeasure (P n)] in
/-- The natural likelihood ratio equals the ordinary normal log likelihood
ratio at the reported (mean, variance) coordinates on valid fits. -/
theorem lr_eq_reported (c : ℝ) {q : ℕ → V}
    (sample : ∀ n, IIDSample (P n) ((model c).law (q n)))
    (m : ∀ n, Ω n → V) (n : ℕ) (x : Ω n)
    (hq : q n ∈ (model c).domain) (hm : m n x ∈ (model c).domain) :
    (model c).lrStatistic sample m n x =
      2 * (sampleLogLikelihood (sample n) logDensity n x (toReported c (m n x)) -
        sampleLogLikelihood (sample n) logDensity n x (toReported c (q n))) := by
  classical
  simp only [Model.lrStatistic, hm, ite_true, sampleLogLikelihood]
  congr 1
  congr 1
  · apply Finset.sum_congr rfl
    intro i _
    exact density_eq c _ hm
  · apply Finset.sum_congr rfl
    intro i _
    exact density_eq c _ hq


/-- Compact-uniform LR coverage indexed by the reported parameter. The fitted
values are represented in natural coordinates. -/
theorem lr_coverage_uniform_reported (c : ℝ)
    (laws : V → ∀ n, Measure (Ω n)) [∀ r n, IsProbabilityMeasure (laws r n)]
    (samples : ∀ r n, IIDSample (laws r n) ((model c).law ((toNatural c) r)))
    (m : V → ∀ n, Ω n → V) (hm : ∀ r n, Measurable (m r n))
    {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain)
    (hmax : ∀ (q : ℕ → V) (p : V), (∀ n, q n ∈ K) → p ∈ K → Tendsto q atTop (𝓝 p) →
      Tendsto (fun n ↦ laws (q n) n {x | ¬ (m (q n) n x ∈ (model c).domain ∧
        IsMaxOn (sampleLogLikelihood (samples (q n) n) (model c).logDensity n x)
          (model c).domain (m (q n) n x))}) atTop (𝓝 0)) (cutoff : ℝ) :
    TendstoUniformlyOn
      (fun n r ↦ (laws r n).real {x | (model c).lrStatistic (samples r) (m r) n x ≤ cutoff})
      (fun _ ↦ (Uniform.chiSquare 2).real (Iic cutoff)) atTop K := by
  have ht : ContinuousOn (toNatural c) K := by
    intro r hr
    apply ContinuousAt.continuousWithinAt
    have h0 : ContinuousAt (fun x : V ↦ x 0) r :=
      (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 2)).continuous.continuousAt
    have h1 : ContinuousAt (fun x : V ↦ x 1) r :=
      (EuclideanSpace.proj (𝕜 := ℝ) (1 : Fin 2)).continuous.continuousAt
    have hv : 0 < r 1 := hKD hr
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    fin_cases i
    · exact (h0.sub continuousAt_const).div h1 hv.ne'
    · exact continuousAt_const.div (continuousAt_const.mul h1) (mul_ne_zero (by norm_num) hv.ne')
  have hd (r : V) (hr : r ∈ K) : (toNatural c) r ∈ (model c).domain := by
    change 0 < 1 / (2 * r 1)
    have : 0 < r 1 := hKD hr
    positivity
  exact (model c).lr_coverage_uniform_indexed (toNatural c) laws samples m hm hK ht hd
    (fun r hr ↦ lr_minimal c (hd r hr)) hmax cutoff
    (Uniform.chiSquare_frontier_Iic 2 (by decide) cutoff)

end Asymptotics.ExpFamily.Normal


end
