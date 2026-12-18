module

public import Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.JumpReduction
import Mathlib.Probability.Independence.Integration
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Asymptotics.Reparam.Delta
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.MeasureTheory.Function.LpSeminorm.Basic
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Bounds
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Extreme and score joint limits -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ}

omit [IsProbabilityMeasure P] in
/-- Exact finite-sample factorization for a multiplicative test on the
event that all observations exceed the threshold. The test may depend on
sample size (for instance a normalized score characteristic function). -/
theorem jump_restricted_product (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (a : ℝ) (g : ℝ → ℂ) (hg : Measurable g) :
    (∫ ω in {ω | a < sampleMin sample n ω},
       ∏ i : Fin n, g (sample.obs i ω) ∂P) =
      (∫ x in Ioi a, g x ∂ν) ^ n := by
  let f : ℝ → ℂ := (Ioi a).indicator g
  have hf : Measurable f := hg.indicator measurableSet_Ioi
  have hi : iIndepFun (fun i : Fin n ↦ sample.obs i) P :=
    sample.independent.precomp Fin.val_injective
  have he : (fun ω ↦ ∏ i : Fin n, f (sample.obs i ω)) =
      {ω | a < sampleMin sample n ω}.indicator
        (fun ω ↦ ∏ i : Fin n, g (sample.obs i ω)) := by
    funext ω
    by_cases h : a < sampleMin sample n ω
    · rw [indicator_of_mem h]
      apply Finset.prod_congr rfl
      intro i _
      exact indicator_of_mem ((lt_sampleMin_iff sample hn ω a).mp h i i.isLt) _
    · rw [indicator_of_notMem h]
      have hh : ∃ i : ℕ, i < n ∧ ¬ a < sample.obs i ω := by
        by_contra! hh
        exact h ((lt_sampleMin_iff sample hn ω a).mpr hh)
      obtain ⟨i, hi, hbad⟩ := hh
      apply Finset.prod_eq_zero (Finset.mem_univ (⟨i, hi⟩ : Fin n))
      exact indicator_of_notMem hbad _
  have hm : AEMeasurable (sampleMin sample n) P := aemeasurable_sampleMin sample n
  have hme : NullMeasurableSet {ω | a < sampleMin sample n ω} P :=
    hm.nullMeasurable measurableSet_Ioi
  rw [← integral_indicator₀ hme, ← he]
  rw [hi.integral_fun_prod_comp (fun i ↦ (sample.law i).aemeasurable)
    (fun _ ↦ hf.aestronglyMeasurable)]
  have hh (i : Fin n) : (∫ ω, f (sample.obs i ω) ∂P) = ∫ x in Ioi a, g x ∂ν := by
    change (∫ ω, (f ∘ sample.obs i) ω ∂P) = _
    rw [(sample.law i).integral_comp hf.aestronglyMeasurable]
    -- The law integral is exactly the indicator integral.
    rw [← integral_indicator measurableSet_Ioi]
  simp_rw [hh]
  simp

/-- Powers on the closed unit disk have Lipschitz constant at most the exponent. -/
theorem jump_pow_difference (z w : ℂ) (hz : ‖z‖ ≤ 1) (hw : ‖w‖ ≤ 1) (n : ℕ) :
    ‖z ^ n - w ^ n‖ ≤ (n : ℝ) * ‖z - w‖ := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [pow_succ, pow_succ, show z^n*z-w^n*w = (z^n-w^n)*z+w^n*(z-w) by ring]
    calc
      _ ≤ ‖(z^n-w^n)*z‖ + ‖w^n*(z-w)‖ := norm_add_le _ _
      _ ≤ ‖z^n-w^n‖ + ‖z-w‖ := by
        simp only [norm_mul, norm_pow]
        gcongr
        · exact mul_le_of_le_one_right (norm_nonneg _) hz
        · exact mul_le_of_le_one_left (norm_nonneg _) (pow_le_one₀ (norm_nonneg _) hw)
      _ ≤ _ := by push_cast; linarith

/-- The one-observation characteristic-function discrepancy caused by
truncation. The subtraction of the unrestricted mean cancels the leading
rare-event probability, leaving only the oscillation of the test about one. -/
theorem jump_truncation_difference [IsProbabilityMeasure ν] (a : ℝ)
    (g : ℝ → ℂ) (hg : Integrable g ν) :
    ‖(∫ x in Ioi a, g x ∂ν) -
      ((ν.real (Ioi a) : ℂ) * ∫ x, g x ∂ν)‖ ≤
      (∫ x in Iic a, ‖g x - 1‖ ∂ν) +
        ν.real (Iic a) * ‖(∫ x, g x ∂ν) - 1‖ := by
  have hsum := integral_add_compl (measurableSet_Iic (a := a)) hg
  rw [compl_Iic] at hsum
  have hc : ν.real (Ioi a) = 1 - ν.real (Iic a) := by
    rw [← compl_Iic, probReal_compl_eq_one_sub measurableSet_Iic]
  have he : (∫ x in Ioi a, g x ∂ν) -
      ((ν.real (Ioi a) : ℂ) * ∫ x, g x ∂ν) =
      -(∫ x in Iic a, (g x - 1) ∂ν) +
        (ν.real (Iic a) : ℂ) * ((∫ x, g x ∂ν) - 1) := by
    rw [hc, Complex.ofReal_sub, Complex.ofReal_one,
      integral_sub hg.integrableOn (integrable_const 1), setIntegral_const]
    rw [← hsum]
    rw [Complex.real_smul, mul_one]
    ring
  rw [he]
  calc
    _ ≤ ‖-(∫ x in Iic a, (g x - 1) ∂ν)‖ +
        ‖(ν.real (Iic a) : ℂ) * ((∫ x, g x ∂ν)-1)‖ := norm_add_le _ _
    _ ≤ _ := by
      rw [norm_neg, norm_mul, Complex.norm_real, Real.norm_of_nonneg measureReal_nonneg]
      exact add_le_add_left (norm_integral_le_integral_norm _) _

omit [IsProbabilityMeasure P] in
/-- Finite-sample decorrelation bound for a multiplicative test of modulus
at most one. It applies without assuming independence of the minimum and
the score sum. -/
theorem jump_restricted_product_bound [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (a : ℝ) (g : ℝ → ℂ) (hg : Measurable g) (hgI : Integrable g ν)
    (hbound : ∀ x, ‖g x‖ ≤ 1) :
    ‖(∫ ω in {ω | a < sampleMin sample n ω},
      ∏ i : Fin n, g (sample.obs i ω) ∂P) -
      (ν.real (Ioi a) : ℂ)^n * (∫ x, g x ∂ν)^n‖ ≤
      (n : ℝ) * ((∫ x in Iic a, ‖g x-1‖ ∂ν) +
        ν.real (Iic a) * ‖(∫ x, g x ∂ν)-1‖) := by
  rw [jump_restricted_product sample hn a g hg, ← mul_pow]
  have h₁ : ‖∫ x in Ioi a, g x ∂ν‖ ≤ 1 := by
    calc
      _ ≤ 1 * (ν.real (Ioi a)) := by
        simpa [measureReal_def, Measure.restrict_apply_univ] using
          (norm_integral_le_of_norm_le_const (μ := ν.restrict (Ioi a)) (C := 1)
            (ae_of_all _ hbound))
      _ ≤ _ := by simp
  have h₂ : ‖∫ x, g x ∂ν‖ ≤ 1 := by
    simpa using (norm_integral_le_of_norm_le_const (μ := ν) (C := 1) (ae_of_all _ hbound))
  have h₃ : ‖(ν.real (Ioi a) : ℂ) * ∫ x, g x ∂ν‖ ≤ 1 := by
    rw [norm_mul, Complex.norm_real, Real.norm_of_nonneg measureReal_nonneg]
    exact (mul_le_of_le_one_right measureReal_nonneg h₂).trans measureReal_le_one
  exact (jump_pow_difference _ _ h₁ h₃ n).trans
    (mul_le_mul_of_nonneg_left (jump_truncation_difference a g hgI) (Nat.cast_nonneg _))

omit [IsProbabilityMeasure P] in
/-- The centered empirical mean on the root-n scale is a normalized score. -/
theorem jump_centered_mean (sample : IIDSample P ν) (g : ℝ → ℝ) (b : ℝ)
    (n : ℕ) (ω : Ω) :
    rootNError (empiricalMean sample g) b n ω =
      normalizedScore sample (fun x ↦ g x - b) n ω := by
  by_cases hn : n = 0
  · simp [hn, rootNError, normalizedScore]
  have hp : (0 : ℝ) < n := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hs := Real.sqrt_pos.mpr hp
  simp only [rootNError, empiricalMean, normalizedScore, smul_eq_mul,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  field_simp
  rw [Real.sq_sqrt hp.le]

/-- The half-normal joint law reduces to the joint law of its endpoint and
centered empirical second moment. The square-root delta remainder and the
moving-endpoint RMS perturbation are both discharged. -/
theorem hnorm_joint_of_second_moment {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (hjoint :
      let := isProbabilityMeasure_expMeasure
        (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
      TendstoInDistribution
        (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
          rootNError (empiricalMean sample (fun x ↦ (x-μ)^2)) (σ^2) n ω))
        atTop id (fun _ ↦ P)
        ((expMeasure (Real.sqrt (2/Real.pi)/σ)).prod (gaussianReal 0 (2*σ^4).toNNReal))) :
    let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
    Consistent P (hnormRMS sample (sampleMin sample)) σ ∧
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError (hnormRMS sample (sampleMin sample)) σ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure (Real.sqrt (2/Real.pi)/σ)).prod (gaussianReal 0 (σ^2/2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
  let A := empiricalMean sample (fun x ↦ (x-μ)^2)
  let X : ℕ → Ω → ℝ := fun n ω ↦ (n : ℝ)*(sampleMin sample n ω-μ)
  let R := gaussianReal 0 (2*σ^4).toNNReal
  let Q := gaussianReal 0 (σ^2/2).toNNReal
  let F := expMeasure (Real.sqrt (2/Real.pi)/σ)
  have hA (n : ℕ) : AEMeasurable (A n) P := by
    unfold A empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((sample.law i).aemeasurable.sub_const μ).pow_const 2).const_smul ((n : ℝ)⁻¹)
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hA n).mk _, fun n ↦ (hA n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate (σ^2)) atTop id
      (fun _ ↦ P) R := by
    refine (hnorm_second_moment_limit hσ sample).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hA n).ae_eq_mk] with ω hw
    change Real.sqrt (n : ℝ) * (A n ω - σ^2) =
      Real.sqrt (n : ℝ) * ((hA n).mk _ ω - σ^2)
    rw [hw]
  have hder := Real.hasDerivAt_sqrt (show σ^2 ≠ 0 by positivity)
  rw [Real.sqrt_sq hσ.le] at hder
  let D : ℝ →L[ℝ] ℝ := ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (1/(2*σ))
  have hD (x : ℝ) : D x = (1/(2*σ))*x := by
    simp [D, ContinuousLinearMap.smulRight_apply, mul_comm]
  have hmap : R.map D = Q := by
    change R.map (fun x ↦ D x) = Q
    simp_rw [hD]
    dsimp [R, Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg (show 0 ≤ 2*σ^4 by positivity),
      Real.toNNReal_of_nonneg (show 0 ≤ σ^2/2 by positivity)]
    field_simp
  have hJ : TendstoInDistribution (fun n ω ↦ (X n ω, rootNError m.estimate (σ^2) n ω))
      atTop id (fun _ ↦ P) (F.prod R) := by
    refine hjoint.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hA n).ae_eq_mk] with ω hw
    change (X n ω, Real.sqrt (n : ℝ)*(A n ω-σ^2)) =
      (X n ω, Real.sqrt (n : ℝ)*((hA n).mk _ ω-σ^2))
    rw [hw]
  have hj := hJ.continuous_comp (g := fun p : ℝ × ℝ ↦ (p.1, D p.2))
      (continuous_fst.prodMk (D.continuous.comp continuous_snd))
  have hj' : TendstoInDistribution
      (fun n ω ↦ (X n ω, D (rootNError m.estimate (σ^2) n ω)))
      atTop id (fun _ ↦ P) (F.prod Q) := by
    refine ⟨hj.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have he : (F.prod R).map (Prod.map id D) = F.prod Q := by
      rw [← Measure.map_prod_map F R measurable_id D.continuous.measurable, Measure.map_id, hmap]
    have he' : (⟨(F.prod R).map (Prod.map id D), inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
        ⟨(F.prod Q).map id, inferInstance⟩ := Subtype.ext (by change (F.prod R).map (Prod.map id D) = (F.prod Q).map id; rw [he, Measure.map_id])
    exact he' ▸ hj.tendsto
  have hrem := Reparam.delta_remainder hder.hasFDerivAt hm
  rw [Real.sqrt_sq hσ.le] at hrem
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    ((aemeasurable_sampleMin sample n).sub_const μ).const_mul _
  have hk : TendstoInDistribution
      (fun n ω ↦ (X n ω, rootNError (hnormRMS sample (fun _ _ ↦ μ)) σ n ω))
      atTop id (fun _ ↦ P) (F.prod Q) := by
    have hh := jump_joint_transfer hj' hX
      (fun n ↦ ((Real.continuous_sqrt.measurable.comp
        (m.measurable_estimate n)).aemeasurable.sub_const σ).const_mul (Real.sqrt n)) hrem
    refine hh.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hA n).ae_eq_mk] with ω hw
    change (X n ω, Real.sqrt (n : ℝ)*(Real.sqrt ((hA n).mk _ ω)-σ)) =
      (X n ω, Real.sqrt (n : ℝ)*(hnormRMS sample (fun _ _ ↦ μ) n ω-σ))
    rw [← hw]
    have he : Real.sqrt (A n ω) = hnormRMS sample (fun _ _ ↦ μ) n ω := by
      unfold A empiricalMean hnormRMS
      rw [← Fin.sum_univ_eq_sum_range]
      congr 1
      ring
    rw [he]
  refine ⟨(hnorm_scale_consistency hσ sample).2, ?_⟩
  apply jump_joint_transfer hk hX
  · intro n
    have h : AEMeasurable (hnormRMS sample (sampleMin sample) n) P := by
      unfold hnormRMS
      apply Real.continuous_sqrt.measurable.comp_aemeasurable
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
        (((sample.law (i : Fin n)).aemeasurable.sub (aemeasurable_sampleMin sample n)).pow_const 2)).div_const _
    exact (h.sub_const σ).const_mul _
  · have h := hnorm_rms_perturbation sample μ
      (boundedInProbability_of_limit (hnorm_endpoint_limit hσ sample))
    apply h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all P fun _ ↦ rfl)
    simp [rootNError, smul_eq_mul]
    ring

section Mixed

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

@[expose] noncomputable def scoreChar (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) : ℂ :=
  Complex.exp ((↑((Real.sqrt (n : ℝ))⁻¹ * ⟪s x, u⟫) : ℂ) * Complex.I)

private theorem scoreChar_measurable (u : E) {s : ℝ → E} (hs : Measurable s) (n : ℕ) :
    Measurable (scoreChar u s n) := by unfold scoreChar; fun_prop

private theorem scoreChar_norm (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) :
    ‖scoreChar u s n x‖ = 1 := by
  simp [scoreChar, Complex.norm_exp]

private theorem scoreChar_bound (u : E) (s : ℝ → E) (n : ℕ) (x : ℝ) :
    ‖scoreChar u s n x - 1‖ ≤ (Real.sqrt (n : ℝ))⁻¹ * ‖u‖ * ‖s x‖ := by
  unfold scoreChar
  rw [mul_comm _ Complex.I]
  refine (Real.norm_exp_I_mul_ofReal_sub_one_le).trans ?_
  rw [norm_mul, Real.norm_of_nonneg (inv_nonneg.mpr (Real.sqrt_nonneg _))]
  calc
    _ ≤ (Real.sqrt (n : ℝ))⁻¹ * (‖s x‖ * ‖u‖) :=
      mul_le_mul_of_nonneg_left (norm_inner_le_norm _ _) (by positivity)
    _ = _ := by ring

private theorem scoreChar_prod (sample : IIDSample P ν) (u : E) (s : ℝ → E)
    (n : ℕ) (ω : Ω) :
    (∏ i : Fin n, scoreChar u s n (sample.obs i ω)) =
      Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ) * Complex.I) := by
  rw [normalizedScore_eq_fin, finNormalizedScore, real_inner_smul_left, sum_inner]
  simp only [scoreChar, ← Complex.exp_sum, Finset.mul_sum, Complex.ofReal_sum,
    Complex.ofReal_mul, Finset.sum_mul]

private theorem scoreChar_integrable [IsProbabilityMeasure ν] (u : E) {s : ℝ → E}
    (hs : Measurable s) (n : ℕ) : Integrable (scoreChar u s n) ν :=
  ⟨(scoreChar_measurable u hs n).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (ae_of_all _ fun x ↦ (scoreChar_norm u s n x).le)⟩

private theorem scoreChar_unrestricted (sample : IIDSample P ν) (u : E) {s : ℝ → E}
    (hs : Measurable s) (n : ℕ) :
    (∫ x, scoreChar u s n x ∂ν)^n =
      ∫ ω, Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ)*Complex.I) ∂P := by
  simp_rw [← scoreChar_prod]
  rw [(sample.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (sample.law i).aemeasurable)
    (fun _ ↦ (scoreChar_measurable u hs n).aestronglyMeasurable)]
  have he (i : Fin n) : (∫ ω, scoreChar u s n (sample.obs i ω) ∂P) =
      ∫ x, scoreChar u s n x ∂ν :=
    (sample.law i).integral_comp (scoreChar_measurable u hs n).aestronglyMeasurable
  simp_rw [he]
  simp

private theorem sqrt_inv_tendsto : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) := by
  apply Tendsto.inv_tendsto_atTop
  exact Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop

private theorem scoreChar_mean_tendsto [IsProbabilityMeasure ν] (u : E) {s : ℝ → E}
    (hs : Measurable s) : Tendsto (fun n ↦ ∫ x, scoreChar u s n x ∂ν) atTop (𝓝 1) := by
  have h : Tendsto (fun n ↦ ∫ x, scoreChar u s n x ∂ν) atTop
      (𝓝 (∫ _ : ℝ, (1 : ℂ) ∂ν)) := by
    apply tendsto_integral_filter_of_norm_le_const
    · exact Eventually.of_forall fun n ↦ (scoreChar_measurable u hs n).aestronglyMeasurable
    · exact ⟨1, Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦ (scoreChar_norm u s n x).le⟩
    · apply ae_of_all
      intro x
      have h' := (sqrt_inv_tendsto.mul_const ⟪s x, u⟫)
      rw [zero_mul] at h'
      have hc := (Complex.continuous_ofReal.continuousAt.tendsto.comp h').mul_const Complex.I
      have he := Complex.continuous_exp.continuousAt.tendsto.comp hc
      simpa [scoreChar, Function.comp_def] using he
  simpa using h

/-- Restricted Cauchy–Schwarz, in the real-valued integral form. -/
private theorem jump_restrict_cs [IsProbabilityMeasure ν] {s : ℝ → E}
    (h2 : MemLp s 2 ν) (a : ℝ) :
    (∫ x in Iic a, ‖s x‖ ∂ν) ≤ Real.sqrt (ν.real (Iic a)) *
      Real.sqrt (∫ x in Iic a, ‖s x‖^2 ∂ν) := by
  have h := integral_mul_le_Lp_mul_Lq_of_nonneg (μ := ν.restrict (Iic a))
    (p := 2) (q := 2) (f := fun _ : ℝ ↦ (1 : ℝ)) (g := fun x ↦ ‖s x‖)
    (by norm_num [Real.holderConjugate_iff])
    (ae_of_all _ fun _ ↦ zero_le_one) (ae_of_all _ fun _ ↦ norm_nonneg _)
    (memLp_const _) (by simpa using (h2.restrict (Iic a)).norm)
  simpa [Real.sqrt_eq_rpow, Real.rpow_natCast, measureReal_def, Measure.restrict_apply_univ]
    using h

private theorem jump_rare_integral [IsProbabilityMeasure ν] {s : ℝ → E}
    (h2 : MemLp s 2 ν) {a : ℕ → ℝ}
    (ha : ∀ᵐ x ∂ν, ∀ᶠ n in atTop, a n < x) :
    Tendsto (fun n ↦ ∫ x in Iic (a n), ‖s x‖^2 ∂ν) atTop (𝓝 0) := by
  simp_rw [← integral_indicator measurableSet_Iic]
  have hi : Integrable (fun x ↦ ‖s x‖^2) ν := h2.integrable_norm_pow (by decide)
  have h : Tendsto (fun n ↦ ∫ x, (Iic (a n)).indicator (fun x ↦ ‖s x‖^2) x ∂ν)
      atTop (𝓝 (∫ _ : ℝ, (0 : ℝ) ∂ν)) := by
    apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ ‖s x‖^2)
    · exact Eventually.of_forall fun n ↦ (hi.indicator measurableSet_Iic).aestronglyMeasurable
    · exact Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦ by
        by_cases hx : x ∈ Iic (a n) <;> simp [hx, abs_of_nonneg (sq_nonneg ‖s x‖)]
    · exact hi
    · filter_upwards [ha] with x hx
      apply tendsto_const_nhds.congr'
      filter_upwards [hx] with n hn
      exact (indicator_of_notMem (not_le.mpr hn) _).symm
  simpa using h

private theorem scoreChar_rare_tendsto [IsProbabilityMeasure ν] (u : E) {s : ℝ → E}
    (hs : Measurable s) (h2 : MemLp s 2 ν) {a : ℕ → ℝ} {k : ℝ}
    (ha : ∀ᵐ x ∂ν, ∀ᶠ n in atTop, a n < x)
    (hp : Tendsto (fun (n : ℕ) ↦ (n : ℝ) * ν.real (Iic (a n))) atTop (𝓝 k)) :
    Tendsto (fun (n : ℕ) ↦ (n : ℝ) * ∫ x in Iic (a n), ‖scoreChar u s n x - 1‖ ∂ν)
      atTop (𝓝 0) := by
  have hR := jump_rare_integral h2 ha
  have hlim := ((Real.continuous_sqrt.continuousAt.tendsto.comp hp).mul_const ‖u‖).mul
      (Real.continuous_sqrt.continuousAt.tendsto.comp hR)
  simp only [Function.comp_apply, Real.sqrt_zero, mul_zero] at hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
  · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ norm_nonneg _)
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    have hsqrt := Real.sqrt_pos.mpr hn'
    have hb : (∫ x in Iic (a n), ‖scoreChar u s n x-1‖ ∂ν) ≤
        (Real.sqrt (n : ℝ))⁻¹ * ‖u‖ * (∫ x in Iic (a n), ‖s x‖ ∂ν) := by
      rw [← integral_const_mul]
      apply integral_mono
      · exact ((scoreChar_integrable u hs n).sub (integrable_const 1)).norm.integrableOn
      · exact ((h2.integrable (by norm_num)).norm.const_mul _).integrableOn
      · exact scoreChar_bound u s n
    calc
      _ ≤ (n : ℝ) * ((Real.sqrt (n : ℝ))⁻¹ * ‖u‖ *
          (∫ x in Iic (a n), ‖s x‖ ∂ν)) :=
        mul_le_mul_of_nonneg_left hb hn'.le
      _ ≤ (n : ℝ) * ((Real.sqrt (n : ℝ))⁻¹ * ‖u‖ *
          (Real.sqrt (ν.real (Iic (a n))) * Real.sqrt (∫ x in Iic (a n), ‖s x‖^2 ∂ν))) := by
        gcongr
        exact jump_restrict_cs h2 _
      _ = _ := by
        rw [Real.sqrt_mul hn'.le]
        have he : (n : ℝ) * (Real.sqrt (n : ℝ))⁻¹ = Real.sqrt (n : ℝ) := by
          field_simp
          exact (Real.sq_sqrt hn'.le).symm
        calc
          _ = ((n : ℝ) * (Real.sqrt (n : ℝ))⁻¹) * Real.sqrt (ν.real (Iic (a n))) *
              ‖u‖ * Real.sqrt (∫ x in Iic (a n), ‖s x‖^2 ∂ν) := by ring
          _ = _ := by rw [he]

private theorem jump_cdf_zero [IsProbabilityMeasure ν] {θ f : ℝ}
    (h : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f)) :
    ν (Iic θ) = 0 := by
  have hs : Tendsto (fun s : ℝ ↦ cdf ν (θ + s)) (𝓝[>] 0) (𝓝 0) := by
    have he := h.mul (tendsto_id.mono_left nhdsWithin_le_nhds)
    rw [mul_zero] at he
    refine he.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact div_mul_cancel₀ _ (ne_of_gt hs)
  have hz : cdf ν θ = 0 :=
    le_antisymm (ge_of_tendsto hs (by
      filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
      exact (monotone_cdf ν) (le_add_of_nonneg_right (le_of_lt hs)))) (cdf_nonneg _ _)
  rw [cdf_eq_real, measureReal_def, ENNReal.toReal_eq_zero_iff] at hz
  exact hz.resolve_right (measure_ne_top _ _)

private theorem jump_threshold_mass [IsProbabilityMeasure ν] {θ f : ℝ}
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f)) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ)*ν.real (Iic (θ+t/(n : ℝ))))
      atTop (𝓝 (f * max t 0)) := by
  by_cases ht : 0 < t
  · rw [max_eq_left ht.le]
    have hd : Tendsto (fun n : ℕ ↦ t / (n : ℝ)) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
      · simpa [div_eq_mul_inv] using
          (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul t
      · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
        exact div_pos ht (Nat.cast_pos.mpr hn)
    refine ((hslope.comp hd).mul_const t).congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    dsimp only [Function.comp_apply]
    rw [cdf_eq_real]
    field_simp
  · rw [max_eq_right (le_of_not_gt ht), mul_zero]
    apply tendsto_const_nhds.congr
    intro n
    have h : Iic (θ+t/(n : ℝ)) ⊆ Iic θ :=
      Iic_subset_Iic.mpr (by linarith [div_nonpos_of_nonpos_of_nonneg (le_of_not_gt ht) (Nat.cast_nonneg n)])
    have hz := measure_mono_null h (jump_cdf_zero hslope)
    simp [measureReal_def, hz]

private theorem jump_threshold_ae [IsProbabilityMeasure ν] {θ f : ℝ}
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f)) (t : ℝ) :
    ∀ᵐ x ∂ν, ∀ᶠ n : ℕ in atTop, θ+t/(n : ℝ) < x := by
  have h : ∀ᵐ x ∂ν, θ < x := by
    rw [ae_iff]
    rw [show {x : ℝ | ¬θ < x} = Iic θ by ext x; simp]
    exact jump_cdf_zero hslope
  filter_upwards [h] with x hx
  have ht : Tendsto (fun n : ℕ ↦ θ+t/(n : ℝ)) atTop (𝓝 θ) := by
    have hh := ((tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul t).const_add θ
    simpa [div_eq_mul_inv] using hh
  exact ht.eventually (Iio_mem_nhds hx)

private theorem jump_mixed_char [IsProbabilityMeasure ν] (sample : IIDSample P ν)
    {θ f : ℝ} (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ+s)/s) (𝓝[>] 0) (𝓝 f))
    (s : ℝ → E) (hs : Measurable s) (h2 : MemLp s 2 ν)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hc : TendstoInDistribution (normalizedScore sample s) atTop id (fun _ ↦ P) Q)
    (t : ℝ) (u : E) :
    Tendsto (fun n : ℕ ↦ ∫ ω in {ω | t < (n : ℝ)*(sampleMin sample n ω-θ)},
      Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((expMeasure f).real (Ioi t) : ℂ) * charFun Q u)) := by
  let := isProbabilityMeasure_expMeasure hf
  let a : ℕ → ℝ := fun n ↦ θ+t/(n : ℝ)
  let g := scoreChar u s
  have hp := jump_threshold_mass hslope t
  have hr := scoreChar_rare_tendsto u hs h2 (jump_threshold_ae hslope t) hp
  have hm := scoreChar_mean_tendsto (ν := ν) u hs
  have hnorm := (hm.sub (tendsto_const_nhds (x := (1 : ℂ)))).norm
  rw [sub_self, norm_zero] at hnorm
  have hbound := hr.add (hp.mul hnorm)
  rw [mul_zero, add_zero] at hbound
  have hclt := hc.tendsto_charFun u
  rw [Measure.map_id] at hclt
  have hclt' : Tendsto (fun n ↦ (∫ x, g n x ∂ν)^n) atTop (𝓝 (charFun Q u)) := by
    refine hclt.congr fun n ↦ ?_
    rw [charFun_apply, integral_map (hc.forall_aemeasurable n) (by fun_prop)]
    exact (scoreChar_unrestricted sample u hs n).symm
  have htail : Tendsto (fun n : ℕ ↦ (ν.real (Ioi (a n)))^n) atTop
      (𝓝 ((expMeasure f).real (Ioi t))) := by
    have hh := Real.tendsto_one_add_pow_exp_of_tendsto
      (show Tendsto (fun n : ℕ ↦ (n : ℝ) * -ν.real (Iic (a n))) atTop
        (𝓝 (-(f * max t 0))) by simpa only [mul_neg] using hp.neg)
    have he : Real.exp (-(f*max t 0)) = (expMeasure f).real (Ioi t) := by
      rw [exp_tail hf]
      by_cases ht : 0 ≤ t
      · simp [ht, max_eq_left ht]
      · simp [ht, max_eq_right (le_of_not_ge ht)]
    rw [he] at hh
    refine hh.congr fun n ↦ ?_
    rw [← compl_Iic, probReal_compl_eq_one_sub measurableSet_Iic, sub_eq_add_neg]
  have htail' : Tendsto (fun n : ℕ ↦ (ν.real (Ioi (a n)) : ℂ)^n) atTop
      (𝓝 ((expMeasure f).real (Ioi t) : ℂ)) := by
    refine (Complex.continuous_ofReal.continuousAt.tendsto.comp htail).congr fun n ↦ ?_
    rw [Function.comp_apply, Complex.ofReal_pow]
  have hmain := htail'.mul hclt'
  apply (tendsto_iff_norm_sub_tendsto_zero).2
  have hdiff := (hmain.sub (tendsto_const_nhds (x := ((expMeasure f).real (Ioi t) : ℂ) * charFun Q u))).norm
  rw [sub_self, norm_zero] at hdiff
  have hsum := hbound.add hdiff
  rw [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ norm_nonneg _)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have he : {ω | t < (n : ℝ)*(sampleMin sample n ω-θ)} =
      {ω | a n < sampleMin sample n ω} := by
    ext ω
    simp only [mem_setOf_eq]
    rw [← div_lt_iff₀' (Nat.cast_pos.mpr hn), lt_sub_iff_add_lt, add_comm]
  let z := (ν.real (Ioi (a n)) : ℂ)^n * (∫ x, g n x ∂ν)^n
  let y := ∫ ω in {ω | a n < sampleMin sample n ω},
      Complex.exp ((↑⟪normalizedScore sample s n ω, u⟫ : ℂ)*Complex.I) ∂P
  let w := ((expMeasure f).real (Ioi t) : ℂ)*charFun Q u
  rw [he]
  change ‖y-w‖ ≤ _
  calc
    _ ≤ ‖y-z‖ + ‖z-w‖ := by rw [show y-w = (y-z)+(z-w) by ring]; exact norm_add_le _ _
    _ ≤ _ := by
      apply add_le_add_left
      have hh := jump_restricted_product_bound sample hn (a n) (g n)
        (scoreChar_measurable u hs n) (scoreChar_integrable u hs n)
        (fun x ↦ (scoreChar_norm u s n x).le)
      dsimp [y,z,g] at *
      simp_rw [← scoreChar_prod]
      convert hh using 1 <;> ring

/-- Mixed characteristic limits on endpoint tails give product limits on
the tail crossed with every continuity set of the nuisance law. -/
private theorem mixed_char_rectangle {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {Q : Measure E} [IsProbabilityMeasure Q] (t : ℝ) (p : ℝ) (hp : 0 < p)
    (hmix : ∀ u : E, Tendsto (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((p : ℂ)*charFun Q u)))
    (A : Set E) (hA : MeasurableSet A) (hbd : Q (frontier A) = 0) :
    Tendsto (fun n ↦ P.real ((X n ⁻¹' Ioi t) ∩ (Y n ⁻¹' A)))
      atTop (𝓝 (p * Q.real A)) := by
  let M : ℕ → Measure E := fun n ↦ (P.restrict (X n ⁻¹' Ioi t)).map (Y n)
  haveI (n : ℕ) : IsFiniteMeasure (M n) := by dsimp [M]; infer_instance
  have hm (n : ℕ) : AEMeasurable (Y n) (P.restrict (X n ⁻¹' Ioi t)) :=
    (hY n).restrict
  have hM (n : ℕ) (B : Set E) (hB : MeasurableSet B) :
      M n B = P ((X n ⁻¹' Ioi t) ∩ (Y n ⁻¹' B)) := by
    dsimp only [M]
    rw [Measure.map_apply_of_aemeasurable (hm n) hB,
      Measure.restrict_apply₀' ((hX n).nullMeasurable measurableSet_Ioi), inter_comm]
  have hmass : Tendsto (fun n ↦ (M n).real univ) atTop (𝓝 p) := by
    have hh := Complex.continuous_re.continuousAt.tendsto.comp (hmix 0)
    simp only [charFun_zero, probReal_univ, Complex.ofReal_one, mul_one, Complex.ofReal_re] at hh
    refine hh.congr fun n ↦ ?_
    simp only [Function.comp_apply, inner_zero_right, Complex.ofReal_zero, zero_mul,
      Complex.exp_zero, setIntegral_const, Complex.real_smul, mul_one, Complex.ofReal_re]
    simp [measureReal_def, hM n univ MeasurableSet.univ]
  have hpos : ∀ᶠ n in atTop, 0 < (M n).real univ :=
    hmass.eventually (Ioi_mem_nhds hp)
  have hnz : ∀ᶠ n in atTop, M n univ ≠ 0 := hpos.mono fun n hn ↦
    fun hz ↦ by simp [measureReal_def, hz] at hn
  let N : ℕ → Measure E := fun n ↦ if M n univ = 0 then Q else (M n univ)⁻¹ • M n
  have hprob (n : ℕ) : IsProbabilityMeasure (N n) := by
    dsimp [N]
    split_ifs with hz
    · infer_instance
    · exact ⟨by rw [Measure.smul_apply, smul_eq_mul, ENNReal.inv_mul_cancel hz (measure_ne_top _ _)]⟩
  let R (n : ℕ) : ProbabilityMeasure E := ⟨N n, hprob n⟩
  let q : ProbabilityMeasure E := ⟨Q, inferInstance⟩
  have hchars (u : E) : Tendsto (fun n ↦ charFun (M n) u) atTop
      (𝓝 ((p : ℂ) * charFun Q u)) := by
    refine (hmix u).congr fun n ↦ ?_
    dsimp only [M]
    rw [charFun_apply, integral_map (hm n) (by fun_prop)]
  have hnorm : Tendsto R atTop (𝓝 q) := by
    apply ProbabilityMeasure.tendsto_of_tendsto_charFun
    intro u
    have hd := (Complex.continuous_ofReal.continuousAt.tendsto.comp hmass).inv₀
      (by exact_mod_cast hp.ne')
    have hh := hd.mul (hchars u)
    have he : (p : ℂ)⁻¹ * ((p : ℂ)*charFun Q u) = charFun Q u := by
      rw [← mul_assoc, inv_mul_cancel₀ (by exact_mod_cast hp.ne'), one_mul]
    rw [he] at hh
    refine hh.congr' ?_
    filter_upwards [hnz] with n hn
    change ((M n).real univ : ℂ)⁻¹ * charFun (M n) u = charFun (N n) u
    dsimp only [N]
    rw [if_neg hn]
    simp_rw [charFun_apply]
    rw [integral_smul_measure,
      Complex.real_smul, ENNReal.toReal_inv, Complex.ofReal_inv, measureReal_def]
  have hA' := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hnorm hbd
  have hreal := (ENNReal.tendsto_toReal (measure_ne_top Q A)).comp hA'
  have hh := hmass.mul hreal
  refine hh.congr' ?_
  filter_upwards [hnz] with n hn
  change (M n).real univ * (N n A).toReal = _
  dsimp only [N]
  rw [if_neg hn, Measure.smul_apply, smul_eq_mul, ENNReal.toReal_mul,
    ENNReal.toReal_inv, measureReal_def, ← mul_assoc, mul_inv_cancel₀, one_mul,
    hM n A hA, measureReal_def]
  exact ENNReal.toReal_ne_zero.mpr ⟨hn, measure_ne_top _ _⟩

/-- Mixed upper-tail characteristic functions determine the joint weak
limit, without requiring the nuisance limit to have no atoms. Limit tails
of mass zero are allowed. -/
theorem joint_of_mixed_char {X : ℕ → Ω → ℝ} {Y : ℕ → Ω → E}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure ℝ} [IsProbabilityMeasure F] {Q : Measure E} [IsProbabilityMeasure Q]
    (hmix : ∀ (t : ℝ) (u : E), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' Ioi t),
        Complex.exp ((↑⟪Y n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi t) : ℂ)*charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q) := by
  have hrect (t : ℝ) (B : Set E) (hB : MeasurableSet B) (hnull : Q (frontier B) = 0) :
      Tendsto (fun n ↦ P.real ((X n ⁻¹' Ioi t) ∩ (Y n ⁻¹' B)))
        atTop (𝓝 (F.real (Ioi t) * Q.real B)) := by
    rcases measureReal_nonneg.lt_or_eq with hp | hz
    · exact mixed_char_rectangle hX hY t _ hp (hmix t) B hB hnull
    have ht := Complex.continuous_re.continuousAt.tendsto.comp (hmix t 0)
    rw [← hz, Complex.ofReal_zero, zero_mul] at ht
    have htail : Tendsto (fun n ↦ P.real (X n ⁻¹' Ioi t)) atTop (𝓝 0) := by
      refine ht.congr fun n ↦ ?_
      simp only [Function.comp_apply, inner_zero_right, Complex.ofReal_zero, zero_mul,
        Complex.exp_zero, setIntegral_const, Complex.real_smul, mul_one,
        Complex.ofReal_re, Complex.zero_re]
    rw [← hz, zero_mul]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds htail
      (fun _ ↦ measureReal_nonneg) (fun _ ↦ measureReal_mono inter_subset_left)
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  let T := {s : Set E | MeasurableSet s ∧ Q (frontier s) = 0}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  have hT : IsPiSystem T := by
    intro a ha b hb _
    refine ⟨ha.1.inter hb.1, measure_mono_null (frontier_inter_subset a b) ?_⟩
    exact measure_union_null (measure_mono_null inter_subset_left ha.2)
      (measure_mono_null inter_subset_right hb.2)
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure (ℝ × E) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × E) := ⟨F.prod Q, inferInstance⟩
  have hq : (⟨(F.prod Q).map id, inferInstance⟩ : ProbabilityMeasure (ℝ × E)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  apply (hS.prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨a,b,_,rfl⟩, _, ⟨hB,_⟩, rfl⟩
    exact measurableSet_Ioc.prod hB
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨⟨a,b⟩,hab,hvsub⟩ := (nhds_basis_Ioo x.1).mem_iff.mp hv
    obtain ⟨d,hxd,hdb⟩ := exists_between hab.2
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hnull⟩ := exists_null_frontier_thickening Q {x.2} hr
    rw [Metric.thickening_singleton] at hnull
    refine ⟨Ioc a d ×ˢ Metric.ball x.2 r',
      ⟨_, ⟨a,d,hab.1.trans hxd,rfl⟩, _, ⟨Metric.isOpen_ball.measurableSet,hnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,mem_of_superset (Ioo_mem_nhds hab.1 hxd) Ioo_subset_Ioc_self,
        _,Metric.ball_mem_nhds _ hr'.1,subset_rfl⟩, ?_⟩
    have hleft : Ioc a d ⊆ v := fun y hy ↦ hvsub ⟨hy.1,hy.2.trans_lt hdb⟩
    exact (prod_mono hleft ((Metric.ball_subset_ball hr'.2.le).trans hrsub)).trans hsub
  · rintro _ ⟨_, ⟨a,b,hab,rfl⟩, B, ⟨hB,hnull⟩, rfl⟩
    have hh (t : ℝ) : Tendsto (fun n ↦ (μ n : Measure (ℝ × E)).real (Ioi t ×ˢ B))
        atTop (𝓝 (F.real (Ioi t) * Q.real B)) := by
      refine (hrect t B hB hnull).congr fun n ↦ ?_
      exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hXY n)
          (measurableSet_Ioi.prod hB))).symm
    have he (M : Measure (ℝ × E)) [IsProbabilityMeasure M] :
        M.real (Ioc a b ×ˢ B) = M.real (Ioi a ×ˢ B) - M.real (Ioi b ×ˢ B) := by
      rw [← Ioi_sdiff_Ioi]
      have hset : (Ioi a \ Ioi b) ×ˢ B = (Ioi a ×ˢ B) \ (Ioi b ×ˢ B) := by
        rw [prod_sdiff_prod, sdiff_self, prod_empty, empty_union]
      rw [hset, measureReal_sdiff (prod_mono_left (Ioi_subset_Ioi hab.le))
        (measurableSet_Ioi.prod hB)]
    have htarget : (F.prod Q).real (Ioc a b ×ˢ B) =
        F.real (Ioi a)*Q.real B-F.real (Ioi b)*Q.real B := by
      rw [he, measureReal_prod_prod, measureReal_prod_prod]
    have ht : Tendsto (fun n ↦ (μ n : Measure (ℝ × E)).real (Ioc a b ×ˢ B))
        atTop (𝓝 ((q : Measure (ℝ × E)).real (Ioc a b ×ˢ B))) := by
      change Tendsto _ _ (𝓝 ((F.prod Q).real (Ioc a b ×ˢ B)))
      rw [htarget]
      exact ((hh a).sub (hh b)).congr fun n ↦ (he (μ n)).symm
    have hc := tendsto_real_toNNReal ht
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using hc

end Mixed

/-- Asymptotic independence of the extreme and an iid score sum.
Finite-sample independence, used in the exponential model, is not assumed. -/
theorem jump_score_joint {E : Type*} [NormedAddCommGroup E]
    [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
    [MeasurableSpace E] [BorelSpace E]
    [IsProbabilityMeasure ν] (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (hslope : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f))
    (score : ℝ → E) (hscore : Measurable score)
    (h2 : MemLp score 2 ν) (hmean : ∫ x, score x ∂ν = 0)
    {Q : Measure E} [IsProbabilityMeasure Q]
    (hclt : TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P) Q) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ) * (sampleMin sample n ω - θ), normalizedScore sample score n ω))
      atTop id (fun _ ↦ P) ((expMeasure f).prod Q) := by
  let := isProbabilityMeasure_expMeasure hf
  exact joint_of_mixed_char
    (fun n ↦ ((aemeasurable_sampleMin sample n).sub_const θ).const_mul _)
    hclt.forall_aemeasurable (jump_mixed_char sample hf hslope score hscore h2 hclt)

/-- The half-normal joint law, for its closed-form
global MLE. The variance is in the reported scale coordinate. -/
theorem hnorm_joint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
    Consistent P (hnormRMS sample (sampleMin sample)) σ ∧
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError (hnormRMS sample (sampleMin sample)) σ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure (Real.sqrt (2/Real.pi)/σ)).prod (gaussianReal 0 (σ^2/2).toNNReal)) := by
  let : IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
  obtain ⟨hlp, hmean, _⟩ := hnorm_squared_moments (μ := μ) hσ
  let score : ℝ → ℝ := fun x ↦ (x-μ)^2 - σ^2
  have hs : Measurable score := by dsimp [score]; fun_prop
  have h2 : MemLp score 2 (jumpLaw μ (hnormDensity μ σ)) :=
    hlp.sub (memLp_const _)
  have hm : ∫ x, score x ∂jumpLaw μ (hnormDensity μ σ) = 0 := by
    dsimp [score]
    rw [integral_sub (hlp.integrable (by norm_num)) (integrable_const _), hmean]
    simp
  have hc : TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^4).toNNReal) := by
    refine (hnorm_second_moment_limit hσ sample).congr (fun n ↦ ae_of_all P fun ω ↦ ?_)
      (ae_of_all _ fun _ ↦ rfl)
    exact jump_centered_mean sample (fun x ↦ (x-μ)^2) (σ^2) n ω
  have hsl : Tendsto (fun s : ℝ ↦ cdf (jumpLaw μ (hnormDensity μ σ)) (μ+s)/s)
      (𝓝[>] 0) (𝓝 (Real.sqrt (2/Real.pi)/σ)) := by
    have h := jump_density_slope (θ := μ) (d := hnormDensity μ σ)
      (by unfold hnormDensity; fun_prop) (by intro x; unfold hnormDensity; positivity)
    simpa [hnormDensity] using h
  apply hnorm_joint_of_second_moment hσ sample
  refine (jump_score_joint sample (by positivity) hsl score hs h2 hm hc).congr
    (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  exact congrArg (Prod.mk ((n : ℝ)*(sampleMin sample n ω-μ))) (jump_centered_mean sample (fun x ↦ (x-μ)^2) (σ^2) n ω).symm



/-- The Pareto-II log-excess transform has exactly the exponential law. -/
theorem pareto2_log_law {μ σ α : ℝ} (hσ : 0 < σ) :
    (pareto2Law μ σ α).map (fun x ↦ Real.log (1+(x-μ)/σ)) = expMeasure α := by
  rw [pareto2Law, Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x : ℝ ↦ Real.log (1+(x-μ)/σ)) ∘
      (fun y : ℝ ↦ μ+σ*(Real.exp y-1)) = id := by
    ext y
    simp only [Function.comp_apply, id_eq, add_sub_cancel_left]
    rw [mul_div_cancel_left₀ _ hσ.ne']
    simp
  rw [he, Measure.map_id]

/-- The held-scale shape maximizer is the reciprocal mean log excess,
including datasets with zero residuals, provided their logged sum is positive. -/
theorem pareto2_shape_maximizer {n : ℕ} (hn : 0 < n)
    (l : Fin n → ℝ) (hL : 0 < ∑ i, l i) :
    let a := (n : ℝ) / ∑ i, l i
    a ∈ Ioi 0 ∧
      ∀ b ∈ Ioi (0 : ℝ), b ≠ a →
        Finset.univ.sum (fun i : Fin n ↦ Real.log b - (b+1)*l i) < Finset.univ.sum (fun i : Fin n ↦ Real.log a - (a+1)*l i) := by
  dsimp only
  let a := (n : ℝ) / ∑ i, l i
  have hnp : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have ha : 0 < a := div_pos hnp hL
  have hprod : a * (∑ i, l i) = n := div_mul_cancel₀ _ hL.ne'
  refine ⟨ha, ?_⟩
  intro b hb hba
  change b ≠ a at hba
  have hb' : 0 < b := hb
  have hratio : b/a ≠ 1 := by
    intro h
    apply hba
    exact (div_eq_iff ha.ne').mp h |>.trans (one_mul a)
  have hlog := Real.log_lt_sub_one_of_pos (div_pos hb' ha) hratio
  rw [Real.log_div hb'.ne' ha.ne'] at hlog
  have hmul := mul_lt_mul_of_pos_left hlog hnp
  have he : (n : ℝ) * (b/a) = b * (∑ i, l i) := by
    rw [← hprod]
    field_simp
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, ← Finset.mul_sum]
  change (n : ℝ)*Real.log b-(b+1)*(∑ i, l i) <
    (n : ℝ)*Real.log a-(a+1)*(∑ i, l i)
  calc
    _ < (n : ℝ)*Real.log a + (n : ℝ)*(b/a-1) - (b+1)*(∑ i, l i) := by linarith
    _ = _ := by rw [mul_sub, he, mul_one, ← hprod]; ring

/-- A shift of the Pareto-II endpoint changes each log excess by at most
the shift divided by the held scale when both endpoints are feasible. -/
theorem pareto2_log_shift_bound {x a b σ : ℝ} (hσ : 0 < σ)
    (ha : a ≤ x) (hb : b ≤ x) :
    |Real.log (1+(x-a)/σ) - Real.log (1+(x-b)/σ)| ≤ |a-b|/σ := by
  have haux (u v : ℝ) (hu : 1 ≤ u) (hv : u ≤ v) :
      Real.log v - Real.log u ≤ v-u := by
    have hu' : 0 < u := by linarith
    have hv' : 0 < v := hu'.trans_le hv
    have h := Real.log_le_sub_one_of_pos (div_pos hv' hu')
    rw [Real.log_div hv'.ne' hu'.ne'] at h
    have he : v/u-1 = (v-u)/u := by field_simp
    rw [he] at h
    exact h.trans ((div_le_iff₀ hu').mpr (by
      nlinarith [mul_nonneg (sub_nonneg.mpr hv) (sub_nonneg.mpr hu)]))
  have hA : 1 ≤ 1+(x-a)/σ := by linarith [div_nonneg (sub_nonneg.mpr ha) hσ.le]
  have hB : 1 ≤ 1+(x-b)/σ := by linarith [div_nonneg (sub_nonneg.mpr hb) hσ.le]
  have hposA : 0 < 1+(x-a)/σ := by linarith
  have hposB : 0 < 1+(x-b)/σ := by linarith
  rcases le_total a b with hab | hba
  · have horder : 1+(x-b)/σ ≤ 1+(x-a)/σ := by
      linarith [div_le_div_of_nonneg_right (show x-b ≤ x-a by linarith) hσ.le]
    rw [abs_of_nonneg (sub_nonneg.mpr (Real.log_le_log hposB horder)),
      abs_of_nonpos (sub_nonpos.mpr hab)]
    calc
      _ ≤ (1+(x-a)/σ)-(1+(x-b)/σ) := haux _ _ hB horder
      _ = _ := by ring
  · have horder : 1+(x-a)/σ ≤ 1+(x-b)/σ := by
      linarith [div_le_div_of_nonneg_right (show x-a ≤ x-b by linarith) hσ.le]
    rw [abs_of_nonpos (sub_nonpos.mpr (Real.log_le_log hposA horder)),
      abs_of_nonneg (sub_nonneg.mpr hba)]
    calc
      _ = Real.log (1+(x-b)/σ)-Real.log (1+(x-a)/σ) := by ring
      _ ≤ (1+(x-b)/σ)-(1+(x-a)/σ) := haux _ _ hA horder
      _ = _ := by ring

/-- Pareto II observations on the exponential log-excess scale. -/
noncomputable def pareto2Logs {μ σ α : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (pareto2Law μ σ α)) : IIDSample P (expMeasure α) where
  obs i := (fun x ↦ Real.log (1+(x-μ)/σ)) ∘ sample.obs i
  independent := sample.independent.comp (fun _ x ↦ Real.log (1+(x-μ)/σ))
    (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ Real.log (1+(x-μ)/σ)) (expMeasure α) (pareto2Law μ σ α)
    from ⟨(by fun_prop), pareto2_log_law hσ⟩).comp (sample.law i)

private theorem pareto2_support {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    ∀ᵐ ω ∂P, ∀ i, μ < sample.obs i ω := by
  let := isProbabilityMeasure_expMeasure hα
  have hpos : ∀ᵐ y ∂expMeasure α, 0 < y := by
    rw [ae_iff]
    have hz : cdf (expMeasure α) 0 = 0 := by simp [cdf_expMeasure_eq hα]
    rw [cdf_eq_real, measureReal_def, ENNReal.toReal_eq_zero_iff] at hz
    rw [show {y : ℝ | ¬0 < y} = Iic 0 by ext y; simp]
    exact hz.resolve_right (measure_ne_top _ _)
  apply ae_all_iff.mpr
  intro i
  apply ((sample.law i).ae_iff (show Measurable (fun x : ℝ ↦ μ < x) by fun_prop)).mpr
  unfold pareto2Law
  apply (ae_map_iff (show AEMeasurable (fun y : ℝ ↦ μ+σ*(Real.exp y-1)) (expMeasure α) by fun_prop)
    measurableSet_Ioi).mpr
  filter_upwards [hpos] with y hy
  have h := Real.one_lt_exp_iff.mpr hy
  linarith [mul_pos hσ (sub_pos.mpr h)]

private theorem jump_min_le_obs (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (ω : Ω) {i : ℕ} (hi : i < n) : sampleMin sample n ω ≤ sample.obs i ω := by
  unfold sampleMin
  rw [dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
  exact Finset.inf'_le _ (Finset.mem_range.mpr hi)

private theorem jump_min_attained (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (ω : Ω) : ∃ i < n, sampleMin sample n ω = sample.obs i ω := by
  obtain ⟨i,hi,he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i ↦ sample.obs i ω)
  exact ⟨i, Finset.mem_range.mp hi, by simpa [sampleMin,hn.ne'] using he⟩

private theorem pareto2_min_log {μ σ α : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (pareto2Law μ σ α)) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (hpos : ∀ i, μ < sample.obs i ω) :
    sampleMin (pareto2Logs hσ sample) n ω =
      Real.log (1+(sampleMin sample n ω-μ)/σ) := by
  let r := pareto2Logs hσ sample
  obtain ⟨i,hi,he⟩ := jump_min_attained sample hn ω
  have hm : μ < sampleMin sample n ω := he ▸ hpos i
  have he' : r.obs i ω = Real.log (1+(sampleMin sample n ω-μ)/σ) := by
    change Real.log (1+(sample.obs i ω-μ)/σ) = _
    rw [he]
  apply le_antisymm
  · rw [← he']
    exact jump_min_le_obs r hn ω hi
  · obtain ⟨j,hj,hj'⟩ := jump_min_attained r hn ω
    rw [hj']
    change Real.log _ ≤ Real.log (1+(sample.obs j ω-μ)/σ)
    apply Real.log_le_log
    · linarith [div_nonneg (sub_nonneg.mpr hm.le) hσ.le]
    · linarith [div_le_div_of_nonneg_right (sub_le_sub_right (jump_min_le_obs sample hn ω hj) μ) hσ.le]

private theorem pareto2_min_exp {μ σ α : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (pareto2Law μ σ α)) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (hpos : ∀ i, μ < sample.obs i ω) :
    sampleMin sample n ω = μ+σ*(Real.exp (sampleMin (pareto2Logs hσ sample) n ω)-1) := by
  rw [pareto2_min_log hσ sample hn ω hpos, Real.exp_log]
  · field_simp
    ring
  · obtain ⟨i,hi,he⟩ := jump_min_attained sample hn ω
    rw [he]
    linarith [div_nonneg (sub_nonneg.mpr (hpos i).le) hσ.le]

/-- The mean log excess with any supplied endpoint. -/
noncomputable def pareto2LogMean {μ σ α : ℝ}
    (sample : IIDSample P (pareto2Law μ σ α)) (b : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) : ℝ :=
  (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, Real.log (1+(sample.obs i ω-b n ω)/σ)

private theorem pareto2_logMean_measurable {μ σ α : ℝ}
    (sample : IIDSample P (pareto2Law μ σ α)) (b : ℕ → Ω → ℝ)
    (hb : ∀ n, AEMeasurable (b n) P) (n : ℕ) : AEMeasurable (pareto2LogMean sample b n) P := by
  unfold pareto2LogMean
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
    Real.measurable_log.comp_aemeasurable
      ((((sample.law i).aemeasurable.sub (hb n)).div_const σ).const_add 1)).const_mul _

private theorem pareto2_logMean_true {μ σ α : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    pareto2LogMean sample (fun _ _ ↦ μ) = empiricalMean (pareto2Logs hσ sample) id := by
  rfl

private theorem pareto2_logMean_bound {μ σ α : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (pareto2Law μ σ α)) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (hpos : ∀ i, μ < sample.obs i ω) :
    |pareto2LogMean sample (sampleMin sample) n ω -
      pareto2LogMean sample (fun _ _ ↦ μ) n ω| ≤
      |sampleMin sample n ω-μ|/σ := by
  have hp : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  unfold pareto2LogMean
  rw [← mul_sub, abs_mul, abs_of_nonneg (inv_nonneg.mpr hp.le), ← Finset.sum_sub_distrib]
  calc
    _ ≤ (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n,
      |Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ) -
        Real.log (1+(sample.obs i ω-μ)/σ)| := by
      gcongr
      exact Finset.abs_sum_le_sum_abs _ _
    _ ≤ (n : ℝ)⁻¹ * ∑ _i ∈ Finset.range n, |sampleMin sample n ω-μ|/σ := by
      gcongr with i hi
      exact pareto2_log_shift_bound hσ (jump_min_le_obs sample hn ω (Finset.mem_range.mp hi)) (hpos i).le
    _ = _ := by simp [Finset.sum_const, nsmul_eq_mul, hp.ne']

/-- A pathwise bound by tight variables can be relaxed to an almost sure bound. -/
private theorem jump_product_negligible_ae {X L D : ℕ → Ω → ℝ}
    (hX : BoundedInProbability P X) (hL : BoundedInProbability P L)
    (hD : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, ‖D n ω‖*Real.sqrt n ≤ ‖X n ω‖*‖L n ω‖) :
    TendstoInMeasure P D atTop (fun _ ↦ 0) := by
  let D' n ω := if ‖D n ω‖*Real.sqrt n ≤ ‖X n ω‖*‖L n ω‖ then D n ω else 0
  have hb : ∀ᶠ n in atTop, ∀ ω, ‖D' n ω‖*Real.sqrt n ≤ ‖X n ω‖*‖L n ω‖ := by
    apply Eventually.of_forall
    intro n ω
    dsimp [D']
    split_ifs with h
    · exact h
    · simp; positivity
  apply TendstoInMeasure.congr' _ (ae_of_all _ fun _ ↦ rfl) (jump_product_negligible hX hL hb)
  filter_upwards [hD] with n hn
  filter_upwards [hn] with ω hw
  dsimp only [D']
  rw [if_pos hw]

private theorem jump_constant_tight (c : ℝ) : BoundedInProbability P (fun (_ : ℕ) (_ : Ω) ↦ c) := by
  intro η hη
  exact ⟨‖c‖, norm_nonneg _, Eventually.of_forall fun n ↦ by simpa using hη⟩

private theorem pareto2_logMean_gap_close {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError (pareto2LogMean sample (sampleMin sample)) α⁻¹ n ω -
        rootNError (exponentialGapMean (pareto2Logs hσ sample)) α⁻¹ n ω)
      atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  apply jump_product_negligible_ae (boundedInProbability_of_limit (pareto2_endpoint_limit hσ hα sample))
    (jump_constant_tight (P := P) (2/σ))
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  filter_upwards [pareto2_support hσ hα sample] with ω hpos
  have hp : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  let A := pareto2LogMean sample (sampleMin sample) n ω
  let B := pareto2LogMean sample (fun _ _ ↦ μ) n ω
  let T := sampleMin (pareto2Logs hσ sample) n ω
  let d := sampleMin sample n ω-μ
  have hd : 0 ≤ d := by
    obtain ⟨i,hi,he⟩ := jump_min_attained sample hn ω
    dsimp [d]; rw [he]; linarith [hpos i]
  have hT : 0 ≤ T := by
    dsimp [T]
    rw [pareto2_min_log hσ sample hn ω hpos]
    exact Real.log_nonneg (by have hh := div_nonneg hd hσ.le; dsimp [d] at hh; linarith)
  have hT' : T ≤ d/σ := by
    dsimp [T]
    rw [pareto2_min_log hσ sample hn ω hpos]
    have hh := Real.log_le_sub_one_of_pos (show 0 < 1+d/σ by positivity)
    dsimp [d] at hh ⊢
    linarith
  have hab : |A-B| ≤ d/σ := by
    have hh := pareto2_logMean_bound hσ sample hn ω hpos
    simpa only [A,B,d,abs_of_nonneg hd] using hh
  have he : exponentialGapMean (pareto2Logs hσ sample) n ω = B-T := by
    rw [exponentialGapMean, ← pareto2_logMean_true hσ sample]
  simp only [rootNError, smul_eq_mul, he, ← mul_sub, norm_mul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  change Real.sqrt n * ‖A-α⁻¹-(B-T-α⁻¹)‖ * Real.sqrt n ≤ ‖(n : ℝ)‖ * ‖d‖ * ‖2/σ‖
  rw [show A-α⁻¹-(B-T-α⁻¹) = (A-B)+T by ring, Real.norm_eq_abs,
    Real.norm_of_nonneg hp.le, Real.norm_eq_abs, abs_of_nonneg hd,
    Real.norm_of_nonneg (show 0 ≤ (2:ℝ)/σ by positivity)]
  calc
    _ ≤ Real.sqrt n * (|A-B|+|T|) * Real.sqrt n := by gcongr; exact abs_add_le _ _
    _ ≤ Real.sqrt n * (d/σ+d/σ) * Real.sqrt n := by
      rw [abs_of_nonneg hT]
      gcongr
    _ = _ := by
      rw [mul_comm (Real.sqrt (n : ℝ)) _, mul_assoc, ← pow_two, Real.sq_sqrt hp.le]
      ring

/-- Reciprocal fits of two consistent positive means inherit their root-n
asymptotic equivalence. -/
private theorem jump_reciprocal_close {A B : ℕ → Ω → ℝ} {b : ℝ} (hb : 0 < b)
    (hA : Consistent P A b) (hB : Consistent P B b)
    (hD : TendstoInMeasure P (fun n ω ↦ rootNError A b n ω-rootNError B b n ω)
      atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt n*((A n ω)⁻¹-(B n ω)⁻¹))
      atTop (fun _ ↦ 0) := by
  rw [Consistent,tendstoInMeasure_iff_norm] at hA hB
  rw [tendstoInMeasure_iff_norm] at hD ⊢
  intro ε hε
  have h1 := hA (b/2) (by positivity)
  have h2 := hB (b/2) (by positivity)
  have h3 := hD (ε*(b/2)^2) (by positivity)
  have hsum := (h1.add h2).add h3
  simp only [add_zero] at hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hsum
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  let U := {ω | b/2 ≤ ‖A n ω-b‖}
  let V := {ω | b/2 ≤ ‖B n ω-b‖}
  let W := {ω | ε*(b/2)^2 ≤ ‖rootNError A b n ω-rootNError B b n ω-0‖}
  have hsub : {ω | ε ≤ ‖Real.sqrt n*((A n ω)⁻¹-(B n ω)⁻¹)-0‖} ⊆ (U ∪ V) ∪ W := by
    intro ω hw
    by_contra hn
    have ha : ‖A n ω-b‖ < b/2 := lt_of_not_ge fun hh ↦ hn (Or.inl (Or.inl hh))
    have hb' : ‖B n ω-b‖ < b/2 := lt_of_not_ge fun hh ↦ hn (Or.inl (Or.inr hh))
    have ha' : b/2 < A n ω := by rw [Real.norm_eq_abs, abs_lt] at ha; linarith [ha.1]
    have hb'' : b/2 < B n ω := by rw [Real.norm_eq_abs, abs_lt] at hb'; linarith [hb'.1]
    have hp : 0 < A n ω * B n ω := mul_pos (by linarith) (by linarith)
    have hprod : (b/2)^2 ≤ A n ω*B n ω := by
      rw [pow_two]
      exact mul_le_mul ha'.le hb''.le (by positivity) (by linarith)
    have he : (A n ω)⁻¹-(B n ω)⁻¹ = (B n ω-A n ω)/(A n ω*B n ω) := by
      field_simp [show A n ω ≠ 0 by linarith, show B n ω ≠ 0 by linarith]
    simp only [mem_setOf_eq, sub_zero, norm_mul, Real.norm_of_nonneg (Real.sqrt_nonneg _),
      he, norm_div, Real.norm_of_nonneg hp.le, ← mul_div_assoc] at hw
    have hle := (le_div_iff₀ hp).mp hw
    apply hn
    right
    change ε*(b/2)^2 ≤ ‖rootNError A b n ω-rootNError B b n ω-0‖
    rw [sub_zero, rootNError, rootNError, ← smul_sub, smul_eq_mul, norm_mul,
      Real.norm_of_nonneg (Real.sqrt_nonneg _),
      show A n ω-b-(B n ω-b) = -(B n ω-A n ω) by ring, norm_neg]
    exact (mul_le_mul_of_nonneg_left hprod hε.le).trans hle
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add_left (measure_union_le _ _) _))

private theorem pareto2_fit_eq_inv {μ σ α : ℝ}
    (sample : IIDSample P (pareto2Law μ σ α)) (m : EstimatorSequence Ω ℝ)
    {n : ℕ} (hn : 0 < n) (ω : Ω)
    (hpos : 0 < pareto2LogMean sample (sampleMin sample) n ω)
    (hm : m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun a ↦ ∑ i ∈ Finset.range n,
        (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)))
      (Ioi 0) (m.estimate n ω)) :
    m.estimate n ω = (pareto2LogMean sample (sampleMin sample) n ω)⁻¹ := by
  let l : Fin n → ℝ := fun i ↦ Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)
  have hp : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hL_eq : (∑ i, l i) = ∑ i ∈ Finset.range n,
      Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)) n
  have hsum (a : ℝ) : Finset.univ.sum (fun i : Fin n ↦ Real.log a-(a+1)*l i) =
      ∑ i ∈ Finset.range n, (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ Real.log a-(a+1)*Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)) n
  have hL : 0 < ∑ i, l i := by
    rw [hL_eq]
    unfold pareto2LogMean at hpos
    exact pos_of_mul_pos_right hpos (inv_nonneg.mpr hp.le)
  have H := pareto2_shape_maximizer hn l hL
  dsimp only at H
  have he : (pareto2LogMean sample (sampleMin sample) n ω)⁻¹ = (n : ℝ)/(∑ i,l i) := by
    unfold pareto2LogMean
    rw [hL_eq]
    simp [div_eq_mul_inv, mul_comm]
  rw [he]
  by_contra hne
  have hlt := H.2 _ hm.1 hne
  have hle := hm.2 H.1
  rw [hsum,hsum] at hlt
  exact (not_lt_of_ge hle) hlt

/-- Known-endpoint Pareto II shape: the reciprocal mean is consistent,
has Gaussian variance alpha squared, and admits the influence expansion
with score minus alpha squared times the centered log excess. -/
theorem pareto2_known_shape_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    let A := pareto2LogMean sample (fun _ _ ↦ μ)
    let C := fun (n : ℕ) ω ↦ (A n ω)⁻¹
    Consistent P C α ∧
      TendstoInDistribution (rootNError C α) atTop id (fun _ ↦ P)
        (gaussianReal 0 (α^2).toNNReal) ∧
      TendstoInMeasure P
        (fun n ω ↦ rootNError C α n ω - normalizedScore sample
          (fun x ↦ -(α^2)*(Real.log (1+(x-μ)/σ)-α⁻¹)) n ω)
        atTop (fun _ ↦ 0) := by
  let A := pareto2LogMean sample (fun _ _ ↦ μ)
  let C : ℕ → Ω → ℝ := fun n ω ↦ (A n ω)⁻¹
  let R := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
  let Q := gaussianReal 0 (α^2).toNNReal
  have hA : TendstoInDistribution (rootNError A α⁻¹) atTop id (fun _ ↦ P) R := by
    dsimp [A]
    rw [pareto2_logMean_true hσ sample]
    exact exponential_mean_limit hα (pareto2Logs hσ sample)
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    pareto2_logMean_measurable sample _ (fun _ ↦ aemeasurable_const) n
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hAm n).mk _,fun n ↦ (hAm n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate α⁻¹) atTop id (fun _ ↦ P) R := by
    refine hA.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hAm n).ae_eq_mk] with ω hw
    simp [rootNError, m, hw]
  have hd := (hasDerivAt_id α⁻¹).inv (inv_ne_zero hα.ne')
  have hder : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-(α^2)) α⁻¹ := by
    convert hd using 1 <;> simp [Pi.inv_def, div_eq_mul_inv, inv_pow]
  let D : ℝ →L[ℝ] ℝ := ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(α^2))
  have hD (x : ℝ) : D x = -(α^2)*x := by simp [D, ContinuousLinearMap.smulRight_apply, mul_comm]
  have hmap : R.map D = Q := by
    change R.map (fun x ↦ D x) = Q
    simp_rw [hD]
    dsimp [R,Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg (show 0 ≤ (α^2)⁻¹ by positivity), sq_nonneg]
    field_simp
  have hR := Reparam.delta_remainder hder.hasFDerivAt hm
  rw [inv_inv] at hR
  have hlin : TendstoInDistribution (fun n ω ↦ D (rootNError m.estimate α⁻¹ n ω))
      atTop id (fun _ ↦ P) Q := by
    have hh := hm.continuous_comp D.continuous
    refine ⟨hh.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have he : (⟨R.map D,inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨Q.map id,inferInstance⟩ := Subtype.ext (by change R.map D = Q.map id; rw [hmap,Measure.map_id])
    exact he ▸ hh.tendsto
  have hc' := limit_of_sub_tendstoInMeasure hlin
    (fun n ↦ (((m.measurable_estimate n).aemeasurable.inv).sub_const α).const_mul (Real.sqrt n)) hR
  have hc : TendstoInDistribution (rootNError C α) atTop id (fun _ ↦ P) Q := by
    refine hc'.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hAm n).ae_eq_mk] with ω hw
    simp [rootNError,C,m,hw]
  refine ⟨jump_consistent_of_rootN_tight (boundedInProbability_of_limit hc),hc,?_⟩
  apply hR.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [(hAm n).ae_eq_mk] with ω hw
  change rootNError (fun k u ↦ (m.estimate k u)⁻¹) α n ω -
    D (rootNError m.estimate α⁻¹ n ω) = _
  have he : m.estimate n ω = A n ω := hw.symm
  have hmean := jump_centered_mean sample (fun x ↦ Real.log (1+(x-μ)/σ)) α⁻¹ n ω
  have hAeq : rootNError A α⁻¹ n ω =
      normalizedScore sample (fun x ↦ Real.log (1+(x-μ)/σ)-α⁻¹) n ω := hmean
  have hscore : normalizedScore sample (fun x ↦ -(α^2)*(Real.log (1+(x-μ)/σ)-α⁻¹)) n ω =
      -(α^2)*normalizedScore sample (fun x ↦ Real.log (1+(x-μ)/σ)-α⁻¹) n ω := by
    simp only [normalizedScore,smul_eq_mul,← Finset.mul_sum]
    ring
  rw [hD,hscore,← hAeq]
  simp [rootNError,he,C,A]

/-- At the known endpoint the reciprocal log-mean is the unique shape
MLE almost surely for every positive sample size. -/
theorem pareto2_known_shape_maximizer_ae {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P,
      let a := (pareto2LogMean sample (fun _ _ ↦ μ) n ω)⁻¹
      a ∈ Ioi 0 ∧ ∀ b ∈ Ioi (0 : ℝ), b ≠ a →
        (∑ i ∈ Finset.range n, (Real.log b-(b+1)*Real.log (1+(sample.obs i ω-μ)/σ))) <
        (∑ i ∈ Finset.range n, (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-μ)/σ))) := by
  filter_upwards [pareto2_support hσ hα sample] with ω hpos
  let l : Fin n → ℝ := fun i ↦ Real.log (1+(sample.obs i ω-μ)/σ)
  have hl (i : Fin n) : 0 < l i := by
    dsimp [l]
    exact Real.log_pos (by linarith [div_pos (sub_pos.mpr (hpos i)) hσ])
  have hL : 0 < ∑ i, l i := by
    exact Finset.sum_pos (fun i _ ↦ hl i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hL_eq : (∑ i,l i) = ∑ i ∈ Finset.range n, Real.log (1+(sample.obs i ω-μ)/σ) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ Real.log (1+(sample.obs i ω-μ)/σ)) n
  have hsum (a : ℝ) : Finset.univ.sum (fun i : Fin n ↦ Real.log a-(a+1)*l i) =
      ∑ i ∈ Finset.range n, (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-μ)/σ)) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ Real.log a-(a+1)*Real.log (1+(sample.obs i ω-μ)/σ)) n
  have he : (pareto2LogMean sample (fun _ _ ↦ μ) n ω)⁻¹ = (n : ℝ)/(∑ i,l i) := by
    unfold pareto2LogMean
    rw [hL_eq]
    simp [div_eq_mul_inv,mul_comm]
  dsimp only
  rw [he]
  obtain ⟨ha,hstrict⟩ := pareto2_shape_maximizer hn l hL
  refine ⟨ha,fun b hb hne ↦ ?_⟩
  simpa only [hsum] using hstrict b hb hne

/-- Coincidence except on a set of vanishing probability suffices for
negligibility at any deterministic scaling. -/
private theorem jump_scale_eq_prob {A B : ℕ → Ω → ℝ}
    (h : Tendsto (fun n ↦ P {ω | A n ω ≠ B n ω}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt n*(A n ω-B n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw he
  simp [he,not_le.mpr hε] at hw

/-- Pareto II shape inference with fixed scale and estimated threshold. -/
theorem pareto2_held_scale_joint {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α))
    (m : EstimatorSequence Ω ℝ)
    (hmax : JumpMaximizes sample
      (fun y a ↦ Real.log a - (a+1)*Real.log (1+y/σ)) (Ioi 0) m) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    Consistent P m.estimate α ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(sampleMin sample n ω-μ),
        rootNError m.estimate α n ω)) atTop id (fun _ ↦ P)
        ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
  let : NullSingletonClass (expMeasure (α/σ)) := exp_nullSingleton
  let : NullSingletonClass (gaussianReal 0 (α^2).toNNReal) :=
    nullSingletonClass_gaussianReal (ne_of_gt (Real.toNNReal_pos.mpr (sq_pos_of_pos hα)))
  let r := pareto2Logs hσ sample
  let A := pareto2LogMean sample (sampleMin sample)
  let B := exponentialGapMean r
  let X : ℕ → Ω → ℝ := fun n ω ↦ (n : ℝ)*(sampleMin sample n ω-μ)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    ((aemeasurable_sampleMin sample n).sub_const μ).const_mul _
  have hAm (n : ℕ) : AEMeasurable (A n) P :=
    pareto2_logMean_measurable sample _ (aemeasurable_sampleMin sample) n
  have hBm (n : ℕ) : AEMeasurable (B n) P :=
    ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (r.law i).aemeasurable).const_mul
      (n : ℝ)⁻¹).sub (aemeasurable_sampleMin r n)
  have hB := exponential_gap_mean_limit hα r
  have hclose := pareto2_logMean_gap_close hσ hα sample
  have hA : TendstoInDistribution (rootNError A α⁻¹) atTop id
      (fun _ ↦ P) (gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal) :=
    limit_of_sub_tendstoInMeasure hB (fun n ↦ ((hAm n).sub_const _).const_mul _) hclose
  have hAc := jump_consistent_of_rootN_tight (boundedInProbability_of_limit hA)
  have hBc := jump_consistent_of_rootN_tight (boundedInProbability_of_limit hB)
  have hJ := joint_of_independent (pareto2_endpoint_limit hσ hα sample)
    (exponential_shape_limit hα r) (by
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
      have hi := (exponential_indep_min_shape hα r hn).comp
        (φ := fun x ↦ (n : ℝ)*(μ+σ*(Real.exp x-1)-μ)) (ψ := id) (by fun_prop) measurable_id
      apply hi.congr ?_ (ae_of_all _ fun _ ↦ rfl)
      filter_upwards [pareto2_support hσ hα sample] with ω hpos
      change (n : ℝ)*(μ+σ*(Real.exp (sampleMin r n ω)-1)-μ) = _
      rw [← pareto2_min_exp hσ sample hn ω hpos])
  have hrec := jump_reciprocal_close (inv_pos.mpr hα) hAc hBc hclose
  let C : ℕ → Ω → ℝ := fun n ω ↦ (A n ω)⁻¹
  have hCJ : TendstoInDistribution (fun n ω ↦ (X n ω,rootNError C α n ω))
      atTop id (fun _ ↦ P) ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)) := by
    apply jump_joint_transfer hJ hX (fun n ↦ ((hAm n).inv.sub_const α).const_mul _)
    apply hrec.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [rootNError, C, B, exponentialShape, smul_eq_mul]
    ring
  have hbad : Tendsto (fun n ↦ P {ω | m.estimate n ω ≠ C n ω}) atTop (𝓝 0) := by
    have hcons := (tendstoInMeasure_iff_norm.mp hAc) (α⁻¹) (inv_pos.mpr hα)
    have hs := hmax.add hcons
    rw [add_zero] at hs
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hs
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    let U := {ω | ¬ (m.estimate n ω ∈ Ioi 0 ∧
      IsMaxOn (fun a ↦ ∑ i ∈ Finset.range n,
        (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)))
      (Ioi 0) (m.estimate n ω))}
    let V := {ω | α⁻¹ ≤ ‖A n ω-α⁻¹‖}
    have hsub : {ω | m.estimate n ω ≠ C n ω} ⊆ U ∪ V := by
      intro ω hw
      by_contra h
      have hm : m.estimate n ω ∈ Ioi 0 ∧
        IsMaxOn (fun a ↦ ∑ i ∈ Finset.range n,
          (Real.log a-(a+1)*Real.log (1+(sample.obs i ω-sampleMin sample n ω)/σ)))
        (Ioi 0) (m.estimate n ω) := not_not.mp (fun hh ↦ h (Or.inl hh))
      have hpos : 0 < A n ω := by
        have hh : ‖A n ω-α⁻¹‖ < α⁻¹ := lt_of_not_ge fun hv ↦ h (Or.inr hv)
        rw [Real.norm_eq_abs, abs_lt] at hh
        linarith [hh.1]
      exact hw (pareto2_fit_eq_inv sample m hn ω hpos hm)
    exact (measure_mono hsub).trans (measure_union_le _ _)
  have hmJ : TendstoInDistribution (fun n ω ↦ (X n ω, rootNError m.estimate α n ω))
      atTop id (fun _ ↦ P) ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)) := by
    apply jump_joint_transfer hCJ hX (fun n ↦ ((m.measurable_estimate n).aemeasurable.sub_const α).const_mul _)
    apply (jump_scale_eq_prob hbad).congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    simp [rootNError, smul_eq_mul]
    ring
  have hcm : TendstoInDistribution (rootNError m.estimate α) atTop id (fun _ ↦ P)
      (gaussianReal 0 (α^2).toNNReal) := by
    have hh := hmJ.continuous_comp continuous_snd
    refine ⟨hh.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have he : (⟨((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)).map Prod.snd,
        inferInstance⟩ : ProbabilityMeasure ℝ) = ⟨(gaussianReal 0 (α^2).toNNReal).map id,inferInstance⟩ :=
      Subtype.ext (by change ((expMeasure (α/σ)).prod (gaussianReal 0 (α^2).toNNReal)).map Prod.snd = (gaussianReal 0 (α^2).toNNReal).map id; rw [Measure.map_id, Measure.map_snd_prod, measure_univ, one_smul])
    exact he ▸ hh.tendsto
  exact ⟨jump_consistent_of_rootN_tight (boundedInProbability_of_limit hcm), hmJ⟩


end Asymptotics.Threshold

end
