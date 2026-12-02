module

public import Asymptotics.Threshold.Exponential
import Asymptotics.Basic.Empirical
import Asymptotics.Reparam.Delta
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.SpecialFunctions.Sqrt
import all UnivariateML.Family.Endpoint
public import UnivariateML.Family.Transfers2

set_option linter.style.header false

/-! # Jump endpoints with estimated nuisance coordinates

The score perturbation, endpoint limits, and closed-form half-normal marginal
results are independent of the named open joint-law statements. -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- For a strictly decreasing excess log density, the largest feasible endpoint
strictly improves the likelihood over every smaller feasible endpoint. -/
theorem endpoint_strict_improvement {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {g : ℝ → ℝ} (hg : StrictAntiOn g (Ici 0)) {a b : ℝ}
    (hab : a < b) (hb : ∀ i, b ≤ x i) :
    (∑ i, g (x i - a)) < ∑ i, g (x i - b) := by
  have hi (i : Fin n) : g (x i - a) < g (x i - b) :=
    hg (sub_nonneg.mpr (hb i)) (sub_nonneg.mpr (hab.le.trans (hb i))) (by linarith)
  exact Finset.sum_lt_sum (fun i _ ↦ (hi i).le)
    ⟨⟨0, hn⟩, Finset.mem_univ _, hi ⟨0, hn⟩⟩

omit [IsProbabilityMeasure P] in
/-- A product bound with two stochastically bounded factors and a diverging
deterministic denominator gives a negligible error. Neither independence nor
moments of the factors are required. -/
theorem jump_product_negligible {E : Type*} [NormedAddCommGroup E]
    {X L : ℕ → Ω → ℝ} {D : ℕ → Ω → E}
    (hX : BoundedInProbability P X) (hL : BoundedInProbability P L)
    (hD : ∀ᶠ n in atTop, ∀ ω, ‖D n ω‖ * Real.sqrt n ≤ ‖X n ω‖ * ‖L n ω‖) :
    TendstoInMeasure P D atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro η hη
  have hh : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, hr⟩ := hX (η / 2) hh
  obtain ⟨S, hS, hs⟩ := hL (η / 2) hh
  have ht : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr, hs, hD, ht.eventually (eventually_gt_atTop (R * S / ε))] with n hr hs hd ht
  have hsub : {ω | ε ≤ ‖D n ω - 0‖} ⊆
      {ω | R < ‖X n ω‖} ∪ {ω | S < ‖L n ω‖} := by
    intro ω hw
    simp only [mem_ofPred_eq, sub_zero] at hw
    by_contra H
    simp only [mem_union, mem_ofPred_eq, not_or, not_lt] at H
    have hmul := mul_le_mul H.1 H.2 (norm_nonneg _) hR
    have hlt := (div_lt_iff₀ hε).mp ht
    have hle := mul_le_mul_of_nonneg_right hw (Real.sqrt_nonneg (n : ℝ))
    nlinarith [hd ω]
  calc
    _ ≤ P ({ω | R < ‖X n ω‖} ∪ {ω | S < ‖L n ω‖}) := measure_mono hsub
    _ ≤ P {ω | R < ‖X n ω‖} + P {ω | S < ‖L n ω‖} := measure_union_le _ _
    _ < η / 2 + η / 2 := ENNReal.add_lt_add hr hs
    _ = η := ENNReal.add_halves η



omit [IsProbabilityMeasure ν] in
/-- An integrable per-observation envelope has a tight empirical mean. -/
theorem jump_envelope_tight (sample : IIDSample P ν) {L : ℝ → ℝ}
    (hm : Measurable L) (hi : Integrable L ν) :
    BoundedInProbability P (empiricalMean sample L) := by
  have h := tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((Finset.aemeasurable_fun_sum _ fun i _ ↦
      hm.comp_aemeasurable (sample.law i).aemeasurable).const_smul
        ((n : ℝ)⁻¹)).aestronglyMeasurable)
    (sample.empiricalMean_tendsto_ae hm hi)
  intro η hη
  refine ⟨‖∫ x, L x ∂ν‖ + 1, by positivity, ?_⟩
  have ht := (tendstoInMeasure_iff_norm.mp h) 1 one_pos
  filter_upwards [ht.eventually (Iio_mem_nhds hη)] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ‖∫ x, L x ∂ν‖ + 1 < ‖empiricalMean sample L n ω‖ at hw
  change 1 ≤ ‖empiricalMean sample L n ω - ∫ x, L x ∂ν‖
  linarith [norm_sub_norm_le (empiricalMean sample L n ω) (∫ x, L x ∂ν)]

/-- The normalized sum of an endpoint-Lipschitz score changes by o_P(1).
The envelope bound is global in the shift; local bounds can instead be
used on the event that the estimated shift lies in their neighborhood. -/
theorem jump_score_perturbation {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (sample : IIDSample P ν) (g : ℝ → ℝ → E) (θ : ℝ)
    (b : ℕ → Ω → ℝ) (L : ℝ → ℝ)
    (hL : Measurable L) (hi : Integrable L ν) (hnonneg : ∀ x, 0 ≤ L x)
    (hLip : ∀ x t, ‖g t x - g θ x‖ ≤ |t - θ| * L x)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ) * (b n ω - θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (g (b n ω) (sample.obs i ω) - g θ (sample.obs i ω)))
      atTop (fun _ ↦ 0) := by
  apply jump_product_negligible hb (jump_envelope_tight sample hL hi)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  intro ω
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 hn'
  rw [norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr hs.le)]
  rw [mul_comm (Real.sqrt (n : ℝ))⁻¹, mul_assoc, inv_mul_cancel₀ hs.ne', mul_one]
  calc
    _ ≤ ∑ i ∈ Finset.range n, ‖g (b n ω) (sample.obs i ω) - g θ (sample.obs i ω)‖ :=
      norm_sum_le _ _
    _ ≤ ∑ i ∈ Finset.range n, |b n ω - θ| * L (sample.obs i ω) :=
      Finset.sum_le_sum fun i _ ↦ hLip _ _
    _ = _ := by
      rw [← Finset.mul_sum, norm_mul, Real.norm_of_nonneg hn'.le,
        empiricalMean, norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr hn'.le),
        Real.norm_of_nonneg (Finset.sum_nonneg fun i _ ↦ hnonneg _), Real.norm_eq_abs]
      field_simp

/-- A root-n nuisance linearization can use the score at the random endpoint
instead of the true endpoint if its difference satisfies the envelope bound.
The linearization of the *plug-in* estimator itself is a separate obligation. -/
theorem jump_nuisance_transfer {E : Type*} [NormedAddCommGroup E]
    [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {Q : Measure E} [IsProbabilityMeasure Q]
    {X L : ℕ → Ω → ℝ} {A B : ℕ → Ω → E}
    (hB : TendstoInDistribution B atTop id (fun _ ↦ P) Q)
    (hA : ∀ n, AEMeasurable (A n) P)
    (hX : BoundedInProbability P X) (hL : BoundedInProbability P L)
    (hbound : ∀ᶠ n in atTop, ∀ ω,
      ‖A n ω - B n ω‖ * Real.sqrt n ≤ ‖X n ω‖ * ‖L n ω‖) :
    TendstoInDistribution A atTop id (fun _ ↦ P) Q :=
  limit_of_sub_tendstoInMeasure hB hA (jump_product_negligible hX hL hbound)



/-- Half-normal log density is strictly decreasing in the nonnegative excess. -/
theorem hnorm_excess_strictAnti {σ : ℝ} (hσ : 0 < σ) :
    StrictAntiOn (fun y : ℝ ↦ -y^2 / (2 * σ^2)) (Ici 0) := by
  intro a ha b hb hab
  have ha' : 0 ≤ a := ha
  have hb' : 0 ≤ b := hb
  apply (div_lt_div_iff_of_pos_right (by positivity : 0 < 2 * σ^2)).mpr
  nlinarith

/-- Half-t (including half-Cauchy at nu = 1): strict endpoint monotonicity
for every positive scale and degrees of freedom. -/
theorem ht_excess_strictAnti {σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν) :
    StrictAntiOn (fun y : ℝ ↦ -(ν+1)/2 * Real.log (1 + y^2/(ν*σ^2))) (Ici 0) := by
  intro a ha b hb hab
  have ha' : 0 ≤ a := ha
  have hb' : 0 ≤ b := hb
  have hsq : a^2 < b^2 := by nlinarith
  have hd : 0 < ν*σ^2 := by positivity
  have hlog : Real.log (1 + a^2/(ν*σ^2)) < Real.log (1 + b^2/(ν*σ^2)) :=
    Real.log_lt_log (by positivity) (by linarith [(div_lt_div_iff_of_pos_right hd).mpr hsq])
  exact mul_lt_mul_of_neg_left hlog (by linarith)

/-- Pareto II with fixed positive scale and shape: strict endpoint monotonicity. -/
theorem pareto2_excess_strictAnti {σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α) :
    StrictAntiOn (fun y : ℝ ↦ -(α+1) * Real.log (1 + y/σ)) (Ici 0) := by
  intro a ha b hb hab
  have ha' : 0 ≤ a := ha
  have hb' : 0 ≤ b := hb
  exact mul_lt_mul_of_neg_left
    (Real.log_lt_log (by positivity) (by linarith [(div_lt_div_iff_of_pos_right hσ).mpr hab])) (by linarith)

/-- Exact difference in the half-normal sufficient statistic when translating
by a fitted endpoint instead of the true one. -/
theorem hnorm_shift_squares {n : ℕ} (x : Fin n → ℝ) (μ δ : ℝ) :
    (∑ i, (x i - (μ + δ))^2) - (∑ i, (x i - μ)^2) =
      -2 * δ * (∑ i, (x i - μ)) + (n : ℝ) * δ^2 := by
  calc
    _ = ∑ i : Fin n, (-2 * δ * (x i - μ) + δ^2) := by
      rw [← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      ring
    _ = _ := by rw [Finset.sum_add_distrib, ← Finset.mul_sum]; simp


/-- The fixed-nuisance endpoint maximizer is exactly the sample minimum. -/
theorem jump_endpoint_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {g : ℝ → ℝ} (hg : StrictAntiOn g (Ici 0)) (b : ℝ) :
    b ∈ {a | ∀ i, a ≤ x i} ∧
      IsMaxOn (fun a ↦ ∑ i, g (x i - a)) {a | ∀ i, a ≤ x i} b ↔
      b = UnivariateML.Endpoint.sampleMin hn x := by
  let m := UnivariateML.Endpoint.sampleMin hn x
  have hm : ∀ i, m ≤ x i := by
    intro i
    unfold m UnivariateML.Endpoint.sampleMin
    exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩)
  have hj : ∃ i, x i = m := by
    unfold m UnivariateML.Endpoint.sampleMin
    exact (Finset.mem_image.mp (Finset.min'_mem _ _)).imp fun _ h ↦ h.2
  obtain ⟨j, hj⟩ := hj
  constructor
  · rintro ⟨hb, hmax⟩
    have hle : b ≤ m := hj ▸ hb j
    exact hle.eq_of_not_lt fun h ↦ (endpoint_strict_improvement hn x hg h hm).not_ge (hmax hm)
  · intro hb
    subst b
    refine ⟨hm, fun a ha ↦ ?_⟩
    have hle : a ≤ m := hj ▸ ha j
    rcases hle.lt_or_eq with h | h
    · exact (endpoint_strict_improvement hn x hg h hm).le
    · subst a; exact le_rfl

/-- Pareto II law, given by the exponential log-excess transformation. -/
noncomputable def pareto2Law (μ σ α : ℝ) : Measure ℝ :=
  (expMeasure α).map (fun y ↦ μ + σ * (Real.exp y - 1))

/-- Fixed positive scale and shape: the Pareto II endpoint MLE has the
exponential limit with rate alpha/sigma. -/
theorem pareto2_endpoint_limit {μ σ α : ℝ} (hσ : 0 < σ) (hα : 0 < α)
    (sample : IIDSample P (pareto2Law μ σ α)) :
    let := isProbabilityMeasure_expMeasure (div_pos hα hσ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (sampleMin sample n ω - μ))
      atTop id (fun _ ↦ P) (expMeasure (α / σ)) := by
  let := isProbabilityMeasure_expMeasure hα
  let : IsProbabilityMeasure (pareto2Law μ σ α) := by
    unfold pareto2Law
    infer_instance
  let g := fun s : ℝ ↦ Real.log (1 + s / σ)
  have hg : g 0 = 0 := by simp [g]
  have hd : HasDerivAt g σ⁻¹ 0 := by
    have h := (((hasDerivAt_id (0 : ℝ)).div_const σ).const_add 1).log (by simp)
    simpa [g, div_eq_mul_inv] using h
  have hpos : ∀ᶠ s in 𝓝[>] (0 : ℝ), 0 ≤ g s := by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact Real.log_nonneg (by have h := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)
  apply lower_endpoint_limit sample (div_pos hα hσ)
  have h := exp_cdf_slope hα hg hd hpos
  rw [← div_eq_mul_inv] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
  congr 1
  rw [cdf_eq_real, cdf_eq_real, pareto2Law, measureReal_def, measureReal_def,
    Measure.map_apply (by fun_prop) measurableSet_Iic]
  congr 2
  ext y
  change y ≤ Real.log (1 + s/σ) ↔ μ + σ * (Real.exp y - 1) ≤ μ + s
  rw [Real.le_log_iff_exp_le (by have h := div_nonneg (show 0 ≤ s from hs.le) hσ.le; linarith)]
  constructor
  · intro h
    have hh := (le_div_iff₀ hσ).mp (show Real.exp y - 1 ≤ s/σ by linarith)
    linarith
  · intro h
    have hh := (le_div_iff₀ hσ).mpr (show (Real.exp y - 1) * σ ≤ s by linarith [mul_comm σ (Real.exp y - 1)])
    linarith


/-- Continuous inside-support density restricted to a lower half-line. -/
noncomputable def jumpLaw (θ : ℝ) (d : ℝ → ℝ) : Measure ℝ :=
  (volume.restrict (Ioi θ)).withDensity (fun x ↦ ENNReal.ofReal (d x))

/-- A continuous inside-support density has the right CDF slope equal to its
endpoint value. Normalization follows from existence of the supplied iid sample. -/
theorem jump_density_slope {θ : ℝ} {d : ℝ → ℝ}
    (hd : Continuous d) (hnonneg : ∀ x, 0 ≤ d x)
    [IsProbabilityMeasure (jumpLaw θ d)] :
    Tendsto (fun s : ℝ ↦ cdf (jumpLaw θ d) (θ + s) / s)
      (𝓝[>] 0) (𝓝 (d θ)) := by
  have hder := intervalIntegral.integral_hasDerivAt_right
    (hd.intervalIntegrable θ θ) hd.stronglyMeasurable.stronglyMeasurableAtFilter hd.continuousAt
  have hshift : HasDerivAt (fun s : ℝ ↦ θ + s) 1 0 := (hasDerivAt_id (0 : ℝ)).const_add θ
  have hder' : HasDerivAt (fun u ↦ ∫ x in θ..u, d x) (d θ) ((fun s : ℝ ↦ θ+s) 0) := by simpa using hder
  have hcomp := hder'.comp 0 hshift
  have hh : HasDerivAt (fun s : ℝ ↦ ∫ x in θ..(θ+s), d x) (d θ) 0 := by
    simpa [Function.comp_def] using hcomp
  apply hh.tendsto_slope_zero_right.congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
  have hθs : θ ≤ θ+s := by linarith [show 0 < s from hs]
  have he : Iic (θ+s) ∩ Ioi θ = Ioc θ (θ+s) := by ext x; simp [and_comm]
  rw [cdf_eq_real, jumpLaw, measureReal_def, withDensity_apply _ measurableSet_Iic,
    Measure.restrict_restrict measurableSet_Iic, he,
    ← integral_eq_lintegral_of_nonneg_ae (ae_of_all _ hnonneg) hd.aestronglyMeasurable,
    ← intervalIntegral.integral_of_le hθs]
  simp [div_eq_inv_mul, smul_eq_mul]

/-- Half-normal inside-support density. -/
noncomputable def hnormDensity (μ σ x : ℝ) : ℝ :=
  Real.sqrt (2 / Real.pi) / σ * Real.exp (-(x-μ)^2 / (2*σ^2))

/-- Half-t inside-support density, including half-Cauchy at nu = 1. -/
noncomputable def htDensity (μ σ ν x : ℝ) : ℝ :=
  (2 * Real.Gamma ((ν+1)/2) / (Real.Gamma (ν/2) * Real.sqrt (ν*Real.pi) * σ)) *
    (1 + (x-μ)^2/(ν*σ^2)) ^ (-(ν+1)/2)

/-- Half-normal endpoint limit for fixed scale. -/
theorem hnorm_endpoint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (s : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2 / Real.pi) / σ by positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ)*(sampleMin s n ω-μ))
      atTop id (fun _ ↦ P) (expMeasure (Real.sqrt (2 / Real.pi) / σ)) := by
  let : IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ)) :=
    (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply lower_endpoint_limit s (by positivity)
  have h := jump_density_slope (θ := μ) (d := hnormDensity μ σ)
    (by unfold hnormDensity; fun_prop) (by intro x; unfold hnormDensity; positivity)
  simpa [hnormDensity] using h

/-- Half-t endpoint limit for fixed scale and degrees of freedom. -/
theorem ht_endpoint_limit {μ σ ν : ℝ} (hσ : 0 < σ) (hν : 0 < ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    let f := 2 * Real.Gamma ((ν+1)/2) / (Real.Gamma (ν/2) * Real.sqrt (ν*Real.pi) * σ)
    let := isProbabilityMeasure_expMeasure (show 0 < f by
      dsimp [f]; positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ)*(sampleMin s n ω-μ))
      atTop id (fun _ ↦ P) (expMeasure f) := by
  let : IsProbabilityMeasure (jumpLaw μ (htDensity μ σ ν)) :=
    (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hc : Continuous (htDensity μ σ ν) := by
    unfold htDensity
    apply continuous_const.mul
    apply Continuous.rpow_const (by fun_prop)
    intro x
    left
    positivity
  have hp (x : ℝ) : 0 ≤ htDensity μ σ ν x := by
    unfold htDensity
    positivity
  have h := jump_density_slope hc hp (θ := μ)
  apply lower_endpoint_limit s (by positivity)
  simpa [htDensity] using h


/-- Half-Cauchy inside-support density. -/
noncomputable def hcauchyDensity (μ σ x : ℝ) : ℝ :=
  (2 / (Real.pi * σ)) / (1 + (x-μ)^2 / σ^2)

/-- Half-Cauchy endpoint MLE limit for fixed scale. -/
theorem hcauchy_endpoint_limit {μ σ : ℝ} (hσ : 0 < σ)
    (s : IIDSample P (jumpLaw μ (hcauchyDensity μ σ))) :
    let := isProbabilityMeasure_expMeasure (show 0 < 2 / (Real.pi * σ) by positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ)*(sampleMin s n ω-μ))
      atTop id (fun _ ↦ P) (expMeasure (2 / (Real.pi * σ))) := by
  let : IsProbabilityMeasure (jumpLaw μ (hcauchyDensity μ σ)) :=
    (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have hc : Continuous (hcauchyDensity μ σ) := by
    unfold hcauchyDensity
    apply continuous_const.div (by fun_prop)
    intro x
    positivity
  have h := jump_density_slope hc (by intro x; unfold hcauchyDensity; positivity) (θ := μ)
  apply lower_endpoint_limit s (by positivity)
  simpa [hcauchyDensity] using h

/-- Half-Cauchy strict monotonicity in log-density form. -/
theorem hcauchy_excess_strictAnti {σ : ℝ} (hσ : 0 < σ) :
    StrictAntiOn (fun y : ℝ ↦ -Real.log (1+y^2/σ^2)) (Ici 0) := by
  simpa using ht_excess_strictAnti hσ (show (0 : ℝ) < 1 by norm_num)


/-- Half-normal RMS is 1-Lipschitz in the endpoint, for every dataset.
This is stronger than a stochastic envelope estimate. -/
theorem hnorm_rms_lipschitz {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (a b : ℝ) :
    |Real.sqrt ((∑ i, (x i-a)^2)/(n : ℝ)) -
      Real.sqrt ((∑ i, (x i-b)^2)/(n : ℝ))| ≤ |a-b| := by
  let u : EuclideanSpace ℝ (Fin n) := WithLp.toLp 2 (fun i ↦ x i-a)
  let v : EuclideanSpace ℝ (Fin n) := WithLp.toLp 2 (fun i ↦ x i-b)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.2 hn'
  have he (c : ℝ) : Real.sqrt ((∑ i, (x i-c)^2)/(n : ℝ)) =
      ‖(WithLp.toLp 2 (fun i ↦ x i-c) : EuclideanSpace ℝ (Fin n))‖ / Real.sqrt n := by
    rw [Real.sqrt_div (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _), EuclideanSpace.norm_eq]
    simp [Real.norm_eq_abs, sq_abs]
  rw [he, he, ← sub_div, abs_div, abs_of_pos hs]
  apply (div_le_iff₀ hs).mpr
  have h := abs_norm_sub_norm_le u v
  have he' : ‖u-v‖ = |a-b| * Real.sqrt n := by
    rw [EuclideanSpace.norm_eq]
    have hpt (i : Fin n) : (u-v) i = b-a := by
      change (x i-a) - (x i-b) = _
      ring
    simp only [hpt, Real.norm_eq_abs, sq_abs, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    rw [Real.sqrt_mul hn'.le, Real.sqrt_sq_eq_abs, abs_sub_comm b a, mul_comm]
  rw [he'] at h
  exact h


/-- RMS at an arbitrary endpoint, with empty sample assigned zero. -/
noncomputable def hnormRMS (sample : IIDSample P ν) (b : ℕ → Ω → ℝ)
    (n : ℕ) (ω : Ω) : ℝ :=
  Real.sqrt ((∑ i : Fin n, (sample.obs i ω - b n ω)^2)/(n : ℝ))

omit [IsProbabilityMeasure ν] in
/-- For a root-n limit of the known-endpoint RMS, substituting the sample
minimum does not change that limit. The known-endpoint law and moments are
not hypotheses of the deterministic Lipschitz estimate above. -/
theorem hnorm_rms_perturbation (sample : IIDSample P ν) (θ : ℝ)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ)*(sampleMin sample n ω-θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt n *
      (hnormRMS sample (sampleMin sample) n ω -
        hnormRMS sample (fun _ _ ↦ θ) n ω)) atTop (fun _ ↦ 0) := by
  have hL : BoundedInProbability P (fun (_ : ℕ) (_ : Ω) ↦ (1 : ℝ)) := by
    intro η hη
    refine ⟨1, one_pos.le, Eventually.of_forall fun n ↦ ?_⟩
    simpa using hη
  apply jump_product_negligible hb hL
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  intro ω
  rw [norm_mul, Real.norm_of_nonneg (Real.sqrt_nonneg _), mul_comm (Real.sqrt (n : ℝ)),
    mul_assoc, ← pow_two, Real.sq_sqrt (Nat.cast_nonneg _), norm_mul,
    Real.norm_of_nonneg (Nat.cast_nonneg _), norm_one, mul_one, Real.norm_eq_abs,
    Real.norm_eq_abs]
  rw [mul_comm _ (n : ℝ)]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  exact hnorm_rms_lipschitz hn (fun i ↦ sample.obs i ω) _ _


/-- Pareto II all-free likelihood is unbounded at every nonempty sample,
even with the threshold pinned to its observed minimum. -/
theorem pareto2_free_unbounded {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ∃ μ, (∀ i, μ ≤ x i) ∧ ∀ C : ℝ, ∃ σ α : ℝ, 0 < σ ∧ 0 < α ∧
      C < ∑ i, (Real.log α - Real.log σ -
        (α+1)*Real.log (1+(x i-μ)/σ)) := by
  classical
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  let y : Fin n → ℝ := fun i ↦ x i - x j
  have hy (i : Fin n) : 0 ≤ y i := sub_nonneg.mpr (hj i (Finset.mem_univ _))
  let α : ℝ := (2 * n)⁻¹
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have ha : 0 < α := by dsimp [α]; positivity
  let L (i : Fin n) : ℝ := Real.log α - (α+1)*Real.log (1+y i)
  refine ⟨x j, fun i ↦ hj i (Finset.mem_univ _), ?_⟩
  intro C
  let t := 2 * (max 0 (C - Real.log α - ∑ i ∈ Finset.univ.erase j, L i) + 1)
  have ht : 0 < t := by dsimp [t]; positivity
  have hex : 1 ≤ Real.exp t := by simpa using Real.exp_le_exp.mpr ht.le
  refine ⟨Real.exp (-t), α, Real.exp_pos _, ha, ?_⟩
  have hterm (i : Fin n) : -t*α + L i ≤ Real.log α - Real.log (Real.exp (-t)) -
      (α+1)*Real.log (1+y i / Real.exp (-t)) := by
    have hbound : 1 + y i / Real.exp (-t) ≤ Real.exp t * (1 + y i) := by
      rw [Real.exp_neg, div_inv_eq_mul]
      nlinarith only [hex]
    have hyi := hy i
    have hl := Real.log_le_log (by positivity) hbound
    rw [Real.log_mul (Real.exp_ne_zero _) (by positivity), Real.log_exp] at hl
    have hmul := mul_le_mul_of_nonneg_left hl (show 0 ≤ α+1 by positivity)
    rw [Real.log_exp]
    dsimp [L]
    nlinarith
  have hjterm : Real.log α - Real.log (Real.exp (-t)) -
      (α+1)*Real.log (1+y j / Real.exp (-t)) = Real.log α + t := by
    simp [y, sub_neg_eq_add]
  change C < ∑ i, (Real.log α - Real.log (Real.exp (-t)) -
      (α+1)*Real.log (1+y i/Real.exp (-t)))
  rw [← Finset.sum_erase_add _ _ (Finset.mem_univ j), hjterm]
  have hs := Finset.sum_le_sum (fun i (_ : i ∈ Finset.univ.erase j) ↦ hterm i)
  rw [Finset.sum_add_distrib, Finset.sum_const, nsmul_eq_mul] at hs
  have hcard : ((Finset.univ.erase j).card : ℝ) ≤ n := by
    have h := Finset.card_le_card (Finset.erase_subset j Finset.univ)
    simp only [Finset.card_univ, Fintype.card_fin] at h
    exact_mod_cast h
  have htt : (n : ℝ) * (t*α) = t/2 := by
    dsimp [α]
    field_simp
  have hm := mul_le_mul_of_nonneg_right hcard (show 0 ≤ t*α by positivity)
  have hC := le_max_right 0 (C - Real.log α - ∑ i ∈ Finset.univ.erase j, L i)
  have htC : C - Real.log α - ∑ i ∈ Finset.univ.erase j, L i < t / 2 := by
    dsimp [t]
    linarith
  nlinarith


/-- Joint Slutsky step: replacing only the nuisance coordinate by an
asymptotically equivalent one preserves the joint limit (not merely marginals). -/
theorem jump_joint_transfer {E : Type*} [NormedAddCommGroup E]
    [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]
    {Q : Measure (ℝ × E)} [IsProbabilityMeasure Q]
    {X : ℕ → Ω → ℝ} {A B : ℕ → Ω → E}
    (h : TendstoInDistribution (fun n ω ↦ (X n ω, B n ω)) atTop id (fun _ ↦ P) Q)
    (hX : ∀ n, AEMeasurable (X n) P) (hA : ∀ n, AEMeasurable (A n) P)
    (he : TendstoInMeasure P (fun n ω ↦ A n ω - B n ω) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n ω ↦ (X n ω, A n ω)) atTop id (fun _ ↦ P) Q := by
  apply limit_of_sub_tendstoInMeasure h (fun n ↦ (hX n).prodMk (hA n))
  rw [tendstoInMeasure_iff_norm] at he ⊢
  intro ε hε
  have hset (n : ℕ) : {ω | ε ≤ ‖(X n ω, A n ω) - (X n ω, B n ω) - 0‖} =
      {ω | ε ≤ ‖A n ω - B n ω - 0‖} := by
    ext ω
    simp [Prod.norm_def]
  simpa only [hset] using he ε hε

/-- The known-endpoint RMS CLT transfers to the free-endpoint scale.
The known-endpoint CLT is discharged below by the Gamma-integral moments.
The asymptotic independence theorem remains separate. -/
theorem hnorm_scale_transfer {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    (hknown : TendstoInDistribution
      (rootNError (hnormRMS sample (fun _ _ ↦ μ)) σ)
      atTop id (fun _ ↦ P) (gaussianReal 0 (σ^2/2).toNNReal)) :
    TendstoInDistribution (rootNError (hnormRMS sample (sampleMin sample)) σ)
      atTop id (fun _ ↦ P) (gaussianReal 0 (σ^2/2).toNNReal) := by
  let : IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  let := isProbabilityMeasure_expMeasure (show 0 < Real.sqrt (2/Real.pi)/σ by positivity)
  apply limit_of_sub_tendstoInMeasure hknown
  · intro n
    have h : AEMeasurable (hnormRMS sample (sampleMin sample) n) P := by
      unfold hnormRMS
      apply Real.continuous_sqrt.measurable.comp_aemeasurable
      exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
        (((sample.law (i : Fin n)).aemeasurable.sub (aemeasurable_sampleMin sample n)).pow_const 2)).div_const _
    change AEMeasurable (fun ω ↦ Real.sqrt (n : ℝ) * (hnormRMS sample (sampleMin sample) n ω - σ)) P
    exact (h.sub_const σ).const_mul _
  · have h := hnorm_rms_perturbation sample μ
      (boundedInProbability_of_limit (hnorm_endpoint_limit hσ sample))
    apply h.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all P fun _ ↦ rfl)
    simp [rootNError, smul_eq_mul]
    ring

/-- Raw even residual moments from the Gamma integral. -/
theorem hnorm_even_moment {μ σ : ℝ} (hσ : 0 < σ) (k : ℕ) :
    (∫ x, (x-μ)^(2*k) ∂jumpLaw μ (hnormDensity μ σ)) =
      (Real.sqrt (2/Real.pi)/σ) * ((1/(2*σ^2)) ^ (-(((2*k : ℕ) : ℝ)+1)/2) * (1/2) * Real.Gamma ((((2*k : ℕ) : ℝ)+1)/2)) := by
  have hp (x : ℝ) : 0 ≤ hnormDensity μ σ x := by unfold hnormDensity; positivity
  have hm : Measurable (hnormDensity μ σ) := by unfold hnormDensity; fun_prop
  rw [jumpLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun x ↦ ENNReal.ofReal_lt_top) _]
  simp_rw [ENNReal.toReal_ofReal (hp _), smul_eq_mul, hnormDensity]
  let c := Real.sqrt (2/Real.pi)/σ
  let b := 1/(2*σ^2)
  have hb : 0 < b := by dsimp [b]; positivity
  have he : (volume.restrict (Ioi μ)).map (fun x : ℝ ↦ x-μ) =
      volume.restrict (Ioi 0) := by
    ext u hu
    rw [Measure.map_apply (by fun_prop) hu, Measure.restrict_apply (hu.preimage (by fun_prop)),
      Measure.restrict_apply hu]
    calc
      _ = volume ((fun x : ℝ ↦ x + -μ) ⁻¹' (u ∩ Ioi 0)) := by
        congr 1
        ext x
        change ((x-μ ∈ u) ∧ μ < x) ↔ ((x + -μ ∈ u) ∧ 0 < x + -μ)
        rw [sub_eq_add_neg]
        constructor <;> intro h <;> exact ⟨h.1, by linarith [h.2]⟩
      _ = _ := by
        rw [← Measure.map_apply (by fun_prop) (hu.inter measurableSet_Ioi),
          (measurePreserving_add_right volume (-μ)).map_eq]
  let g (z : ℝ) := c * (z ^ (((2*k : ℕ) : ℝ)) * Real.exp (-b*z^(2 : ℝ)))
  have hmap : (∫ z, g z ∂volume.restrict (Ioi 0)) =
      ∫ x, g (x-μ) ∂volume.restrict (Ioi μ) := by
    rw [← he, integral_map (by fun_prop) (by dsimp [g]; fun_prop)]
  calc
    _ = ∫ x, g (x-μ) ∂volume.restrict (Ioi μ) := by
      apply setIntegral_congr_fun measurableSet_Ioi
      intro x hx
      dsimp [g, c, b]
      rw [Real.rpow_natCast, Real.rpow_two]
      ring_nf
    _ = _ := by
      rw [← hmap]
      dsimp [g]
      rw [integral_const_mul, integral_rpow_mul_exp_neg_mul_rpow (by norm_num) (by linarith [Nat.cast_nonneg (α := ℝ) (2*k)]) hb]


/-- Half-normal squared residual has mean sigma squared and variance
twice sigma to the fourth, with a finite second moment. -/
theorem hnorm_squared_moments {μ σ : ℝ} (hσ : 0 < σ)
    [IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ))] :
    MemLp (fun x : ℝ ↦ (x-μ)^2) 2 (jumpLaw μ (hnormDensity μ σ)) ∧
    (∫ x, (x-μ)^2 ∂jumpLaw μ (hnormDensity μ σ)) = σ^2 ∧
    Var[fun x : ℝ ↦ (x-μ)^2; jumpLaw μ (hnormDensity μ σ)] = 2*σ^4 := by
  let b := 1/(2*σ^2)
  let c := Real.sqrt (2/Real.pi)/σ
  have hb : 0 < b := by dsimp [b]; positivity
  have h0 := hnorm_even_moment (μ := μ) hσ 0
  have h1 := hnorm_even_moment (μ := μ) hσ 1
  have h2 := hnorm_even_moment (μ := μ) hσ 2
  norm_num only [Nat.reduceMul, Nat.cast_zero, Nat.cast_ofNat, pow_zero, integral_const,
    probReal_univ, smul_eq_mul, one_mul, mul_one] at h0 h1 h2
  change 1 = c * (b ^ (-(1/2) : ℝ) * (1/2) * Real.Gamma (1/2)) at h0
  rw [show (-(1/2) : ℝ) = -1/2 by ring] at h0
  change (∫ x, (x-μ)^2 ∂jumpLaw μ (hnormDensity μ σ)) =
      c * (b ^ (-(3/2) : ℝ) * (1/2) * Real.Gamma (3/2)) at h1
  change (∫ x, (x-μ)^4 ∂jumpLaw μ (hnormDensity μ σ)) =
      c * (b ^ (-(5/2) : ℝ) * (1/2) * Real.Gamma (5/2)) at h2
  have h1' : (∫ x, (x-μ)^2 ∂jumpLaw μ (hnormDensity μ σ)) = σ^2 := by
    rw [h1, show (-(3/2) : ℝ) = -1/2 + -1 by norm_num,
      Real.rpow_add hb, Real.rpow_neg_one,
      show (3/2 : ℝ) = 1/2 + 1 by norm_num, Real.Gamma_add_one (by norm_num)]
    have he : b⁻¹ = 2*σ^2 := by dsimp [b]; field_simp
    rw [he]
    linear_combination -σ^2 * h0
  have h2' : (∫ x, (x-μ)^4 ∂jumpLaw μ (hnormDensity μ σ)) = 3*σ^4 := by
    rw [h2, show (-(5/2) : ℝ) = -1/2 + -2 by norm_num,
      Real.rpow_add hb, show (-2 : ℝ) = -(2:ℝ) by norm_num,
      Real.rpow_neg hb.le, Real.rpow_two,
      show (5/2 : ℝ) = (1/2+1)+1 by norm_num,
      Real.Gamma_add_one (by norm_num), Real.Gamma_add_one (by norm_num)]
    have he : (b^2)⁻¹ = 4*σ^4 := by dsimp [b]; field_simp; ring
    rw [he]
    linear_combination -3*σ^4*h0
  have hLp : MemLp (fun x : ℝ ↦ (x-μ)^2) 2 (jumpLaw μ (hnormDensity μ σ)) := by
    apply (memLp_two_iff_integrable_sq (by fun_prop)).2
    have h : Integrable (fun x : ℝ ↦ (x-μ)^4) (jumpLaw μ (hnormDensity μ σ)) :=
      Integrable.of_integral_ne_zero (by rw [h2']; positivity)
    simpa only [← pow_mul] using h
  refine ⟨hLp, h1', ?_⟩
  rw [variance_eq_sub hLp]
  simp only [Pi.pow_apply, ← pow_mul] 
  rw [h2', h1']
  ring


/-- Known-endpoint half-normal second-moment estimator has its scalar CLT. -/
theorem hnorm_second_moment_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    TendstoInDistribution (rootNError (empiricalMean sample (fun x ↦ (x-μ)^2)) (σ^2))
      atTop id (fun _ ↦ P) (gaussianReal 0 (2*σ^4).toNNReal) := by
  let : IsProbabilityMeasure (jumpLaw μ (hnormDensity μ σ)) :=
    (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨hLp, hm, hv⟩ := hnorm_squared_moments (μ := μ) hσ
  let f : ℝ → ℝ := fun x ↦ (x-μ)^2
  have hf : Measurable f := by dsimp [f]; fun_prop
  let X : ℕ → Ω → ℝ := fun i ω ↦ f (sample.obs i ω)
  have hm' : (∫ ω, X 0 ω ∂P) = σ^2 :=
    ((sample.law 0).integral_comp hLp.aestronglyMeasurable).trans hm
  have hv' : Var[X 0; P] = 2*σ^4 := by
    change Var[f ∘ sample.obs 0; P] = 2*σ^4
    rw [← variance_map (hf.aemeasurable) (sample.law 0).aemeasurable, (sample.law 0).map_eq]
    exact hv
  have hg : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 (2*σ^4).toNNReal) := ⟨measurable_id.aemeasurable, by simp [hv']⟩
  have hLp' : MemLp (X 0) 2 P := (sample.law 0).memLp_comp hLp
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp'
    (sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf))
    (fun i ↦ (sample.identDistrib i 0).comp hf)
  change TendstoInDistribution
    (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ * (∑ k ∈ Finset.range n, X k ω -
      (n : ℝ) * (∫ ω, X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hm'] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : n = 0
  · simp [hn, rootNError]
  · have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
    have hs := Real.sqrt_pos.mpr hn'
    have hsq := Real.sq_sqrt hn'.le
    simp only [rootNError, empiricalMean, smul_eq_mul, f, X]
    field_simp
    rw [hsq]

/-- Known-endpoint scale is the square-root of the empirical second moment.
Delta method gives inverse scale information sigma squared over two. -/
theorem hnorm_known_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    TendstoInDistribution (rootNError (hnormRMS sample (fun _ _ ↦ μ)) σ)
      atTop id (fun _ ↦ P) (gaussianReal 0 (σ^2/2).toNNReal) := by
  let A := empiricalMean sample (fun x ↦ (x-μ)^2)
  have h := hnorm_second_moment_limit hσ sample
  have hA (n : ℕ) : AEMeasurable (A n) P := by
    unfold A empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((sample.law i).aemeasurable.sub_const μ).pow_const 2).const_smul ((n : ℝ)⁻¹)
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hA n).mk _, fun n ↦ (hA n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate (σ^2)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (2*σ^4).toNNReal) := by
    refine h.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hA n).ae_eq_mk] with ω hw
    change Real.sqrt (n : ℝ) * (A n ω - σ^2) =
      Real.sqrt (n : ℝ) * ((hA n).mk _ ω - σ^2)
    rw [hw]
  have hderiv := Real.hasDerivAt_sqrt (show σ^2 ≠ 0 by positivity)
  rw [Real.sqrt_sq hσ.le] at hderiv
  have hd := Reparam.delta_method hderiv.hasFDerivAt Real.continuous_sqrt.measurable hm
  let Q := gaussianReal 0 (σ^2/2).toNNReal
  let R := gaussianReal 0 (2*σ^4).toNNReal
  have hmap : R.map ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (1 / (2*σ))) ∘ id) = Q := by
    change R.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (1 / (2*σ))) x) = Q
    have he : (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (1 / (2*σ))) x) =
        fun x : ℝ ↦ (1/(2*σ))*x := by ext x; simp [ContinuousLinearMap.smulRight_apply, mul_comm]
    rw [he]
    dsimp [R, Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg (show 0 ≤ 2*σ^4 by positivity),
      Real.toNNReal_of_nonneg (show 0 ≤ σ^2/2 by positivity)]
    field_simp
  have hs : TendstoInDistribution (rootNError (fun n ↦ Real.sqrt ∘ m.estimate n) σ)
      atTop id (fun _ ↦ P) Q := by
    refine ⟨?_, measurable_id.aemeasurable, ?_⟩
    · intro n
      change AEMeasurable (fun ω ↦ Real.sqrt (n : ℝ) * (Real.sqrt (m.estimate n ω)-σ)) P
      exact ((Real.continuous_sqrt.measurable.comp (m.measurable_estimate n)).aemeasurable.sub_const σ).const_mul _
    · have ht := hd.tendsto
      rw [Real.sqrt_sq hσ.le] at ht
      convert ht using 2
      congr 1
      apply Subtype.ext
      change Q.map id = R.map ((ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (1/(2*σ))) ∘ id)
      rw [Measure.map_id, hmap]
  refine hs.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [(hA n).ae_eq_mk] with ω hw
  change Real.sqrt (n : ℝ)*(Real.sqrt ((hA n).mk _ ω)-σ) =
    Real.sqrt (n : ℝ)*(hnormRMS sample (fun _ _ ↦ μ) n ω-σ)
  rw [← hw]
  congr 2
  unfold A empiricalMean hnormRMS
  rw [← Fin.sum_univ_eq_sum_range]
  congr 1
  ring

/-- Unconditional nuisance marginal for the free-endpoint half-normal MLE. -/
theorem hnorm_free_scale_limit {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    TendstoInDistribution (rootNError (hnormRMS sample (sampleMin sample)) σ)
      atTop id (fun _ ↦ P) (gaussianReal 0 (σ^2/2).toNNReal) :=
  hnorm_scale_transfer hσ sample (hnorm_known_scale_limit hσ sample)


omit [IsProbabilityMeasure P] in
/-- Root-n tightness implies consistency, even when estimators are only
a.e. measurable (no selection of a measurable representative is needed). -/
theorem jump_consistent_of_rootN_tight {a : ℕ → Ω → ℝ} {θ : ℝ}
    (h : BoundedInProbability P (rootNError a θ)) :
    Consistent P a θ := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := h η hη
  have ht : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ)) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hR, ht.eventually (eventually_gt_atTop (R/ε))] with n hn hs
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change ε ≤ ‖a n ω-θ‖ at hw
  change R < ‖rootNError a θ n ω‖
  rw [rootNError, norm_smul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hs).trans_le
    (mul_le_mul_of_nonneg_left hw (Real.sqrt_nonneg _))

/-- Global consistency of both closed-form half-normal scale fits, obtained
from their unconditional marginal limits. -/
theorem hnorm_scale_consistency {μ σ : ℝ} (hσ : 0 < σ)
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ))) :
    Consistent P (hnormRMS sample (fun _ _ ↦ μ)) σ ∧
      Consistent P (hnormRMS sample (sampleMin sample)) σ :=
  ⟨jump_consistent_of_rootN_tight (boundedInProbability_of_limit (hnorm_known_scale_limit hσ sample)),
    jump_consistent_of_rootN_tight (boundedInProbability_of_limit (hnorm_free_scale_limit hσ sample))⟩



/-- Maximization over the nuisance at the observed minimum, with arbitrary
values on samples where a maximum does not exist. -/
def JumpMaximizes {E : Type*} [MeasurableSpace E] (sample : IIDSample P ν)
    (ell : ℝ → E → ℝ) (domain : Set E) (m : EstimatorSequence Ω E) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ domain ∧
    IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, ell (sample.obs i ω-sampleMin sample n ω) q)
      domain (m.estimate n ω))}) atTop (𝓝 0)






/-- The half-normal explicit estimator is almost surely the unique global
maximizer from sample size two, by the finite-sample library theorem. -/
theorem hnorm_fit_unique_ae {μ σ : ℝ}
    (sample : IIDSample P (jumpLaw μ (hnormDensity μ σ)))
    {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∀ p : ℝ × ℝ,
      (p ∈ UnivariateML.HalfNormal.domain (fun i : Fin n ↦ sample.obs i ω) ∧
        IsMaxOn (fun q ↦ UnivariateML.HalfNormal.logLik (fun i : Fin n ↦ sample.obs i ω) q.1 q.2)
          (UnivariateML.HalfNormal.domain (fun i : Fin n ↦ sample.obs i ω)) p) ↔
      p = (sampleMin sample n ω, hnormRMS sample (sampleMin sample) n ω) := by
  let : NullSingletonClass (jumpLaw μ (hnormDensity μ σ)) := by unfold jumpLaw; infer_instance
  filter_upwards [ae_nonconstant sample hn] with ω hw p
  have hp : 0 < n := by omega
  rw [UnivariateML.HalfNormal.jointMLE hp hw p]
  rw [← sampleMin_eq_fin sample hp ω]
  rfl


/-- Local Lipschitz envelope version. The event that a rate-n tight endpoint
is outside the fixed Lipschitz neighborhood has probability tending to zero. -/
theorem jump_score_perturbation_local {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (sample : IIDSample P ν) (g : ℝ → ℝ → E) (θ : ℝ)
    (b : ℕ → Ω → ℝ) (L : ℝ → ℝ)
    (hL : Measurable L) (hi : Integrable L ν) (hnonneg : ∀ x, 0 ≤ L x)
    {r : ℝ} (hr : 0 < r)
    (hLip : ∀ x t, |t-θ| ≤ r → ‖g t x - g θ x‖ ≤ |t - θ| * L x)
    (hb : BoundedInProbability P (fun (n : ℕ) ω ↦ (n : ℝ) * (b n ω - θ))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n,
        (g (b n ω) (sample.obs i ω) - g θ (sample.obs i ω))) atTop (fun _ ↦ 0) := by
  let g' (t x : ℝ) := if |t-θ| ≤ r then g t x else g θ x
  have hθ (x : ℝ) : g' θ x = g θ x := by simp [g']
  have hLip' : ∀ x t, ‖g' t x - g' θ x‖ ≤ |t-θ| * L x := by
    intro x t
    rw [hθ]
    by_cases h : |t-θ| ≤ r
    · simpa [g', h] using hLip x t h
    · simp [g', h, mul_nonneg (abs_nonneg _) (hnonneg _)]
  have h := jump_score_perturbation sample g' θ b L hL hi hnonneg hLip' hb
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, _, hR⟩ := hb (η/2) hhalf
  have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [hR, (h ε hε).eventually (Iio_mem_nhds hhalf),
    ht.eventually (eventually_gt_atTop (R/r)), eventually_gt_atTop (0 : ℕ)] with n hR hε' ht hn
  let A := {ω | R < ‖(n:ℝ)*(b n ω-θ)‖}
  let B := {ω | ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • ∑ i ∈ Finset.range n,
    (g' (b n ω) (sample.obs i ω) - g' θ (sample.obs i ω)) - 0‖}
  have hsub : {ω | ε ≤ ‖(Real.sqrt (n:ℝ))⁻¹ • ∑ i ∈ Finset.range n,
    (g (b n ω) (sample.obs i ω) - g θ (sample.obs i ω)) - 0‖} ⊆ A ∪ B := by
    intro ω hw
    by_cases hloc : |b n ω-θ| ≤ r
    · right
      simpa only [B, mem_ofPred_eq, hθ, g', ite_eq_left hloc] using hw
    · left
      change R < ‖(n:ℝ)*(b n ω-θ)‖
      rw [norm_mul, Real.norm_of_nonneg (Nat.cast_nonneg _), Real.norm_eq_abs]
      have ht' := (div_lt_iff₀ hr).mp ht
      exact ht'.trans_le (mul_le_mul_of_nonneg_left (le_of_not_ge hloc) (Nat.cast_nonneg _))
  calc
    _ ≤ P (A ∪ B) := measure_mono hsub
    _ ≤ P A + P B := measure_union_le _ _
    _ < η/2+η/2 := ENNReal.add_lt_add hR hε'
    _ = η := ENNReal.add_halves η

end Asymptotics.Threshold

end
