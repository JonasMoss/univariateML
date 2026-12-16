module

public import Asymptotics.Families.FrechetGeometry
public import Asymptotics.Families.FrechetScore
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-!
# Clearance for arbitrary positive Fréchet shape

The standardized log excess has the standard Gumbel law for every
positive shape. Its lower tail gives a clearance threshold with
per-observation failure probability exactly $(n+1)^{-2}$.

## Deviations

The window is pointwise at a fixed positive shape and scale. The
bounds do not require a restriction on the shape of fitted competitors.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.Frechet

/-- Lower tail of the standard Gumbel observation. -/
theorem standardLaw_Iio (a : ℝ) :
    standardLaw.real (Iio a) = exp (-exp (-a)) := by
  let F (z : ℝ) := exp (-exp (-z))
  let d := LocScale.baseDensity Gumbel.loss
  have hd : Integrable d := by simpa [d] using Gumbel.integrable_weight 0 (r := 0) le_rfl
  have hF (z : ℝ) : HasDerivAt F (d z) z := by
    convert (hasDerivAt_id z).neg.exp.neg.exp using 1
    · rfl
    unfold d LocScale.baseDensity Gumbel.loss
    rw [show -(z + exp (-z)) = -z + -exp (-z) by ring, exp_add]
    change exp (-z) * exp (-exp (-z)) = exp (-exp (-z)) * (-(exp (-z) * -1))
    ring
  have hleft : Tendsto F atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
      (tendsto_exp_atTop.comp tendsto_neg_atBot_atTop))
  have hi : (∫ z in Iic a, d z) = F a - 0 :=
    integral_Iic_of_hasDerivAt_of_tendsto' (fun z _ ↦ hF z) hd.integrableOn hleft
  rw [measureReal_def, standardLaw, withDensity_apply _ measurableSet_Iio,
    ← ofReal_integral_eq_lintegral_ofReal hd.integrableOn (ae_of_all _ fun _ ↦ (exp_pos _).le),
    ← integral_Iic_eq_integral_Iio, hi, sub_zero, ENNReal.toReal_ofReal (exp_pos _).le]

/-- Arbitrary positive shape via standardization of the true log excess. -/
theorem lower_edge_probability_pos {p : Param} (hp : p ∈ positiveDomain)
    {t : ℝ} (ht : 0 < t) :
    (law p).real (Iio (p.2.1 + t)) = exp (-((t / p.2.2) ^ (-p.1))) := by
  let f := standardize p.1 p.2.1 p.2.2
  let a := p.1 * log (t / p.2.2)
  have hm : (law p).map f = standardLaw := standardize_map_reportedLaw hp.1 hp.2
  have he : Iio (p.2.1 + t) =ᵐ[law p] f ⁻¹' Iio a := by
    filter_upwards [ae_above_threshold p] with x hx
    change (x < p.2.1 + t) ↔ (p.1 * log ((x - p.2.1) / p.2.2) < p.1 * log (t / p.2.2))
    rw [mul_lt_mul_iff_right₀ hp.1,
      Real.log_lt_log_iff (div_pos (sub_pos.mpr hx) hp.2) (div_pos ht hp.2),
      div_lt_div_iff_of_pos_right hp.2]
    constructor <;> intro <;> linarith
  rw [measureReal_def, measure_congr he,
    ← Measure.map_apply (measurable_standardize _ _ _) measurableSet_Iio, hm,
    ← measureReal_def, standardLaw_Iio, Real.rpow_def_of_pos (div_pos ht hp.2)]
  unfold a
  ring_nf

/-- Clearance at a logarithmic cutoff, using an exact tail probability.
The parameter-dependent constant is chosen so that a sample union bound
is of order 1/n. -/
@[expose] noncomputable def clearance (p : Param) (n : ℕ) : ℝ :=
  p.2.2*(2*Real.log ((n:ℝ)+1))^(-p.1⁻¹)

theorem clearance_probability_pos {p : Param} (hp : p ∈ positiveDomain)
    {n : ℕ} (hn : 0 < n) :
    (law p).real (Iio (p.2.1 + clearance p n)) = ((n : ℝ) + 1)⁻¹ ^ 2 := by
  have hk : 0 < p.1 := hp.1
  have hs := hp.2
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hlog : 0 < 2 * Real.log ((n : ℝ) + 1) := mul_pos two_pos (Real.log_pos (by linarith))
  have hc : 0 < clearance p n := mul_pos hs (Real.rpow_pos_of_pos hlog _)
  rw [lower_edge_probability_pos hp hc]
  unfold clearance
  rw [mul_div_cancel_left₀ _ hs.ne', ← Real.rpow_mul hlog.le,
    show -p.1⁻¹ * -p.1 = 1 by field_simp, Real.rpow_one,
    show -(2 * Real.log ((n : ℝ) + 1)) = -(Real.log ((n : ℝ) + 1) + Real.log ((n : ℝ) + 1)) by ring,
    Real.exp_neg, Real.exp_add, Real.exp_log (by positivity)]
  rw [pow_two, mul_inv_rev]

theorem clearance_failure_le_pos {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ positiveDomain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) :
    P {w | ∃ i : Fin n, s.obs i w < p.2.1 + clearance p n} ≤
      ENNReal.ofReal ((n : ℝ) * ((n : ℝ) + 1)⁻¹ ^ 2) := by
  let : IsProbabilityMeasure (law p) := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let A := Iio (p.2.1 + clearance p n)
  have hA : MeasurableSet A := measurableSet_Iio
  have he (i : Fin n) : P (s.obs i ⁻¹' A) = ENNReal.ofReal (((n : ℝ) + 1)⁻¹ ^ 2) := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable hA, (s.law i).map_eq,
      ← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def,
      clearance_probability_pos hp hn]
  rw [show {w | ∃ i : Fin n, s.obs i w < p.2.1 + clearance p n} =
    ⋃ i : Fin n, s.obs i ⁻¹' A by ext w; simp [A]]
  have h := measure_iUnion_le (μ := P) (fun i : Fin n ↦ s.obs i ⁻¹' A)
  simp_rw [he] at h
  rw [tsum_fintype, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h
  exact h.trans_eq (by rw [ENNReal.ofReal_mul (Nat.cast_nonneg n), ENNReal.ofReal_natCast])

theorem clearance_failure_tendsto_pos {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ positiveDomain)
    (s : IIDSample P (law p)) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ i : Fin n, s.obs i w < p.2.1 + clearance p n}) atTop (𝓝 0) := by
  have hlim : Tendsto (fun n : ℕ ↦ ((n : ℝ) + 1)⁻¹) atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ (1 : ℝ) tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hlim' : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (((n : ℝ) + 1)⁻¹)) atTop (𝓝 0) := by
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp hlim
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim'
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply (clearance_failure_le_pos hp s hn).trans
  apply ENNReal.ofReal_le_ofReal
  have hpos : 0 < (n : ℝ) + 1 := by positivity
  field_simp [hpos.ne']
  linarith

theorem clearance_tendsto_zero {p : Param} (hp : p ∈ fitDomain) :
    Tendsto (clearance p) atTop (𝓝 0) := by
  have hk : 0 < p.1 := zero_lt_one.trans_le hp.1
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have hl := (Real.tendsto_log_atTop.comp hn).const_mul_atTop two_pos
  have he := (tendsto_rpow_neg_atTop (inv_pos.mpr hk)).comp hl
  change Tendsto (fun n : ℕ ↦ p.2.2*(2*Real.log ((n:ℝ)+1))^(-p.1⁻¹)) atTop (𝓝 0)
  simpa [Function.comp_def] using he.const_mul p.2.2

/-- A deterministic window small relative to the edge cutoff, but large
on the root-n scale. -/
@[expose] noncomputable def window (n : ℕ) : ℝ := ((n:ℝ)+1)^(-(1/4:ℝ))

theorem window_tendsto_zero : Tendsto window atTop (𝓝 0) := by
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  exact (tendsto_rpow_neg_atTop (by norm_num : 0 < (1/4:ℝ))).comp hn

theorem window_div_clearance_pos {p : Param} (hp : p ∈ positiveDomain) :
    Tendsto (fun n ↦ window n / clearance p n) atTop (𝓝 0) := by
  have hn : Tendsto (fun n : ℕ ↦ (n : ℝ) + 1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1 : ℝ) tendsto_natCast_atTop_atTop
  have h := (isLittleO_log_rpow_rpow_atTop (p.1⁻¹)
    (by norm_num : 0 < (1 / 4 : ℝ))).tendsto_div_nhds_zero.comp hn
  have H := h.const_mul (2 ^ (p.1⁻¹) / p.2.2)
  simp only [mul_zero] at H
  refine H.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : 0 < (n : ℝ) + 1 := by positivity
  have hl : 0 < Real.log ((n : ℝ) + 1) :=
    Real.log_pos (by exact_mod_cast Nat.lt_add_of_pos_left hn)
  have ht : 0 < 2 * Real.log ((n : ℝ) + 1) := by positivity
  simp only [Function.comp_apply, window, clearance, Real.rpow_neg hn'.le, Real.rpow_neg ht.le,
    Real.mul_rpow (by norm_num : 0 ≤ (2 : ℝ)) hl.le]
  field_simp [hp.2.ne', (Real.rpow_pos_of_pos hn' _).ne',
    (Real.rpow_pos_of_pos hl _).ne', (Real.rpow_pos_of_pos (by norm_num : 0 < (2 : ℝ)) _).ne']

theorem lower_edge_probability {p : Param} (hp : p ∈ fitDomain)
    {t : ℝ} (ht : 0 < t) :
    (law p).real (Iio (p.2.1+t)) = Real.exp (-((t/p.2.2)^(-p.1))) :=
  lower_edge_probability_pos (fitDomain_positive hp) ht

theorem clearance_probability {p : Param} (hp : p ∈ fitDomain)
    {n : ℕ} (hn : 0 < n) :
    (law p).real (Iio (p.2.1+clearance p n)) = ((n:ℝ)+1)⁻¹ ^ 2 :=
  clearance_probability_pos (fitDomain_positive hp) hn

theorem clearance_failure_le {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) {n : ℕ} (hn : 0 < n) :
    P {w | ∃ i : Fin n, s.obs i w < p.2.1+clearance p n} ≤
      ENNReal.ofReal ((n:ℝ)*((n:ℝ)+1)⁻¹^2) :=
  clearance_failure_le_pos (fitDomain_positive hp) s hn

theorem clearance_failure_tendsto {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ i : Fin n, s.obs i w < p.2.1+clearance p n}) atTop (𝓝 0) :=
  clearance_failure_tendsto_pos (fitDomain_positive hp) s

theorem window_div_clearance {p : Param} (hp : p ∈ fitDomain) :
    Tendsto (fun n ↦ window n / clearance p n) atTop (𝓝 0) :=
  window_div_clearance_pos (fitDomain_positive hp)

theorem rootN_window_tendsto : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*window n) atTop atTop := by
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have H := ((tendsto_rpow_atTop (by norm_num : 0 < (1/4:ℝ))).comp hn).const_mul_atTop
    (by norm_num : 0 < (1/2:ℝ))
  refine tendsto_atTop_mono' _ ?_ H
  filter_upwards [eventually_ge_atTop (1:ℕ)] with n hn
  change (1/2:ℝ)*((n:ℝ)+1)^(1/4:ℝ) ≤ Real.sqrt (n:ℝ)*window n
  have hn' : 0 < (n:ℝ)+1 := by positivity
  have hn'' : (1:ℝ) ≤ n := by exact_mod_cast hn
  rw [window,Real.rpow_neg hn'.le,← div_eq_mul_inv]
  apply (le_div_iff₀ (Real.rpow_pos_of_pos hn' _)).mpr
  rw [mul_assoc,← Real.rpow_add hn',show (1/4:ℝ)+1/4=1/2 by norm_num,← Real.sqrt_eq_rpow]
  apply (sq_le_sq₀ (by positivity) (Real.sqrt_nonneg _)).mp
  rw [mul_pow,Real.sq_sqrt hn'.le,Real.sq_sqrt (Nat.cast_nonneg _)]
  nlinarith

end Asymptotics.Frechet

end
