module

public import Asymptotics.Edge.Poisson
public import Asymptotics.Uniform.CLT
public import Asymptotics.Basic.Empirical
public import Mathlib.Probability.CentralLimitTheorem
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction

set_option linter.style.header false

/-! # Rates, cutoffs and moments for power-edge Gaussian regimes

Family-free ingredients of the regular (α > 2) and critical (α = 2) edge
regimes: the √n and √(n log n) rates, Smith's logarithmic cutoff, inverse
moments of the canonical power distance law, and a bounded row-iid scalar
CLT. Names stay in `Asymptotics.Endpoint`, as in `Endpoint.PowerBetaGaussian`.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint

/-- Exact truncated inverse moments in the regular regime. -/
theorem gaussian_tail_inverse_moment {α M : ℝ} (hα : 1 < α) (hM : 0 < M)
    (hM1 : M ≤ 1) (k : ℕ) (hk : (k : ℝ) < α) :
    (∫ y in Ioi M, (y⁻¹)^k ∂scaledDistanceLaw α 1) =
      α * ((1 - M^(α-(k:ℝ)))/(α-(k:ℝ))) := by
  rw [scaledDistance_tail_moment hα hM hM1 k,
    integral_rpow (Or.inl (by linarith)),
    show α-1-(k:ℝ)+1 = α-(k:ℝ) by ring, Real.one_rpow, div_one, Real.one_rpow]

/-- Untruncated inverse moments, whenever the power is integrable. -/
theorem gaussian_inverse_moment {α : ℝ} (hα : 1 < α) (k : ℕ)
    (hk : (k : ℝ) < α) :
    (∫ y, (y⁻¹)^k ∂scaledDistanceLaw α 1) = α / (α-(k:ℝ)) := by
  rw [scaledDistanceLaw_density hα (by norm_num : (0:ℝ)<1),
    integral_withDensity_eq_integral_toReal_smul (by fun_prop)
      (ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top) _]
  have he : (∫ y in Ioc (0:ℝ) 1,
      (ENNReal.ofReal (α * y^(α-1)/1^α)).toReal • (y⁻¹)^k) =
      ∫ y in Ioc (0:ℝ) 1, α * y^(α-1-(k:ℝ)) := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
    have hy0 : 0 < y := hy.1
    rw [Real.one_rpow, div_one, ENNReal.toReal_ofReal
      (mul_nonneg (by linarith) (Real.rpow_nonneg hy0.le _)), smul_eq_mul]
    have hp : (y⁻¹)^k = y ^ (-(k:ℝ)) := by
      rw [Real.rpow_neg hy0.le, Real.rpow_natCast, inv_pow]
    rw [hp, mul_assoc, ← Real.rpow_add hy0]
    ring_nf
  rw [he, ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1),
    intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith)),
    show α-1-(k:ℝ)+1 = α-(k:ℝ) by ring,
    Real.one_rpow, Real.zero_rpow (by linarith : α-(k:ℝ) ≠ 0), sub_zero]
  ring

/-- The inverse powers used in the preceding moment computations
are genuinely integrable, not merely totalized Bochner integrals. -/
theorem gaussian_inverse_integrable {α : ℝ} (hα : 1 < α) (k : ℕ)
    (hk : (k : ℝ) < α) :
    Integrable (fun y ↦ (y⁻¹)^k) (scaledDistanceLaw α 1) := by
  rw [scaledDistanceLaw_density hα (by norm_num : (0:ℝ)<1),
    integrable_withDensity_iff_integrable_smul' (by fun_prop)
      (ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top)]
  apply (show Integrable (fun y : ℝ ↦ α * y^(α-1-(k:ℝ)))
      (volume.restrict (Ioc 0 1)) from
    ((intervalIntegral.intervalIntegrable_rpow' (show -1 < α-1-(k:ℝ) by linarith)
      (a := 0) (b := 1)).1.const_mul α)).congr
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
  have hy0 : 0 < y := hy.1
  rw [Real.one_rpow, div_one, ENNReal.toReal_ofReal
    (mul_nonneg (by linarith) (Real.rpow_nonneg hy0.le _)), smul_eq_mul]
  have hp : (y⁻¹)^k = y ^ (-(k:ℝ)) := by
    rw [Real.rpow_neg hy0.le, Real.rpow_natCast, inv_pow]
  rw [hp, mul_assoc, ← Real.rpow_add hy0]
  ring_nf

@[expose] noncomputable def regularRate (n : ℕ) : ℝ := Real.sqrt n
@[expose] noncomputable def criticalRate (n : ℕ) : ℝ := Real.sqrt ((n : ℝ) * Real.log n)

theorem regularRate_atTop : Tendsto regularRate atTop atTop :=
  Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop

theorem criticalRate_atTop : Tendsto criticalRate atTop atTop :=
  Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop.atTop_mul_atTop₀
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop))

/-- A slightly smaller-than-root-n cutoff, with vanishing excluded mass
and vanishing normalized maximum summand. This is Smith's logarithmic cutoff. -/
@[expose] noncomputable def criticalCutoff (n : ℕ) : ℝ :=
  if 2 ≤ n then (Real.sqrt ((n:ℝ)*Real.sqrt (Real.log n)))⁻¹ else 1

theorem criticalCutoff_pos (n : ℕ) : 0 < criticalCutoff n := by
  unfold criticalCutoff
  split_ifs with hn
  · have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
    exact inv_pos.mpr (Real.sqrt_pos.mpr (mul_pos (by linarith)
      (Real.sqrt_pos.mpr (Real.log_pos hn'))))
  · norm_num

theorem criticalCutoff_rare :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*criticalCutoff n ^ 2) atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp
    (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hp : 0 < Real.sqrt (Real.log n) := Real.sqrt_pos.mpr (Real.log_pos hn')
  have hn0 : 0 < (n:ℝ) := by linarith
  simp only [criticalCutoff, ite_eq_left hn, Pi.inv_apply, Function.comp_apply, inv_pow,
    Real.sq_sqrt (mul_nonneg hn0.le hp.le)]
  field_simp [hn0.ne',hp.ne']

theorem criticalCutoff_tendsto_zero : Tendsto criticalCutoff atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop.atTop_mul_atTop₀
      (Real.tendsto_sqrt_atTop.comp
        (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)))).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  simp [criticalCutoff, hn]

theorem criticalCutoff_lt_one : ∀ᶠ n in atTop, criticalCutoff n < 1 :=
  criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds (by norm_num))

/-- Exact cutoff mass and size are compatible with a row CLT: the largest
retained inverse distance divided by the critical rate vanishes. -/
theorem criticalCutoff_normalized_bound :
    Tendsto (fun n ↦ (criticalCutoff n)⁻¹/criticalRate n) atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp (Real.tendsto_sqrt_atTop.comp
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop))).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl
  simp only [criticalCutoff, ite_eq_left hn, inv_inv, criticalRate,
    Pi.inv_apply, Function.comp_apply]
  rw [Real.sqrt_mul hn0.le, Real.sqrt_mul hn0.le]
  have hss := Real.sqrt_pos.mpr hs
  have hsq := Real.sq_sqrt hs.le
  field_simp [hs.ne',hss.ne',(Real.sqrt_pos.mpr hn0).ne']
  nlinarith

theorem criticalCutoff_log_ratio :
    Tendsto (fun (n : ℕ) ↦ -2*Real.log (criticalCutoff n)/Real.log n)
      atTop (𝓝 1) := by
  have hl := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have h := (Real.isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp hl).const_mul (1/2:ℝ)
  have h' := h.const_add 1
  simp only [mul_zero, add_zero] at h'
  refine h'.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl0 := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl0
  simp only [criticalCutoff, ite_eq_left hn, Function.comp_apply, id_eq, Real.log_inv,
    Real.log_sqrt (mul_nonneg hn0.le hs.le)]
  rw [Real.log_mul hn0.ne' hs.ne', Real.log_sqrt hl0.le]
  field_simp [hl0.ne']

/-- Scalar row-iid CLT, derived from the row characteristic function theorem
with Lindeberg checked by a uniform bound on normalized single terms. -/
theorem bounded_row_scalar_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (Y : ℕ → ℕ → Ω → ℝ)
    (hind : ∀ n, iIndepFun (Y n) P)
    (hid : ∀ n i, IdentDistrib (Y n i) (Y n 0) P P)
    (h2 : ∀ n, MemLp (Y n 0) 2 P)
    (h0 : ∀ n, (∫ ω, Y n 0 ω ∂P) = 0)
    (hv : Tendsto (fun n ↦ ∫ ω, (Y n 0 ω)^2 ∂P) atTop (𝓝 1))
    (K : ℕ → ℝ) (hK : Tendsto K atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ ω, |Uniform.scale n * Y n 0 ω| ≤ K n) :
    TendstoInDistribution (fun n ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have hm (n : ℕ) : AEMeasurable
      (fun ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hid n i).aemeasurable_fst).const_mul _
  refine ⟨hm, aemeasurable_id, ?_⟩
  apply ProbabilityMeasure.tendsto_iff_tendsto_charFun.mpr
  intro t
  let Z := fun n ω ↦ t*Y n 0 ω
  have hz : ∀ n, MemLp (Z n) 2 P := fun n ↦ (h2 n).const_mul t
  have hm0 (n : ℕ) : (∫ ω, Z n ω ∂P) = 0 := by
    unfold Z
    rw [integral_const_mul, h0 n, mul_zero]
  have hv' : Tendsto (fun n ↦ ∫ ω, (Z n ω)^2 ∂P) atTop (𝓝 (t^2)) := by
    simp only [Z, mul_pow, integral_const_mul]
    simpa only [mul_one] using hv.const_mul (t^2)
  have hL : Uniform.Lindeberg (fun _ ↦ P) Z := by
    intro δ hδ
    refine tendsto_const_nhds.congr' ?_
    have hh := (hK.const_mul |t|).eventually (Iio_mem_nhds (by simpa using hδ))
    filter_upwards [hb,hh,eventually_gt_atTop (0:ℕ)] with n hn hs hn0
    have hr : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have he : {ω | δ*Real.sqrt (n:ℝ) < |Z n ω|} = ∅ := by
      ext ω
      simp only [mem_ofPred_eq, mem_empty_iff_false, iff_false]
      intro h
      have h' := hn ω
      rw [Uniform.scale, abs_mul, abs_of_pos (inv_pos.mpr hr)] at h'
      have hh' : |Y n 0 ω| ≤ K n * Real.sqrt (n:ℝ) := by
        rw [← div_eq_inv_mul] at h'
        exact (div_le_iff₀ hr).mp h'
      have hm := mul_le_mul_of_nonneg_left hh' (abs_nonneg t)
      have hs' := mul_lt_mul_of_pos_right hs hr
      unfold Z at h
      rw [abs_mul] at h
      nlinarith
    simp [he]
  have h := Uniform.tendsto_charFun_row_pow (fun _ ↦ P) hz hm0 hv' hL
  simp only [ProbabilityMeasure.coe_mk, Measure.map_id, charFun_gaussianReal,
    Complex.ofReal_zero, mul_zero, zero_mul, zero_sub, NNReal.coe_one, Complex.ofReal_one, one_mul, ← neg_div]
  push_cast at h
  refine h.congr fun n ↦ ?_
  rw [show (fun ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω) =
      (fun ω ↦ (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y n i ω) from rfl,
    charFun_inv_sqrt_mul_sum (hind n) (hid n)]
  rw [charFun_map_mul_comp (hid n 0).aemeasurable_fst]
  simp [Uniform.scale, mul_comm]

theorem critical_centering_error :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*2*criticalCutoff n/criticalRate n)
       atTop (𝓝 0) := by
  have h := (Real.continuous_sqrt.continuousAt.tendsto.comp criticalCutoff_rare).mul
    ((Real.tendsto_sqrt_atTop.comp
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop)
  have h' := h.const_mul 2
  simp only [Real.sqrt_zero, mul_zero] at h'
  refine h'.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have ht := criticalCutoff_pos n
  simp only [Function.comp_apply, Pi.inv_apply, criticalRate]
  rw [Real.sqrt_mul hn0.le, Real.sqrt_sq ht.le, Real.sqrt_mul hn0.le]
  field_simp [(Real.sqrt_pos.mpr hn0).ne',(Real.sqrt_pos.mpr hl).ne']
  nlinarith [Real.sq_sqrt hn0.le]

theorem tailInverse_bounds {M : ℝ} (hM : 0 < M) (d : ℝ) :
    0 ≤ tailInverse M d ∧ tailInverse M d ≤ M⁻¹ := by
  by_cases hd : d ∈ Ioi M
  · rw [tailInverse, indicator_of_mem hd]
    exact ⟨inv_nonneg.mpr (hM.trans hd).le, (inv_le_inv₀ (hM.trans hd) hM).mpr hd.le⟩
  · rw [tailInverse, indicator_of_notMem hd]
    exact ⟨le_rfl,inv_nonneg.mpr hM.le⟩

end Asymptotics.Endpoint

end
