module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-!
# Critical log likelihood on bounded endpoint windows

At a quadratic CDF edge, clearance makes every displacement in a bounded
window feasible with high probability. The sum of inverse squares gives
the deterministic curvature, even though its mean is infinite.

## Deviations

These expansions concern the singular log-distance factors. A model's
remaining density factors need their own approximation. The pair result
allows arbitrary dependence between the two distance samples, and makes
no assertion of independence of the limiting scores.
-/

public section

open Set Filter Topology MeasureTheory Real
open Asymptotics.Endpoint

namespace Asymptotics.Edge.Gaussian

/-- Center each log-distance increment by its actual linear term. -/
@[expose] noncomputable def logRemainder (r : ℝ) (n : ℕ) (d : ℕ → ℝ) (z : ℝ) : ℝ :=
  ∑ i ∈ Finset.range n, (log (1 + z / (r * d i)) - z / (r * d i))

private theorem cubic {u ρ : ℝ} (hu : |u| ≤ ρ) (hρ : ρ ≤ 1 / 2) :
    |log (1 + u) - u + u ^ 2 / 2| ≤ 2 * ρ * u ^ 2 := by
  have h := abs_log_sub_add_sum_range_le (show |-u| < 1 by rw [abs_neg]; linarith) 2
  norm_num [Finset.sum_range_succ] at h
  rw [show log (1+u)-u+u^2/2 = -u + u^2/2 + log (1+u) by ring]
  refine h.trans ((div_le_iff₀ (show 0 < 1 - |u| by linarith)).mpr ?_)
  rw [pow_succ, sq_abs]
  have h0 : 0 ≤ ρ := le_trans (abs_nonneg _) hu
  nlinarith only [mul_le_mul_of_nonneg_left hu (sq_nonneg u),
    mul_le_mul_of_nonneg_left (hu.trans hρ) (show 0 ≤ ρ * u ^ 2 by positivity)]

/-- A finite-sample bound using only the observed minimum and quadratic variation. -/
theorem logRemainder_bound {n : ℕ} {r K ρ z c : ℝ} {d : ℕ → ℝ}
    (hr : 0 < r) (hK : 0 < K) (hρ : 0 < ρ) (hhalf : ρ ≤ 1 / 2)
    (hz : |z| ≤ K) (hclear : ∀ i < n, K / ρ / r < d i)
    (hvar : |(∑ i ∈ Finset.range n, (d i)⁻¹ ^ 2) / r ^ 2 - c| ≤ ρ) :
    feasible r n d z ∧
    |logRemainder r n d z + c * z ^ 2 / 2| ≤
      2 * ρ * K ^ 2 * (c + ρ) + ρ * K ^ 2 / 2 := by
  let V := (∑ i ∈ Finset.range n, (d i)⁻¹ ^ 2) / r ^ 2
  let u (i : ℕ) := z / (r * d i)
  have hsmall (i : ℕ) (hi : i < n) : 0 < r * d i ∧ |u i| ≤ ρ := by
    have h1 := (div_lt_iff₀ hr).mp (hclear i hi)
    rw [mul_comm] at h1
    have hp : 0 < r * d i := (div_pos hK hρ).trans h1
    refine ⟨hp, ?_⟩
    unfold u
    rw [abs_div, abs_of_pos hp, div_le_iff₀ hp, mul_comm ρ]
    exact hz.trans ((div_lt_iff₀ hρ).mp h1).le
  constructor
  · intro i hi
    obtain ⟨hp,hu⟩ := hsmall i hi
    have hb : -1 < z / (r * d i) := by change -1 < u i; linarith [(abs_le.mp hu).1]
    linarith [(lt_div_iff₀ hp).mp hb]
  have he : (∑ i ∈ Finset.range n, u i ^ 2) = z ^ 2 * V := by
    unfold V u
    rw [←mul_div_assoc, Finset.mul_sum, Finset.sum_div]
    apply Finset.sum_congr rfl
    intro i _
    simp only [div_eq_mul_inv, mul_pow, mul_inv]
    ring
  have hsum : |logRemainder r n d z + (z ^ 2 * V) / 2| ≤ 2 * ρ * (z ^ 2 * V) := by
    rw [←he, Finset.sum_div, Finset.mul_sum]
    unfold logRemainder
    rw [←Finset.sum_add_distrib]
    exact (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i hi ↦
      cubic (hsmall i (Finset.mem_range.mp hi)).2 hhalf)
  have hz2 : z ^ 2 ≤ K ^ 2 := by
    rw [←sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) hz _
  have hV : V ≤ c + ρ := by unfold V; linarith [(abs_le.mp hvar).2]
  have hV0 : 0 ≤ V := by unfold V; positivity
  rw [show logRemainder r n d z + c * z ^ 2 / 2 =
    (logRemainder r n d z + z ^ 2 * V / 2) - (V - c) * z ^ 2 / 2 by ring]
  refine (abs_sub _ _).trans (add_le_add (hsum.trans ?_) ?_)
  · rw [mul_assoc (2 * ρ)]
    exact mul_le_mul_of_nonneg_left (mul_le_mul hz2 hV hV0 (sq_nonneg _)) (by positivity)
  · rw [abs_div, abs_mul, abs_of_nonneg (sq_nonneg z), abs_of_pos (by norm_num : (0:ℝ) < 2)]
    exact div_le_div_of_nonneg_right (mul_le_mul hvar hz2 (sq_nonneg _) hρ.le) (by norm_num)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c : ℝ} {p : ℝ → ℝ}

/-- Uniform critical expansion of the singular log factor on every fixed bounded
window. The exceptional probability is an outer probability, so no measurability
of a supremum over uncountably many displacements is needed. -/
theorem critical_log_expansion (h : EdgeLaw ν c 2) (hp : EdgeDensity ν c 2 p)
    (s : IIDSample P ν) {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬∀ z : ℝ, |z| ≤ K →
      feasible (criticalRate n) n (fun i ↦ s.obs i ω) z ∧
      |logRemainder (criticalRate n) n (fun i ↦ s.obs i ω) z + c * z ^ 2 / 2| < ε})
      atTop (𝓝 0) := by
  have ht : Tendsto (fun ρ : ℝ ↦ 2 * ρ * K ^ 2 * (c + ρ) + ρ * K ^ 2 / 2)
      (𝓝[>] 0) (𝓝 0) := by
    have hc : Continuous (fun ρ : ℝ ↦ 2 * ρ * K ^ 2 * (c + ρ) + ρ * K ^ 2 / 2) := by fun_prop
    simpa using (hc.continuousWithinAt (x := 0) (s := Ioi 0)).tendsto
  have hsmall : ∀ᶠ ρ in 𝓝[>] (0:ℝ), 0 < ρ ∧ ρ < 1/2 ∧
      2 * ρ * K ^ 2 * (c + ρ) + ρ * K ^ 2 / 2 < ε := by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (Iio_mem_nhds (show (0:ℝ) < 1/2 by norm_num)),
      ht.eventually (Iio_mem_nhds hε)] with ρ hρ hhalf he
    exact ⟨hρ,hhalf,he⟩
  obtain ⟨ρ,hρ,hhalf,he⟩ := hsmall.exists
  let E n := {ω | ρ ≤ ‖(∑ i ∈ Finset.range n, (s.obs i ω)⁻¹ ^ 2) / (criticalRate n) ^ 2 - c‖}
  let F n := {ω | ∃ i : Fin n, s.obs i ω ≤ K / ρ / criticalRate n}
  have hE : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) :=
    tendstoInMeasure_iff_norm.mp (critical_square_lln h hp s) ρ hρ
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := by
    have hf := ENNReal.tendsto_ofReal (critical_clearance h s (K / ρ) (div_pos hK hρ))
    rw [ENNReal.ofReal_zero] at hf
    exact hf.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF)
  · exact Eventually.of_forall fun _ ↦ bot_le
  filter_upwards [criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn
  refine le_trans (measure_mono ?_) (measure_union_le (E n) (F n))
  intro ω hw
  by_contra hb
  apply hw
  intro z hz
  have hvar := lt_of_not_ge (show ¬ρ ≤ ‖(∑ i ∈ Finset.range n, (s.obs i ω)⁻¹ ^ 2) /
    (criticalRate n) ^ 2 - c‖ from fun h ↦ hb (Or.inl h))
  rw [Real.norm_eq_abs] at hvar
  have hclear (i : ℕ) (hi : i < n) : K / ρ / criticalRate n < s.obs i ω :=
    lt_of_not_ge fun h ↦ hb (Or.inr ⟨⟨i,hi⟩,h⟩)
  have hh := logRemainder_bound hn hK hρ (le_of_lt hhalf) hz hclear hvar.le
  exact ⟨hh.1,hh.2.trans_lt he⟩

/-- Joint support and likelihood control for two critical edges on the same
sample space. Endpoint coefficients and distance laws can differ. -/
theorem critical_pair_log_expansion
    {ν' : Measure ℝ} [IsProbabilityMeasure ν'] {c' : ℝ} {p' : ℝ → ℝ}
    (h : EdgeLaw ν c 2) (hp : EdgeDensity ν c 2 p) (s : IIDSample P ν)
    (h' : EdgeLaw ν' c' 2) (hp' : EdgeDensity ν' c' 2 p') (s' : IIDSample P ν')
    {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬∀ z w : ℝ, |z| ≤ K → |w| ≤ K →
      feasible (criticalRate n) n (fun i ↦ s.obs i ω) z ∧
      feasible (criticalRate n) n (fun i ↦ s'.obs i ω) w ∧
      |logRemainder (criticalRate n) n (fun i ↦ s.obs i ω) z +
        logRemainder (criticalRate n) n (fun i ↦ s'.obs i ω) w +
        (c * z ^ 2 + c' * w ^ 2) / 2| < ε}) atTop (𝓝 0) := by
  have hL := critical_log_expansion h hp s hK (half_pos hε)
  have hR := critical_log_expansion h' hp' s' hK (half_pos hε)
  have ht := hL.add hR
  rw [add_zero] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le)
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hw
  by_contra hb
  obtain ⟨hl,hr⟩ := not_or.mp hb
  apply hw
  intro z w hz hw'
  obtain ⟨hf,ha⟩ := (not_not.mp hl) z hz
  obtain ⟨hf',hb'⟩ := (not_not.mp hr) w hw'
  exact ⟨hf,hf',abs_lt.mpr (by constructor <;> linarith [(abs_lt.mp ha).1,
    (abs_lt.mp ha).2,(abs_lt.mp hb').1,(abs_lt.mp hb').2])⟩

end Asymptotics.Edge.Gaussian
