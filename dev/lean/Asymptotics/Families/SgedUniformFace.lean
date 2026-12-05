module

public import Asymptotics.Families.SgedKernelLaw
public import Asymptotics.Threshold.Uniform
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.SgedKernel

theorem uniform_normalizer_limit :
    Tendsto (fun v : ℝ ↦ Gamma (1+1/v)) atTop (𝓝 1) := by
  have h : ContinuousAt Gamma (1:ℝ) := (hasDerivAt_Gamma_of_pos one_pos).continuousAt
  have ht := tendsto_inv_atTop_zero (𝕜 := ℝ)
  simpa [Function.comp_def, one_div] using h.tendsto.comp (show Tendsto (fun v : ℝ ↦ 1+v⁻¹) atTop (𝓝 1) by simpa using ht.const_add 1)

theorem power_inside {r : ℝ} (hr : 0≤r) (hr' : r<1) :
    Tendsto (fun v : ℝ ↦ exp (-(r^v))) atTop (𝓝 1) := by
  rcases eq_or_lt_of_le hr with he|he
  · subst r
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with v hv
    simp [zero_rpow hv.ne']
  · have h := (tendsto_rpow_atTop_of_base_lt_one r (by linarith) hr').neg
    simpa [Function.comp_def] using continuous_exp.continuousAt.tendsto.comp h

theorem power_outside {r : ℝ} (hr : 1<r) :
    Tendsto (fun v : ℝ ↦ exp (-(r^v))) atTop (𝓝 0) :=
  tendsto_exp_neg_atTop_nhds_zero.comp (tendsto_rpow_atTop_of_base_gt_one r hr)

theorem uniform_peak_limit {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    Tendsto (fun v : ℝ ↦ ((a+b)*Gamma (1+1/v))⁻¹) atTop (𝓝 (a+b)⁻¹) := by
  simpa using (uniform_normalizer_limit.const_mul (a+b)).inv₀ (by positivity : (a+b)*1≠0)

/-- Pointwise limit at observations strictly inside the limiting interval. -/
theorem uniform_inside {m a b x : ℝ} (ha : 0<a) (hb : 0<b)
    (hx : x∈Ioo (m-a) (m+b)) :
    Tendsto (fun v : ℝ ↦ density (v,m,a,b) x) atTop (𝓝 (a+b)⁻¹) := by
  have h1 : 0≤max (m-x) 0/a := div_nonneg (le_max_right _ _) ha.le
  have h2 : 0≤max (x-m) 0/b := div_nonneg (le_max_right _ _) hb.le
  have h3 : max (m-x) 0/a<1 := (div_lt_one ha).2 (max_lt (by linarith [hx.1]) ha)
  have h4 : max (x-m) 0/b<1 := (div_lt_one hb).2 (max_lt (by linarith [hx.2]) hb)
  have h := (uniform_peak_limit ha hb).mul ((power_inside h1 h3).mul (power_inside h2 h4))
  simp only [mul_one] at h
  apply h.congr'
  filter_upwards [eventually_ge_atTop (1:ℝ)] with v hv
  rw [density_eq (show (v,m,a,b)∈domain from ⟨hv,ha,hb⟩),loss,width,neg_add,exp_add]

/-- Pointwise limit outside the closed limiting interval. -/
theorem uniform_outside {m a b x : ℝ} (ha : 0<a) (hb : 0<b)
    (hx : x<m-a ∨ m+b<x) :
    Tendsto (fun v : ℝ ↦ density (v,m,a,b) x) atTop (𝓝 0) := by
  rcases hx with hx|hx
  · have hr : 1<(m-x)/a := (lt_div_iff₀ ha).2 (by linarith)
    have h := (uniform_peak_limit ha hb).mul (power_outside hr)
    simp only [mul_zero] at h
    apply h.congr'
    filter_upwards [eventually_ge_atTop (1:ℝ)] with v hv
    have hd : (v,m,a,b)∈domain := ⟨hv,ha,hb⟩
    rw [density_eq hd,loss_left hd (show x≤m by linarith)]
    rfl
  · have hr : 1<(x-m)/b := (lt_div_iff₀ hb).2 (by linarith)
    have h := (uniform_peak_limit ha hb).mul (power_outside hr)
    simp only [mul_zero] at h
    apply h.congr'
    filter_upwards [eventually_ge_atTop (1:ℝ)] with v hv
    have hd : (v,m,a,b)∈domain := ⟨hv,ha,hb⟩
    rw [density_eq hd,loss_right hd (show m≤x by linarith)]
    rfl

end Asymptotics.SgedKernel
