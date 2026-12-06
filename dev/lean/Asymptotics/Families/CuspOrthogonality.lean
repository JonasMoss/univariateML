module

public import Asymptotics.Families.CuspFamilyExperiment
import all Asymptotics.Families.CuspFamilyExperiment
public import Asymptotics.Families.SgedSubunitPath
public import Asymptotics.Families.CuspRateTransfer
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Analysis.Calculus.Deriv.Slope

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Cusp

variable {X : Type*} [MeasurableSpace X] {ν : Measure X}

/-- A bounded L² sequence converging almost everywhere to zero is
asymptotically orthogonal to each fixed L² test function. Young's
inequality gives a dominated nonnegative remainder; this avoids
requiring any fixed pointwise envelope for the cusp score. -/
theorem weak_L2_abs_zero (Z : ℕ→X→ℝ) (S : X→ℝ)
    (hZ : ∀ n, MemLp (Z n) 2 ν) (hS : MemLp S 2 ν)
    (hpt : ∀ᵐ x ∂ν, Tendsto (fun n ↦ Z n x) atTop (𝓝 0))
    {C : ℝ} (hC : 0≤C) (hb : ∀ᶠ n in atTop, (∫ x,(Z n x)^2 ∂ν)≤C) :
    Tendsto (fun n ↦ ∫ x, |Z n x*S x| ∂ν) atTop (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  let δ := ε/(2*(C+1))
  have hδ : 0<δ := by dsimp [δ]; positivity
  let F (n : ℕ) (x : X) := max (|Z n x*S x|-δ*(Z n x)^2) 0
  have hFi (n : ℕ) : AEStronglyMeasurable (F n) ν := by
    have hm : AEMeasurable (fun x ↦ |Z n x*S x|) ν := continuous_abs.measurable.comp_aemeasurable ((hZ n).aemeasurable.mul hS.aemeasurable)
    exact ((hm.sub (((hZ n).aemeasurable.pow_const 2).const_mul δ)).max aemeasurable_const).aestronglyMeasurable
  have hFb (n : ℕ) (x : X) : F n x≤(S x)^2/(4*δ) := by
    unfold F
    apply max_le _ (by positivity)
    rw [abs_mul]
    apply (le_div_iff₀ (show 0<4*δ by positivity)).mpr
    rw [← sq_abs (Z n x),← sq_abs (S x)]
    nlinarith only [sq_nonneg (2*δ*|Z n x|-|S x|)]
  have hFn (n : ℕ) (x : X) : 0≤F n x := le_max_right _ _
  have hFint (n : ℕ) : Integrable (F n) ν :=
    (hS.integrable_sq.div_const (4*δ)).mono' (hFi n)
      (ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (hFn n x)]; exact hFb n x)
  have hlim : Tendsto (fun n ↦ ∫ x,F n x ∂ν) atTop (𝓝 0) := by
    have H : Tendsto (fun n ↦ ∫ x,F n x ∂ν) atTop (𝓝 (∫ _ : X,(0:ℝ) ∂ν)) := by
      apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ (S x)^2/(4*δ))
      · exact Eventually.of_forall hFi
      · exact Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦ by
          rw [Real.norm_of_nonneg (hFn n x)]
          exact hFb n x
      · exact hS.integrable_sq.div_const _
      · filter_upwards [hpt] with x hx
        have H := (((hx.mul_const (S x)).abs).sub ((hx.pow 2).const_mul δ)).max
          (tendsto_const_nhds (x:=(0:ℝ)))
        simpa [F] using H
    simpa using H
  filter_upwards [hb,hlim.eventually (Iio_mem_nhds (half_pos hε))] with n hn hF
  have hprod := (hZ n).integrable_mul hS
  have hpt' (x : X) : |Z n x*S x|≤δ*(Z n x)^2+F n x := by
    have h := le_max_left (|Z n x*S x|-δ*(Z n x)^2) 0
    linarith
  have hi := integral_mono hprod.abs ((hZ n).integrable_sq.const_mul δ |>.add (hFint n)) hpt'
  simp only [Pi.add_apply] at hi
  rw [integral_add ((hZ n).integrable_sq.const_mul δ) (hFint n),integral_const_mul] at hi
  have hδC : δ*C<ε/2 := by
    unfold δ
    rw [div_mul_eq_mul_div]
    apply (div_lt_iff₀ (show 0<2*(C+1) by positivity)).mpr
    nlinarith
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (integral_nonneg fun _ ↦ abs_nonneg _)]
  change (∫ x, |Z n x*S x| ∂ν) ≤ δ * (∫ x, Z n x ^ 2 ∂ν) + ∫ x, F n x ∂ν at hi
  linarith [mul_le_mul_of_nonneg_left hn hδ.le]

theorem critical_rootN_step_zero :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*criticalStep n) atTop (𝓝 0) := by
  have H := (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop
  apply H.congr'
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast (show 1<n by omega)
  have hn0 : 0<(n:ℝ) := by linarith
  have hln := log_pos hn'
  simp only [Pi.inv_apply,Function.comp_apply,criticalStep,Endpoint.criticalRate,sqrt_mul hn0.le]
  field_simp [(sqrt_pos_of_pos hn0).ne',(sqrt_pos_of_pos hln).ne']

theorem subcritical_rootN_step_zero {v : ℝ} (hv : 0<v) (hv2 : v<1/2) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*subcriticalStep v n) atTop (𝓝 0) := by
  have he : 1/2-(2*v+1)⁻¹<0 := by
    have h := (lt_div_iff₀ (by linarith : 0<2*v+1)).mpr (show (1/2:ℝ)*(2*v+1)<1 by linarith)
    simpa [one_div] using sub_neg.mpr h
  have H : Tendsto (fun n : ℕ ↦ (n:ℝ)^(1/2-(2*v+1)⁻¹)) atTop (𝓝 0) := by
    simpa only [neg_neg,Function.comp_def] using (tendsto_rpow_neg_atTop (neg_pos.mpr he)).comp tendsto_natCast_atTop_atTop
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have h : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [sub_eq_add_neg,rpow_add h,← sqrt_eq_rpow,subcriticalStep]

/-- Ordinary differentiability at an observation away from the moving
cusp suffices for pointwise vanishing at the root-n nuisance scale. -/
theorem rootN_contrast_pointwise {f : ℝ→ℝ} {θ g : ℝ} (hf : HasDerivAt f g θ)
    (r : ℕ→ℝ) (hr : Tendsto r atTop (𝓝[>] 0))
    (hroot : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*r n) atTop (𝓝 0)) :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)*(f (θ+r n)-f θ)) atTop (𝓝 0) := by
  have H : Tendsto (fun x : ℝ ↦ (f (θ+x)-f θ)/x) (𝓝[>] 0) (𝓝 g) := by
    simpa [smul_eq_mul,div_eq_mul_inv,mul_comm] using hf.tendsto_slope_zero_right
  have h := (H.comp hr).mul hroot
  rw [mul_zero] at h
  apply h.congr'
  filter_upwards [hr.eventually self_mem_nhdsWithin] with n hn
  have hn' : 0<r n := hn
  dsimp only [Function.comp_apply]
  field_simp [hn'.ne']
  <;> ring

end Asymptotics.Cusp
end
