module

public import Asymptotics.Families.CuspPowerIncrements
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Cusp

/-- Magnification of a bounded continuous density against a fixed
integrable magnified contrast. -/
theorem magnified_density_integral {f G : ℝ → ℝ} {m : ℝ}
    (hf : Measurable f) (hc : ContinuousAt f m) {C : ℝ}
    (hf0 : ∀ x, 0 ≤ f x) (hfC : ∀ x, f x ≤ C)
    (hG : Integrable G) (u : ℝ) :
    Tendsto (fun r : ℝ ↦ ∫ x, f (m+r*u+r*x)*G x) (𝓝[>] 0)
      (𝓝 (f m * ∫ x,G x)) := by
  rw [← integral_const_mul]
  apply tendsto_integral_filter_of_dominated_convergence (fun x ↦ C*‖G x‖)
  · exact Eventually.of_forall fun r ↦
      (hf.comp (by fun_prop : Measurable (fun x : ℝ ↦ m+r*u+r*x))).aestronglyMeasurable.mul hG.aestronglyMeasurable
  · exact Eventually.of_forall fun r ↦ ae_of_all _ fun x ↦ by
      rw [norm_mul,Real.norm_of_nonneg (hf0 _)]
      exact mul_le_mul_of_nonneg_right (hfC _) (norm_nonneg _)
  · exact hG.norm.const_mul _
  · apply ae_of_all
    intro x
    have h : Tendsto (fun r : ℝ ↦ m+r*u+r*x) (𝓝[>] 0) (𝓝 m) := by
      have h' : Continuous (fun r : ℝ ↦ m+r*u+r*x) := by fun_prop
      have ht := h'.continuousAt (x := (0:ℝ)) |>.tendsto
      simpa using ht.mono_left (nhdsWithin_le_nhds (s := Ioi (0:ℝ)))
    exact (hc.tendsto.comp h).mul_const _

/-- Exact change of variables: both the shrinking window and the
power contrast contribute to the second moment. -/
theorem magnified_increment_identity {v h : ℝ} (hh : 0<h) (a b t : ℝ)
    (f : ℝ → ℝ) :
    (∫ x, f x*(twoPiecePower v a b (x-t+h)-twoPiecePower v a b (x-t))^2) =
      h^(2*v+1) * ∫ x, f (t+h*x)*(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  let F := fun y ↦ f (t+h*y)*(twoPiecePower v a b (y+1)-twoPiecePower v a b y)^2
  have E (x : ℝ) : f x*(twoPiecePower v a b (x-t+h)-twoPiecePower v a b (x-t))^2 =
      (h^v)^2*F (h⁻¹*(x-t)) := by
    rw [twoPiecePower_increment_scale hh]
    dsimp [F]
    have he : t+h*(h⁻¹*(x-t))=x := by field_simp; ring
    rw [he]
    ring
  simp_rw [E]
  rw [integral_const_mul]
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integral_comp
    (Homeomorph.addRight (-t)).measurableEmbedding (fun x ↦ F (h⁻¹*x))
  have htrans : (∫ x,F (h⁻¹*(x-t))) = ∫ x,F (h⁻¹*x) := by
    simpa [sub_eq_add_neg] using ht
  rw [htrans,Measure.integral_comp_inv_mul_left,abs_of_pos hh,smul_eq_mul]
  rw [show 2*v+1=v+v+1 by ring,rpow_add hh,rpow_add hh,rpow_one,pow_two]
  ring

/-- Exact asymptotic second-moment coefficient for a moving center at
distance of order h. In particular this is stronger than a two-sided
rate comparison. -/
theorem subcritical_increment_equivalent {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (a b m u : ℝ) {f : ℝ → ℝ} (hf : Measurable f) (hc : ContinuousAt f m)
    {C : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x, f x≤C) :
    Tendsto (fun h : ℝ ↦
      (∫ x, f x*(twoPiecePower v a b (x-(m+h*u)+h)-
        twoPiecePower v a b (x-(m+h*u)))^2)/h^(2*v+1)) (𝓝[>] 0)
      (𝓝 (f m*∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2)) := by
  apply (magnified_density_integral hf hc hf0 hfC
    (twoPiecePower_unit_sq_integrable hv hv2 a b) u).congr'
  filter_upwards [self_mem_nhdsWithin] with h hh
  have hh' : 0<h := hh
  rw [magnified_increment_identity hh']
  field_simp [(rpow_pos_of_pos hh' (2*v+1)).ne']

noncomputable def powerContrast (v a b t x : ℝ) :=
  twoPiecePower v a b x-twoPiecePower v a b (x-t)

theorem powerContrast_sq_integrable {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (a b t : ℝ) : Integrable (fun x ↦ powerContrast v a b t x ^2) := by
  rcases lt_trichotomy t 0 with hn|rfl|hp
  · have h := twoPiecePower_increment_sq_integrable hv hv2 (neg_pos.mpr hn) a b
    apply h.congr
    exact ae_of_all _ fun x ↦ by simp only [powerContrast,sub_eq_add_neg]; ring
  · simp [powerContrast]
  · let F := fun x ↦ (twoPiecePower v a b (x+t)-twoPiecePower v a b x)^2
    have h := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integrable_comp_of_integrable
      (twoPiecePower_increment_sq_integrable hv hv2 hp a b)
    apply h.congr
    exact ae_of_all _ fun x ↦ by
      change F (x+(-t))=_
      simp [F,powerContrast,sub_eq_add_neg]

theorem powerContrast_product_integrable {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (a b s t : ℝ) : Integrable (fun x ↦ powerContrast v a b s x*powerContrast v a b t x) := by
  have h := ((powerContrast_sq_integrable hv hv2 a b s).add
    (powerContrast_sq_integrable hv hv2 a b t)).div_const 2
  apply h.mono' (((twoPiecePower_continuous hv a b).sub
      ((twoPiecePower_continuous hv a b).comp (continuous_id.sub continuous_const))).mul
      ((twoPiecePower_continuous hv a b).sub
      ((twoPiecePower_continuous hv a b).comp (continuous_id.sub continuous_const)))).aestronglyMeasurable
  exact ae_of_all _ fun x ↦ by
    simp only [Real.norm_eq_abs,Pi.mul_apply,Pi.sub_apply,Pi.add_apply,Function.comp_apply,id_eq,abs_mul]
    change |powerContrast v a b s x| * |powerContrast v a b t x| ≤
      (powerContrast v a b s x^2+powerContrast v a b t x^2)/2
    nlinarith [sq_nonneg (|powerContrast v a b s x|-|powerContrast v a b t x|),
      sq_abs (powerContrast v a b s x),sq_abs (powerContrast v a b t x)]

theorem powerContrast_hom {v h : ℝ} (hh : 0<h) (a b t x : ℝ) :
    powerContrast v a b (h*t) (h*x)=h^v*powerContrast v a b t x := by
  unfold powerContrast
  rw [← mul_sub,twoPiecePower_hom hh,twoPiecePower_hom hh]
  ring

theorem magnified_covariance_identity {v h : ℝ} (hh : 0<h) (a b m s t : ℝ)
    (f : ℝ → ℝ) :
    (∫ x, f x*powerContrast v a b (h*s) (x-m)*powerContrast v a b (h*t) (x-m)) =
      h^(2*v+1)*∫ x,f (m+h*x)*powerContrast v a b s x*powerContrast v a b t x := by
  let F := fun x ↦ f (m+h*x)*powerContrast v a b s x*powerContrast v a b t x
  have E (x : ℝ) : f x*powerContrast v a b (h*s) (x-m)*powerContrast v a b (h*t) (x-m) =
      (h^v)^2*F (h⁻¹*(x-m)) := by
    have he : h*(h⁻¹*(x-m))=x-m := by field_simp
    have hf : m+h*(h⁻¹*(x-m))=x := by rw [he]; ring
    dsimp [F]
    rw [hf,← he,powerContrast_hom hh,powerContrast_hom hh]
    rw [he]
    ring
  simp_rw [E]
  rw [integral_const_mul]
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-m)).integral_comp
    (Homeomorph.addRight (-m)).measurableEmbedding (fun x ↦ F (h⁻¹*x))
  have htrans : (∫ x,F (h⁻¹*(x-m))) = ∫ x,F (h⁻¹*x) := by
    simpa [sub_eq_add_neg] using ht
  rw [htrans,Measure.integral_comp_inv_mul_left,abs_of_pos hh,smul_eq_mul]
  rw [show 2*v+1=v+v+1 by ring,rpow_add hh,rpow_add hh,rpow_one,pow_two]
  ring

/-- All finite-index uncentered covariance coefficients of the location
log likelihood process, for any bounded continuous true density. -/
theorem subcritical_covariance_equivalent {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (a b m s t : ℝ) {f : ℝ → ℝ} (hf : Measurable f) (hc : ContinuousAt f m)
    {C : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x, f x≤C) :
    Tendsto (fun h : ℝ ↦
      (∫ x,f x*powerContrast v a b (h*s) (x-m)*powerContrast v a b (h*t) (x-m))/
        h^(2*v+1)) (𝓝[>] 0)
      (𝓝 (f m*∫ x,powerContrast v a b s x*powerContrast v a b t x)) := by
  have hl := magnified_density_integral hf hc hf0 hfC
    (powerContrast_product_integrable hv hv2 a b s t) 0
  apply hl.congr'
  filter_upwards [self_mem_nhdsWithin] with h hh
  have hh' : 0<h := hh
  rw [magnified_covariance_identity hh']
  simp only [mul_zero,add_zero,mul_assoc]
  field_simp [(rpow_pos_of_pos hh' (2*v+1)).ne']


/-- The unit-displacement squared norm is the only kernel-dependent
constant in the fractional Brownian covariance. -/
theorem powerContrast_sq_integral {v : ℝ} (hv : 0<v) (a b t : ℝ) :
    (∫ x,powerContrast v a b t x^2) =
      |t|^(2*v+1)*∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  rcases lt_trichotomy t 0 with hn|rfl|hp
  · rw [abs_of_neg hn,← twoPiecePower_increment_integral (neg_pos.mpr hn)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by simp only [powerContrast,sub_eq_add_neg]; ring
  · simp [powerContrast,zero_rpow (by linarith : 2*v+1≠0)]
  · rw [abs_of_pos hp,← twoPiecePower_increment_integral hp]
    let F := fun x ↦ (twoPiecePower v a b (x+t)-twoPiecePower v a b x)^2
    have ht := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integral_comp
      (Homeomorph.addRight (-t)).measurableEmbedding F
    calc
      _ = ∫ x,F (x+(-t)) := by
        apply integral_congr_ae
        exact ae_of_all _ fun x ↦ by simp [F,powerContrast,sub_eq_add_neg]
      _ = _ := ht

theorem powerContrast_diff_integral {v : ℝ} (hv : 0<v) (a b s t : ℝ) :
    (∫ x,(powerContrast v a b s x-powerContrast v a b t x)^2) =
      |s-t|^(2*v+1)*∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  let F := fun x ↦ powerContrast v a b (s-t) x^2
  have ht := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integral_comp
    (Homeomorph.addRight (-t)).measurableEmbedding F
  calc
    _ = ∫ x,F (x+(-t)) := by
      apply integral_congr_ae
      exact ae_of_all _ fun x ↦ by
        simp only [F,powerContrast]
        rw [show x + -t=x-t by ring,show x-t-(s-t)=x-s by ring]
        ring
    _ = ∫ x,F x := ht
    _ = _ := powerContrast_sq_integral hv a b (s-t)

theorem powerContrast_covariance_fractional {v : ℝ} (hv : 0<v) (hv2 : v<1/2)
    (a b s t : ℝ) :
    (∫ x,powerContrast v a b s x*powerContrast v a b t x) =
      (|s|^(2*v+1)+|t|^(2*v+1)-|s-t|^(2*v+1))/2 *
        ∫ x,(twoPiecePower v a b (x+1)-twoPiecePower v a b x)^2 := by
  let S := powerContrast v a b s
  let T := powerContrast v a b t
  have hS := powerContrast_sq_integrable hv hv2 a b s
  have hT := powerContrast_sq_integrable hv hv2 a b t
  have hST := powerContrast_product_integrable hv hv2 a b s t
  have E : (∫ x,(S x-T x)^2) =
      (∫ x,S x^2)+(∫ x,T x^2)-2*(∫ x,S x*T x) := by
    simp_rw [show ∀ x, (S x-T x)^2=S x^2+T x^2-2*(S x*T x) by intro x; ring]
    have H := integral_sub (hS.add hT) (hST.const_mul 2)
    simp only [Pi.add_apply,Pi.sub_apply] at H
    change (∫ x,S x^2+T x^2-2*(S x*T x)) = _
    rw [H]
    have H2 := integral_add hS hT
    rw [H2,integral_const_mul]
  dsimp [S,T] at E
  rw [powerContrast_diff_integral hv,powerContrast_sq_integral hv,powerContrast_sq_integral hv] at E
  linarith


end Asymptotics.Cusp
end
