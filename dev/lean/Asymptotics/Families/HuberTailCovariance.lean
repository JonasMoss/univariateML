module

public import Asymptotics.Families.HuberTailProduct
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

/-! # Dependence between moving Huber cutoffs under normal truth

The tail experiment has a closed form kernel. The three terms in
the covariance come from exponential moments of orders four, three
and two. Subtracting the product of means has vanishing effect.

## Deviations

The sample-size result takes the scalar cutoff normalization as
a hypothesis. The deterministic product limit holds as b diverges.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

private theorem mono_int (k : ℕ) :
    IntegrableOn (fun u : ℝ ↦ u^k * exp (-u)) (Ioi 0) := by
  apply ((Burr.integrable_abs_pow_exp k (by norm_num : 0 < (1:ℝ))).integrableOn
    (s := Ioi (0:ℝ))).congr_fun _ measurableSet_Ioi
  intro u hu
  simp [abs_of_pos hu]

private theorem mono_eq (k : ℕ) :
    (∫ u in Ioi (0:ℝ), u^k * exp (-u)) = (k.factorial : ℝ) := by
  have h := integral_rpow_mul_exp_neg_rpow (p := 1) (q := (k:ℝ)) (by norm_num)
    (by linarith [Nat.cast_nonneg (α := ℝ) k])
  simp only [Real.rpow_natCast,Real.rpow_one,div_one,one_mul] at h
  rw [Real.Gamma_nat_eq_factorial] at h
  exact h

theorem poly_integral (d : ℝ) : IntegrableOn (poly d) (Ioi 0) ∧
    (∫ u in Ioi 0, poly d u) = 24 + 12*d + 2*d^2 := by
  have he : poly d = fun u ↦ u^4 * exp (-u) + (2*d) * (u^3 * exp (-u)) +
      d^2 * (u^2 * exp (-u)) := by funext u; unfold poly; ring
  have hi : IntegrableOn (fun u : ℝ ↦ u^4 * exp (-u) + 2*d * (u^3 * exp (-u))) (Ioi 0) :=
    (mono_int 4).add ((mono_int 3).const_mul (2*d))
  rw [he]
  refine ⟨hi.add ((mono_int 2).const_mul (d^2)),?_⟩
  rw [integral_add hi ((mono_int 2).const_mul (d^2)),
    integral_add (mono_int 4) ((mono_int 3).const_mul (2*d)),integral_const_mul,
    integral_const_mul,mono_eq,mono_eq,mono_eq]
  norm_num [Nat.factorial]
  ring

theorem profile_limit (s t : ℝ) :
    Tendsto (fun b ↦ ∫ u in Ioi 0, profile b s t u) atTop
      (𝓝 (24 + 12*(t-s) + 2*(t-s)^2)) := by
  obtain ⟨hi,he⟩ := poly_integral (t-s)
  rw [← he]
  apply tendsto_integral_filter_of_dominated_convergence (poly (t-s)) _ _ hi
  · filter_upwards with u
    have h : Tendsto (fun b : ℝ ↦ (t+u)^2 / (2*b^2)) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop ((tendsto_pow_atTop (by decide : 2 ≠ 0)).const_mul_atTop
        (by norm_num : (0:ℝ) < 2))
    simpa [profile,Function.comp_def] using
      (continuous_exp.continuousAt.tendsto.comp h.neg).const_mul (poly (t-s) u)
  · exact .of_forall fun b ↦ (show Continuous (profile b s t) by
      unfold profile poly; fun_prop).aestronglyMeasurable
  · filter_upwards with b
    filter_upwards with u
    have hp : 0 ≤ poly (t-s) u := by unfold poly; positivity
    unfold profile
    rw [norm_of_nonneg (by positivity)]
    exact mul_le_of_le_one_right hp (exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))

theorem cutoff_limit (t : ℝ) : Tendsto (fun b ↦ cutoff b t) atTop atTop := by
  have h : Tendsto (fun b : ℝ ↦ t / b) atTop (𝓝 0) := tendsto_const_nhds.div_atTop tendsto_id
  apply tendsto_atTop.mpr
  intro a
  filter_upwards [eventually_ge_atTop (a+1),h.eventually (lt_mem_nhds (by norm_num : (-1:ℝ) < 0))]
    with b hb ht
  unfold cutoff
  linarith

private theorem ordered_limit {s t : ℝ} (hst : s ≤ t) :
    Tendsto (fun b ↦ weight b * ∫ z, product b s t z ∂gaussianReal 0 1)
      atTop (𝓝 (kernel s t)) := by
  have h := (profile_limit s t).const_mul (exp (-t) / 2)
  rw [show exp (-t) / 2 * (24 + 12*(t-s) + 2*(t-s)^2) = kernel s t by
    rw [kernel,max_eq_right hst,abs_of_nonpos (sub_nonpos.mpr hst)]; ring] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0,(cutoff_limit s).eventually (eventually_gt_atTop 0),
    (cutoff_limit t).eventually (eventually_gt_atTop 0)] with b hb hs ht
  exact (scaled_product hb hs ht hst).symm

theorem product_limit (s t : ℝ) :
    Tendsto (fun b ↦ weight b * ∫ z, product b s t z ∂gaussianReal 0 1)
      atTop (𝓝 (kernel s t)) := by
  rcases le_total s t with h|h
  · exact ordered_limit h
  rw [show kernel s t = kernel t s by rw [kernel,kernel,max_comm,abs_sub_comm]]
  exact (ordered_limit h).congr fun b ↦ by simp only [product,mul_comm (bump (cutoff b t) _)]

def Base (b : ℕ → ℝ) := Tendsto b atTop atTop ∧
  Tendsto (fun n : ℕ ↦ (n:ℝ) / weight (b n)) atTop (𝓝 1)

theorem sample_product {b : ℕ → ℝ} (hb : Base b) (s t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ z, product (b n) s t z ∂gaussianReal 0 1)
      atTop (𝓝 (kernel s t)) := by
  have h := hb.2.mul ((product_limit s t).comp hb.1)
  rw [one_mul] at h
  apply h.congr'
  filter_upwards [hb.1.eventually (eventually_gt_atTop 0)] with n hn
  dsimp only [Function.comp_apply]
  have hw : 0 < weight (b n) := by unfold weight; positivity
  field_simp

open LeftHuberNormalNoise

theorem shift_scale {b : ℕ → ℝ} (hb : Base b) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(cutoff (b n) t)^2/2)/(cutoff (b n) t)^5)
      atTop (𝓝 (sqrt (2*π)*exp (-t))) := by
  have hp : Tendsto (fun n ↦ (b n)^2) atTop atTop :=
    (tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hb.1
  have hh : Tendsto (fun n ↦ t^2/(2*(b n)^2)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (hp.const_mul_atTop (by norm_num : (0:ℝ)<2))
  have he : Tendsto (fun n ↦ exp (-t - t^2/(2*(b n)^2))) atTop (𝓝 (exp (-t))) := by
    simpa [Function.comp_def] using continuous_exp.continuousAt.tendsto.comp (hh.const_sub (-t))
  have ht : Tendsto (fun n ↦ t / (b n)^2) atTop (𝓝 0) := tendsto_const_nhds.div_atTop hp
  have hr : Tendsto (fun n ↦ b n / cutoff (b n) t) atTop (𝓝 1) := by
    have h := (ht.const_add 1).inv₀ (by norm_num)
    rw [add_zero,inv_one] at h
    apply h.congr'
    filter_upwards [hb.1.eventually (eventually_gt_atTop 0)] with n hn
    rw [show 1 + t / (b n)^2 = cutoff (b n) t / b n by unfold cutoff; field_simp,
      inv_div]
  have H := ((hb.2.mul_const (sqrt (2*π))).mul he).mul (hr.pow 5)
  rw [one_mul,one_pow,mul_one] at H
  apply H.congr'
  filter_upwards [hb.1.eventually (eventually_gt_atTop 0)] with n hn
  rw [show -(cutoff (b n) t)^2/2 = -((b n)^2/2) + (-t-t^2/(2*(b n)^2)) by
    unfold cutoff; field_simp; ring,exp_add,exp_neg]
  unfold weight
  have hπ : 0 < sqrt (2*π) := by positivity
  field_simp

theorem sample_covariance {b : ℕ → ℝ} (hb : Base b) (s t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ProbabilityTheory.covariance
      (bump (cutoff (b n) s)) (bump (cutoff (b n) t)) (gaussianReal 0 1))
      atTop (𝓝 (kernel s t)) := by
  let m (u : ℝ) (n : ℕ) := ∫ z, bump (cutoff (b n) u) z ∂gaussianReal 0 1
  have hm (u : ℝ) : Tendsto (fun n : ℕ ↦ (n:ℝ) * m u n ^ 2) atTop (𝓝 0) :=
    scaled_mean_square _ ((cutoff_limit u).comp hb.1) (shift_scale hb u)
  have hc : Tendsto (fun n : ℕ ↦ (n:ℝ) * (m s n * m t n)) atTop (𝓝 0) := by
    have h := (hm s).add (hm t)
    rw [zero_add] at h
    apply squeeze_zero_norm _ h
    intro n
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (Nat.cast_nonneg n),abs_mul,← mul_add]
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
    nlinarith [sq_nonneg (|m s n| - |m t n|),sq_abs (m s n),sq_abs (m t n)]
  have h := (sample_product hb s t).sub hc
  rw [sub_zero] at h
  apply h.congr'
  filter_upwards [((cutoff_limit s).comp hb.1).eventually (eventually_gt_atTop 0),
    ((cutoff_limit t).comp hb.1).eventually (eventually_gt_atTop 0)] with n hs ht
  simp only [Function.comp_apply] at hs ht
  rw [covariance_eq_sub (bump_memLp hs) (bump_memLp ht),mul_sub]
  rfl

end
end Asymptotics.HuberTail
end
