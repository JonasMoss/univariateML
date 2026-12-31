module

public import UnivariateML.Family.Poilog
public import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-! # Poisson-lognormal variance score at the Poisson member

Changing the standard deviation has zero first derivative at zero. Two
derivatives under a standard Gaussian integral, followed by Cauchy's mean
value theorem, give the right derivative in half-variance.

## Deviations

The sign test rules out zero scale for overdispersed samples when
location is free. The reverse implication is not asserted.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace UnivariateML.Poilog
open MixedPoisson

noncomputable section

private def u (k : ℕ) (x : ℝ) := pmf (Real.exp x) k

private def g (k : ℕ) (x : ℝ) := k * u k x - (k+1:ℝ) * u (k+1) x

private def H (k : ℕ) (x : ℝ) := k * g k x - (k+1:ℝ) * g (k+1) x

private theorem g_eq (k : ℕ) (x : ℝ) : g k x = ((k:ℝ) - Real.exp x) * u k x := by
  unfold g u pmf
  rw [pow_succ,Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ]
  field_simp

private theorem H_eq (k : ℕ) (x : ℝ) :
    H k x = (((k:ℝ) - Real.exp x)^2 - Real.exp x) * u k x := by
  have he : (k+1:ℝ)*u (k+1) x = Real.exp x * u k x := by
    linarith [show (k:ℝ)*u k x - (k+1:ℝ)*u (k+1) x =
      ((k:ℝ) - Real.exp x) * u k x from g_eq k x]
  rw [H,g_eq,g_eq,Nat.cast_succ,mul_left_comm (k+1:ℝ) _ (u _ _),he]
  ring

private theorem du (k : ℕ) (x : ℝ) : HasDerivAt (u k) (g k x) x := by
  have he : u k = fun t ↦ Real.exp ((k:ℝ)*t - Real.exp t) / k.factorial := by
    funext t
    rw [sub_eq_add_neg,Real.exp_add,Real.exp_nat_mul,mul_comm]
    rfl
  rw [g_eq,he]
  convert ((((hasDerivAt_id' x).const_mul (k:ℝ)).sub
    (hasDerivAt_id' x).exp).exp.div_const (k.factorial:ℝ)) using 1
  simp only [Pi.sub_apply]
  ring

private theorem dg (k : ℕ) (x : ℝ) : HasDerivAt (g k) (H k x) x :=
  ((du k x).const_mul (k:ℝ)).sub ((du (k+1) x).const_mul (k+1:ℝ))

private theorem norm_g (k : ℕ) (x : ℝ) : ‖g k x‖ ≤ 2*k+1 := by
  have h (j : ℕ) : ‖u j x‖ ≤ 1 := by
    rw [u,Real.norm_of_nonneg (pmf_pos (Real.exp_pos _) j).le]
    exact pmf_le_one (Real.exp_pos _).le _
  apply (norm_sub_le ..).trans
  rw [norm_mul,norm_mul,Real.norm_of_nonneg (by positivity : 0 ≤ (k:ℝ)),
    Real.norm_of_nonneg (by positivity : 0 ≤ (k:ℝ)+1)]
  nlinarith [h k,h (k+1)]

private theorem norm_H (k : ℕ) (x : ℝ) :
    ‖H k x‖ ≤ (k:ℝ)*(2*k+1)+(k+1:ℝ)*(2*((k+1:ℕ):ℝ)+1) := by
  apply (norm_sub_le ..).trans
  rw [norm_mul,norm_mul,Real.norm_of_nonneg (by positivity : 0 ≤ (k:ℝ)),
    Real.norm_of_nonneg (by positivity : 0 ≤ (k:ℝ)+1)]
  exact add_le_add (mul_le_mul_of_nonneg_left (norm_g _ _) (by positivity))
    (mul_le_mul_of_nonneg_left (norm_g _ _) (by positivity))

private def first (μ : ℝ) (k : ℕ) (s : ℝ) :=
  ∫ z, z * g k (μ+s*z) ∂gaussianReal 0 1

private theorem integrable_first (μ s : ℝ) (k : ℕ) :
    Integrable (fun z ↦ z * g k (μ+s*z)) (gaussianReal 0 1) := by
  have hi : Integrable (fun z ↦ z) (gaussianReal 0 1) :=
    (memLp_id_gaussianReal' 2 (by norm_num)).integrable (by norm_num)
  apply (hi.norm.mul_const (2*k+1:ℝ)).mono' (by unfold g u pmf; fun_prop)
  refine ae_of_all _ fun z ↦ ?_
  rw [norm_mul]
  exact mul_le_mul_of_nonneg_left (norm_g _ _) (norm_nonneg _)

private theorem mass_deriv (μ s : ℝ) (k : ℕ) :
    HasDerivAt (fun t ↦ mass (μ,t) k) (first μ k s) s := by
  let F (t z : ℝ) := u k (μ+t*z)
  let G (t z : ℝ) := z * g k (μ+t*z)
  have hi : Integrable (fun z ↦ z) (gaussianReal 0 1) :=
    (memLp_id_gaussianReal' 2 (by norm_num)).integrable (by norm_num)
  have hf (t : ℝ) : Integrable (F t) (gaussianReal 0 1) :=
    integrable_pmf (measurable_rate (μ,t)) (rate_pos _) k
  refine (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := F) (F' := G) (x₀ := s) univ_mem
    (Eventually.of_forall fun t ↦ (hf t).aestronglyMeasurable) (hf _)
    (integrable_first μ s k).aestronglyMeasurable ?_
    (hi.norm.mul_const (2*k+1:ℝ)) ?_).2
  · refine ae_of_all _ fun z t _ ↦ ?_
    unfold G
    rw [norm_mul]
    exact mul_le_mul_of_nonneg_left (norm_g _ _) (norm_nonneg _)
  · refine ae_of_all _ fun z t _ ↦ ?_
    simpa [F,G,Function.comp_def,mul_comm] using (du k (μ+t*z)).comp t
      (((hasDerivAt_id' t).mul_const z).const_add μ)

private theorem first_zero (μ : ℝ) (k : ℕ) : first μ k 0 = 0 := by
  simp [first,integral_mul_const,integral_id_gaussianReal]

/-- The standard deviation score vanishes at the Poisson member. -/
theorem zero_scale_deriv (μ : ℝ) (k : ℕ) :
    HasDerivAt (fun t ↦ Real.log (mass (μ,t) k)) 0 0 := by
  simpa only [first_zero,zero_div] using (mass_deriv μ 0 k).log (mass_pos _ _).ne'

private theorem first_deriv (μ : ℝ) (k : ℕ) :
    HasDerivAt (first μ k) (H k μ) 0 := by
  let G (t z : ℝ) := z * g k (μ+t*z)
  let J (t z : ℝ) := z^2 * H k (μ+t*z)
  let B := (k:ℝ)*(2*k+1)+(k+1:ℝ)*(2*((k+1:ℕ):ℝ)+1)
  have hi : Integrable (fun z ↦ z^2) (gaussianReal 0 1) :=
    (memLp_id_gaussianReal' 2 (by norm_num)).integrable_sq
  have h2 : (∫ z, z^2 ∂gaussianReal 0 1) = 1 := by
    have h := variance_fun_id_gaussianReal (μ := 0) (v := 1)
    rw [variance_eq_integral measurable_id'.aemeasurable] at h
    simpa [integral_id_gaussianReal] using h
  have he : H k μ = ∫ z, J 0 z ∂gaussianReal 0 1 := by
    simp [J,integral_mul_const,h2]
  rw [he]
  refine (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := G) (F' := J) (x₀ := 0) univ_mem
    (Eventually.of_forall fun t ↦ (integrable_first μ t k).aestronglyMeasurable)
    (integrable_first μ 0 k) (by unfold J H g u pmf; fun_prop) ?_
    (hi.norm.mul_const B) ?_).2
  · refine ae_of_all _ fun z t _ ↦ ?_
    unfold J
    rw [norm_mul]
    exact mul_le_mul_of_nonneg_left (norm_H _ _) (norm_nonneg _)
  · refine ae_of_all _ fun z t _ ↦ ?_
    have h := ((dg k (μ+t*z)).comp t
      (((hasDerivAt_id' t).mul_const z).const_add μ)).const_mul z
    convert h using 1
    · rfl
    unfold J
    ring

private theorem mass_half_variance_deriv (μ : ℝ) (k : ℕ) :
    HasDerivWithinAt (fun h ↦ mass (μ, Real.sqrt (2*h)) k) (H k μ) (Ioi 0) 0 := by
  rw [hasDerivWithinAt_iff_tendsto_slope' (lt_irrefl (0:ℝ))]
  have ht := (first_deriv μ k).tendsto_slope.mono_left (nhdsGT_le_nhdsNE 0)
  rw [Metric.tendsto_nhds] at ht ⊢
  intro ε hε
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (ht ε hε)
  change 0 < δ at hδ
  filter_upwards [Ioo_mem_nhdsGT (show 0 < δ^2/2 by positivity)] with h hh
  let b := Real.sqrt (2*h)
  have hb : 0 < b := Real.sqrt_pos.mpr (mul_pos (by norm_num) hh.1)
  have hb' : b^2 = 2*h := Real.sq_sqrt (by linarith [hh.1])
  have hd : b < δ := by nlinarith [hh.2]
  have hg (x : ℝ) : HasDerivAt (fun t : ℝ ↦ t^2/2) x x := by
    convert ((hasDerivAt_id' x).pow 2).div_const 2 using 1
    ring
  obtain ⟨x,hx,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope
    (fun s ↦ mass (μ,s) k) (first μ k) hb
    (fun s _ ↦ (mass_deriv μ s k).continuousAt.continuousWithinAt)
    (fun s _ ↦ mass_deriv μ s k) _ _ (fun s _ ↦ (hg s).continuousAt.continuousWithinAt)
    (fun s _ ↦ hg s)
  have hs : slope (fun t ↦ mass (μ,Real.sqrt (2*t)) k) 0 h =
      slope (first μ k) 0 x := by
    simp only [slope_def_field,first_zero,sub_zero,mul_zero,Real.sqrt_zero]
    simp only [hb',zero_pow (by norm_num : 2 ≠ 0),zero_div,sub_zero] at he
    exact (div_eq_div_iff hh.1.ne' hx.1.ne').mpr (by dsimp [b] at he; linarith)
  rw [hs]
  exact hδ' (show x ∈ Ioo 0 δ from ⟨hx.1,hx.2.trans hd⟩)

/-- The one-sided log likelihood derivative in `h = sdlog²/2`. -/
theorem half_variance_score (μ : ℝ) (k : ℕ) :
    HasDerivWithinAt (fun h ↦ Real.log (mass (μ, Real.sqrt (2*h)) k))
      (((k:ℝ) - Real.exp μ)^2 - Real.exp μ) (Ici 0) 0 := by
  have he := (mass_half_variance_deriv μ k).Ici_of_Ioi.log (mass_pos _ _).ne'
  rw [mul_zero,Real.sqrt_zero,mass_zero_scale,H_eq,u,mul_div_cancel_right₀ _
    (pmf_pos (Real.exp_pos _) k).ne'] at he
  exact he

theorem fixed_location_score (x : ℕ → ℕ) (n : ℕ) (μ : ℝ) :
    HasDerivWithinAt (fun h ↦ logLikelihood x n (μ,Real.sqrt (2*h)))
      (∑ i ∈ Finset.range n, (((x i : ℝ)-Real.exp μ)^2-Real.exp μ)) (Ici 0) 0 :=
  HasDerivWithinAt.fun_sum fun i _ ↦ half_variance_score μ (x i)

/-- At the fitted Poisson location, the derivative is n times sample
variance (divisor n) minus n times sample mean. -/
theorem fitted_poisson_score (x : ℕ → ℕ) (n : ℕ) {m : ℝ} (hm : 0 < m) :
    HasDerivWithinAt (fun h ↦ logLikelihood x n (Real.log m,Real.sqrt (2*h)))
      ((∑ i ∈ Finset.range n, ((x i : ℝ) - m) ^ 2) - n * m) (Ici 0) 0 := by
  simpa only [Real.exp_log hm,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul] using fixed_location_score x n (Real.log m)

/-- An overdispersed sample rules out every Poisson fit. -/
theorem overdispersion_improves (x : ℕ → ℕ) {n : ℕ} (hn : 0 < n)
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    (hv : n * m < ∑ i ∈ Finset.range n, ((x i : ℝ) - m) ^ 2) :
    ∃ s > 0, ∀ μ, logLikelihood x n (μ,0) < logLikelihood x n (Real.log m,s) := by
  have hd := (fitted_poisson_score x n hm).Ioi_of_Ici
  have ht := (hasDerivWithinAt_iff_tendsto_slope' (lt_irrefl (0:ℝ))).mp hd
  have hp : ∀ᶠ h : ℝ in 𝓝[>] 0, 0 < h := self_mem_nhdsWithin
  obtain ⟨h,hh,hs⟩ := (hp.and (ht.eventually (lt_mem_nhds (sub_pos.mpr hv)))).exists
  rw [slope_def_field,sub_zero,mul_zero,Real.sqrt_zero] at hs
  rw [lt_div_iff₀ hh,zero_mul,sub_pos] at hs
  refine ⟨Real.sqrt (2*h),by positivity,fun μ ↦ ?_⟩
  by_cases he : μ = Real.log m
  · rw [he]; exact hs
  · exact (strict_poisson hn hm hmx he).trans hs

end
end UnivariateML.Poilog
end
