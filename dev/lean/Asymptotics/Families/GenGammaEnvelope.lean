module

public import Asymptotics.Families.GenGamma
import all UnivariateML.Family.Shape3GenGamma
import all UnivariateML.Family.GT3GeneralizedGamma
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Set Real Filter Topology
namespace Asymptotics.GenGamma

open UnivariateML.Shape3GenGamma

/-- The scaled peak remains bounded in the exponential-wall charts. -/
theorem scaled_peak_bounded :
    ∃ C : ℝ, ∀ q : ℝ, peak q + Real.log (1+|q|) ≤ C := by
  let F (q : ℝ) := peak q + log (1+|q|)
  have hF : Continuous F := by
    unfold F
    have h : Continuous (fun q : ℝ ↦ 1+|q|) := continuous_const.add continuous_abs
    have hp : Continuous Asymptotics.GenGamma.peak := by
      convert peak_continuous using 1
      funext q
      unfold Asymptotics.GenGamma.peak UnivariateML.Shape3GenGamma.peak
      by_cases hq : q=0 <;> simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,stirlingError,stirlingMain] <;> ring
    exact hp.add (h.log (fun q ↦ by positivity))
  obtain ⟨C,hC⟩ := (isCompact_Icc (a := (-1:ℝ)) (b := 1)).bddAbove_image hF.continuousOn
  let G (k : ℝ) := k*log k - log (Gamma (k+1))-k
  have hG : ContinuousOn G (Icc (0:ℝ) 1) := by
    have hg : ContinuousOn (fun k : ℝ ↦ Gamma (k+1)) (Icc 0 1) := by
      intro k hk
      exact ((Real.hasDerivAt_Gamma_of_pos (s := k+1) (by linarith [hk.1])).continuousAt.comp
        (f := fun k : ℝ ↦ k+1) (x := k) (by fun_prop)).continuousWithinAt
    exact (continuous_mul_log.continuousOn.sub (hg.log fun k hk ↦
      (Gamma_pos_of_pos (by linarith [hk.1] : 0 < k+1)).ne')).sub continuous_id.continuousOn
  obtain ⟨D,hD⟩ := (isCompact_Icc (a := (0:ℝ)) (b := 1)).bddAbove_image hG
  refine ⟨max C (D+log 2),fun q ↦ ?_⟩
  by_cases h : |q| ≤ 1
  · exact (hC ⟨q,abs_le.mp h,rfl⟩).trans (le_max_left _ _)
  have hq : 1 < |q| := lt_of_not_ge h
  have hq0 : q ≠ 0 := by intro he; simp [he] at hq; linarith
  let k := 1/q^2
  have hk : 0 < k := by dsimp [k]; positivity
  have hk1 : k ≤ 1 := by
    dsimp [k]
    apply (div_le_iff₀ (sq_pos_of_ne_zero hq0)).mpr
    rw [one_mul,← sq_abs]
    nlinarith
  have hGk := hD ⟨k,⟨hk.le,hk1⟩,rfl⟩
  have hEq : peak q + log (1+|q|) = G k + log (1+|q|⁻¹) := by
    unfold peak G
    rw [UnivariateML.GenGammaTwoPoint.logDensity,ite_eq_right hq0]
    have hqabs : 0 < |q| := abs_pos.mpr hq0
    have hklog : log k = -2*log |q| := by
      dsimp [k]
      rw [one_div,log_inv,← sq_abs,log_pow]
      ring
    have hgamma : log (Gamma (k+1)) = log k+log (Gamma k) := by
      rw [Gamma_add_one hk.ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne']
    simp only [div_one,sub_zero,mul_zero,exp_zero,sub_self,zero_mul]
    change log |q|+(k*log k-k-log (Gamma k))+log (1+|q|) =
      k*log k-log (Gamma (k+1))-k+log (1+|q|⁻¹)
    rw [hgamma,hklog,show 1+|q| = |q| *(1+|q|⁻¹) by field_simp [hqabs.ne']; ring,
      log_mul hqabs.ne' (by positivity)]
    ring
  have hlog : log (1+|q|⁻¹) ≤ log 2 := log_le_log (by positivity)
    (by linarith [inv_le_one_of_one_le₀ hq.le])
  rw [hEq]
  exact (add_le_add hGk hlog).trans (le_max_right _ _)

noncomputable def regularLoss (q z : ℝ) : ℝ := if q = 0 then z^2/2 else (exp (q*z)-1-q*z)/q^2

private theorem regularLoss_eq (q z : ℝ) : regularLoss q z = loss q z := rfl

/-- The rescaled loss is uniformly coercive, including at the normal seam
and at both infinite-shape walls. -/
theorem scaled_loss_lower (q u : ℝ) :
    exp (-1)/2 * (|u|-1) ≤ regularLoss q ((1+|q|)*u) := by
  rw [regularLoss_eq]
  let c := exp (-1)/2
  have hc : 0 < c := half_pos (exp_pos _)
  have hc1 : c ≤ 1 := by dsimp [c]; linarith [exp_le_one_iff.mpr (by norm_num : (-1:ℝ) ≤ 0)]
  by_cases hu : |u| ≤ 1
  · exact (mul_nonpos_of_nonneg_of_nonpos hc.le (sub_nonpos.mpr hu)).trans (loss_nonneg _ _)
  have hu1 : 1 < |u| := lt_of_not_ge hu
  by_cases hq : |q| ≤ 1
  · have h := loss_uniform (by norm_num : 0 ≤ (1:ℝ)) hq ((1+|q|)*u)
    rw [abs_mul,abs_of_nonneg (by positivity : 0 ≤ 1+|q|)] at h
    have he : |u| ≤ (1+|q|)*|u| := by nlinarith [mul_nonneg (abs_nonneg q) (abs_nonneg u)]
    exact (mul_le_mul_of_nonneg_left (sub_le_sub_right he 1) hc.le).trans h
  have hq1 : 1 < |q| := lt_of_not_ge hq
  have hq0 : q ≠ 0 := by intro he; simp [he] at hq1; linarith
  let w := q*((1+|q|)*u)
  have hw : |w|-1 ≤ exp w-1-w := by
    by_cases h0 : 0 ≤ w
    · rw [abs_of_nonneg h0]
      nlinarith [quadratic_le_exp_of_nonneg h0,sq_nonneg (w-1)]
    · rw [abs_of_nonpos (le_of_not_ge h0)]
      linarith [exp_pos w]
  have hq2 : 1 ≤ q^2 := by rw [← sq_abs]; nlinarith
  have hh : q^2*(|u|-1) ≤ |w|-1 := by
    have he : |w| = |q| *(1+|q|)*|u| := by
      dsimp [w]; rw [abs_mul,abs_mul,abs_of_nonneg (by positivity : 0 ≤ 1+|q|)]; ring
    rw [he,← sq_abs] at *
    nlinarith [mul_nonneg (abs_nonneg q) (abs_nonneg u)]
  have h := (le_div_iff₀ (sq_pos_of_ne_zero hq0)).mpr (show (|u|-1)*q^2 ≤ exp w-1-w by linarith)
  have he : loss q ((1+|q|)*u) = (exp w-1-w)/q^2 := by simp [loss,hq0,w]
  rw [he]
  exact (by nlinarith [mul_nonneg (sub_nonneg.mpr hc1) (sub_nonneg.mpr hu1.le)] :
    c*(|u|-1) ≤ |u|-1).trans h


theorem scaled_density_upper {C : ℝ} (hC : ∀ q : ℝ, peak q+log (1+|q|) ≤ C)
    {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    logDensity y p ≤ C-log (p 1*(1+|p 2|)) -
      (exp (-1)/2)*(|y-p 0|/(p 1*(1+|p 2|))-1) := by
  have hs : 0 < p 1 := hp
  let d := p 1*(1+|p 2|)
  have hd : 0 < d := by dsimp [d]; positivity
  have he : (1+|p 2|)*((y-p 0)/d)=(y-p 0)/p 1 := by
    dsimp [d]
    field_simp [show 1+|p 2| ≠ 0 by positivity]
  have h := scaled_loss_lower (p 2) ((y-p 0)/d)
  rw [he,regularLoss_eq,abs_div,abs_of_pos hd] at h
  unfold logDensity
  rw [log_density_eq hs]
  rw [show log (p 1*(1+|p 2|)) = log (p 1)+log (1+|p 2|) by
    exact log_mul hs.ne' (by positivity)]
  have hpEq : UnivariateML.Shape3GenGamma.peak (p 2) = peak (p 2) := by
    unfold Asymptotics.GenGamma.peak UnivariateML.Shape3GenGamma.peak
    by_cases hq : p 2=0 <;> simp [UnivariateML.GenGammaTwoPoint.logDensity,hq,stirlingError,stirlingMain] <;> ring
  rw [hpEq]
  change _ ≤ _ at h
  dsimp [d] at h
  linarith [hC (p 2)]

/-- Uniform deterministic two-point ceiling, independently of shape, scale,
and location. The singularity is only logarithmic in the data separation. -/
theorem two_point_ceiling :
    ∃ A : ℝ, ∀ (p : Parameter), p ∈ domain → ∀ x y : ℝ, x ≠ y →
      logDensity x p+logDensity y p ≤ A-2*log |x-y| := by
  obtain ⟨C,hC⟩ := scaled_peak_bounded
  let c := exp (-1)/2
  have hc : 0 < c := half_pos (exp_pos _)
  refine ⟨2*C+2*c+2*log (2/c)-2,fun p hp x y hxy ↦ ?_⟩
  have hs : 0 < p 1 := hp
  let d := p 1*(1+|p 2|)
  have hd : 0 < d := by dsimp [d]; positivity
  have h₁ := scaled_density_upper hC hp x
  have h₂ := scaled_density_upper hC hp y
  have hdist : 0 < |x-y| := abs_pos.mpr (sub_ne_zero.mpr hxy)
  have ht : |x-y| ≤ |x-p 0|+|y-p 0| := by
    convert abs_sub (x-p 0) (y-p 0) using 1
    ring
  have ht' := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_right ht hd.le) hc.le
  rw [add_div] at ht'
  have hz := log_le_sub_one_of_pos (show 0 < c*|x-y|/(2*d) by positivity)
  rw [log_div (by positivity) (by positivity),log_mul hc.ne' hdist.ne',
    log_mul (by norm_num : (2:ℝ) ≠ 0) hd.ne'] at hz
  have hz' : log (2/c) = log 2-log c := log_div (by norm_num) hc.ne'
  have hlin : 2*log c+2*log |x-y|-2*log 2-2*log d ≤ c*|x-y|/d-2 := by
    have he : c*|x-y|/(2*d) = (c*(|x-y|/d))/2 := by ring
    rw [he] at hz
    rw [mul_div_assoc]
    linarith
  change logDensity x p ≤ C-log d-c*(|x-p 0|/d-1) at h₁
  change logDensity y p ≤ C-log d-c*(|y-p 0|/d-1) at h₂
  rw [mul_add] at ht'
  rw [mul_sub] at h₁ h₂
  rw [← mul_div_assoc] at ht'
  linarith

end Asymptotics.GenGamma
