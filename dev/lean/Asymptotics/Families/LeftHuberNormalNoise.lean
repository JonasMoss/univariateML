module
public import Asymptotics.Families.LeftHuberNormalMoments
public import Asymptotics.Families.LeftRareBumpCLT
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal
namespace Asymptotics.LeftHuberNormalNoise
open LeftHuberNormalMoments

theorem moment_integrable {c d : ℝ} (hc : 0<c) (hd : d≤1) {k : ℕ} (hk : 0<k) :
    Integrable (fun z ↦ bump c z^k*exp (d*bump c z)) (gaussianReal 0 1) := by
  rw [gaussianReal_of_var_ne_zero _ (by norm_num : (1:ℝ≥0)≠0),
    integrable_withDensity_iff_integrable_smul' (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)]
  apply ((weighted_integrable hc hd hk).const_mul (1/sqrt (2*π))).congr
  apply ae_of_all
  intro z
  simp only [gaussianPDF,ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _),smul_eq_mul]
  simp only [gaussianPDFReal, NNReal.coe_one, sub_zero]
  unfold weighted
  rw [exp_add]
  ring

theorem bump_memLp {c : ℝ} (hc : 0<c) : MemLp (bump c) 2 (gaussianReal 0 1) := by
  apply (memLp_two_iff_integrable_sq (show AEStronglyMeasurable (bump c) _ from
    (show Continuous (bump c) by unfold bump; fun_prop).aestronglyMeasurable)).mpr
  simpa using moment_integrable (d:=0) hc zero_le_one (by norm_num : 0<2)

noncomputable def info (r : ℝ) := 12*r/sqrt (2*π)

theorem info_pos {r : ℝ} (hr : 0<r) : 0 < info r := by unfold info; positivity [Real.pi_pos]

theorem scaled_second (c : ℕ→ℝ) (hc : Tendsto c atTop atTop) {r : ℝ}
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ z,bump (c n) z^2 ∂gaussianReal 0 1)) atTop (𝓝 (info r)) := by
  have H := hscale.mul ((normal_moment_limit (d:=0) zero_le_one (by norm_num : 0<2)).comp hc)
  norm_num at H
  have he : r*(2/(sqrt 2*sqrt π)*6)=info r := by
    unfold info
    rw [sqrt_mul (by norm_num : 0≤(2:ℝ))]
    ring
  rw [he] at H
  apply H.congr'
  filter_upwards [hc.eventually (eventually_gt_atTop (0:ℝ))] with n hn
  field_simp [hn.ne']
  rw [exp_neg]
  field_simp [exp_ne_zero _]

theorem scaled_third (c : ℕ→ℝ) (hc : Tendsto c atTop atTop) {r d : ℝ} (hd : d≤1)
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ z,bump (c n) z^3*exp (d*bump (c n) z) ∂gaussianReal 0 1)) atTop (𝓝 0) := by
  have H := (hscale.mul ((normal_moment_limit hd (by norm_num : 0<3)).comp hc)).mul
    ((tendsto_inv_atTop_zero.comp hc).pow 2)
  simp only [zero_pow (by norm_num : 2≠0),mul_zero] at H
  apply H.congr'
  filter_upwards [hc.eventually (eventually_gt_atTop (0:ℝ))] with n hn
  norm_num [Function.comp_apply]
  field_simp [hn.ne']
  rw [exp_neg]
  field_simp [exp_ne_zero _]
  simp only [mul_comm (bump (c n) _) d]

theorem scaled_mean_square (c : ℕ→ℝ) (hc : Tendsto c atTop atTop) {r : ℝ}
    (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ z,bump (c n) z ∂gaussianReal 0 1)^2) atTop (𝓝 0) := by
  have he : Tendsto (fun n ↦ exp (-(c n)^2/2)) atTop (𝓝 0) := by
    have H := ((tendsto_pow_atTop (by norm_num : 2≠0)).comp hc).atTop_mul_const (by norm_num : 0<(1:ℝ)/2)
    apply (tendsto_exp_neg_atTop_nhds_zero.comp H).congr
    intro n
    change exp (-((c n)^2*(1/2)))=_
    congr 1
    ring
  have H := (hscale.mul (((normal_moment_limit (d:=0) zero_le_one (by norm_num : 0<1)).comp hc).pow 2)).mul
    (he.mul (tendsto_inv_atTop_zero.comp hc))
  simp only [mul_zero] at H
  apply H.congr'
  filter_upwards [hc.eventually (eventually_gt_atTop (0:ℝ))] with n hn
  norm_num [Function.comp_apply]
  field_simp [hn.ne']
  simp only [show -(c n)^2/2= -((c n)^2/2) by ring,exp_neg]
  field_simp [exp_ne_zero _]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The moving tail has a Gaussian, not bounded-intensity Poisson,
centered likelihood noise at the nondegenerate information scale. -/
theorem centered_tail_limit (c : ℕ→ℝ) (hc0 : ∀ n,0<c n) (hc : Tendsto c atTop atTop)
    {r : ℝ} (hr : 0<r) (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r))
    (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (fun n ω ↦ ∑ j∈Finset.range n,
      (bump (c n) (sample.obs j ω)-(∫ z,bump (c n) z ∂gaussianReal 0 1)))
      atTop id (fun _ ↦ P) (gaussianReal 0 (info r).toNNReal) := by
  apply LeftRareBumpCLT.centered_limit sample (fun n ↦ bump (c n))
    (fun n ↦ (show Continuous (bump (c n)) by unfold bump; fun_prop).measurable)
    (fun n z ↦ by unfold bump; positivity)
    (fun n ↦ by simpa using moment_integrable (d:=0) (hc0 n) zero_le_one (by norm_num : 0<3))
    (fun n ↦ bump_memLp (hc0 n)) (info_pos hr) (scaled_second c hc hscale)
  · simpa using scaled_third c hc (d:=0) zero_le_one hscale
  · exact scaled_mean_square c hc hscale

#print axioms centered_tail_limit
end Asymptotics.LeftHuberNormalNoise
