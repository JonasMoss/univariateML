module
public import Asymptotics.Families.LeftHuberNormalNoise
public import Asymptotics.Families.CuspLocalExperiment
import all UnivariateML.Family.LocScaleHuber
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftHuberNormalExperiment
open LeftHuberNormalMoments LeftHuberNormalNoise
open UnivariateML.Huber UnivariateML.LocScaleHuber

theorem exp_positive_remainder : ∃ C>0,∀ t≥0, 0≤exp t-1-t-t^2/2 ∧
    exp t-1-t-t^2/2≤C*t^3*exp t := by
  obtain ⟨C,hC⟩ := (Real.exp_sub_sum_range_isBigO_pow 3).exists_nonneg
  obtain ⟨δ,hδ,hE⟩ := Metric.mem_nhds_iff.mp hC.2.bound
  refine ⟨C+δ⁻¹^3,by positivity [hC.1],?_⟩
  intro t ht
  have h := Real.sum_le_exp_of_nonneg ht 3
  norm_num [Finset.sum_range_succ] at h
  have h0 : 0≤exp t-1-t-t^2/2 := by linarith
  refine ⟨h0,?_⟩
  by_cases htδ : t<δ
  · have H := hE (show t∈Metric.ball (0:ℝ) δ by simpa [Real.dist_eq,abs_of_nonneg ht] using htδ)
    change ‖exp t-∑ i∈Finset.range 3,t^i/i.factorial‖≤C*‖t^3‖ at H
    norm_num [Finset.sum_range_succ,Real.norm_eq_abs,abs_pow,abs_of_nonneg ht] at H
    have he : exp t-(1+t+t^2/2)=exp t-1-t-t^2/2 := by ring
    rw [he,abs_of_nonneg h0] at H
    have h' : C≤(C+δ⁻¹^3)*exp t := by
      apply le_trans (show C≤C+δ⁻¹^3 from le_add_of_nonneg_right (by positivity))
      exact le_mul_of_one_le_right (show 0≤C+δ⁻¹^3 by positivity [hC.1]) (one_le_exp_iff.mpr ht)
    exact H.trans (by nlinarith only [mul_le_mul_of_nonneg_right h' (pow_nonneg ht 3)])
  · have hD : 1≤δ⁻¹^3*t^3 := by
      rw [← mul_pow]
      exact one_le_pow₀ (by rw [inv_mul_eq_div]; exact (one_le_div hδ).mpr (le_of_not_gt htδ))
    have h' : 1≤(C+δ⁻¹^3)*t^3 := by nlinarith [mul_nonneg hC.1 (pow_nonneg ht 3)]
    exact (show exp t-1-t-t^2/2≤exp t by nlinarith [sq_nonneg t]).trans
      (by simpa using mul_le_mul_of_nonneg_right h' (exp_pos t).le)

theorem loss_identity {c : ℝ} (hc : 0<c) (z : ℝ) :
    rho c z=z^2/2-bump c z := by
  rw [rho_eq_piecewise hc.le]
  unfold bump
  by_cases h : |z|≤c
  · rw [if_pos h,max_eq_right (sub_nonpos.mpr h)]
    ring
  · rw [if_neg h,max_eq_left (sub_nonneg.mpr (le_of_not_ge h))]
    nlinarith [sq_abs z]

noncomputable def Z (c : ℝ) := ∫ z,exp (bump c z) ∂gaussianReal 0 1

theorem normalizer_identity {c : ℝ} (hc : 0<c) :
    Z c=normalizer c/sqrt (2*π) := by
  rw [Z,integral_gaussianReal_eq_integral_smul (by norm_num)]
  have he (z : ℝ) : gaussianPDFReal 0 1 z • exp (bump c z)=
      (1/sqrt (2*π))*HuberRegular.kernel c z := by
    rw [smul_eq_mul,gaussianPDFReal,NNReal.coe_one,sub_zero,HuberRegular.kernel,loss_identity hc]
    rw [mul_assoc,← exp_add]
    congr 2 <;> ring
  simp_rw [he,integral_const_mul,HuberRegular.kernel_integral hc]
  ring

theorem Z_pos {c : ℝ} (hc : 0<c) : 0<Z c := by
  rw [normalizer_identity hc]
  exact div_pos (normalizer_pos hc) (sqrt_pos.mpr (by positivity [Real.pi_pos]))

theorem integral_exp_remainder {c : ℝ} (hc : 0<c) {C : ℝ} (hC : 0<C)
    (hR : ∀ t≥0,0≤exp t-1-t-t^2/2 ∧ exp t-1-t-t^2/2≤C*t^3*exp t) :
    0≤Z c-1-(∫ z,bump c z ∂gaussianReal 0 1)-(∫ z,bump c z^2 ∂gaussianReal 0 1)/2 ∧
    Z c-1-(∫ z,bump c z ∂gaussianReal 0 1)-(∫ z,bump c z^2 ∂gaussianReal 0 1)/2≤
      C*(∫ z,bump c z^3*exp (bump c z) ∂gaussianReal 0 1) := by
  have hI : Integrable (fun z ↦ exp (bump c z)) (gaussianReal 0 1) :=
    Integrable.of_integral_ne_zero (Z_pos hc).ne'
  have hB := bump_memLp hc
  have h1 := hB.integrable (by norm_num)
  have h2 := hB.integrable_sq
  have h3 := moment_integrable hc le_rfl (by norm_num : 0<3)
  let f (z : ℝ) := exp (bump c z)-1-bump c z-bump c z^2/2
  have hf : Integrable f (gaussianReal 0 1) := (((hI.sub (integrable_const _)).sub h1).sub (h2.div_const 2))
  have h0 : 0≤∫ z,f z ∂gaussianReal 0 1 := integral_nonneg fun z ↦ (hR _ (by unfold bump; positivity)).1
  have hU : (∫ z,f z ∂gaussianReal 0 1)≤∫ z,C*(bump c z^3*exp (bump c z)) ∂gaussianReal 0 1 := by
    apply integral_mono hf (by simpa using h3.const_mul C)
    intro z
    exact (hR _ (by unfold bump; positivity)).2.trans_eq (by ring)
  have he : (∫ z,f z ∂gaussianReal 0 1)=Z c-1-(∫ z,bump c z ∂gaussianReal 0 1)-(∫ z,bump c z^2 ∂gaussianReal 0 1)/2 := by
    unfold f
    rw [integral_sub (f:=fun z ↦ exp (bump c z)-1-bump c z) ((hI.sub (integrable_const _)).sub h1) (h2.div_const 2),
      integral_sub (f:=fun z ↦ exp (bump c z)-1) (hI.sub (integrable_const _)) h1,integral_sub hI (integrable_const _),integral_div,integral_const]
    simp [Z]
  rw [he] at h0 hU
  rw [integral_const_mul] at hU
  exact ⟨h0,hU⟩

theorem drift_limit (c : ℕ→ℝ) (hc0 : ∀ n,0<c n) (hc : Tendsto c atTop atTop)
    {r : ℝ} (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*((∫ z,bump (c n) z ∂gaussianReal 0 1)-log (Z (c n)))) atTop
      (𝓝 (-info r/2)) := by
  let m (n : ℕ) := ∫ z,bump (c n) z ∂gaussianReal 0 1
  let q (n : ℕ) := ∫ z,bump (c n) z^2 ∂gaussianReal 0 1
  let e (n : ℕ) := Z (c n)-1-m n-q n/2
  obtain ⟨C,hC,hR⟩ := exp_positive_remainder
  have he : Tendsto (fun n : ℕ ↦ (n:ℝ)*e n) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun n : ℕ ↦ C*((n:ℝ)*(∫ z,bump (c n) z^3*exp (bump (c n) z) ∂gaussianReal 0 1)))
    · simpa using (scaled_third c hc (d:=1) le_rfl hscale).const_mul C
    · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_exp_remainder (hc0 n) hC hR).1
    · apply Eventually.of_forall
      intro n
      have H := (integral_exp_remainder (hc0 n) hC hR).2
      have H' := mul_le_mul_of_nonneg_left H (Nat.cast_nonneg (α:=ℝ) n)
      unfold e m q
      nlinarith only [H']
  have hq := scaled_second c hc hscale
  have hm2 := scaled_mean_square c hc hscale
  have hN0 := tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hm0 : Tendsto m atTop (𝓝 0) := by
    have H := hm2.mul hN0
    rw [mul_zero] at H
    have H' : Tendsto (fun n ↦ (m n)^2) atTop (𝓝 0) := by
      apply H.congr'
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      change (n:ℝ)*m n^2*(n:ℝ)⁻¹=m n^2
      field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']
    have Hs := continuous_sqrt.continuousAt.tendsto.comp H'
    rw [sqrt_zero] at Hs
    apply Hs.congr
    intro n
    exact sqrt_sq (integral_nonneg fun z ↦ by unfold bump; positivity)
  have hR0 : Tendsto (fun n ↦ Z (c n)-1-m n) atTop (𝓝 0) := by
    have H := ((hq.div_const 2).add he).mul hN0
    simp only [add_zero,mul_zero] at H
    apply H.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change (((n:ℝ)*q n)/2+(n:ℝ)*e n)*(n:ℝ)⁻¹=_
    unfold e
    field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']
    ring
  have hR : Tendsto (fun n : ℕ ↦ (n:ℝ)*(Z (c n)-1-m n)) atTop (𝓝 (info r/2)) := by
    have H := (hq.div_const 2).add he
    simp only [add_zero] at H
    apply H.congr
    intro n
    change (n:ℝ)*q n/2+(n:ℝ)*e n=_
    unfold e
    ring
  have hz0 : Tendsto (fun n ↦ Z (c n)-1) atTop (𝓝 0) := by
    have H := hR0.add hm0
    rw [add_zero] at H
    apply H.congr
    intro n
    simp
  have hz2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(Z (c n)-1)^2) atTop (𝓝 0) := by
    have H := ((hR.mul hR0).add hm2).add ((hR.mul hm0).const_mul 2)
    simp only [mul_zero,zero_add,add_zero] at H
    apply H.congr
    intro n
    change (n:ℝ)*(Z (c n)-1-m n)*(Z (c n)-1-m n)+(n:ℝ)*m n^2+
      2*((n:ℝ)*(Z (c n)-1-m n)*m n)=_
    ring
  have hlog : Tendsto (fun n : ℕ ↦ (n:ℝ)*(log (Z (c n))-(Z (c n)-1))) atTop (𝓝 0) := by
    apply tendsto_zero_iff_norm_tendsto_zero.mpr
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun n : ℕ ↦ (n:ℝ)*(Z (c n)-1)^2/(1-|Z (c n)-1|))
    · have H := hz2.div (hz0.abs.const_sub 1) (by norm_num)
      change Tendsto (fun n : ℕ ↦ (n:ℝ)*(Z (c n)-1)^2/(1-|Z (c n)-1|)) _ _ at H
      simpa using H
    · exact Eventually.of_forall fun _ ↦ norm_nonneg _
    · filter_upwards [hz0.abs.eventually (Iio_mem_nhds (by norm_num : |(0:ℝ)|<1))] with n hn
      have H := abs_log_sub_add_sum_range_le (x:=-(Z (c n)-1)) (by rw [abs_neg]; exact hn) 1
      norm_num [Finset.sum_range_succ,abs_neg] at H
      rw [show 1-Z (c n)=-(Z (c n)-1) by ring,neg_sq,abs_neg] at H
      rw [norm_mul,Real.norm_of_nonneg (Nat.cast_nonneg _),Real.norm_eq_abs]
      have he : log (Z (c n))-(Z (c n)-1)=-(Z (c n)-1)+log (Z (c n)) := by ring
      rw [he]
      exact (mul_le_mul_of_nonneg_left H (Nat.cast_nonneg _)).trans_eq (by ring)
  have H := hR.neg.sub hlog
  simp only [sub_zero] at H
  rw [show -(info r/2)= -info r/2 by ring] at H
  apply H.congr
  intro n
  change -((n:ℝ)*(Z (c n)-1-m n))-(n:ℝ)*(log (Z (c n))-(Z (c n)-1))=_
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Actual normalized likelihood-ratio limit at the moving normal tail
scale with location and Gaussian scale fixed. -/
theorem likelihood_ratio_limit (c : ℕ→ℝ) (hc0 : ∀ n,0<c n) (hc : Tendsto c atTop atTop)
    {r : ℝ} (hr : 0<r) (hscale : Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(c n)^2/2)/(c n)^5) atTop (𝓝 r))
    (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (fun n ω ↦ ∑ j∈Finset.range n,
      (bump (c n) (sample.obs j ω)-log (normalizer (c n)/sqrt (2*π))))
      atTop (fun z : ℝ ↦ z-info r/2) (fun _ ↦ P) (gaussianReal 0 (info r).toNNReal) := by
  have hN := centered_tail_limit c hc0 hc hr hscale sample
  have hD := drift_limit c hc0 hc hscale
  have hM : TendstoInMeasure P (fun (n:ℕ) (_:Ω) ↦ (n:ℝ)*((∫ z,bump (c n) z ∂gaussianReal 0 1)-log (Z (c n))))
      atTop (fun _ ↦ -info r/2) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hD)
  have H := hN.add_of_tendstoInMeasure_const hM (fun _ ↦ aemeasurable_const)
  exact H.congr (fun n ↦ ae_of_all _ fun ω ↦ by
    simp only [Pi.add_apply,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,normalizer_identity (hc0 n)]
    ring) (ae_of_all _ fun z ↦ by simp; ring)

#print axioms likelihood_ratio_limit
end Asymptotics.LeftHuberNormalExperiment
