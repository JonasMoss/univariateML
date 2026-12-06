module
public import Asymptotics.Basic.Model
public import PaperLib.Probability.CentralLimitTheorem.LindebergFeller
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftRareBumpCLT
variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- Lyapunov CLT for nonnegative shrinking perturbations; no uniform
pointwise bound is imposed on the log-density bumps. -/
theorem centered_limit (sample : IIDSample P ν) (g : ℕ→X→ℝ)
    (hg : ∀ n,Measurable (g n)) (h0 : ∀ n x,0≤g n x)
    (hi : ∀ n,Integrable (fun x ↦ g n x^3) ν)
    (h2 : ∀ n,MemLp (g n) 2 ν)
    {I : ℝ} (hI : 0<I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,g n x^2 ∂ν)) atTop (𝓝 I))
    (h3 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,g n x^3 ∂ν)) atTop (𝓝 0))
    (hm : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,g n x ∂ν)^2) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ ∑ j∈Finset.range n,(g n (sample.obs j ω)-(∫ x,g n x ∂ν)))
      atTop id (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  let m (n : ℕ) := ∫ x,g n x ∂ν
  let f (n : ℕ) (x : X) := g n x-m n
  let D (n j : ℕ) (ω : Ω) := f n (sample.obs j ω)
  have hm0 (n : ℕ) : 0≤m n := integral_nonneg (h0 n)
  have hf (n : ℕ) : Measurable (f n) := (hg n).sub_const _
  have hf2 (n : ℕ) : MemLp (f n) 2 ν := (h2 n).sub (memLp_const _)
  have hM : Tendsto m atTop (𝓝 0) := by
    have H := hm.mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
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
    exact sqrt_sq (hm0 n)
  have hm3 : Tendsto (fun n : ℕ ↦ (n:ℝ)*m n^3) atTop (𝓝 0) := by
    have H := hm.mul hM
    rw [mul_zero] at H
    apply H.congr
    intro n
    change (n:ℝ)*m n^2*m n=_
    ring
  have hb (n : ℕ) (x : X) : |f n x|^3≤4*(g n x^3+m n^3) := by
    have h := (abs_sub _ _).trans (by rw [abs_of_nonneg (h0 n x),abs_of_nonneg (hm0 n)] : |g n x|+|m n|≤g n x+m n)
    have H := pow_le_pow_left₀ (abs_nonneg _) h 3
    apply H.trans
    nlinarith only [mul_nonneg (add_nonneg (h0 n x) (hm0 n)) (sq_nonneg (g n x-m n))]
  have hf3 (n : ℕ) : Integrable (fun x ↦ |f n x|^3) ν := by
    apply (((hi n).add (integrable_const (m n^3))).const_mul 4).mono'
      ((continuous_abs.measurable.comp (hf n)).pow_const 3).aestronglyMeasurable
    exact ae_of_all _ fun x ↦ by change ‖|f n x|^3‖≤4*(g n x^3+m n^3); rw [Real.norm_of_nonneg (pow_nonneg (abs_nonneg _) _)]; exact hb n x
  have hF3 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,|f n x|^3 ∂ν)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (h:=fun n : ℕ ↦ 4*((n:ℝ)*(∫ x,g n x^3 ∂ν)+(n:ℝ)*m n^3))
    · simpa using (h3.add hm3).const_mul 4
    · exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun x ↦ pow_nonneg (abs_nonneg _) _)
    · apply Eventually.of_forall
      intro n
      have H := integral_mono (hf3 n) (((hi n).add (integrable_const (m n^3))).const_mul 4) (hb n)
      rw [integral_const_mul] at H
      change _≤4*(∫ x,g n x^3+m n^3 ∂ν) at H
      rw [integral_add (hi n) (integrable_const _),integral_const] at H
      simp only [probReal_univ,one_smul] at H
      have h := mul_le_mul_of_nonneg_left H (Nat.cast_nonneg (α:=ℝ) n)
      nlinarith only [h]
  have hFmean (n : ℕ) : (∫ x,f n x ∂ν)=0 := by
    unfold f
    rw [integral_sub ((h2 n).integrable (by norm_num)) (integrable_const _),integral_const]
    simp [m]
  have hFvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,f n x^2 ∂ν)) atTop (𝓝 I) := by
    have H := hvar.sub hm
    rw [sub_zero] at H
    apply H.congr
    intro n
    have he (x : X) : f n x^2=g n x^2+m n^2-2*m n*g n x := by unfold f; ring
    simp_rw [he]
    have hI := (h2 n).integrable (by norm_num)
    rw [integral_sub (f:=fun x ↦ g n x^2+m n^2) ((h2 n).integrable_sq.add (integrable_const _)) (hI.const_mul _),
      integral_add (h2 n).integrable_sq (integrable_const _),integral_const_mul,integral_const]
    simp [m]
    ring
  have hDm (n j : ℕ) : AEMeasurable (D n j) P := (hf n).comp_aemeasurable (sample.law j).aemeasurable
  have hD3 (n j : ℕ) : (∫ ω,|D n j ω|^3 ∂P)=(∫ x,|f n x|^3 ∂ν) := by
    unfold D
    have h : Measurable (fun x ↦ |f n x|^3) := (continuous_abs.measurable.comp (hf n)).pow_const 3
    rw [← integral_map (sample.law j).aemeasurable h.aestronglyMeasurable,(sample.law j).map_eq]
  have hD2 (n j : ℕ) : (∫ ω,D n j ω^2 ∂P)=(∫ x,f n x^2 ∂ν) := by
    unfold D
    rw [← integral_map (sample.law j).aemeasurable ((hf n).pow_const 2).aestronglyMeasurable,(sample.law j).map_eq]
  apply tendstoInDistribution_sum_of_lyapunov (X:=D) (k:=id) (δ:=1) (v:=I.toNNReal) (P:=fun _ ↦ P) (by norm_num)
  · intro n j hj
    exact (hDm n j).aestronglyMeasurable
  · intro n j hj
    norm_num [Real.rpow_natCast]
    have H : Integrable (fun x ↦ |f n x|^3) (P.map (sample.obs j)) := by rw [(sample.law j).map_eq]; exact hf3 n
    exact H.comp_aemeasurable (sample.law j).aemeasurable
  · simpa only [id_eq,show (2:ℝ)+1=3 by norm_num,show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast,hD3,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul] using hF3
  · intro n
    exact iIndepFun.precomp (g:=(Subtype.val : Finset.range n → ℕ)) Subtype.val_injective (sample.independent.comp (fun _ ↦ f n) (fun _ ↦ hf n))
  · intro n j hj
    unfold D
    rw [← integral_map (sample.law j).aemeasurable (hf n).aestronglyMeasurable,(sample.law j).map_eq,hFmean]
  · rw [Real.coe_toNNReal _ hI.le]
    simpa [hD2,Finset.sum_const,nsmul_eq_mul] using hFvar
  · exact ⟨aemeasurable_id,Measure.map_id⟩

#print axioms centered_limit
end Asymptotics.LeftRareBumpCLT
