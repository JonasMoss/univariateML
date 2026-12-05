module

public import Asymptotics.Families.CuspNormalizedContrast
public import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Cusp

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- The triangular row log-contrast CLT, using uniform smallness
instead of square-integrability of a fixed location score. The
variance is allowed to depend on the local-index displacement. -/
theorem local_contrast_centered_clt (sample : IIDSample P ν)
    (D : ℕ → X → ℝ) (hm : ∀ n, Measurable (D n)) (h2 : ∀ n, MemLp (D n) 2 ν)
    {I : ℝ} (hI : 0<I)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*Var[D n;ν]) atTop (𝓝 I))
    (B : ℕ → ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ x, |D n x|≤B n) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,
      (D n (sample.obs i w)-∫ x,D n x ∂ν)) atTop id (fun _ ↦ P)
      (gaussianReal 0 I.toNNReal) := by
  let E (n : ℕ) := ∫ x,D n x ∂ν
  let Z (n : ℕ) (x : X) := sqrt (n:ℝ)/sqrt I*(D n x-E n)
  let Y (n i : ℕ) (w : Ω) := Z n (sample.obs i w)
  have hZ (n : ℕ) : Measurable (Z n) := ((hm n).sub_const _).const_mul _
  have hZi (n : ℕ) : MemLp (Z n) 2 ν := ((h2 n).sub (memLp_const _)).const_mul _
  have hZ0 (n : ℕ) : (∫ x,Z n x ∂ν)=0 := by
    unfold Z E
    rw [integral_const_mul,integral_sub ((h2 n).integrable (by norm_num)) (integrable_const _),integral_const]
    simp
  have hV (n : ℕ) : (∫ x,Z n x^2 ∂ν)=(n:ℝ)*Var[D n;ν]/I := by
    simp only [Z,mul_pow,integral_const_mul]
    rw [div_pow,sq_sqrt (Nat.cast_nonneg n),sq_sqrt hI.le,variance_eq_integral (hm n).aemeasurable]
    unfold E
    ring
  have hY2 (n : ℕ) : MemLp (Y n 0) 2 P := by
    exact (show MemLp (Z n) 2 (P.map (sample.obs 0)) by rw [(sample.law 0).map_eq]; exact hZi n).comp_of_map (sample.law 0).aemeasurable
  have hY0 (n : ℕ) : (∫ w,Y n 0 w ∂P)=0 := by
    change (∫ w,Z n (sample.obs 0 w) ∂P)=0
    rw [← integral_map (sample.law 0).aemeasurable (hZ n).aestronglyMeasurable,(sample.law 0).map_eq,hZ0]
  have hYvar : Tendsto (fun n ↦ ∫ w,Y n 0 w^2 ∂P) atTop (𝓝 1) := by
    have h := hvar.div_const I
    rw [div_self hI.ne'] at h
    apply h.congr
    intro n
    change _ = ∫ w,Z n (sample.obs 0 w)^2 ∂P
    rw [← integral_map (sample.law 0).aemeasurable ((hZ n).pow_const 2).aestronglyMeasurable,
      (sample.law 0).map_eq,hV]
  let K := fun n ↦ 2*B n/sqrt I
  have hK : Tendsto K atTop (𝓝 0) := by
    simpa [K] using (hB.const_mul 2).div_const (sqrt I)
  have hbound : ∀ᶠ n in atTop, ∀ w, |Uniform.scale n*Y n 0 w|≤K n := by
    filter_upwards [hb,eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hnpos : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (Nat.cast_pos.mpr hn0)
    have hE : |E n|≤B n := by
      calc
        _ ≤ ∫ x,|D n x| ∂ν := abs_integral_le_integral_abs
        _ ≤ ∫ _ : X,B n ∂ν := integral_mono ((h2 n).integrable (by norm_num)).abs (integrable_const _) hn
        _ = _ := by simp
    intro w
    have he : Uniform.scale n*Y n 0 w=(D n (sample.obs 0 w)-E n)/sqrt I := by
      unfold Uniform.scale Y Z
      field_simp [hnpos.ne']
    rw [he,abs_div,abs_of_pos (sqrt_pos_of_pos hI)]
    apply (div_le_div_of_nonneg_right _ (sqrt_nonneg I))
    exact (abs_sub _ _).trans (by linarith [hn (sample.obs 0 w),hE] : _ ≤ 2*B n)
  have H := Endpoint.bounded_row_scalar_clt Y
    (fun n ↦ sample.independent.comp (fun _ ↦ Z n) (fun _ ↦ hZ n))
    (fun n i ↦ (sample.identDistrib i 0).comp (hZ n)) hY2 hY0 hYvar K hK hbound
  let A : ℝ→ℝ := fun x ↦ sqrt I*x
  have hA : Continuous A := continuous_const.mul continuous_id
  have hmap : (gaussianReal 0 1).map A=gaussianReal 0 I.toNNReal := by
    unfold A
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    rw [NNReal.coe_mul,NNReal.coe_one,mul_one,Real.coe_toNNReal _ hI.le]
    simp [sq_sqrt hI.le]
  have hlim := H.continuous_comp hA
  have hlim' : TendstoInDistribution (fun n w ↦ A (Uniform.scale n*∑ i ∈ Finset.range n,Y n i w))
      atTop id (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
    refine ⟨hlim.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(gaussianReal 0 1).map (A ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨(gaussianReal 0 I.toNNReal).map id,inferInstance⟩ := Subtype.ext (by simpa [Measure.map_id] using hmap)
    exact he ▸ hlim.tendsto
  refine hlim'.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  by_cases hn : n=0
  · subst n; simp [A]
  · have hnpos : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))
    unfold A Uniform.scale Y Z
    rw [← Finset.mul_sum]
    field_simp [hnpos.ne',(sqrt_pos_of_pos hI).ne']
    <;> ring

/-- Each normalized likelihood ratio with uniformly small summands
has the Gaussian log-likelihood shift prescribed by its exact
second-moment coefficient. -/
theorem normalized_row_mean {I : ℝ} (hI : 0≤I)
    (D : ℕ → X → ℝ) (h2 : ∀ n, MemLp (D n) 2 ν)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n x)^2 ∂ν) atTop (𝓝 I))
    (B : ℕ → ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ x, |D n x|≤B n)
    (hnormal : ∀ᶠ n in atTop, (∫ x,exp (D n x) ∂ν)=1) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x ∂ν) atTop (𝓝 (-I/2)) := by
  let r (n : ℕ) := (sqrt (n:ℝ))⁻¹
  have hr : ∀ᶠ n in atTop, r n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact inv_ne_zero (sqrt_pos_of_pos (Nat.cast_pos.mpr hn)).ne'
  have hF : ∀ᶠ n in atTop, MemLp (fun x ↦ D n x/r n) 2 ν :=
    Eventually.of_forall fun n ↦ by
      simpa [div_eq_mul_inv,mul_comm] using (h2 n).const_mul (r n)⁻¹
  have hnorm : Tendsto (fun n ↦ ∫ x,(D n x/r n)^2 ∂ν) atTop (𝓝 I) := by
    apply hvar.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp only [div_pow,integral_div,r,inv_pow,sq_sqrt (Nat.cast_nonneg n)]
    field_simp
  have hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ x, |D n x|<ε := by
    intro ε hε
    filter_upwards [hb,hB.eventually (Iio_mem_nhds hε)] with n hn he x
    exact (hn x).trans_lt he
  have hMean := normalized_contrast_mean (ν:=ν) D r I hI hr hF hnorm hsmall hnormal
  have hMean' : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x ∂ν) atTop (𝓝 (-I/2)) := by
    apply hMean.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp only [r,inv_pow,sq_sqrt (Nat.cast_nonneg n),div_inv_eq_mul,mul_comm]
  exact hMean'

theorem local_contrast_gaussian {I : ℝ} (hI : 0<I) (sample : IIDSample P ν)
    (D : ℕ → X → ℝ) (hm : ∀ n, Measurable (D n)) (h2 : ∀ n, MemLp (D n) 2 ν)
    (hvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(D n x)^2 ∂ν) atTop (𝓝 I))
    (B : ℕ → ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ x, |D n x|≤B n)
    (hnormal : ∀ᶠ n in atTop, (∫ x,exp (D n x) ∂ν)=1) :
    TendstoInDistribution (fun n w ↦ ∑ i ∈ Finset.range n,D n (sample.obs i w))
      atTop (fun z : ℝ ↦ z-I/2) (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  let r (n : ℕ) := (sqrt (n:ℝ))⁻¹
  have hr : ∀ᶠ n in atTop, r n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact inv_ne_zero (sqrt_pos_of_pos (Nat.cast_pos.mpr hn)).ne'
  have hF : ∀ᶠ n in atTop, MemLp (fun x ↦ D n x/r n) 2 ν :=
    Eventually.of_forall fun n ↦ by
      simpa [div_eq_mul_inv,mul_comm] using (h2 n).const_mul (r n)⁻¹
  have hnorm : Tendsto (fun n ↦ ∫ x,(D n x/r n)^2 ∂ν) atTop (𝓝 I) := by
    apply hvar.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp only [div_pow,integral_div,r,inv_pow,sq_sqrt (Nat.cast_nonneg n)]
    field_simp
  have hsmall : ∀ ε>0, ∀ᶠ n in atTop, ∀ x, |D n x|<ε := by
    intro ε hε
    filter_upwards [hb,hB.eventually (Iio_mem_nhds hε)] with n hn he x
    exact (hn x).trans_lt he
  have hMean := normalized_contrast_mean (ν:=ν) D r I hI.le hr hF hnorm hsmall hnormal
  have hMean' : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n x ∂ν) atTop (𝓝 (-I/2)) := by
    apply hMean.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp only [r,inv_pow,sq_sqrt (Nat.cast_nonneg n),div_inv_eq_mul,mul_comm]
  have hM2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,D n x ∂ν)^2) atTop (𝓝 0) := by
    have H := (hMean'.pow 2).mul (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)))
    rw [mul_zero] at H
    apply H.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    dsimp only [Function.comp_apply]
    field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']
  have hV : Tendsto (fun n : ℕ ↦ (n:ℝ)*Var[D n;ν]) atTop (𝓝 I) := by
    have H := hvar.sub hM2
    rw [sub_zero] at H
    apply H.congr
    intro n
    rw [variance_eq_sub (h2 n)]
    simp only [Pi.pow_apply]
    ring
  have hC := local_contrast_centered_clt sample D hm h2 hI hV B hB hb
  have hM : TendstoInMeasure P (fun (n:ℕ) (_:Ω) ↦ (n:ℝ)*∫ x,D n x ∂ν)
      atTop (fun _ ↦ -I/2) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ hMean')
  have H := hC.add_of_tendstoInMeasure_const hM (fun _ ↦ aemeasurable_const)
  exact H.congr (fun n ↦ ae_of_all _ fun w ↦ by
    simp only [Pi.add_apply,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring) (ae_of_all _ fun z ↦ by simp; ring)


end Asymptotics.Cusp
end
