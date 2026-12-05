module

public import Asymptotics.Families.CuspLocalExperiment

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Cusp

variable {Ω X ι : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [Fintype ι]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A finite collection of local contrasts has a Gaussian limit on
every nondegenerate linear projection. The pairwise kernel is supplied
by the actual rescaled contrast covariance theorem, not a fixed score. -/
theorem finite_projection_gaussian (sample : IIDSample P ν)
    (D : ℕ→ι→X→ℝ) (hm : ∀ n t, Measurable (D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (C : ι→ι→ℝ) (hc : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (D n t x) ∂ν)=1)
    (a : ι→ℝ) {I : ℝ} (hI : 0<I) (hIC : I=∑ s,∑ t,a s*a t*C s t) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n, D n t (sample.obs i w)))
      atTop (fun z : ℝ ↦ z- (∑ t,a t*C t t)/2) (fun _ ↦ P) (gaussianReal 0 I.toNNReal) := by
  classical
  let F (n : ℕ) (x : X) := ∑ t,a t*D n t x
  have hFm (n : ℕ) : Measurable (F n) :=
    Finset.measurable_fun_sum _ fun t _ ↦ (hm n t).const_mul _
  have hF2 (n : ℕ) : MemLp (F n) 2 ν :=
    memLp_finsetSum _ fun t _ ↦ (h2 n t).const_mul _
  have hC0 (t : ι) : 0≤C t t := by
    apply ge_of_tendsto (hc t t)
    exact Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg n) (integral_nonneg fun x ↦ mul_self_nonneg _)
  have hM (t : ι) : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n t x ∂ν) atTop (𝓝 (-C t t/2)) :=
    normalized_row_mean (hC0 t) (fun n ↦ D n t) (fun n ↦ h2 n t)
      (by simpa [pow_two] using hc t t) B hB (hb.mono fun _ h x ↦ h t x) (Eventually.of_forall fun n ↦ hnorm n t)
  have hE : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x ∂ν) atTop (𝓝 (-(∑ t,a t*C t t)/2)) := by
    have H := tendsto_finsetSum Finset.univ (fun t _ ↦ (hM t).const_mul (a t))
    have he : (∑ t,a t*(-C t t/2))= -(∑ t,a t*C t t)/2 := by
      rw [← Finset.sum_neg_distrib,Finset.sum_div]
      apply Finset.sum_congr rfl
      intro t _
      ring
    rw [he] at H
    apply H.congr
    intro n
    unfold F
    rw [integral_finsetSum _ (fun t _ ↦ ((h2 n t).integrable (by norm_num)).const_mul _)]
    simp_rw [integral_const_mul,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro t _
    ring
  have hsq (n : ℕ) : (∫ x,(F n x)^2 ∂ν) = ∑ s,∑ t,a s*a t*(∫ x,D n s x*D n t x ∂ν) := by
    have he (x : X) : (F n x)^2=∑ s,∑ t,a s*a t*(D n s x*D n t x) := by
      unfold F
      rw [pow_two,Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro s _
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro t _
      ring
    simp_rw [he]
    have H := integral_finsetSum Finset.univ (fun s _ ↦ integrable_finsetSum Finset.univ (fun t _ ↦ ((h2 n s).integrable_mul (h2 n t)).const_mul (a s*a t)))
    simp only [Pi.mul_apply] at H
    rw [H]
    apply Finset.sum_congr rfl
    intro s _
    have H2 := integral_finsetSum Finset.univ (fun t _ ↦ ((h2 n s).integrable_mul (h2 n t)).const_mul (a s*a t))
    simp only [Pi.mul_apply] at H2
    rw [H2]
    simp_rw [integral_const_mul]
  have hFvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(F n x)^2 ∂ν) atTop (𝓝 I) := by
    have H := tendsto_finsetSum Finset.univ (fun s _ ↦ tendsto_finsetSum Finset.univ
      (fun t _ ↦ (hc s t).const_mul (a s*a t)))
    rw [← hIC] at H
    apply H.congr
    intro n
    rw [hsq,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro s _
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro t _
    ring
  have hE2 : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,F n x ∂ν)^2) atTop (𝓝 0) := by
    have H := (hE.pow 2).mul (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ)))
    rw [mul_zero] at H
    apply H.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    dsimp only [Function.comp_apply]
    field_simp [show (n:ℝ)≠0 by exact_mod_cast hn.ne']
  have hV : Tendsto (fun n : ℕ ↦ (n:ℝ)*Var[F n;ν]) atTop (𝓝 I) := by
    have H := hFvar.sub hE2
    rw [sub_zero] at H
    apply H.congr
    intro n
    rw [variance_eq_sub (hF2 n)]
    simp only [Pi.pow_apply]
    ring
  let K (n : ℕ) := (∑ t,|a t|)*B n
  have hK : Tendsto K atTop (𝓝 0) := by simpa [K] using hB.const_mul (∑ t,|a t|)
  have hKb : ∀ᶠ n in atTop, ∀ x, |F n x|≤K n := by
    filter_upwards [hb] with n hn x
    unfold F K
    calc
      _ ≤ ∑ t,|a t*D n t x| := Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ t,|a t| *B n := Finset.sum_le_sum fun t _ ↦ by rw [abs_mul]; exact mul_le_mul_of_nonneg_left (hn t x) (abs_nonneg _)
      _ = _ := by rw [Finset.sum_mul]
  have hC := local_contrast_centered_clt sample F hFm hF2 hI hV K hK hKb
  have hME : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*∫ x,F n x ∂ν) atTop
      (fun _ ↦ -(∑ t,a t*C t t)/2) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hE)
  have H := hC.add_of_tendstoInMeasure_const hME (fun _ ↦ aemeasurable_const)
  refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ by simp; ring)
  simp only [Pi.add_apply,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,sub_add_cancel]
  unfold F
  rw [Finset.sum_comm]
  apply Finset.sum_congr rfl
  intro t _
  rw [Finset.mul_sum]

end Asymptotics.Cusp
end
