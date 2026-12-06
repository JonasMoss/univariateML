module

public import Asymptotics.Families.CuspCriticalLinearization
import all Asymptotics.Families.CuspCriticalLinearization
import all Asymptotics.Families.CuspFiniteDimensional

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.RateupDegenerateProjection
open Cusp

variable {Ω X ι : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [Fintype ι]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

/-- A zero-variance linear projection converges in probability to its deterministic drift. -/
theorem finite_projection_degenerate (sample : IIDSample P ν)
    (D : ℕ→ι→X→ℝ) (hm : ∀ n t, Measurable (D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (C : ι→ι→ℝ) (hc : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (B : ℕ→ℝ) (hB : Tendsto B atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ t x, |D n t x|≤B n)
    (hnorm : ∀ n t,(∫ x,exp (D n t x) ∂ν)=1)
    (a : ι→ℝ) {I : ℝ} (hI : I=0) (hIC : I=∑ s,∑ t,a s*a t*C s t) :
    TendstoInMeasure P (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n, D n t (sample.obs i w)))
      atTop (fun _ ↦ -(∑ t,a t*C t t)/2) := by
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
  let G (n : ℕ) (x : X) := sqrt (n:ℝ)*F n x
  have hG2 (n : ℕ) : MemLp (G n) 2 ν := (hF2 n).const_mul _
  have hGv : Tendsto (fun n ↦ ∫ x,G n x^2 ∂ν) atTop (𝓝 0) := by
    rw [hI] at hFvar
    simpa [G,mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul] using hFvar
  have hsmall := centered_normalized_row_small sample G (fun n ↦ (hFm n).const_mul _) hG2 hGv
  have hME : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n:ℝ)*∫ x,F n x ∂ν)
      atTop (fun _ ↦ -(∑ t,a t*C t t)/2) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hE)
  let U (n : ℕ) (w : Ω) := normalizedScore sample (fun x ↦ G n x-∫ y,G n y ∂ν) n w
  let V (n : ℕ) := (n:ℝ)*∫ x,F n x ∂ν
  let c := -(∑ t,a t*C t t)/2
  have H : TendstoInMeasure P (fun n w ↦ U n w + V n) atTop (fun _ ↦ c) := by
    rw [tendstoInMeasure_iff_dist] at hsmall hME ⊢
    intro ε hε
    have H := (hsmall (ε/2) (half_pos hε)).add (hME (ε/2) (half_pos hε))
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t:={w | ε/2≤dist (U n w) 0} ∪ {w | ε/2≤dist (V n) c}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hn
    have h1 : dist (U n w) 0 < ε/2 := not_le.mp fun h ↦ hn (Or.inl h)
    have h2 : dist (V n) c < ε/2 := not_le.mp fun h ↦ hn (Or.inr h)
    change ε≤dist (U n w+V n) c at hw
    rw [Real.dist_eq,sub_zero] at h1
    rw [Real.dist_eq] at h2 hw
    have h := abs_add_le (U n w) (V n-c)
    rw [← add_sub_assoc] at h
    linarith
  apply H.congr' _ (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply ae_of_all
  intro w
  have hs : 0<sqrt (n:ℝ) := sqrt_pos_of_pos (Nat.cast_pos.mpr hn)
  simp only [U,V,Pi.add_apply,normalizedScore,smul_eq_mul,G,integral_const_mul]
  simp_rw [← mul_sub,← Finset.mul_sum,← mul_assoc,inv_mul_cancel₀ hs.ne',one_mul]
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,sub_add_cancel]
  unfold F
  rw [Finset.sum_comm]
  apply Finset.sum_congr rfl
  intro t _
  rw [Finset.mul_sum]

end Asymptotics.RateupDegenerateProjection
end
