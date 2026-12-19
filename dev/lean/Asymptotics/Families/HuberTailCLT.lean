module

public import Asymptotics.Families.LeftRareBumpCLT

set_option linter.style.header false

/-! # Signed projections of unbounded rare contributions

The Lyapunov condition with exponent three is stable under finite
signed sums. Consequently, pairwise covariance convergence suffices
for a Gaussian limit for every projection, even at zero variance.

## Deviations

The observations in each row are iid. The third absolute moments
are required to be finite with their row sums tending to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.RareProjection
variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]

structure Small (ν : Measure X) (g : ℕ → X → ℝ) : Prop where
  meas : ∀ n, Measurable (g n)
  int : ∀ n, Integrable (fun x ↦ |g n x|^3) ν
  lim : Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x, |g n x|^3 ∂ν) atTop (𝓝 0)

variable {g h : ℕ → X → ℝ}

omit [IsProbabilityMeasure ν] in
theorem Small.add (hg : Small ν g) (hh : Small ν h) :
    Small ν (fun n x ↦ g n x + h n x) := by
  have hm (n : ℕ) := (hg.meas n).add (hh.meas n)
  have hb (n : ℕ) (x : X) :
      |g n x + h n x|^3 ≤ 4 * (|g n x|^3 + |h n x|^3) := by
    refine (pow_le_pow_left₀ (abs_nonneg _) (abs_add_le _ _) 3).trans ?_
    nlinarith only [mul_nonneg (add_nonneg (abs_nonneg (g n x)) (abs_nonneg (h n x)))
      (sq_nonneg (|g n x| - |h n x|))]
  have hi (n : ℕ) : Integrable (fun x ↦ |g n x + h n x|^3) ν := by
    refine (((hg.int n).add (hh.int n)).const_mul 4).mono'
      ((continuous_abs.measurable.comp (hm n)).pow_const 3).aestronglyMeasurable ?_
    filter_upwards with x
    rw [norm_of_nonneg (by positivity)]
    exact hb n x
  refine ⟨hm,hi,?_⟩
  have H := (hg.lim.add hh.lim).const_mul 4
  rw [zero_add,mul_zero] at H
  refine squeeze_zero (fun n ↦ mul_nonneg (Nat.cast_nonneg _) (integral_nonneg
    fun _ ↦ by positivity)) ?_ H
  intro n
  have h' := integral_mono (hi n) (((hg.int n).add (hh.int n)).const_mul 4) (hb n)
  simp only [Pi.add_apply] at h'
  rw [integral_const_mul,integral_add (hg.int n) (hh.int n)] at h'
  exact (mul_le_mul_of_nonneg_left h' (Nat.cast_nonneg n)).trans_eq (by ring)

omit [IsProbabilityMeasure ν] in
theorem Small.scale (hg : Small ν g) (a : ℝ) :
    Small ν (fun n x ↦ a * g n x) := by
  refine ⟨fun n ↦ (hg.meas n).const_mul _,fun n ↦ ?_,?_⟩
  · simp only [abs_mul,mul_pow]
    exact (hg.int n).const_mul _
  simp only [abs_mul,mul_pow,integral_const_mul]
  have H := hg.lim.const_mul (|a|^3)
  rw [mul_zero] at H
  exact H.congr fun n ↦ mul_left_comm _ _ _

theorem Small.center (hg : Small ν g)
    (hm : Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ x,g n x ∂ν)^2) atTop (𝓝 0)) :
    Small ν (fun n x ↦ g n x - (∫ z,g n z ∂ν)) := by
  let m (n : ℕ) := ∫ x,g n x ∂ν
  have hs : Tendsto (fun n ↦ m n ^ 2) atTop (𝓝 0) := by
    refine squeeze_zero' (.of_forall fun _ ↦ sq_nonneg _) ?_ hm
    filter_upwards [eventually_ge_atTop 1] with n hn
    exact le_mul_of_one_le_left (sq_nonneg _) (by exact_mod_cast hn)
  have ha : Tendsto (fun n ↦ |m n|) atTop (𝓝 0) := by simpa [Real.sqrt_sq_eq_abs] using hs.sqrt
  simp only [sub_eq_add_neg]
  refine hg.add ⟨fun _ ↦ measurable_const,fun _ ↦ integrable_const _,?_⟩
  simp only [abs_neg,integral_const,probReal_univ,one_smul]
  have H := hm.mul ha
  rw [mul_zero] at H
  exact H.congr fun n ↦ by dsimp only [m]; rw [mul_assoc,← sq_abs,← pow_succ]

variable [Fintype ι]

theorem projection (sample : IIDSample P ν) (D : ℕ → ι → X → ℝ)
    (h3 : ∀ t, Small ν (fun n ↦ D n t))
    (h2 : ∀ n t, MemLp (D n t) 2 ν)
    (h0 : ∀ n t, (∫ x, D n t x ∂ν) = 0)
    (C : ι → ι → ℝ)
    (hc : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (a : ι → ℝ) :
    TendstoInDistribution (fun n w ↦ ∑ t,a t*(∑ i ∈ Finset.range n, D n t (sample.obs i w)))
      atTop id (fun _ ↦ P) (gaussianReal 0 (∑ s,∑ t,a s*a t*C s t).toNNReal) := by
  classical
  let f (n : ℕ) (x : X) := ∑ t,a t*D n t x
  let I := ∑ s,∑ t,a s*a t*C s t
  have hh (A : Finset ι) : Small ν (fun n x ↦ ∑ t ∈ A,a t*D n t x) := by
    induction A using Finset.induction_on with
    | empty =>
      simp only [Finset.sum_empty]
      exact ⟨fun _ ↦ measurable_const,fun _ ↦ integrable_const _,by simp⟩
    | @insert t A ht ih =>
      simp only [Finset.sum_insert ht]
      exact ((h3 t).scale (a t)).add ih
  have hf : Small ν f := hh Finset.univ
  have hFmean (n : ℕ) : (∫ x,f n x ∂ν) = 0 := by
    unfold f
    rw [integral_finsetSum _ (fun t _ ↦ ((h2 n t).integrable (by norm_num)).const_mul _)]
    simp [integral_const_mul,h0]
  have hsq (n : ℕ) : (∫ x,(f n x)^2 ∂ν) = ∑ s,∑ t,a s*a t*(∫ x,D n s x*D n t x ∂ν) := by
    have he (x : X) : (f n x)^2=∑ s,∑ t,a s*a t*(D n s x*D n t x) := by
      unfold f
      rw [pow_two,Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro s _
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro t _
      ring
    simp_rw [he]
    have H := integral_finsetSum Finset.univ (fun s _ ↦
      integrable_finsetSum Finset.univ (fun t _ ↦
        ((h2 n s).integrable_mul (h2 n t)).const_mul (a s*a t)))
    simp only [Pi.mul_apply] at H
    rw [H]
    apply Finset.sum_congr rfl
    intro s _
    have H2 := integral_finsetSum Finset.univ (fun t _ ↦
      ((h2 n s).integrable_mul (h2 n t)).const_mul (a s*a t))
    simp only [Pi.mul_apply] at H2
    rw [H2]
    simp_rw [integral_const_mul]
  have hFvar : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,(f n x)^2 ∂ν) atTop (𝓝 I) := by
    have H := tendsto_finsetSum Finset.univ (fun s _ ↦ tendsto_finsetSum Finset.univ
      (fun t _ ↦ (hc s t).const_mul (a s*a t)))
    apply H.congr
    intro n
    rw [hsq,Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro s _
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro t _
    ring
  have hI : 0 ≤ I := ge_of_tendsto hFvar (.of_forall fun n ↦
    mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ sq_nonneg _))
  simp_rw [Finset.mul_sum]
  simp_rw [Finset.sum_comm (s := (Finset.univ : Finset ι)) (t := Finset.range _)]
  have hDm (n j : ℕ) : AEMeasurable (fun w ↦ f n (sample.obs j w)) P :=
    (hf.meas n).comp_aemeasurable (sample.law j).aemeasurable
  have hD3 (n j : ℕ) : (∫ ω,|f n (sample.obs j ω)|^3 ∂P)=(∫ x,|f n x|^3 ∂ν) := by
    have h : Measurable (fun x ↦ |f n x|^3) :=
      (continuous_abs.measurable.comp (hf.meas n)).pow_const 3
    rw [← integral_map (sample.law j).aemeasurable h.aestronglyMeasurable,
      (sample.law j).map_eq]
  have hD2 (n j : ℕ) : (∫ ω,f n (sample.obs j ω)^2 ∂P)=(∫ x,f n x^2 ∂ν) := by
    rw [← integral_map (sample.law j).aemeasurable ((hf.meas n).pow_const 2).aestronglyMeasurable,
      (sample.law j).map_eq]
  apply tendstoInDistribution_sum_of_lyapunov (X:=fun n j w ↦ f n (sample.obs j w))
    (k:=id) (δ:=1) (v:=I.toNNReal) (P:=fun _ ↦ P) (by norm_num)
  · intro n j hj
    exact (hDm n j).aestronglyMeasurable
  · intro n j hj
    norm_num [Real.rpow_natCast]
    have H : Integrable (fun x ↦ |f n x|^3) (P.map (sample.obs j)) := by
      rw [(sample.law j).map_eq]
      exact hf.int n
    exact H.comp_aemeasurable (sample.law j).aemeasurable
  · simpa only [id_eq,show (2:ℝ)+1=3 by norm_num,show (3:ℝ)=(3:ℕ) by norm_num,Real.rpow_natCast,hD3,
      Finset.sum_const,Finset.card_range,nsmul_eq_mul] using hf.lim
  · intro n
    exact iIndepFun.precomp (g:=(Subtype.val : Finset.range n → ℕ)) Subtype.val_injective
      (sample.independent.comp (fun _ ↦ f n) (fun _ ↦ hf.meas n))
  · intro n j hj
    rw [← integral_map (sample.law j).aemeasurable (hf.meas n).aestronglyMeasurable,
      (sample.law j).map_eq,hFmean]
  · rw [Real.coe_toNNReal _ hI]
    simpa [hD2,Finset.sum_const,nsmul_eq_mul] using hFvar
  · exact ⟨aemeasurable_id,Measure.map_id⟩

end Asymptotics.RareProjection
end
