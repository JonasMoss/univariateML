module

public import Asymptotics.Families.HalfFaceJointLaw
public import Asymptotics.Families.CuspOrthogonality

set_option linter.style.header false

/-! # Asymptotic independence of rare sums from a regular score

The single observation contributions, multiplied by the square root of
the sample size, vanish almost everywhere while remaining bounded in
L². This kills their mixed characteristic function error against any
fixed square integrable score. Finite linear combinations inherit the
same conclusion.

## Deviations

The observations are real and iid. The two marginal limits are inputs.
Neither limit is required to be Gaussian.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.RareScore
noncomputable section

open HalfFaceMixed HalfFaceJointLaw
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

structure Rare (ν : Measure ℝ) (D : ℕ → ℝ → ℝ) : Prop where
  meas : ∀ n, Measurable (D n)
  two : ∀ n, MemLp (D n) 2 ν
  cross : ∀ S : ℝ → ℝ, MemLp S 2 ν →
    Tendsto (fun n : ℕ ↦ ∫ x, |sqrt (n:ℝ) * D n x * S x| ∂ν) atTop (𝓝 0)

omit [IsProbabilityMeasure ν] in
theorem of_second {D : ℕ → ℝ → ℝ} (hm : ∀ n, Measurable (D n))
    (h2 : ∀ n, MemLp (D n) 2 ν)
    (hpt : ∀ᵐ x ∂ν, Tendsto (fun n : ℕ ↦ sqrt (n:ℝ) * D n x) atTop (𝓝 0))
    {J : ℝ} (hv : Tendsto (fun n : ℕ ↦ (n:ℝ) * ∫ x, D n x ^ 2 ∂ν) atTop (𝓝 J)) :
    Rare ν D := by
  refine ⟨hm,h2,fun S hs ↦ ?_⟩
  apply Cusp.weak_L2_abs_zero _ S (fun n ↦ (h2 n).const_mul _) hs hpt
    (C := |J| + 1) (by positivity)
  simp only [mul_pow,sq_sqrt (Nat.cast_nonneg _),integral_const_mul]
  exact (hv.eventually (gt_mem_nhds (lt_add_of_le_of_pos (le_abs_self _) one_pos))).mono
    fun _ h ↦ h.le

omit [IsProbabilityMeasure ν] in
theorem Rare.linear {ι : Type*} [Fintype ι] {D : ι → ℕ → ℝ → ℝ}
    (h : ∀ i, Rare ν (D i)) (a : ι → ℝ) :
    Rare ν (fun n x ↦ ∑ i, a i * D i n x) := by
  refine ⟨fun n ↦ Finset.measurable_fun_sum _ fun i _ ↦ ((h i).meas n).const_mul _,
    fun n ↦ memLp_finsetSum _ fun i _ ↦ ((h i).two n).const_mul _,?_⟩
  intro S hS
  have H := tendsto_finsetSum Finset.univ fun i _ ↦ ((h i).cross S hS).const_mul |a i|
  simp only [mul_zero,Finset.sum_const_zero] at H
  refine squeeze_zero (fun n ↦ integral_nonneg fun x ↦ abs_nonneg _) ?_ H
  intro n
  let f (i : ι) (x : ℝ) := |a i| * |sqrt (n:ℝ) * D i n x * S x|
  have hi (i : ι) : Integrable (f i) ν :=
    ((((h i).two n).const_mul (sqrt (n:ℝ))).integrable_mul hS).abs.const_mul _
  have he : (∫ x, ∑ i, f i x ∂ν) = ∑ i, |a i| * ∫ x, |sqrt (n:ℝ)*D i n x*S x| ∂ν := by
    rw [integral_finsetSum _ (fun i _ ↦ hi i)]
    simp only [f,integral_const_mul]
  rw [← he]
  refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ abs_nonneg _)
    (integrable_finsetSum _ fun i _ ↦ hi i) ?_
  filter_upwards with x
  rw [Finset.mul_sum,Finset.sum_mul]
  refine (Finset.abs_sum_le_sum_abs _ _).trans_eq ?_
  exact Finset.sum_congr rfl fun i _ ↦ by unfold f; rw [← abs_mul]; congr 1; ring

private theorem char_le (x : ℝ) :
    ‖Complex.exp ((x:ℂ)*Complex.I) - 1‖ ≤ |x| := by
  rw [mul_comm]
  exact Real.norm_exp_I_mul_ofReal_sub_one_le.trans_eq (Real.norm_eq_abs _)

private theorem deviation {S : ℝ → ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    (u : ℝ) (n : ℕ) (x : ℝ) :
    ‖scoreChar u S n x - ∫ y, scoreChar u S n y ∂ν‖ ≤
      (sqrt (n:ℝ))⁻¹ * (|u * S x| + ∫ y, |u * S y| ∂ν) := by
  let B := scoreChar u S n
  have he (y : ℝ) : ‖B y - 1‖ ≤ (sqrt (n:ℝ))⁻¹ * |u * S y| := by
    unfold B scoreChar
    exact (char_le _).trans_eq (by
      rw [abs_mul,abs_of_nonneg (by positivity),Real.inner_apply,mul_comm (S y)])
  have hb : Integrable B ν :=
    ⟨(show Measurable B by unfold B scoreChar; fun_prop).aestronglyMeasurable,
      HasFiniteIntegral.of_bounded (C := 1) (ae_of_all _ fun y ↦ by
        simp [B,scoreChar,Complex.norm_exp])⟩
  rw [mul_add]
  refine (norm_sub_le_norm_sub_add_norm_sub _ 1 _).trans (add_le_add (he x) ?_)
  rw [norm_sub_rev,← integral_const_mul]
  have hi : Integrable (fun y ↦ (sqrt (n:ℝ))⁻¹ * |u * S y|) ν :=
    (((hS.integrable (by norm_num)).const_mul u).abs).const_mul _
  have H := norm_integral_le_of_norm_le hi (ae_of_all _ he)
  rw [integral_sub hb (integrable_const _),integral_const,probReal_univ,one_smul] at H
  exact H


theorem joint (s : IIDSample P ν) {D : ℕ → ℝ → ℝ} (h : Rare ν D)
    {S : ℝ → ℝ} (hs : Measurable S) (hS : MemLp S 2 ν)
    {Q N : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure N]
    (hX : TendstoInDistribution (markedSum s D) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) N) :
    TendstoInDistribution (fun n w ↦ (markedSum s D n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) (Q.prod N) := by
  refine joint_of_mixed s D h.meas hs ?_ hX hY
  intro a u A B
  let g (x : ℝ) := |u * S x| + ∫ y, |u * S y| ∂ν
  have hg : MemLp g 2 ν := (hS.const_mul u).norm.add (memLp_const _)
  have hg0 (x) : 0 ≤ g x :=
    add_nonneg (abs_nonneg _) (integral_nonneg fun _ ↦ abs_nonneg _)
  have H := (h.cross g hg).const_mul |a|
  rw [mul_zero] at H
  refine squeeze_zero' (.of_forall fun _ ↦ norm_nonneg _) ?_ H
  filter_upwards [eventually_gt_atTop 0] with n hn
  have ha : Measurable (A n) := by
    have := h.meas n
    unfold A
    fun_prop
  have hb : Measurable (B n) := by unfold B scoreChar; fun_prop
  refine (product_covariance _ _ ha hb (fun x ↦ by simp [A,Complex.norm_exp])
    (fun x ↦ by simp [B,scoreChar,Complex.norm_exp]) n).trans ?_
  rw [← integral_const_mul,← integral_const_mul]
  have hi : Integrable (fun x ↦ |a| * |sqrt (n:ℝ) * D n x * g x|) ν :=
    ((((h.two n).const_mul (sqrt (n:ℝ))).integrable_mul hg).abs).const_mul _
  refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity) hi ?_
  filter_upwards with x
  refine (mul_le_mul_of_nonneg_left (mul_le_mul (char_le (a*D n x))
    (deviation hs hS u n x) (norm_nonneg _) (abs_nonneg _)) (Nat.cast_nonneg n)).trans_eq ?_
  change (n:ℝ) * (|a*D n x| * ((sqrt (n:ℝ))⁻¹ * g x)) = _
  rw [abs_mul,abs_mul,abs_of_nonneg (hg0 x),abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  have hp : 0 < sqrt (n:ℝ) := by positivity
  field_simp
  rw [sq_sqrt (Nat.cast_nonneg _)]
  ring

end
end Asymptotics.RareScore
end
