module

public import Asymptotics.Families.HalfFaceJointLaw
import all Asymptotics.Threshold.JumpJoint

set_option linter.style.header false

/-! # Independent limits for a tail sum and an ordinary score

If the expected absolute departure of each characteristic factor from
one is O(1/n), the sum decouples from every root-n score with finite
second moments. Truncation is applied only to the score. In particular
the tail statistic need not have a first moment or finite support.

## Deviations

The marginal weak limits are hypotheses. The sample is iid and real,
the score takes values in a finite dimensional inner product space.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.ScoreTailJoint
open HalfFaceMixed HalfFaceJointLaw

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [MeasurableSpace E] [BorelSpace E] [FiniteDimensional ℝ E]

private theorem truncation {n a b c g δ : ℝ} (hn : 0 < n) (ha : a ∈ Icc (0 : ℝ) 2)
    (hd : 0 < δ) (hb : b ≤ (√n)⁻¹ * |g| + c) :
    n * (a*b) ≤ n * (a*(δ+c)) + (2/δ) * (if δ ≤ (√n)⁻¹ * |g| then g^2 else 0) := by
  split
  next h =>
    have hpos := sqrt_pos.mpr hn
    have hsq : n * ((√n)⁻¹ * |g|)^2 = g^2 := by
      rw [mul_pow,inv_pow,sq_sqrt hn.le,sq_abs,← mul_assoc,mul_inv_cancel₀ hn.ne',one_mul]
    have h' : n * (2 * ((√n)⁻¹ * |g|)) ≤ (2/δ)*g^2 := by
      rw [div_mul_eq_mul_div,le_div_iff₀ hd,← hsq]
      nlinarith only [mul_le_mul_of_nonneg_left h
        (show 0 ≤ n * ((√n)⁻¹ * |g|) by positivity)]
    have ha' := mul_le_mul_of_nonneg_right ha.2 (show 0 ≤ (√n)⁻¹ * |g| by positivity)
    have he : a*b ≤ a*(δ+c) + 2*((√n)⁻¹ * |g|) := by
      nlinarith only [ha',mul_le_mul_of_nonneg_left hb ha.1,mul_nonneg ha.1 hd.le]
    linarith only [mul_le_mul_of_nonneg_left he hn.le,h']
  next h =>
    rw [mul_zero,add_zero]
    exact mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_left (hb.trans (add_le_add_left (le_of_not_ge h) _)) ha.1) hn.le

omit [IsProbabilityMeasure ν] in
private theorem tails {g : ℝ → ℝ} (hg : Measurable g) (hi : MemLp g 2 ν)
    {δ : ℝ} (hd : 0 < δ) :
    Tendsto (fun n : ℕ ↦ ∫ x, if δ ≤ (√(n:ℝ))⁻¹ * |g x| then g x ^ 2 else 0 ∂ν)
      atTop (𝓝 0) := by
  conv_rhs => rw [← integral_zero ℝ ℝ (μ := ν)]
  refine tendsto_integral_filter_of_dominated_convergence (fun x ↦ g x ^ 2)
    (.of_forall fun n ↦ ?_) (.of_forall fun n ↦ ae_of_all _ fun x ↦ ?_)
    hi.integrable_sq (ae_of_all _ fun x ↦ ?_)
  · exact (Measurable.ite (measurableSet_le measurable_const (by fun_prop))
      (by fun_prop) measurable_const).aestronglyMeasurable
  · split <;> simp [sq_nonneg]
  · have h := Threshold.sqrt_inv_tendsto.mul_const |g x|
    rw [zero_mul] at h
    apply tendsto_const_nhds.congr'
    filter_upwards [h.eventually (gt_mem_nhds hd)] with n hn
    exact (ite_eq_right (not_le.mpr hn)).symm

theorem factor {S : ℝ → E} (hs : Measurable S)
    (u : E) (hi : MemLp (fun x ↦ ⟪S x, u⟫) 2 ν)
    (A : ℕ → ℝ → ℂ) (hA : ∀ n, Measurable (A n)) (ha : ∀ n x, ‖A n x‖ ≤ 1)
    (hb : ∃ C : ℝ, ∀ᶠ n : ℕ in atTop, n * (∫ x, ‖A n x - 1‖ ∂ν) ≤ C) :
    Tendsto (fun n : ℕ ↦ ‖(∫ x, A n x * scoreChar u S n x ∂ν)^n -
      (∫ x, A n x ∂ν)^n * (∫ x, scoreChar u S n x ∂ν)^n‖) atTop (𝓝 0) := by
  obtain ⟨C,hC⟩ := hb
  let B := scoreChar u S
  let m n := ∫ x, B n x ∂ν
  let g (x : ℝ) := ⟪S x, u⟫
  have hg : Measurable g := continuous_inner.measurable.comp (hs.prodMk measurable_const)
  have hm : Tendsto m atTop (𝓝 1) := Threshold.scoreChar_mean_tendsto u hs
  refine tendsto_order.mpr ⟨fun a h ↦ .of_forall fun n ↦ h.trans_le (norm_nonneg _),?_⟩
  intro ε hε
  let δ := ε / (|C|+1)
  have hd : 0 < δ := by unfold δ; positivity
  have hδε : C*δ < ε := by
    unfold δ
    rw [← mul_div_assoc, div_lt_iff₀ (by positivity : 0 < |C|+1)]
    nlinarith [mul_le_mul_of_nonneg_right (le_abs_self C) hε.le]
  let f (n : ℕ) (x : ℝ) := if δ ≤ (√(n:ℝ))⁻¹ * |g x| then g x ^ 2 else 0
  have hL := (((hm.const_sub 1).norm.const_add δ).const_mul C).add
    ((tails hg hi hd).const_mul (2/δ))
  simp only [sub_self,norm_zero,add_zero,mul_zero] at hL
  filter_upwards [hC,hL.eventually (gt_mem_nhds hδε),eventually_gt_atTop 0] with n hn hn' hn0
  have hB : Measurable (B n) := Threshold.scoreChar_measurable u hs n
  have hBn (x) : ‖B n x‖ ≤ 1 := (Threshold.scoreChar_norm u S n x).le
  have hAn (x) : ‖A n x - 1‖ ≤ 2 := (norm_sub_le _ _).trans (by
    rw [norm_one]; linarith [ha n x])
  have hI : Integrable (fun x ↦ ‖A n x - 1‖) ν :=
    ⟨((hA n).sub_const _).norm.aestronglyMeasurable,HasFiniteIntegral.of_bounded
      (C := 2) (ae_of_all _ fun x ↦ by simpa using hAn x)⟩
  have hJ : Integrable (fun x ↦ ‖A n x - 1‖ * ‖B n x - m n‖) ν := by
    refine ⟨(hI.aestronglyMeasurable.mul (hB.sub_const _).norm.aestronglyMeasurable),
      HasFiniteIntegral.of_bounded (C := 2*(1+‖m n‖)) (ae_of_all _ fun x ↦ ?_)⟩
    rw [Real.norm_of_nonneg (by positivity)]
    exact mul_le_mul (hAn x) ((norm_sub_le _ _).trans
      (add_le_add_left (hBn x) _)) (norm_nonneg _) (by norm_num)
  have hfi : Integrable (f n) ν := by
    refine hi.integrable_sq.mono' (Measurable.ite (measurableSet_le measurable_const
      (by fun_prop)) (by fun_prop) measurable_const).aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by unfold f; split <;> simp [g,sq_nonneg]
  let d := δ + ‖1 - m n‖
  have hd' : 0 ≤ d := by unfold d; positivity
  refine lt_of_le_of_lt ((product_covariance (ν := ν) (A n) (B n) (hA n) hB
    (ha n) hBn n).trans ?_) hn'
  change (n:ℝ) * (∫ x, ‖A n x - 1‖ * ‖B n x - m n‖ ∂ν) ≤
    C*d + (2/δ)*(∫ x, f n x ∂ν)
  refine le_trans ?_ (add_le_add_left (mul_le_mul_of_nonneg_right hn hd') _)
  rw [mul_assoc (n:ℝ),← integral_mul_const,← integral_const_mul,← integral_const_mul,
    ← integral_const_mul,← integral_add ((hI.mul_const d).const_mul _) (hfi.const_mul _)]
  apply integral_mono (hJ.const_mul _) (((hI.mul_const d).const_mul _).add (hfi.const_mul _))
  intro x
  apply truncation (Nat.cast_pos.mpr hn0) ⟨norm_nonneg _,hAn x⟩ hd
  refine (norm_sub_le_norm_sub_add_norm_sub _ 1 _).trans (add_le_add_left ?_ _)
  unfold B scoreChar
  rw [mul_comm _ Complex.I]
  apply Real.norm_exp_I_mul_ofReal_sub_one_le.trans
  rw [norm_mul,Real.norm_of_nonneg (by positivity),Real.norm_eq_abs]

/-- Marginal convergence suffices if the characteristic factors have a
bounded total expected deviation from one at each fixed frequency. -/
theorem joint (s : IIDSample P ν) (F : ℕ → ℝ → ℝ) (hF : ∀ n, Measurable (F n))
    (hb : ∀ a : ℝ, ∃ C : ℝ, ∀ᶠ n : ℕ in atTop,
      n * (∫ x, ‖Complex.exp ((↑(a*F n x):ℂ)*Complex.I) - 1‖ ∂ν) ≤ C)
    {S : ℝ → E} (hs : Measurable S) (hi : ∀ u : E, MemLp (fun x ↦ ⟪S x, u⟫) 2 ν)
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {N : Measure E} [IsProbabilityMeasure N]
    (hX : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) N) :
    TendstoInDistribution (fun n w ↦ (markedSum s F n w,normalizedScore s S n w))
      atTop id (fun _ ↦ P) (Q.prod N) := by
  refine joint_of_mixed s F hF hs ?_ hX hY
  intro a u A
  exact factor hs u (hi u) A (fun n ↦ by unfold A; fun_prop)
    (fun n x ↦ by simp [A,Complex.norm_exp]) (hb a)

/-- The Laplace defect controls the characteristic defect for a nonnegative mark. -/
theorem laplace_bound (a : ℝ) {x : ℝ} (hx : 0 ≤ x) :
    ‖Complex.exp ((↑(a*x):ℂ)*Complex.I) - 1‖ ≤
      (2+|a|) * (1-exp (-x)) := by
  let b := ‖Complex.exp ((↑(a*x):ℂ)*Complex.I) - 1‖
  have h₁ : b ≤ 2 := (norm_sub_le _ _).trans (by simp [Complex.norm_exp]; norm_num)
  have h₂ : b ≤ |a| * x := by
    unfold b
    rw [mul_comm _ Complex.I]
    apply Real.norm_exp_I_mul_ofReal_sub_one_le.trans
    rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg hx]
  have h₃ := mul_le_mul_of_nonneg_right (add_one_le_exp x) (exp_pos (-x)).le
  rw [← exp_add,add_neg_cancel,exp_zero] at h₃
  change b ≤ _
  apply le_of_mul_le_mul_right _ (by linarith : 0 < x+1)
  nlinarith only [mul_le_mul_of_nonneg_right h₁ hx,h₂,
    mul_le_mul_of_nonneg_left h₃ (show 0 ≤ 2+|a| by positivity)]

end Asymptotics.ScoreTailJoint
