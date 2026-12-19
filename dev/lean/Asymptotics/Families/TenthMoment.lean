module

public import Asymptotics.Families.SixthMoment

set_option linter.style.header false

/-! # A tenth-moment inequality for the empirical process

A single induction suffices. After subtracting the linear term, we bound
each mixed monomial by a common quadratic remainder. The weight on the
partial sum absorbs this remainder at the scale of the next sample size.

## Deviations

The constants are deliberately loose. The unnormalized bound only
requires a common upper bound on the tenth moments.
-/

public section
open MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Chaining

private theorem tenth_remainder (x y : ℝ) :
    (x + y) ^ 10 ≤ x ^ 10 + 10 * (x ^ 9 * y) +
      1024 * (max |x| |y|) ^ 8 * y ^ 2 := by
  let a := max |x| |y|
  have ha : 0 ≤ a := (abs_nonneg _).trans (le_max_left _ _)
  have h (i j : ℕ) (hij : i + j = 8) : x ^ i * y ^ j ≤ a ^ 8 := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul, abs_pow, abs_pow, ← hij, pow_add]
    exact mul_le_mul (pow_le_pow_left₀ (abs_nonneg _) (le_max_left _ _) _)
      (pow_le_pow_left₀ (abs_nonneg _) (le_max_right _ _) _)
      (by positivity) (by positivity)
  have hp : 45 * x ^ 8 + 120 * (x ^ 7 * y) + 210 * (x ^ 6 * y ^ 2) +
      252 * (x ^ 5 * y ^ 3) + 210 * (x ^ 4 * y ^ 4) + 120 * (x ^ 3 * y ^ 5) +
      45 * (x ^ 2 * y ^ 6) + 10 * (x * y ^ 7) + y ^ 8 ≤ 1024 * a ^ 8 := by
    linarith only [h 8 0 rfl, h 7 1 rfl, h 6 2 rfl, h 5 3 rfl, h 4 4 rfl,
      h 3 5 rfl, h 2 6 rfl, h 1 7 rfl, h 0 8 rfl, show 0 ≤ a ^ 8 by positivity]
  linarith only [mul_le_mul_of_nonneg_right hp (sq_nonneg y)]

private theorem tenth_step {t : ℝ} (ht : 1 ≤ t) (x y : ℝ) :
    t * (x + y) ^ 10 ≤ (t + 1) * x ^ 10 + 10 * t * (x ^ 9 * y) +
      2 ^ 51 * t ^ 5 * y ^ 10 := by
  have ht' : 0 ≤ t := zero_le_one.trans ht
  have h := mul_le_mul_of_nonneg_left (tenth_remainder x y) ht'
  have h₀ : y ^ 2 ≤ 1024 * t * y ^ 2 := le_mul_of_one_le_left (sq_nonneg _) (by linarith)
  rcases le_total (x ^ 2) (1024 * t * y ^ 2) with h₁ | h₁
  · have h₂ : (max |x| |y|) ^ 2 ≤ 1024 * t * y ^ 2 := by
      rcases le_total |x| |y| with hx | hx
      · rwa [max_eq_right hx, sq_abs]
      rwa [max_eq_left hx, sq_abs]
    have h₃ := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (sq_nonneg _) h₂ 4)
      (show 0 ≤ t * y ^ 2 by positivity)
    linarith only [h, h₃, show 0 ≤ x ^ 10 by positivity, show 0 ≤ t ^ 5 * y ^ 10 by positivity]
  have h₂ : |y| ≤ |x| := by
    apply (sq_le_sq₀ (abs_nonneg _) (abs_nonneg _)).mp
    rw [sq_abs, sq_abs]
    exact h₀.trans h₁
  rw [max_eq_left h₂, ← abs_pow, abs_of_nonneg (by positivity : 0 ≤ x ^ 8)] at h
  linarith only [h, mul_le_mul_of_nonneg_right h₁ (by positivity : 0 ≤ x ^ 8),
    show 0 ≤ t ^ 5 * y ^ 10 by positivity]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem integrable_pow_of_ten {f : Ω → ℝ} (hf : MemLp f 10 P)
    (k : ℕ) (hk : k ≤ 10) : Integrable (fun w ↦ f w ^ k) P := by
  by_cases h : k = 0
  · simp [h]
  have hp : MemLp f (k : ℝ≥0∞) P := hf.mono_exponent (by exact_mod_cast hk)
  have hi := hp.integrable_norm_pow h
  apply hi.mono' (hf.aestronglyMeasurable.pow k)
  filter_upwards with w
  simp [norm_pow]

/-- Centered independent sums with uniformly bounded tenth moments. -/
theorem tenthMoment_sum_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h10 : ∀ i, MemLp (Y i) 10 P) (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {m : ℝ} (ht : ∀ i, (∫ w, Y i w ^ 10 ∂P) ≤ m) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 10 ∂P) ≤ 2 ^ 51 * (n : ℝ) ^ 5 * m := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  have hs (n : ℕ) : MemLp (S n) 10 P :=
    memLp_finsetSum _ (fun i _ ↦ h10 i)
  have hi (n : ℕ) := integrable_pow_of_ten (hs n) 10 (by decide)
  have hm₀ : 0 ≤ m := (integral_nonneg (fun _ ↦ by positivity)).trans (ht 0)
  change (∫ w, S n w ^ 10 ∂P) ≤ _
  induction n with
  | zero => simp [S]
  | succ n ih =>
    have h : IndepFun (S n) (Y n) P := by
      convert hind.indepFun_sum_range_succ₀
        (fun i ↦ (h10 i).aestronglyMeasurable.aemeasurable) n using 1
      funext w
      simp [S, Finset.sum_apply]
    have hp : IndepFun (fun w ↦ S n w ^ 9) (Y n) P := by
      exact h.comp (measurable_id.pow_const 9) measurable_id
    have h₉ := integrable_pow_of_ten (hs n) 9 (by decide)
    have h₁ := (h10 n).integrable (by norm_num)
    have hz : (∫ w, S n w ^ 9 * Y n w ∂P) = 0 := by
      rw [hp.integral_fun_mul_eq_mul_integral h₉.aestronglyMeasurable h₁.aestronglyMeasurable,
        hm, mul_zero]
    let t := (n : ℝ) + 1
    have ht₁ : 1 ≤ t := le_add_of_nonneg_left (Nat.cast_nonneg _)
    have ht₀ : 0 < t := zero_lt_one.trans_le ht₁
    have hA := (hi n).const_mul (t + 1)
    have hB := (hp.integrable_mul h₉ h₁).const_mul (10 * t)
    have hC := (integrable_pow_of_ten (h10 n) 10 (by decide)).const_mul (2 ^ 51 * t ^ 5)
    have hu : (∫ w, t * S (n + 1) w ^ 10 ∂P) ≤
        ∫ w, (t + 1) * S n w ^ 10 + 10 * t * (S n w ^ 9 * Y n w) +
          2 ^ 51 * t ^ 5 * Y n w ^ 10 ∂P := by
      apply integral_mono ((hi (n + 1)).const_mul t) ((hA.add hB).add hC)
      intro w
      simpa only [S, Finset.sum_range_succ] using! tenth_step ht₁ (S n w) (Y n w)
    erw [integral_const_mul, integral_add (hA.add hB) hC, integral_add hA hB,
      integral_const_mul, integral_const_mul, integral_const_mul, hz, mul_zero, add_zero] at hu
    rw [Nat.cast_succ]
    apply le_of_mul_le_mul_left _ ht₀
    refine hu.trans ((add_le_add (mul_le_mul_of_nonneg_left ih (by positivity))
      (mul_le_mul_of_nonneg_left (ht n) (by positivity))).trans ?_)
    apply sub_nonneg.mp
    unfold t
    ring_nf
    positivity

theorem iid_normalized_tenthMoment_le {X : Type*} [MeasurableSpace X]
    {ν : Measure X} (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h10 : MemLp f 10 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w) ^ 10 ∂P) ≤ 2 ^ 51 * ∫ x, f x ^ 10 ∂ν := by
  let Y (i : ℕ) := f ∘ sample.obs i
  have hid (i : ℕ) : IdentDistrib (sample.obs i) id P ν := by
    refine ⟨(sample.law i).aemeasurable, aemeasurable_id, ?_⟩
    rw [(sample.law i).map_eq, Measure.map_id]
  have hy (i : ℕ) : IdentDistrib (Y i) f P ν := by simpa [Y] using (hid i).comp hf
  have hY : iIndepFun Y P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have hpow (i : ℕ) : ∫ w, Y i w ^ 10 ∂P = ∫ x, f x ^ 10 ∂ν :=
    ((hy i).comp (measurable_id.pow_const 10)).integral_eq
  have he := tenthMoment_sum_le hY (fun i ↦ (hy i).memLp_iff.mpr h10)
    (fun i ↦ (hy i).integral_eq.trans hm) (fun i ↦ (hpow i).le) n
  change (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ 10 ∂P) ≤ _
  rcases n.eq_zero_or_pos with hn | hn
  · subst n
    simp only [Finset.range_zero, Finset.sum_empty, mul_zero, zero_pow (by decide : (10 : ℕ) ≠ 0),
      integral_zero]
    exact mul_nonneg (by norm_num) (integral_nonneg fun _ ↦ by positivity)
  simp only [mul_pow]
  rw [integral_const_mul, inv_pow, show Real.sqrt (n : ℝ) ^ 10 = (n : ℝ) ^ 5 by
    rw [show (10 : ℕ) = 2 * 5 by decide, pow_mul, Real.sq_sqrt (by positivity)],
    inv_mul_eq_div, div_le_iff₀ (by positivity)]
  exact he.trans_eq (by ring)

theorem centered_tenthMoment_le {f : Ω → ℝ} (hf : MemLp f 10 P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ 10 ∂P) ≤ 1024 * ∫ w, f w ^ 10 ∂P := by
  let m := ∫ w, f w ∂P
  have hi := integrable_pow_of_ten hf 10 (by decide)
  have hv : ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 10) :=
    (show Even (10 : ℕ) by decide).convexOn_pow
  have hj : m ^ 10 ≤ ∫ w, f w ^ 10 ∂P :=
    hv.map_integral_le (continuous_pow 10).continuousOn isClosed_univ (by simp)
      (hf.integrable (by norm_num)) hi
  have hc : MemLp (fun w ↦ f w - m) 10 P := hf.sub (memLp_const _)
  calc
    _ ≤ ∫ w, 512 * (f w ^ 10 + m ^ 10) ∂P := by
      apply integral_mono (integrable_pow_of_ten hc 10 (by decide))
        ((hi.add (integrable_const _)).const_mul _)
      intro w
      have h := hv.2 (Set.mem_univ (f w)) (Set.mem_univ (-m))
        (show (0 : ℝ) ≤ 1 / 2 by norm_num) (show (0 : ℝ) ≤ 1 / 2 by norm_num) (by norm_num)
      simp only [smul_eq_mul] at h
      change (f w - m) ^ 10 ≤ 512 * (f w ^ 10 + m ^ 10)
      linarith only [h]
    _ = 512 * ((∫ w, f w ^ 10 ∂P) + m ^ 10) := by
      rw [integral_const_mul, integral_add hi (integrable_const _), integral_const]
      simp
    _ ≤ _ := by linarith

end Asymptotics.Chaining
end
