module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Independence.Integration
public import Mathlib.Probability.Moments.Variance
public import Mathlib.MeasureTheory.Function.L1Space.Integrable
public import Mathlib.Analysis.Convex.Integral
public import Mathlib.Analysis.Convex.Mul

/-!
# Even moments of root-n normalized iid sums

For a centered iid sample and `p ∈ {2, 4, 6, 10}`,
`E (n^{-1/2} S_n)^p ≤ sumMomentConst p · E f^p` uniformly in `n`, and centering
costs at most `centerMomentConst p`. Their product `kolmogorovConst p` is the
increment constant of the Kolmogorov condition in `Chaining.Equicontinuity`.
-/

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

/-- Constant in `E (n^{-1/2} S_n)^p ≤ sumMomentConst p · E f^p` (orders 2, 4, 6, 10). -/
@[expose] def sumMomentConst : ℕ → ℝ≥0
  | 2 => 1
  | 4 => 3
  | 6 => 100
  | 10 => 2 ^ 51
  | _ => 0

/-- Constant in `E (f - E f)^p ≤ centerMomentConst p · E f^p` (orders 2, 4, 6, 10). -/
@[expose] def centerMomentConst : ℕ → ℝ≥0
  | 2 => 1
  | 4 => 16
  | 6 => 64
  | 10 => 1024
  | _ => 0

/-- Increment constant of the empirical-process Kolmogorov condition. -/
@[expose] def kolmogorovConst (p : ℕ) : ℝ≥0 := sumMomentConst p * centerMomentConst p

@[simp] theorem sumMomentConst_two : sumMomentConst 2 = 1 := rfl
@[simp] theorem kolmogorovConst_two : kolmogorovConst 2 = 1 := by
  simp [kolmogorovConst, centerMomentConst]
@[simp] theorem kolmogorovConst_four : kolmogorovConst 4 = 48 := by
  norm_num [kolmogorovConst, sumMomentConst, centerMomentConst]
@[simp] theorem kolmogorovConst_six : kolmogorovConst 6 = 6400 := by
  norm_num [kolmogorovConst, sumMomentConst, centerMomentConst]
@[simp] theorem kolmogorovConst_ten : kolmogorovConst 10 = 2 ^ 61 := by
  norm_num [kolmogorovConst, sumMomentConst, centerMomentConst]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem integral_add_fun {f g : Ω → ℝ} (hf : Integrable f P) (hg : Integrable g P) :
    (∫ w, f w + g w ∂P) = (∫ w, f w ∂P) + ∫ w, g w ∂P := integral_add hf hg

omit [IsProbabilityMeasure P] in
private theorem integral_sub_fun {f g : Ω → ℝ} (hf : Integrable f P) (hg : Integrable g P) :
    (∫ w, f w - g w ∂P) = (∫ w, f w ∂P) - ∫ w, g w ∂P := integral_sub hf hg

theorem integrable_pow_of_memLp {p : ℝ≥0∞} {f : Ω → ℝ} (hf : MemLp f p P)
    (k : ℕ) (hk : (k : ℝ≥0∞) ≤ p) : Integrable (fun w ↦ f w ^ k) P := by
  by_cases h : k = 0
  · simp [h]
  have hi := (hf.mono_exponent hk).integrable_norm_pow h
  apply hi.mono' (hf.aestronglyMeasurable.pow k)
  filter_upwards with w
  simp [norm_pow]

/-- Jensen's inequality for a positive even power. -/
theorem pow_integral_le_integral_pow {p : ℕ} (hp : Even p) (hp0 : p ≠ 0) {f : Ω → ℝ}
    (hf : MemLp f p P) : (∫ w, f w ∂P) ^ p ≤ ∫ w, f w ^ p ∂P :=
  (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ p) from hp.convexOn_pow).map_integral_le
    (continuous_pow p).continuousOn isClosed_univ (by simp)
    (hf.integrable (by exact_mod_cast Nat.one_le_iff_ne_zero.mpr hp0))
    (integrable_pow_of_memLp hf p le_rfl)

/-- Powers of a partial sum and of the next independent summand factorize. -/
theorem partialSum_mul_pow {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P) {p : ℝ≥0∞}
    (hY : ∀ i, MemLp (Y i) p P) (n a b : ℕ) (ha : (a : ℝ≥0∞) ≤ p) (hb : (b : ℝ≥0∞) ≤ p) :
    Integrable (fun w ↦ (∑ i ∈ Finset.range n, Y i w) ^ a * Y n w ^ b) P ∧
      (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ a * Y n w ^ b ∂P) =
        (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ a ∂P) * (∫ w, Y n w ^ b ∂P) := by
  have h := hind.indepFun_sum_range_succ₀ (fun i ↦ (hY i).aestronglyMeasurable.aemeasurable) n
  have h' : IndepFun (fun w ↦ ∑ i ∈ Finset.range n, Y i w) (Y n) P := by
    convert h using 1
    funext w
    simp [Finset.sum_apply]
  have hp := h'.comp (measurable_id.pow_const a) (measurable_id.pow_const b)
  have hi := integrable_pow_of_memLp (memLp_finsetSum (Finset.range n) (f := Y) (fun i _ ↦ hY i)) a ha
  have hj := integrable_pow_of_memLp (hY n) b hb
  exact ⟨hp.integrable_mul hi hj, hp.integral_fun_mul_eq_mul_integral
    hi.aestronglyMeasurable hj.aestronglyMeasurable⟩

/-- Exact second moment of a sum of independent centered real variables
with a common second moment. -/
theorem secondMoment_sum {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h2 : ∀ i, MemLp (Y i) 2 P) (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 2 ∂P) = n * v := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  change (∫ w, S n w ^ 2 ∂P) = _
  induction n with
  | zero => simp [S]
  | succ n ih =>
    have h : Integrable (fun w ↦ S n w ^ 1 * Y n w ^ 1) P ∧
        (∫ w, S n w ^ 1 * Y n w ^ 1 ∂P) = (∫ w, S n w ^ 1 ∂P) * (∫ w, Y n w ^ 1 ∂P) :=
      partialSum_mul_pow hind h2 n 1 1 (by norm_num) (by norm_num)
    have hcross : (∫ w, S n w * Y n w ∂P) = 0 := by simpa [hm] using h.2
    have hcrossI : Integrable (fun w ↦ S n w * Y n w) P := by simpa using h.1
    have hs : Integrable (fun w ↦ S n w ^ 2) P :=
      integrable_pow_of_memLp (memLp_finsetSum _ (fun i _ ↦ h2 i)) 2 (by norm_num)
    have he : (fun w ↦ S (n+1) w ^ 2) =
        fun w ↦ S n w ^ 2 + 2 * (S n w * Y n w) + Y n w ^ 2 := by
      funext w
      simp only [S, Finset.sum_range_succ]
      ring
    rw [he, integral_add_fun (f := fun w ↦ S n w ^ 2 + 2 * (S n w * Y n w))
      (hs.add (hcrossI.const_mul 2)) (integrable_pow_of_memLp (h2 n) 2 (by norm_num)),
      integral_add_fun hs (hcrossI.const_mul 2), integral_const_mul, hcross, ih, hv]
    push_cast
    ring

/-- Exact fourth moment of sums of independent centered real variables with
common second and fourth moments. Equal distributions are not needed. -/
theorem fourthMoment_sum {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h4 : ∀ i, MemLp (Y i) 4 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 4 ∂P) =
      (n : ℝ) * m4 + 3 * n * (n - 1 : ℝ) * v ^ 2 := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  have hs (n : ℕ) : MemLp (S n) 4 P := memLp_finsetSum _ (fun i _ ↦ h4 i)
  have hsm (n : ℕ) : ∫ w, S n w ∂P = 0 := by
    rw [show S n = fun w ↦ ∑ i ∈ Finset.range n, Y i w from rfl,
      integral_finsetSum _ (fun i _ ↦ (h4 i).integrable (by norm_num))]
    simp [hm]
  have hprod (n a b : ℕ) (ha : a ≤ 4) (hb : b ≤ 4) :
      Integrable (fun w ↦ S n w ^ a * Y n w ^ b) P ∧
      (∫ w, S n w ^ a * Y n w ^ b ∂P) =
        (∫ w, S n w ^ a ∂P) * (∫ w, Y n w ^ b ∂P) :=
    partialSum_mul_pow hind h4 n a b (by exact_mod_cast ha) (by exact_mod_cast hb)
  have htwo (n : ℕ) : ∫ w, S n w ^ 2 ∂P = n * v :=
    secondMoment_sum hind (fun i ↦ (h4 i).mono_exponent (by norm_num)) hm hv n
  change (∫ w, S n w ^ 4 ∂P) = _
  induction n with
  | zero => simp [S]
  | succ n ih =>
    have h31 := hprod n 3 1 (by decide) (by decide)
    have h22 := hprod n 2 2 (by decide) (by decide)
    have h13 := hprod n 1 3 (by decide) (by decide)
    have h31z : (∫ w, S n w ^ 3 * Y n w ^ 1 ∂P) = 0 := by rw [h31.2]; simp [hm]
    have h13z : (∫ w, S n w ^ 1 * Y n w ^ 3 ∂P) = 0 := by rw [h13.2]; simp [hsm]
    have he : (fun w ↦ S (n+1) w ^ 4) =
        fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1) +
          6 * (S n w ^ 2 * Y n w ^ 2) + 4 * (S n w ^ 1 * Y n w ^ 3) + Y n w ^ 4 := by
      funext w
      simp only [S, Finset.sum_range_succ]
      ring
    have hI := integrable_pow_of_memLp (hs n) 4 (by norm_num)
    rw [he, integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1) + 6 * (S n w ^ 2 * Y n w ^ 2) + 4 * (S n w ^ 1 * Y n w ^ 3)) (((hI.add (h31.1.const_mul 4)).add (h22.1.const_mul 6)).add
      (h13.1.const_mul 4)) (integrable_pow_of_memLp (h4 n) 4 (by norm_num)),
      integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1) + 6 * (S n w ^ 2 * Y n w ^ 2)) ((hI.add (h31.1.const_mul 4)).add (h22.1.const_mul 6)) (h13.1.const_mul 4),
      integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1)) (hI.add (h31.1.const_mul 4)) (h22.1.const_mul 6),
      integral_add_fun hI (h31.1.const_mul 4), integral_const_mul, integral_const_mul,
      integral_const_mul, h31z, h13z, h22.2, htwo, hv, hq, ih]
    push_cast
    ring

/-- The fourth moment of an independent centered sum grows at most quadratically. -/
theorem fourthMoment_sum_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h4 : ∀ i, MemLp (Y i) 4 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 4 ∂P) ≤ 3 * m4 * (n : ℝ) ^ 2 := by
  have hm4 : 0 ≤ m4 := by rw [← hq 0]; exact integral_nonneg fun w ↦ by positivity
  have hv4 : v ^ 2 ≤ m4 := by
    have hi := integrable_pow_of_memLp (h4 0) 2 (by norm_num)
    have hj := integrable_pow_of_memLp (h4 0) 4 (by norm_num)
    have he : (fun w ↦ (Y 0 w ^ 2 - v) ^ 2) =
        fun w ↦ Y 0 w ^ 4 - 2 * v * Y 0 w ^ 2 + v ^ 2 := by
      funext w
      ring
    have hn : 0 ≤ ∫ w, (Y 0 w ^ 2 - v) ^ 2 ∂P := integral_nonneg fun _ ↦ sq_nonneg _
    rw [he, integral_add_fun (f := fun w ↦ Y 0 w ^ 4 - 2 * v * Y 0 w ^ 2)
      (hj.sub (hi.const_mul (2*v))) (integrable_const _),
      integral_sub hj (hi.const_mul (2*v)), integral_const_mul, hv, hq,
      integral_const] at hn
    simpa using (show v ^ 2 ≤ m4 by simp at hn; linarith)
  rw [fourthMoment_sum hind h4 hm hv hq n]
  rcases Nat.eq_zero_or_pos n with rfl | hpos
  · simp
  have hn : (0 : ℝ) ≤ n := Nat.cast_nonneg n
  have hn1 : (0 : ℝ) ≤ (n : ℝ) - 1 := by
    have : (1 : ℝ) ≤ n := by exact_mod_cast hpos
    linarith
  nlinarith [mul_le_mul_of_nonneg_left hv4 (mul_nonneg hn hn1), mul_nonneg hn hm4]

/-- Sixth moments of centered independent real sums grow at most cubically. -/
theorem sixthMoment_sum_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h6 : ∀ i, MemLp (Y i) 6 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 m6 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4)
    (hsi : ∀ i, ∫ w, Y i w ^ 6 ∂P = m6) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 6 ∂P) ≤ 100 * m6 * (n : ℝ) ^ 3 := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  have hs (n : ℕ) : MemLp (S n) 6 P := memLp_finsetSum _ (fun i _ ↦ h6 i)
  have hsm (n : ℕ) : ∫ w, S n w ∂P = 0 := by
    rw [show S n = fun w ↦ ∑ i ∈ Finset.range n, Y i w from rfl,
      integral_finsetSum _ (fun i _ ↦ (h6 i).integrable (by norm_num))]
    simp [hm]
  have hprod (n a b : ℕ) (ha : a ≤ 6) (hb : b ≤ 6) :
      Integrable (fun w ↦ S n w ^ a * Y n w ^ b) P ∧
      (∫ w, S n w ^ a * Y n w ^ b ∂P) =
        (∫ w, S n w ^ a ∂P) * (∫ w, Y n w ^ b ∂P) :=
    partialSum_mul_pow hind h6 n a b (by exact_mod_cast ha) (by exact_mod_cast hb)
  have htwo (n : ℕ) : ∫ w, S n w ^ 2 ∂P = n * v :=
    secondMoment_sum hind (fun i ↦ (h6 i).mono_exponent (by norm_num)) hm hv n
  have hv0 : 0 ≤ v := by rw [← hv 0]; exact integral_nonneg fun _ ↦ by positivity
  have hm60 : 0 ≤ m6 := by rw [← hsi 0]; exact integral_nonneg fun _ ↦ by positivity
  have hvm : v*m4 ≤ m6 := by
    have hi2 := integrable_pow_of_memLp (h6 0) 2 (by norm_num)
    have hi4 := integrable_pow_of_memLp (h6 0) 4 (by norm_num)
    have hi6 := integrable_pow_of_memLp (h6 0) 6 (by norm_num)
    have h := integral_nonneg (μ := P) (f := fun w ↦
      Y 0 w ^ 6 - v*Y 0 w^4 - v^2*Y 0 w^2 + v^3) (fun w ↦ by
      have he : Y 0 w ^ 6 - v*Y 0 w^4 - v^2*Y 0 w^2 + v^3 =
        (Y 0 w^2-v)^2*(Y 0 w^2+v) := by ring
      change 0 ≤ _
      change 0 ≤ Y 0 w ^ 6 - v*Y 0 w^4 - v^2*Y 0 w^2 + v^3; rw [he]; positivity)
    rw [integral_add_fun (f := fun w ↦ Y 0 w^6-v*Y 0 w^4-v^2*Y 0 w^2) ((hi6.sub (hi4.const_mul v)).sub (hi2.const_mul (v^2))) (integrable_const _),
      integral_sub_fun (f := fun w ↦ Y 0 w^6-v*Y 0 w^4) (hi6.sub (hi4.const_mul v)) (hi2.const_mul (v^2)),
      integral_sub_fun hi6 (hi4.const_mul v), integral_const_mul, integral_const_mul,
      integral_const,hsi,hq,hv] at h
    simp at h
    nlinarith
  have hv3 : v^3 ≤ m6 := by
    have hi2 := integrable_pow_of_memLp (h6 0) 2 (by norm_num)
    have hi6 := integrable_pow_of_memLp (h6 0) 6 (by norm_num)
    have h := integral_nonneg (μ := P) (f := fun w ↦
      Y 0 w ^ 6 - 3*v^2*Y 0 w^2 + 2*v^3) (fun w ↦ by
      have he : Y 0 w ^ 6 - 3*v^2*Y 0 w^2 + 2*v^3 =
        (Y 0 w^2-v)^2*(Y 0 w^2+2*v) := by ring
      change 0 ≤ _
      change 0 ≤ Y 0 w ^ 6 - 3*v^2*Y 0 w^2 + 2*v^3; rw [he]; positivity)
    rw [integral_add_fun (f := fun w ↦ Y 0 w^6-3*v^2*Y 0 w^2) (hi6.sub (hi2.const_mul (3*v^2))) (integrable_const _),
      integral_sub_fun hi6 (hi2.const_mul (3*v^2)), integral_const_mul,
      integral_const,hsi,hv] at h
    simp at h
    nlinarith
  have hfour (n : ℕ) : ∫ w, S n w^4 ∂P = (n:ℝ)*m4+3*n*(n-1:ℝ)*v^2 :=
    fourthMoment_sum hind (fun i ↦ (h6 i).mono_exponent (by norm_num)) hm hv hq n
  change (∫ w, S n w^6 ∂P) ≤ _
  induction n with
  | zero => simp [S]
  | succ n ih =>
    have h51 := hprod n 5 1 (by decide) (by decide)
    have h42 := hprod n 4 2 (by decide) (by decide)
    have h24 := hprod n 2 4 (by decide) (by decide)
    have h15 := hprod n 1 5 (by decide) (by decide)
    have h51z : (∫ w, S n w^5 * Y n w^1 ∂P) = 0 := by rw [h51.2]; simp [hm]
    have h15z : (∫ w, S n w^1 * Y n w^5 ∂P) = 0 := by rw [h15.2]; simp [hsm]
    have hI := integrable_pow_of_memLp (hs n) 6 (by norm_num)
    have hJ := integrable_pow_of_memLp (h6 n) 6 (by norm_num)
    have he : (∫ w, S (n+1) w^6 ∂P) ≤
        ∫ w, S n w^6 + 6*(S n w^5 * Y n w^1) + 25*(S n w^4 * Y n w^2) +
          25*(S n w^2 * Y n w^4) + 6*(S n w^1 * Y n w^5) + Y n w^6 ∂P := by
      apply integral_mono (integrable_pow_of_memLp (hs (n+1)) 6 (by norm_num))
        (((((hI.add (h51.1.const_mul 6)).add (h42.1.const_mul 25)).add
          (h24.1.const_mul 25)).add (h15.1.const_mul 6)).add hJ)
      intro w
      change S (n+1) w^6 ≤ S n w^6 + 6*(S n w^5*Y n w^1) + 25*(S n w^4*Y n w^2) + 25*(S n w^2*Y n w^4) + 6*(S n w^1*Y n w^5) + Y n w^6
      have hsum : S (n+1) w = S n w + Y n w := by simp [S,Finset.sum_range_succ]
      rw [hsum]
      nlinarith only [sq_nonneg (S n w^2*Y n w-S n w*Y n w^2)]
    rw [integral_add_fun (f := fun w ↦ S n w^6 + 6*(S n w^5*Y n w^1) + 25*(S n w^4*Y n w^2) + 25*(S n w^2*Y n w^4) + 6*(S n w^1*Y n w^5)) ((((hI.add (h51.1.const_mul 6)).add (h42.1.const_mul 25)).add (h24.1.const_mul 25)).add (h15.1.const_mul 6)) hJ,
      integral_add_fun (f := fun w ↦ S n w^6 + 6*(S n w^5*Y n w^1) + 25*(S n w^4*Y n w^2) + 25*(S n w^2*Y n w^4)) (((hI.add (h51.1.const_mul 6)).add (h42.1.const_mul 25)).add (h24.1.const_mul 25)) (h15.1.const_mul 6),
      integral_add_fun (f := fun w ↦ S n w^6 + 6*(S n w^5*Y n w^1) + 25*(S n w^4*Y n w^2)) ((hI.add (h51.1.const_mul 6)).add (h42.1.const_mul 25)) (h24.1.const_mul 25),
      integral_add_fun (f := fun w ↦ S n w^6 + 6*(S n w^5*Y n w^1)) (hI.add (h51.1.const_mul 6)) (h42.1.const_mul 25),
      integral_add_fun (f := fun w ↦ S n w^6) hI (h51.1.const_mul 6),
      integral_const_mul,integral_const_mul,integral_const_mul,integral_const_mul,
      h51z,h15z,h42.2,h24.2,hfour,htwo,hv,hq,hsi] at he
    have hn : 0 ≤ (n:ℝ) := Nat.cast_nonneg _
    have hn' : 0 ≤ (n:ℝ)*(n-1) := by cases n with | zero => simp | succ n => push_cast; simp; positivity
    have hh := mul_le_mul_of_nonneg_left hvm hn
    have hh' := mul_le_mul_of_nonneg_left hv3 hn'
    push_cast
    nlinarith [mul_nonneg hn hm60,mul_nonneg (sq_nonneg (n:ℝ)) hm60]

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

/-- Centered independent sums with uniformly bounded tenth moments. -/
theorem tenthMoment_sum_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h10 : ∀ i, MemLp (Y i) 10 P) (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {m : ℝ} (ht : ∀ i, (∫ w, Y i w ^ 10 ∂P) ≤ m) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 10 ∂P) ≤ 2 ^ 51 * (n : ℝ) ^ 5 * m := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  have hs (n : ℕ) : MemLp (S n) 10 P :=
    memLp_finsetSum _ (fun i _ ↦ h10 i)
  have hi (n : ℕ) := integrable_pow_of_memLp (hs n) 10 (by norm_num)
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
    have h₉ := integrable_pow_of_memLp (hs n) 9 (by norm_num)
    have h₁ := (h10 n).integrable (by norm_num)
    have hz : (∫ w, S n w ^ 9 * Y n w ∂P) = 0 := by
      rw [hp.integral_fun_mul_eq_mul_integral h₉.aestronglyMeasurable h₁.aestronglyMeasurable,
        hm, mul_zero]
    let t := (n : ℝ) + 1
    have ht₁ : 1 ≤ t := le_add_of_nonneg_left (Nat.cast_nonneg _)
    have ht₀ : 0 < t := zero_lt_one.trans_le ht₁
    have hA := (hi n).const_mul (t + 1)
    have hB := (hp.integrable_mul h₉ h₁).const_mul (10 * t)
    have hC := (integrable_pow_of_memLp (h10 n) 10 (by norm_num)).const_mul (2 ^ 51 * t ^ 5)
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

/-- A sum bound `E S_n^p ≤ C n^k` with `p = 2k` is a uniform bound for the
root-n normalized sum, including the empty sum. -/
theorem normalized_pow_le_of_sum_le {Y : ℕ → Ω → ℝ} {p k : ℕ} (hpk : p = 2 * k) (hk : k ≠ 0)
    {C : ℝ} (h : ∀ n : ℕ, (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ p ∂P) ≤ C * (n : ℝ) ^ k)
    (n : ℕ) : (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ p ∂P) ≤ C := by
  subst hpk
  rcases Nat.eq_zero_or_pos n with rfl | hn
  · have h1 := h 1
    simp only [Finset.sum_range_one, Nat.cast_one, one_pow, mul_one] at h1
    have h0 : (0 : ℝ) ^ (2 * k) = 0 := zero_pow (by omega)
    simp only [Nat.cast_zero, Real.sqrt_zero, inv_zero, zero_mul, h0, integral_zero]
    exact (integral_nonneg fun w ↦ (even_two_mul k).pow_nonneg (Y 0 w)).trans h1
  · have hs : Real.sqrt (n : ℝ) ^ (2 * k) = (n : ℝ) ^ k := by
      rw [pow_mul, Real.sq_sqrt (Nat.cast_nonneg _)]
    simp only [mul_pow]
    rw [integral_const_mul, inv_pow, hs, inv_mul_le_iff₀ (pow_pos (Nat.cast_pos.mpr hn) k)]
    exact (h n).trans_eq (mul_comm _ _)

/-- Uniform even-moment bound (orders 2, 4, 6, 10) for the root-n normalized
centered sum of an iid observation sample. -/
theorem iid_normalized_moment_le {p : ℕ} (hp : p = 2 ∨ p = 4 ∨ p = 6 ∨ p = 10)
    {X : Type*} [MeasurableSpace X] {ν : Measure X} (sample : IIDSample P ν) {f : X → ℝ}
    (hf : Measurable f) (hfp : MemLp f p ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w) ^ p ∂P) ≤ sumMomentConst p * ∫ x, f x ^ p ∂ν := by
  let Y (i : ℕ) := f ∘ sample.obs i
  have hid (i : ℕ) : IdentDistrib (sample.obs i) id P ν := by
    refine ⟨(sample.law i).aemeasurable, aemeasurable_id, ?_⟩
    rw [(sample.law i).map_eq, Measure.map_id]
  have hy (i : ℕ) : IdentDistrib (Y i) f P ν := by simpa [Y] using (hid i).comp hf
  have hY : iIndepFun Y P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he (i k : ℕ) : ∫ w, Y i w ^ k ∂P = ∫ x, f x ^ k ∂ν :=
    ((hy i).comp (measurable_id.pow_const k)).integral_eq
  have hYm (i : ℕ) : ∫ w, Y i w ∂P = 0 := (hy i).integral_eq.trans hm
  change (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ p ∂P) ≤ _
  rcases hp with rfl | rfl | rfl | rfl
  · have h2 : MemLp f 2 ν := by exact_mod_cast hfp
    exact (normalized_pow_le_of_sum_le (p := 2) (k := 1) rfl one_ne_zero (C := ∫ x, f x ^ 2 ∂ν)
      (fun n ↦ (secondMoment_sum hY (fun i ↦ (hy i).memLp_iff.mpr h2) hYm (fun i ↦ he i 2) n
        ).trans_le (le_of_eq (by ring))) n).trans_eq (by simp)
  · have h4 : MemLp f 4 ν := by exact_mod_cast hfp
    exact (normalized_pow_le_of_sum_le (p := 4) (k := 2) rfl two_ne_zero
      (fourthMoment_sum_le hY (fun i ↦ (hy i).memLp_iff.mpr h4) hYm (fun i ↦ he i 2)
        (fun i ↦ he i 4)) n).trans_eq (by simp [sumMomentConst])
  · have h6 : MemLp f 6 ν := by exact_mod_cast hfp
    exact (normalized_pow_le_of_sum_le (p := 6) (k := 3) rfl three_ne_zero
      (sixthMoment_sum_le hY (fun i ↦ (hy i).memLp_iff.mpr h6) hYm (fun i ↦ he i 2)
        (fun i ↦ he i 4) (fun i ↦ he i 6)) n).trans_eq (by simp [sumMomentConst])
  · have h10 : MemLp f 10 ν := by exact_mod_cast hfp
    exact (normalized_pow_le_of_sum_le (p := 10) (k := 5) rfl (by decide)
      (C := 2 ^ 51 * ∫ x, f x ^ 10 ∂ν) (fun n ↦ (tenthMoment_sum_le hY
        (fun i ↦ (hy i).memLp_iff.mpr h10) hYm (fun i ↦ (he i 10).le) n).trans_eq (by ring))
      n).trans_eq (by simp [sumMomentConst])

/-- Centering costs `2C` when `(a-b)^p ≤ C (a^p + b^p)` pointwise. -/
private theorem centered_pow_le {p : ℕ} (hp : Even p) (hp0 : p ≠ 0) {C : ℝ}
    (hpt : ∀ a b : ℝ, (a - b) ^ p ≤ C * (a ^ p + b ^ p)) {f : Ω → ℝ} (hf : MemLp f p P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ p ∂P) ≤ 2 * C * ∫ w, f w ^ p ∂P := by
  let m := ∫ w, f w ∂P
  have hi := integrable_pow_of_memLp hf p le_rfl
  have hj : m ^ p ≤ ∫ w, f w ^ p ∂P := pow_integral_le_integral_pow hp hp0 hf
  have hc : MemLp (fun w ↦ f w - m) p P := hf.sub (memLp_const _)
  have hC : 0 ≤ C := by
    have h := hpt 1 0
    rw [sub_zero, one_pow, zero_pow hp0, add_zero, mul_one] at h
    linarith
  calc
    _ ≤ ∫ w, C * (f w ^ p + m ^ p) ∂P := by
      apply integral_mono (integrable_pow_of_memLp hc p le_rfl)
        ((hi.add (integrable_const _)).const_mul _)
      intro w
      exact hpt (f w) m
    _ = C * ((∫ w, f w ^ p ∂P) + m ^ p) := by
      rw [integral_const_mul, integral_add hi (integrable_const _), integral_const]
      simp
    _ ≤ _ := by
      have := mul_le_mul_of_nonneg_left hj hC
      linarith

/-- Centering multiplies an even moment (orders 2, 4, 6, 10) by at most
`centerMomentConst p`. -/
theorem centered_moment_le {p : ℕ} (hp : p = 2 ∨ p = 4 ∨ p = 6 ∨ p = 10) {f : Ω → ℝ}
    (hf : MemLp f p P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ p ∂P) ≤ centerMomentConst p * ∫ w, f w ^ p ∂P := by
  rcases hp with rfl | rfl | rfl | rfl
  · rw [← variance_eq_integral hf.aemeasurable]
    exact (variance_le_expectation_sq hf.aestronglyMeasurable).trans_eq
      (by simp [centerMomentConst])
  · refine (centered_pow_le (by decide) (by decide) (C := 8) (fun a b ↦ ?_) hf).trans_eq
      (by norm_num [centerMomentConst])
    have hh : 0 ≤ (a + b)^2 * (5 * (a - b)^2 + 2 * (a^2 + b^2)) := by positivity
    nlinarith only [hh]
  · refine (centered_pow_le (by decide) (by decide) (C := 32) (fun a b ↦ ?_) hf).trans_eq
      (by norm_num [centerMomentConst])
    have hh : 0 ≤ (a + b)^2 * (15*(a-b)^4+15*(a-b)^2*(a+b)^2+(a+b)^4) := by positivity
    nlinarith only [hh]
  · refine (centered_pow_le (by decide) (by decide) (C := 512) (fun a b ↦ ?_) hf).trans_eq
      (by norm_num [centerMomentConst])
    have h := (show Even (10 : ℕ) by decide).convexOn_pow.2 (Set.mem_univ a)
      (Set.mem_univ (-b)) (show (0 : ℝ) ≤ 1 / 2 by norm_num) (show (0 : ℝ) ≤ 1 / 2 by norm_num)
      (by norm_num)
    simp only [smul_eq_mul] at h
    linarith only [h]

end Asymptotics.Chaining
end
