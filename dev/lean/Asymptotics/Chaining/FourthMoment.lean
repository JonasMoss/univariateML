module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Independence.Integration
public import Mathlib.MeasureTheory.Function.L1Space.Integrable
public import Mathlib.Analysis.Convex.Integral
public import Mathlib.Analysis.Convex.Mul

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Chaining

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem integral_add_fun {f g : Ω → ℝ} (hf : Integrable f P) (hg : Integrable g P) :
    (∫ w, f w + g w ∂P) = (∫ w, f w ∂P) + ∫ w, g w ∂P := integral_add hf hg

theorem integrable_pow_of_four {f : Ω → ℝ} (hf : MemLp f 4 P)
    (k : ℕ) (hk : k ≤ 4) : Integrable (fun w ↦ f w ^ k) P := by
  by_cases h : k = 0
  · simp [h]
  have hp : MemLp f (k : ℝ≥0∞) P := hf.mono_exponent (by exact_mod_cast hk)
  have hi := hp.integrable_norm_pow h
  apply hi.mono' (hf.aestronglyMeasurable.pow k)
  filter_upwards with w
  simp [norm_pow]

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
  have hs (n : ℕ) : MemLp (S n) 4 P := by
    exact memLp_finsetSum _ (fun i _ ↦ h4 i)
  have hsm (n : ℕ) : ∫ w, S n w ∂P = 0 := by
    rw [show S n = fun w ↦ ∑ i ∈ Finset.range n, Y i w from rfl,
      integral_finsetSum _ (fun i _ ↦ (h4 i).integrable (by norm_num))]
    simp [hm]
  have hprod (n a b : ℕ) (ha : a ≤ 4) (hb : b ≤ 4) :
      Integrable (fun w ↦ S n w ^ a * Y n w ^ b) P ∧
      (∫ w, S n w ^ a * Y n w ^ b ∂P) =
        (∫ w, S n w ^ a ∂P) * (∫ w, Y n w ^ b ∂P) := by
    have h := hind.indepFun_sum_range_succ₀ (fun i ↦ (h4 i).aestronglyMeasurable.aemeasurable) n
    have h' : IndepFun (S n) (Y n) P := by
      convert h using 1
      funext w
      simp [S, Finset.sum_apply]
    have hp := h'.comp (measurable_id.pow_const a) (measurable_id.pow_const b)
    have hi := integrable_pow_of_four (hs n) a ha
    have hj := integrable_pow_of_four (h4 n) b hb
    exact ⟨hp.integrable_mul hi hj, hp.integral_fun_mul_eq_mul_integral
      hi.aestronglyMeasurable hj.aestronglyMeasurable⟩
  have htwo (n : ℕ) : ∫ w, S n w ^ 2 ∂P = n * v := by
    induction n with
    | zero => simp [S]
    | succ n ih =>
      have h := hprod n 1 1 (by decide) (by decide)
      have hcross : (∫ w, S n w * Y n w ∂P) = 0 := by simpa [hsm, hm] using h.2
      have hcrossI : Integrable (fun w ↦ S n w * Y n w) P := by simpa using h.1
      have he : (fun w ↦ S (n+1) w ^ 2) =
          fun w ↦ S n w ^ 2 + 2 * (S n w * Y n w) + Y n w ^ 2 := by
        funext w
        simp only [S, Finset.sum_range_succ]
        ring
      rw [he, integral_add_fun (f := fun w ↦ S n w ^ 2 + 2 * (S n w * Y n w)) ((integrable_pow_of_four (hs n) 2 (by decide)).add
        (hcrossI.const_mul 2)) (integrable_pow_of_four (h4 n) 2 (by decide)),
        integral_add_fun (integrable_pow_of_four (hs n) 2 (by decide)) (hcrossI.const_mul 2),
        integral_const_mul, hcross, ih, hv]
      push_cast
      ring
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
    have hI := integrable_pow_of_four (hs n) 4 (by decide)
    rw [he, integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1) + 6 * (S n w ^ 2 * Y n w ^ 2) + 4 * (S n w ^ 1 * Y n w ^ 3)) (((hI.add (h31.1.const_mul 4)).add (h22.1.const_mul 6)).add
      (h13.1.const_mul 4)) (integrable_pow_of_four (h4 n) 4 (by decide)),
      integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1) + 6 * (S n w ^ 2 * Y n w ^ 2)) ((hI.add (h31.1.const_mul 4)).add (h22.1.const_mul 6)) (h13.1.const_mul 4),
      integral_add_fun (f := fun w ↦ S n w ^ 4 + 4 * (S n w ^ 3 * Y n w ^ 1)) (hI.add (h31.1.const_mul 4)) (h22.1.const_mul 6),
      integral_add_fun hI (h31.1.const_mul 4), integral_const_mul, integral_const_mul,
      integral_const_mul, h31z, h13z, h22.2, htwo, hv, hq, ih]
    push_cast
    ring

/-- The fourth moment of the root-n normalized sum is uniformly bounded
by three times the common fourth moment, including the empty sum. -/
theorem normalized_fourthMoment_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h4 : ∀ i, MemLp (Y i) 4 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4) (n : ℕ) :
    (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ 4 ∂P) ≤ 3 * m4 := by
  have hm4 : 0 ≤ m4 := by rw [← hq 0]; exact integral_nonneg fun w ↦ by positivity
  have hv4 : v ^ 2 ≤ m4 := by
    have hi := integrable_pow_of_four (h4 0) 2 (by decide)
    have hj := integrable_pow_of_four (h4 0) 4 (by decide)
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
  cases n with
  | zero => simp; exact by linarith
  | succ n =>
    have hn : (0 : ℝ) < n + 1 := by positivity
    have hs : Real.sqrt ((n : ℝ) + 1) ^ 2 = (n : ℝ) + 1 :=
      Real.sq_sqrt hn.le
    simp only [Nat.cast_succ, mul_pow]
    rw [integral_const_mul]
    have he := fourthMoment_sum hind h4 hm hv hq (n+1)
    push_cast at he
    rw [he, inv_pow, show Real.sqrt ((n : ℝ) + 1) ^ 4 = ((n : ℝ) + 1)^2 by
      rw [show (4 : ℕ) = 2*2 by decide, pow_mul, hs]]
    rw [inv_mul_eq_div, div_le_iff₀ (by positivity)]
    have hh := mul_le_mul_of_nonneg_left hv4 (show 0 ≤ 3 * ((n : ℝ)+1) * ((n : ℝ)+1-1) by have := Nat.cast_nonneg (α := ℝ) n; nlinarith)
    nlinarith

/-- Apply the uniform fourth-moment estimate to an iid observation sample. -/
theorem iid_normalized_fourthMoment_le {X : Type*} [MeasurableSpace X]
    {ν : Measure X} (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h4 : MemLp f 4 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w) ^ 4 ∂P) ≤ 3 * ∫ x, f x ^ 4 ∂ν := by
  let Y (i : ℕ) := f ∘ sample.obs i
  have hid (i : ℕ) : IdentDistrib (sample.obs i) id P ν := by
    refine ⟨(sample.law i).aemeasurable, aemeasurable_id, ?_⟩
    rw [(sample.law i).map_eq, Measure.map_id]
  have hy (i : ℕ) : IdentDistrib (Y i) f P ν := by simpa [Y] using (hid i).comp hf
  have hY : iIndepFun Y P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he (i k : ℕ) : ∫ w, Y i w ^ k ∂P = ∫ x, f x ^ k ∂ν :=
    ((hy i).comp (measurable_id.pow_const k)).integral_eq
  exact normalized_fourthMoment_le hY (fun i ↦ (hy i).memLp_iff.mpr h4)
    (fun i ↦ (hy i).integral_eq.trans hm) (fun i ↦ he i 2) (fun i ↦ he i 4) n

/-- Centering increases the fourth moment by at most a factor 16. -/
theorem centered_fourthMoment_le {f : Ω → ℝ} (hf : MemLp f 4 P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ 4 ∂P) ≤ 16 * ∫ w, f w ^ 4 ∂P := by
  let m := ∫ w, f w ∂P
  have hi := integrable_pow_of_four hf 4 (by decide)
  have hj : m ^ 4 ≤ ∫ w, f w ^ 4 ∂P :=
    (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 4) from
      (show Even (4 : ℕ) by decide).convexOn_pow).map_integral_le
      (continuous_pow 4).continuousOn isClosed_univ (by simp)
      (hf.integrable (by norm_num)) hi
  have hc : MemLp (fun w ↦ f w - m) 4 P := hf.sub (memLp_const _)
  calc
    _ ≤ ∫ w, 8 * (f w ^ 4 + m ^ 4) ∂P := by
      apply integral_mono (integrable_pow_of_four hc 4 (by decide))
        ((hi.add (integrable_const _)).const_mul _)
      intro w
      change (f w - m)^4 ≤ 8 * (f w ^ 4 + m ^ 4)
      have hh : 0 ≤ (f w + m)^2 * (5 * (f w - m)^2 + 2 * ((f w)^2 + m^2)) := by positivity
      nlinarith only [hh]
    _ = 8 * ((∫ w, f w ^ 4 ∂P) + m ^ 4) := by
      rw [integral_const_mul, integral_add hi (integrable_const _), integral_const]
      simp
    _ ≤ _ := by linarith

end Asymptotics.Chaining
end
