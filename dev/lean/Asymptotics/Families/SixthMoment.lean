module

public import Asymptotics.Chaining.FourthMoment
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

omit [IsProbabilityMeasure P] in
private theorem integral_sub_fun {f g : Ω → ℝ} (hf : Integrable f P) (hg : Integrable g P) :
    (∫ w, f w - g w ∂P) = (∫ w, f w ∂P) - ∫ w, g w ∂P := integral_sub hf hg

theorem integrable_pow_of_six {f : Ω → ℝ} (hf : MemLp f 6 P)
    (k : ℕ) (hk : k ≤ 6) : Integrable (fun w ↦ f w ^ k) P := by
  by_cases h : k = 0
  · simp [h]
  have hp : MemLp f (k : ℝ≥0∞) P := hf.mono_exponent (by exact_mod_cast hk)
  have hi := hp.integrable_norm_pow h
  apply hi.mono' (hf.aestronglyMeasurable.pow k)
  filter_upwards with w
  simp [norm_pow]

/-- Sixth moments of centered independent real sums grow at most cubically. -/
theorem sixthMoment_sum_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h6 : ∀ i, MemLp (Y i) 6 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 m6 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4)
    (hsi : ∀ i, ∫ w, Y i w ^ 6 ∂P = m6) (n : ℕ) :
    (∫ w, (∑ i ∈ Finset.range n, Y i w) ^ 6 ∂P) ≤ 100 * (n : ℝ)^3 * m6 := by
  let S (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n, Y i w
  have hs (n : ℕ) : MemLp (S n) 6 P := by
    exact memLp_finsetSum _ (fun i _ ↦ h6 i)
  have hsm (n : ℕ) : ∫ w, S n w ∂P = 0 := by
    rw [show S n = fun w ↦ ∑ i ∈ Finset.range n, Y i w from rfl,
      integral_finsetSum _ (fun i _ ↦ (h6 i).integrable (by norm_num))]
    simp [hm]
  have hprod (n a b : ℕ) (ha : a ≤ 6) (hb : b ≤ 6) :
      Integrable (fun w ↦ S n w ^ a * Y n w ^ b) P ∧
      (∫ w, S n w ^ a * Y n w ^ b ∂P) =
        (∫ w, S n w ^ a ∂P) * (∫ w, Y n w ^ b ∂P) := by
    have h := hind.indepFun_sum_range_succ₀ (fun i ↦ (h6 i).aestronglyMeasurable.aemeasurable) n
    have h' : IndepFun (S n) (Y n) P := by
      convert h using 1
      funext w
      simp [S, Finset.sum_apply]
    have hp := h'.comp (measurable_id.pow_const a) (measurable_id.pow_const b)
    have hi := integrable_pow_of_six (hs n) a ha
    have hj := integrable_pow_of_six (h6 n) b hb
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
      rw [he, integral_add_fun (f := fun w ↦ S n w ^ 2 + 2 * (S n w * Y n w)) ((integrable_pow_of_six (hs n) 2 (by decide)).add
        (hcrossI.const_mul 2)) (integrable_pow_of_six (h6 n) 2 (by decide)),
        integral_add_fun (integrable_pow_of_six (hs n) 2 (by decide)) (hcrossI.const_mul 2),
        integral_const_mul, hcross, ih, hv]
      push_cast
      ring
  have hv0 : 0 ≤ v := by rw [← hv 0]; exact integral_nonneg fun _ ↦ by positivity
  have hm60 : 0 ≤ m6 := by rw [← hsi 0]; exact integral_nonneg fun _ ↦ by positivity
  have hvm : v*m4 ≤ m6 := by
    have hi2 := integrable_pow_of_six (h6 0) 2 (by decide)
    have hi4 := integrable_pow_of_six (h6 0) 4 (by decide)
    have hi6 := integrable_pow_of_six (h6 0) 6 (by decide)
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
    have hi2 := integrable_pow_of_six (h6 0) 2 (by decide)
    have hi6 := integrable_pow_of_six (h6 0) 6 (by decide)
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
    have hI := integrable_pow_of_six (hs n) 6 (by decide)
    have hJ := integrable_pow_of_six (h6 n) 6 (by decide)
    have he : (∫ w, S (n+1) w^6 ∂P) ≤
        ∫ w, S n w^6 + 6*(S n w^5 * Y n w^1) + 25*(S n w^4 * Y n w^2) +
          25*(S n w^2 * Y n w^4) + 6*(S n w^1 * Y n w^5) + Y n w^6 ∂P := by
      apply integral_mono (integrable_pow_of_six (hs (n+1)) 6 (by decide))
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

theorem normalized_sixthMoment_le {Y : ℕ → Ω → ℝ} (hind : iIndepFun Y P)
    (h6 : ∀ i, MemLp (Y i) 6 P)
    (hm : ∀ i, ∫ w, Y i w ∂P = 0)
    {v m4 m6 : ℝ} (hv : ∀ i, ∫ w, Y i w ^ 2 ∂P = v)
    (hq : ∀ i, ∫ w, Y i w ^ 4 ∂P = m4)
    (hsi : ∀ i, ∫ w, Y i w ^ 6 ∂P = m6) (n : ℕ) :
    (∫ w, ((Real.sqrt (n : ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y i w) ^ 6 ∂P) ≤ 100 * m6 := by
  have hm6 : 0 ≤ m6 := by rw [← hsi 0]; exact integral_nonneg fun _ ↦ by positivity
  cases n with
  | zero => simp; linarith
  | succ n =>
    have hn : (0 : ℝ) < n + 1 := by positivity
    have hs : Real.sqrt ((n : ℝ) + 1) ^ 2 = (n : ℝ) + 1 := Real.sq_sqrt hn.le
    simp only [Nat.cast_succ,mul_pow]
    rw [integral_const_mul, inv_pow, show Real.sqrt ((n : ℝ) + 1) ^ 6 = ((n : ℝ)+1)^3 by
      rw [show (6:ℕ)=2*3 by decide,pow_mul,hs],inv_mul_eq_div,div_le_iff₀ (by positivity)]
    have he := sixthMoment_sum_le hind h6 hm hv hq hsi (n+1)
    push_cast at he
    linarith

theorem iid_normalized_sixthMoment_le {X : Type*} [MeasurableSpace X]
    {ν : Measure X} (sample : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h6 : MemLp f 6 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ w, (normalizedScore sample f n w) ^ 6 ∂P) ≤ 100 * ∫ x, f x ^ 6 ∂ν := by
  let Y (i : ℕ) := f ∘ sample.obs i
  have hid (i : ℕ) : IdentDistrib (sample.obs i) id P ν := by
    refine ⟨(sample.law i).aemeasurable, aemeasurable_id, ?_⟩
    rw [(sample.law i).map_eq, Measure.map_id]
  have hy (i : ℕ) : IdentDistrib (Y i) f P ν := by simpa [Y] using (hid i).comp hf
  have hY : iIndepFun Y P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he (i k : ℕ) : ∫ w, Y i w ^ k ∂P = ∫ x, f x ^ k ∂ν :=
    ((hy i).comp (measurable_id.pow_const k)).integral_eq
  exact normalized_sixthMoment_le hY (fun i ↦ (hy i).memLp_iff.mpr h6)
    (fun i ↦ (hy i).integral_eq.trans hm) (fun i ↦ he i 2) (fun i ↦ he i 4) (fun i ↦ he i 6) n

theorem centered_sixthMoment_le {f : Ω → ℝ} (hf : MemLp f 6 P) :
    (∫ w, (f w - ∫ x, f x ∂P) ^ 6 ∂P) ≤ 64 * ∫ w, f w ^ 6 ∂P := by
  let m := ∫ w, f w ∂P
  have hi := integrable_pow_of_six hf 6 (by decide)
  have hj : m ^ 6 ≤ ∫ w, f w ^ 6 ∂P :=
    (show ConvexOn ℝ Set.univ (fun x : ℝ ↦ x ^ 6) from
      (show Even (6 : ℕ) by decide).convexOn_pow).map_integral_le
      (continuous_pow 6).continuousOn isClosed_univ (by simp)
      (hf.integrable (by norm_num)) hi
  have hc : MemLp (fun w ↦ f w - m) 6 P := hf.sub (memLp_const _)
  calc
    _ ≤ ∫ w, 32 * (f w ^ 6 + m ^ 6) ∂P := by
      apply integral_mono (integrable_pow_of_six hc 6 (by decide))
        ((hi.add (integrable_const _)).const_mul _)
      intro w
      change (f w - m)^6 ≤ 32 * (f w ^ 6 + m ^ 6)
      have hh : 0 ≤ (f w + m)^2 * (15*(f w-m)^4+15*(f w-m)^2*(f w+m)^2+(f w+m)^4) := by positivity
      nlinarith only [hh]
    _ = 32 * ((∫ w, f w ^ 6 ∂P) + m ^ 6) := by
      rw [integral_const_mul, integral_add hi (integrable_const _), integral_const]
      simp
    _ ≤ _ := by linarith

end Asymptotics.Chaining
end
