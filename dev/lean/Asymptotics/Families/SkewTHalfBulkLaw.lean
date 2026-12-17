module

public import Asymptotics.Basic.RowMean
public import Asymptotics.Families.SkewTHalfBulk
public import Asymptotics.Families.SkewTHalfMoments
public import Asymptotics.Families.SkewTHalfRace
public import Asymptotics.Families.HalfStudentNormalBulk
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Strong laws for the skew-t location expansion on the spacing space

At positive inverse degrees of freedom the location score and its envelope
are bounded. At the Gaussian endpoint their fourth moments are controlled
by the even moments of the half-normal law.

## Deviations

The almost-sure statements concern the ordered observations coupled by
exponential spacings.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfBulkLaw
open Twopiece4GedPathLaw SkewTHalfRace SkewTHalfBulk
open HalfStudentFiniteTruth (H Q probability)
open HalfStudentFiniteHeldDrift (locScore score_bound score_means)
open SkewTHalfMoments (Q_zero)

variable {b t : ℝ}

private noncomputable def productSample (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ ν)) ν where
  obs i ω := ω i
  independent := by
    rw [iIndepFun_iff_map_fun_eq_infinitePi_map (by fun_prop)]
    change (Measure.infinitePi (fun _ : ℕ ↦ ν)).map id = _
    rw [Measure.map_id]
    simp_rw [Measure.infinitePi_map_eval]
  law i := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ ν) i).hasLaw

private theorem mean_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (Q b t))
    {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    IdentDistrib (fun x ↦ (n : ℝ)⁻¹ * ∑ i, f (obs b t n x i)) (empiricalMean s f n)
      stdExpSpace P := by
  let F (y : Fin n → ℝ) := (n : ℝ)⁻¹ * ∑ i, f (y i)
  have hF : Measurable F := by unfold F; fun_prop
  have he : empiricalMean s f n = fun w ↦ F (fun i ↦ s.obs i.val w) := by
    funext w
    unfold F empiricalMean
    rw [Fin.sum_univ_eq_sum_range (f := fun i ↦ f (s.obs i w))]
    rfl
  rw [he]
  refine ⟨(hF.comp (obs_measurable hb ht n)).aemeasurable,
    hF.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable),
    (iid_law hb ht s hF ?_).symm⟩
  intro σ y
  exact congrArg (fun a : ℝ ↦ (n : ℝ)⁻¹ * a) (Equiv.sum_comp σ (fun i ↦ f (y i)))

theorem mean_ae (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {f : ℝ → ℝ}
    (hf : Measurable f) (hp : MemLp f 4 (Q b t)) :
    ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ avg (obs b t n x) f)
      atTop (𝓝 (∫ z, f z ∂Q b t)) := by
  let _ := probability hb ht
  exact RowMean.tendsto (productSample (Q b t)) hf hp
    (mean_law hb ht (productSample (Q b t)) hf)

private theorem normal_pow (hb : 0 < b) (k : ℕ) :
    MemLp (fun x : ℝ ↦ x ^ k) 4 (Q b 0) := by
  rw [Q_zero hb]
  have hf : Measurable (fun x : ℝ ↦ x ^ k) := by fun_prop
  apply (integrable_norm_rpow_iff hf.aestronglyMeasurable (by norm_num) (by norm_num)).mp
  have h := (HalfStudentNormalBulk.even_integrable hb (k * 2)).const_mul (b ^ (2*(k*2)))
  convert h using 1
  · funext z
    rw [div_pow, mul_div_cancel₀ _ (pow_ne_zero _ hb.ne'), show 2 * (k * 2) = k * 4 by ring]
    norm_num [Real.norm_eq_abs, pow_mul]
    rw [pow_abs, (show Even (4 : ℕ) from ⟨2, rfl⟩).pow_abs]

private theorem normal_mem (hb : 0 < b) :
    MemLp (locScore b 0) 4 (Q b 0) ∧ MemLp (env b 0) 4 (Q b 0) := by
  constructor
  · exact ((normal_pow hb 1).mul_const ((b ^ 2)⁻¹)).ae_eq (ae_of_all _ fun x ↦ by
      simp [locScore, div_eq_mul_inv])
  · have h := ((normal_pow hb 1).norm.const_mul ((b ^ 2)⁻¹)).add
      ((normal_pow hb 3).norm.const_mul ((b ^ 4)⁻¹))
    exact h.ae_eq (ae_of_all _ fun x ↦ by
      simp only [Pi.add_apply, Real.norm_eq_abs, pow_one, env, locScore, add_zero, zero_mul,
        one_mul, abs_div, abs_of_nonneg (sq_nonneg b), abs_pow]
      rw [show |x| ^ 3 = |x| * x^2 by rw [pow_succ, sq_abs, mul_comm]]
      ring)

private theorem normal_mean (hb : 0 < b) :
    (∫ x, locScore b 0 x ∂Q b 0) = H b 0 0 := by
  rw [Q_zero hb, HalfStudentNormalConfine.Q]
  simp only [locScore, add_zero, zero_mul, one_mul]
  rw [integral_div, HalfNormalProfileRate.moment_one (show 0 < sqrt 2 * b by positivity)]
  rw [HalfNormalProfileRate.m, H, HalfStudentNormalConfine.kernel_normal,
    zero_div, zero_pow (by decide : 2 ≠ 0), zero_div, sub_zero,
    neg_div, exp_neg, ← log_sqrt (by positivity : 0 ≤ 2*π),
    exp_log (by positivity), sqrt_mul (by norm_num)]
  field_simp
  nlinarith [sq_sqrt (by norm_num : (0 : ℝ) ≤ 2)]

theorem good_ae (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    ∀ᵐ x ∂stdExpSpace, Good b t (N := id) (fun n ↦ obs b t n x) := by
  let _ := probability hb ht
  have hs : Measurable (locScore b t) := by unfold locScore; fun_prop
  have he : Measurable (env b t) := by unfold env; fun_prop
  have hm : (∫ x, locScore b t x ∂Q b t) = H b t 0 := by
    rcases ht.1.eq_or_lt with h | h
    · subst t; exact normal_mean hb
    · exact (score_means hb h ht.2).1
  have hmem : MemLp (locScore b t) 4 (Q b t) ∧ MemLp (env b t) 4 (Q b t) := by
    rcases ht.1.eq_or_lt with h | h
    · subst t; exact normal_mem hb
    let C := (1+t) * (1/b^2 + 1/t)
    constructor
    · exact MemLp.of_bound hs.aestronglyMeasurable C (ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs]; exact (score_bound hb h x).1)
    · apply MemLp.of_bound he.aestronglyMeasurable (C * (1 + 1/t))
      refine ae_of_all _ fun x ↦ ?_
      have hr : x^2 / (b^2 + t*x^2) ≤ 1/t := by
        rw [div_le_div_iff₀ (by positivity) h]
        nlinarith [sq_nonneg b]
      rw [Real.norm_eq_abs, env, abs_of_nonneg (by positivity)]
      exact mul_le_mul (score_bound hb h x).1 (by linarith) (by positivity) (by positivity)
  have h₁ := mean_ae hb ht hs hmem.1
  rw [hm] at h₁
  filter_upwards [h₁, mean_ae hb ht he hmem.2] with x h₁ h₂
  exact ⟨h₁, h₂⟩

#print axioms good_ae

end Asymptotics.SkewTHalfBulkLaw
end
