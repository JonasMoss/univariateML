module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Distributions.Poisson.Basic
public import Mathlib.Probability.CentralLimitTheorem
public import UnivariateML.Family.Discrete
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false

/-! # The moving-rate Poisson limit in the dossier rate coordinate -/

public section

open Filter Topology MeasureTheory ProbabilityTheory
open scoped Real NNReal

namespace Asymptotics.Uniform.Poisson

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
variable {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]

/-- The extended Poisson MLE is the sample mean, including rate zero on all-zero rows. -/
@[expose] noncomputable def estimate {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) : ℝ :=
  (∑ i ∈ Finset.range n, (sample n).obs i x : ℝ) / n

omit [∀ n, IsProbabilityMeasure (P n)] in
/-- The row estimate maximizes the repository's reduced Poisson likelihood
over nonnegative rates, including the zero-rate fit on an all-zero row. -/
theorem estimate_isMaxOn {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) (n : ℕ) (x : Ω n) :
    IsMaxOn (UnivariateML.Discrete.Poisson.likelihood (estimate sample n x))
      (Set.Ici 0) (estimate sample n x) := by
  have hn : 0 ≤ estimate sample n x :=
    div_nonneg (Finset.sum_nonneg fun _ _ ↦ Nat.cast_nonneg _) (Nat.cast_nonneg _)
  exact (UnivariateML.Discrete.Poisson.unique_mle hn _ hn).2 rfl

private theorem small_exp_remainder {u : ℝ} (hu : |u| ≤ 1) :
    ‖Complex.exp ((u : ℂ) * Complex.I) - 1 - (u : ℂ) * Complex.I + (u : ℂ)^2 / 2‖
      ≤ |u|^3 * Real.exp 1 := by
  have h := Complex.norm_exp_sub_sum_le_norm_mul_exp ((u : ℂ) * Complex.I) 3
  norm_num [Finset.sum_range_succ, Complex.norm_mul] at h
  rw [mul_pow, Complex.I_sq] at h
  convert h.trans (mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr hu) (by positivity)) using 1
  congr 1
  ring

/-- The Poisson rate MLE along any convergent sequence of rates, on the root-n scale.
The argument uses the exact Poisson characteristic function. -/
theorem mle_limit {r : ℕ → ℝ≥0}
    (sample : ∀ n, IIDSample (P n) (poissonMeasure (r n))) {r₀ : ℝ≥0}
    (hr : Tendsto r atTop (𝓝 r₀)) :
    TendstoInDistribution
      (fun (n : ℕ) x ↦ √(n : ℝ) * (estimate sample n x - r n)) atTop id P (gaussianReal 0 r₀) := by
  let X (n : ℕ) (i : ℕ) (x : Ω n) : ℝ := (sample n).obs i x
  have hcast : Measurable (fun k : ℕ ↦ (k : ℝ)) := .of_discrete
  have hX (n i : ℕ) : AEMeasurable (X n i) (P n) :=
    hcast.comp_aemeasurable ((sample n).law i).aemeasurable
  have hm (n : ℕ) : AEMeasurable (fun x ↦ √(n : ℝ) * (estimate sample n x - r n)) (P n) := by
    have hsum := Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦ hX n i)
    change AEMeasurable (fun x ↦ √(n : ℝ) * ((∑ i ∈ Finset.range n, X n i x) / n - r n)) (P n)
    fun_prop
  apply TendstoInDistribution.of_tendsto_charFun hm aemeasurable_id
  intro t
  rw [Measure.map_id, charFun_gaussianReal]
  let u (n : ℕ) := (√(n : ℝ))⁻¹ * t
  let rem (z : ℝ) := Complex.exp ((z : ℂ) * Complex.I) - 1 - (z : ℂ) * Complex.I + (z : ℂ)^2 / 2
  have hu : Tendsto u atTop (𝓝 0) := by
    simpa [u] using (tendsto_inv_atTop_zero.comp
      (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).mul_const t
  have hr' : Tendsto (fun n ↦ (r n : ℝ)) atTop (𝓝 (r₀ : ℝ)) :=
    NNReal.continuous_coe.continuousAt.tendsto.comp hr
  have hu2 (n : ℕ) (hn : n ≠ 0) : (n : ℝ) * u n ^ 2 = t ^ 2 := by
    have h : (n : ℝ) ≠ 0 := by exact_mod_cast hn
    dsimp only [u]
    rw [mul_pow, ← mul_assoc, inv_pow, Real.sq_sqrt (Nat.cast_nonneg _),
      mul_inv_cancel₀ h, one_mul]
  have hrem : Tendsto (fun (n : ℕ) ↦ (n : ℂ) * rem (u n)) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_
      (show Tendsto (fun n ↦ t^2 * |u n| * Real.exp 1) atTop (𝓝 0) by
        simpa using ((continuous_abs.tendsto 0).comp hu |>.const_mul (t^2)).mul_const (Real.exp 1))
    filter_upwards [eventually_ne_atTop (0 : ℕ),
      ((continuous_abs.tendsto 0).comp hu).eventually_le_const (by norm_num : |(0 : ℝ)| < 1)]
      with n hn hsmall
    rw [norm_mul, Complex.norm_natCast]
    calc
      _ ≤ (n : ℝ) * (|u n|^3 * Real.exp 1) :=
        mul_le_mul_of_nonneg_left (small_exp_remainder hsmall) (Nat.cast_nonneg _)
      _ = _ := by rw [pow_succ, sq_abs, ← mul_assoc, ← mul_assoc, hu2 n hn]
  have hlim : Tendsto (fun (n : ℕ) ↦ (n : ℂ) * (r n : ℝ) * rem (u n) -
      (r n : ℝ) * (t : ℂ)^2 / 2) atTop (𝓝 (-(r₀ : ℝ) * (t : ℂ)^2 / 2)) := by
    have hc := (Complex.continuous_ofReal.tendsto (r₀ : ℝ)).comp hr'
    have hs := (hc.mul hrem).sub ((hc.mul_const ((t : ℂ)^2)).div_const 2)
    simp only [mul_zero, zero_sub] at hs
    convert hs using 1
    · funext n
      simp only [Function.comp_apply]
      ring
    · congr 1
      ring
  simp only [Complex.ofReal_zero, mul_zero, zero_mul, zero_sub, ← neg_div, ← neg_mul]
  apply (Complex.continuous_exp.tendsto _ |>.comp hlim).congr'
  filter_upwards [eventually_ne_atTop (0 : ℕ)] with n hn
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn
  have hs : √(n : ℝ) ≠ 0 := Real.sqrt_ne_zero'.mpr (by positivity)
  let S := fun x ↦ ∑ i ∈ Finset.range n, X n i x
  have hS : AEMeasurable S (P n) :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ hX n i
  let f := fun x ↦ (√(n : ℝ))⁻¹ * S x
  let b := -(√(n : ℝ) * r n)
  have hf : AEMeasurable f (P n) := by dsimp [f]; fun_prop
  have he : (fun x ↦ √(n : ℝ) * (estimate sample n x - r n)) = (· + b) ∘ f := by
    funext x
    have hsq := Real.sq_sqrt (Nat.cast_nonneg n)
    change √(n : ℝ) * (S x / n - r n) = _
    dsimp [f, b]
    field_simp
    linear_combination S x * hsq
  have hind : iIndepFun (X n) (P n) := (sample n).independent.comp (fun _ k ↦ (k : ℝ))
    (fun _ ↦ hcast)
  have hid (i : ℕ) := ((sample n).identDistrib i 0).comp hcast
  have hmap : (P n).map (X n 0) = (poissonMeasure (r n)).map (fun k : ℕ ↦ (k : ℝ)) := by
    rw [show X n 0 = (fun k : ℕ ↦ (k : ℝ)) ∘ (sample n).obs 0 from rfl,
      ← AEMeasurable.map_map_of_aemeasurable hcast.aemeasurable ((sample n).law 0).aemeasurable,
      ((sample n).law 0).map_eq]
  rw [he, ← AEMeasurable.map_map_of_aemeasurable (by fun_prop) hf, charFun_map_add_const]
  unfold f S
  rw [charFun_inv_sqrt_mul_sum hind hid, hmap, charFun_map_cast_poissonMeasure,
    ← Complex.exp_nat_mul, ← Complex.exp_add]
  dsimp [Function.comp_def]
  congr 1
  have huc : (n : ℂ) * (u n : ℂ)^2 = (t : ℂ)^2 := by exact_mod_cast hu2 n hn
  have hib : ((b * t : ℝ) : ℂ) = -(n : ℂ) * (r n : ℝ) * (u n : ℝ) := by
    have hb : b * t = -(n : ℝ) * (r n : ℝ) * u n := by
      dsimp [b, u]
      field_simp
      linear_combination -(r n : ℝ) * t * Real.sq_sqrt (Nat.cast_nonneg n)
    exact_mod_cast hb
  change _ = (n : ℂ) * ((r n : ℝ) * (Complex.exp ((u n : ℂ) * Complex.I) - 1)) +
    ((t * b : ℝ) : ℂ) * Complex.I
  rw [mul_comm t b]
  rw [hib]
  unfold rem
  linear_combination ((r n : ℝ) : ℂ) / 2 * huc

end Asymptotics.Uniform.Poisson

end
